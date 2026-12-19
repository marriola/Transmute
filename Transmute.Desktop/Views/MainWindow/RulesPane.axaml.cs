// Project:     Transmute.Desktop
// Module:      Rules pane
// Copyright:   (c) 2026 Matt Arriola
// License:     MIT

using Avalonia.Controls;
using Avalonia.Controls.Primitives;
using Avalonia.Input;
using Avalonia.Interactivity;
using Avalonia.Media;
using Avalonia.Platform.Storage;
using Avalonia.Styling;
using Avalonia.Threading;
using Avalonia.VisualTree;
using Microsoft.Extensions.DependencyInjection;
using MsBox.Avalonia;
using MsBox.Avalonia.Enums;
using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text.Json;
using System.Text.RegularExpressions;
using System.Threading.Tasks;
using Transmute.Desktop.Extensions;
using Transmute.Desktop.Models;
using Transmute.Desktop.Services;
using Transmute.Desktop.ViewModels;

namespace Transmute.Desktop.Views;

public partial class RulesPane : UserControl
{

    private static readonly JsonSerializerOptions _jsonSerializerOptions = new() { TypeInfoResolver = AppJsonContext.Default };

    private static readonly Dictionary<string, string> _keyCompositions = JsonSerializer.Deserialize<Dictionary<string, string>>(Properties.Resources.KeyCompositions, _jsonSerializerOptions)!;

    [GeneratedRegex(@"line (?<line>\d+), column (?<column>\d+)( \(offset (?<offset>\d+)\))?")]
    private static partial Regex LineColumnOffsetRegex();

    private static readonly Regex RE_ERROR_POSITION = LineColumnOffsetRegex();

    private static readonly IBrush DarkModeHyperlinkBrush = new SolidColorBrush(Color.FromRgb(114, 199, 177));

    public RulesPaneViewModel ViewModel => (RulesPaneViewModel)DataContext;

    private MainWindow MainWindow => this.FindAncestorOfType<MainWindow>();

    private readonly ConfigurationService _configurationService = App.Current.Services?.GetService<ConfigurationService>()!;

    private readonly ErrorService _errorService = App.Current.Services?.GetService<ErrorService>()!;

    private readonly IBrush _defaultHyperlinkBrush;

    private bool _dontUpdateNavigationStack = false;

    private readonly List<FilePickerFileType> _ruleFileTypes = [
        new FilePickerFileType("Sound change rule files") { Patterns = [ "*.sc" ] },
        new FilePickerFileType("Any") { Patterns = [ "*.*" ] }
    ];

    private readonly DispatcherTimer _navigationListUpdateTimer = new() { Interval = TimeSpan.FromMilliseconds(1000) };

    private NavigationEntry? _lastNavigationEntry = null;

    public RulesPane()
    {
        InitializeComponent();

        _defaultHyperlinkBrush = Rules.TextArea.TextView.LinkTextForegroundBrush;
        SetHyperlinkColor();
        _configurationService.OSThemeChange += (sender, theme) => SetHyperlinkColor(theme);

        Rules.Options.HighlightCurrentLine = true;
        Rules.Options.AllowScrollBelowDocument = false;
        Rules.Options.WordWrapIndentation = 4;
        Rules.Options.EnableImeSupport = false;

        if (_configurationService != null)
        {
            Rules.WordWrap = _configurationService.Configuration.WordWrap;
        }

        Rules.AddIpaComposition();
        Rules.AddHandler(KeyDownEvent, Rules_KeyDown, RoutingStrategies.Tunnel);
        Rules.AddHandler(KeyUpEvent, Rules_KeyUp, RoutingStrategies.Tunnel);

        _navigationListUpdateTimer.Tick += UpdateNavigationList;
    }

    private void SetHyperlinkColor(ThemeVariant? themeVariant = null)
    {
        Rules.TextArea.TextView.LinkTextForegroundBrush = (themeVariant ?? _configurationService.Configuration.ThemeVariant) == ThemeVariant.Light
            ? _defaultHyperlinkBrush
            : DarkModeHyperlinkBrush;
    }

    public void BeginSearch()
    {
        SearchFlyout.IsReplaceMode = false;
        FlyoutBase.ShowAttachedFlyout(Rules);
    }

    public void BeginReplace()
    {
        SearchFlyout.IsReplaceMode = true;
        FlyoutBase.ShowAttachedFlyout(Rules);
    }

    public void SetWordWrap(bool wordWrap)
    {
        Rules.WordWrap = wordWrap;
    }

    public void SelectRuleTab(string tabIndexString)
    {
        var tabIndex = int.Parse(tabIndexString);
        ViewModel.RulesTab = tabIndex;

        if (tabIndex == 0)
        {
            Rules.Focus();
        }
        else if (tabIndex == 1)
        {
            SelectedTransitionTable.Focus();
        }
    }

    public void FocusNavigationList()
    {
        if (ViewModel.ShowRules)
        {
            HighlightedRule.Focus();
            HighlightedRule.IsDropDownOpen = true;
        }
        else if (ViewModel.ShowTransitionTables)
        {
            SelectedTransitionTable.Focus();
            SelectedTransitionTable.IsDropDownOpen = true;
        }
    }

    public void GoToSymbol()
    {
        int startIndex = Rules.CaretOffset;
        int endIndex = Rules.CaretOffset;

        if (!char.IsAsciiLetter(Rules.Text[startIndex]))
        {
            startIndex--;
        }

        for ( ; startIndex >= 0; startIndex--)
        {
            if (!char.IsAsciiLetter(Rules.Text[startIndex]))
            {
                startIndex++;
                break;
            }
        }

        for ( ; endIndex <= Rules.Text.Length; endIndex++)
        {
            if (!char.IsAsciiLetter(Rules.Text[endIndex]))
            {
                endIndex--;
                break;
            }
        }

        if (startIndex > endIndex)
        {
            return;
        }

        var word = Rules.Text.Substring(startIndex, endIndex - startIndex + 1);

        if (ViewModel.NavigationList.FirstOrDefault(n => n.label == word) is NavigationEntry entry
            && entry.lineNumber is int lineNumber)
        {
            GoToLine(lineNumber);
        }
    }

    public void GoToDestination(string destination)
    {
        TransitionTableGrid.SelectedItems.Clear();
        var destinations = ViewModel.CurrentTransitionTable.Where(t => t.Origin == destination);

        if (!destinations.Any())
        {
            return;
        }

        TransitionTableGrid.ScrollIntoView(destinations.Last(), null);

        foreach (var row in destinations)
        {
            TransitionTableGrid.SelectedItems.Add(row);
        }
    }

    public async Task PromptLine()
    {
        var win = new GoToLineWindow();
        win.LineNumber.Minimum = 1;
        win.LineNumber.Maximum = Rules.LineCount;
        win.LineCount.Text = Rules.LineCount.ToString();

        if (await win.ShowDialog<int?>(MainWindow) is int lineNumber)
        {
            GoToLine(lineNumber);
        }
    }

    public void GoToLine(int lineNumber, bool showRulesTab = true)
    {
        Dispatcher.UIThread.Post(async () =>
        {
            if (showRulesTab)
            {
                ViewModel.RulesTab = 0;
            }

            if (ViewModel.RulesTab == 0)
            {
                Rules.Focus();
            }

            Rules.ScrollToLine(lineNumber + 1);
            await Rules.HighlightLine(lineNumber, false);
            var newLocation = ViewModel.NavigationList.FirstOrDefault(n => n.lineNumber == lineNumber);
            ViewModel.NavigateTo(RulesPaneViewModel.GetOffset(Rules.Text, lineNumber), newLocation?.Description);
            UpdateHighlightedRuleSelection(lineNumber);
        });
    }

    public void GoToHistory(NavigationHistory entry)
    {
        Dispatcher.UIThread.Post(async () =>
        {
            Rules.ScrollToLine(entry.Line + 1);
            await Rules.HighlightLine(entry.Line, false);
            Rules.Focus();
            ViewModel.SelectHistory(entry);
            UpdateHighlightedRuleSelection(entry.Line);
        });
    }

    public void GoToError()
    {
        if (RE_ERROR_POSITION.Match(_errorService.Errors[0]) is var match)
        {
            var line = int.Parse(match.Groups["line"].Value);
            var column = int.Parse(match.Groups["column"].Value);
            var offset = match.Groups.ContainsKey("offset")
                ? int.Parse(match.Groups["offset"].Value)
                : LineToOffset(line) + column - 1;

            Rules.Focus();
            //await Rules.HighlightLine(line, _viewModel.RulesPaneViewModel.GoToHighlight);
            Rules.ScrollToLine(line);
            Rules.CaretOffset = offset;

            ViewModel.UpdateRulesPosition(Rules.CaretOffset);
        }
    }

    public void NavigateBack()
    {
        if (!ViewModel.CanGoBack)
        {
            return;
        }

        var (line, position, _) = ViewModel.NavigateBack();
        Rules.CaretOffset = position;
        Rules.ScrollToLine(line);
        UpdateHighlightedRuleSelection(line);
    }

    public void NavigateForward()
    {
        if (!ViewModel.CanGoForward)
        {
            return;
        }

        var (line, position, _) = ViewModel.NavigateForward();
        Rules.CaretOffset = position;
        Rules.ScrollToLine(line);
        UpdateHighlightedRuleSelection(line);
    }

    public async Task NewRules()
    {
        ViewModel.Reset();
    }

    public async Task OpenRules()
    {
        var file = await MainWindow.StorageProvider.OpenFilePickerAsync(new FilePickerOpenOptions
        {
            Title = "Open Rules",
            AllowMultiple = false,
            FileTypeFilter = _ruleFileTypes,
            SuggestedStartLocation = _configurationService.Configuration.CurrentDirectory != null
                ? await MainWindow.StorageProvider.TryGetFolderFromPathAsync(_configurationService.Configuration.CurrentDirectory)
                : null
        });

        if (file.Count == 0)
        {
            _configurationService.Configuration.CurrentDirectory = null;
            return;
        }

        _configurationService.Configuration.CurrentDirectory = Path.GetDirectoryName(file[0].Path.LocalPath);

        try
        {
            if (!await ViewModel.LoadRules(file[0].Path.LocalPath, await file[0].OpenReadAsync()))
            {
                GoToError();
                return;
            }

            Dispatcher.UIThread.Post(async () => ResetView());
        }
        catch (FileNotFoundException)
        {
            await MessageBoxManager.GetMessageBoxStandard("Transmute", $"File not found: {file[0].Path.LocalPath}", ButtonEnum.Ok, Icon.Error).ShowWindowDialogAsync(MainWindow);
        }
    }

    public async Task SaveRules() => await SaveRules(false);

    public async Task SaveRulesAs() => await SaveRules(true);

    public async Task<bool> SaveRules(bool saveAs)
    {
        var path = ViewModel.RulesPath;

        if (path == null || saveAs)
        {
            var file = await MainWindow.StorageProvider.SaveFilePickerAsync(new FilePickerSaveOptions
            {
                Title = "Save Rules",
                FileTypeChoices = _ruleFileTypes,
                SuggestedStartLocation = _configurationService.Configuration.CurrentDirectory != null
                    ? await MainWindow.StorageProvider.TryGetFolderFromPathAsync(_configurationService.Configuration.CurrentDirectory)
                    : null
            });

            if (file == null)
            {
                _configurationService.Configuration.CurrentDirectory = null;
                return false;
            }

            _configurationService.Configuration.CurrentDirectory = Path.GetDirectoryName(file.Path.LocalPath);
            path = file.Path.LocalPath;
        }

        using (var stream = new StreamWriter(path ?? ViewModel.RulesPath))
        {
            await stream.WriteAsync(Rules.Text);
        }

        Rules.Document.UndoStack.MarkAsOriginalFile();
        ViewModel.IsRulesDirty = false;
        return true;
    }

    /// <summary>
    /// Checks if the rules need to be saved before quitting or loading another rule set.
    /// </summary>
    /// <param name="storageProvider"></param>
    /// <returns>True if the user cancelled, false if the user chose to save or discard.</returns>
    public async Task<bool> CheckRulesDirty()
    {
        if (!ViewModel.IsRulesDirty)
        {
            return false;
        }

        switch (await MessageBoxManager.GetMessageBoxStandard("Transmute", "The rules have unsaved changes. Do you want to save your changes?", ButtonEnum.YesNoCancel).ShowWindowDialogAsync(MainWindow))
        {
            case ButtonResult.Yes:
                if (!await SaveRules(false))
                {
                    return true;
                }

                return false;

            case ButtonResult.No:
                return false;

            default:
                return true;
        }
    }

    public void SelectTransitionTable(NavigationEntry entry)
    {
        if (entry != SelectedTransitionTable.SelectedItem)
        {
            SelectedTransitionTable.SelectedItem = entry;
        }

        var index = ViewModel.TransitionTables.IndexOf(entry);
        ViewModel.LoadTransitionTable(index);
        GoToDestination("S");
    }

    protected override async void OnLoaded(RoutedEventArgs e)
    {
        base.OnLoaded(e);

        if (Design.IsDesignMode)
        {
            return;
        }

        foreach (var path in Program.Arguments.Reverse())
        {
            if (!path.ToLower().EndsWith(".sc"))
            {
                continue;
            }

            await OpenRules(path);
            break;
        }

        if (!_configurationService.IsNew)
        {
            if (_configurationService.Configuration.RulesFontFamily != null)
            {
                Rules.FontFamily = _configurationService.Configuration.RulesFontFamily;
            }

            if (_configurationService.Configuration.RulesFontSize > 0)
            {
                Rules.FontSize = _configurationService.Configuration.RulesFontSize;
            }

            if (_configurationService.Configuration.GridFontFamily != null)
            {
                TransitionTableGrid.FontFamily = _configurationService.Configuration.GridFontFamily;
            }

            if (_configurationService.Configuration.GridFontSize > 0)
            {
                TransitionTableGrid.FontSize = _configurationService.Configuration.GridFontSize;
            }
        }
    }

    internal async Task OpenRules(string path)
    {
        using Stream s = File.OpenRead(path);

        await ViewModel.LoadRules(path, s);
        ResetView();
    }

    private void ResetView()
    {
        HighlightedRule.ScrollViewer?.ScrollToHome();
        SelectedTransitionTable.ScrollViewer?.ScrollToHome();
        Rules.Focus();
        Rules.CaretOffset = 0;
        Rules.Document.UndoStack.MarkAsOriginalFile();
        ViewModel.IsRulesDirty = false;

        if (UpdateHighlightedRuleSelection(1) is NavigationEntry entry
            && entry.lineNumber is int lineNumber)
        {
            ViewModel.NavigateTo(0, entry.Description);
        }
        else
        {
            ViewModel.NavigateTo(0, "1");
        }
    }

    private void Rules_Tapped(object? sender, TappedEventArgs e)
    {
        ViewModel.UpdateRulesPosition(Rules.CaretOffset);

        if (UpdateSelectedRule() is NavigationEntry entry)
        {
            ViewModel.NavigateTo(Rules.CaretOffset, entry.Description);
        }
    }

    private void Rules_TextChanged(object? sender, EventArgs e)
    {
        if (ViewModel.IsLoading)
        {
            ViewModel.IsLoading = false;
        }
        else
        {
            ViewModel.IsRuleSetCompiled = false;
            _navigationListUpdateTimer.Stop();
            _navigationListUpdateTimer.Start();
        }
    }

    private void Rules_KeyUp(object? sender, KeyEventArgs e)
    {
        ViewModel.IsRulesDirty = !Rules.Document.UndoStack.IsOriginalFile;
        ViewModel.UpdateRulesPosition(Rules.CaretOffset);
        UpdateSelectedRule();
    }

    private void Rules_KeyDown(object? sender, KeyEventArgs e)
    {
        if (ViewModel.IpaFix && e.PhysicalKey == PhysicalKey.Space && e.KeySymbol == null)
        {
            // Workaround for space key not registering when using the IPA (SIL) keyboard layout for Keyman

            ViewModel.Rules.Text = ViewModel.Rules.Text.Insert(Rules.CaretOffset, " ");

            if (Rules.CaretOffset < ViewModel.Rules.Text.Length)
            {
                Rules.CaretOffset += 1;
            }
        }

        ViewModel.UpdateRulesPosition(Rules.CaretOffset);
        UpdateSelectedRule();
    }

    private void HighlightedRule_SelectionChanged(object? sender, SelectionChangedEventArgs e)
    {
        if (_dontUpdateNavigationStack)
        {
            _dontUpdateNavigationStack = false;
            return;
        }

        if (e?.AddedItems?.Count > 0
            && e?.AddedItems?[0] is NavigationEntry entry)
        {
            if (entry.isSeparator)
            {
                if (HighlightedRule.SelectedIndex < ViewModel.NavigationList.Count - 1
                    && ViewModel.NavigationList[HighlightedRule.SelectedIndex + 1] is NavigationEntry next
                    && !next.isSeparator)
                {
                    // Move to the next item if the user selected a separator
                    HighlightedRule.SelectedIndex++;
                }
                else
                {
                    _dontUpdateNavigationStack = true;
                    HighlightedRule.SelectedItem = _lastNavigationEntry;
                }
            }
            else if (entry.lineNumber is int lineNumber)
            {
                GoToLine(lineNumber);
                _lastNavigationEntry = entry;
            }
        }
    }

    private void TransitionTable_SelectionChanged(object? sender, SelectionChangedEventArgs e)
    {
        if (e?.AddedItems?.Count > 0 && e?.AddedItems?[0] is NavigationEntry entry)
        {
            SelectTransitionTable(entry);
        }
    }

    private void UpdateNavigationList(object? sender, EventArgs e)
    {
        _navigationListUpdateTimer.Stop();
        if (!ViewModel.PopulateNavigationList())
        {
            return;
        }

        var (currentLineNumber, _) = RulesPaneViewModel.GetLineAndColumn(Rules.Text, Rules.CaretOffset);
        var selectedItem = new int[] { 0, -1, -2, 1, 2 }
            .Select(i => ViewModel.NavigationList.FirstOrDefault(n => n.lineNumber == currentLineNumber + i))
            .FirstOrDefault(n => n != null);

        if (selectedItem != null && selectedItem != HighlightedRule.SelectedItem)
        {
            _dontUpdateNavigationStack = true;
            HighlightedRule.SelectedItem = selectedItem;
        }
    }

    public NavigationEntry? UpdateHighlightedRuleSelection(int line)
    {
        if (ViewModel.NavigationList.FirstOrDefault(n => n.lineNumber == line) is NavigationEntry entry && entry != HighlightedRule.SelectedItem)
        {
            _dontUpdateNavigationStack = true;
            HighlightedRule.SelectedItem = entry;

            return entry;
        }

        return null;
    }

    private void Rules_PointerPressed(object? sender, PointerPressedEventArgs e)
    {
        if (e.Properties.IsXButton1Pressed && ViewModel.CanGoBack)
        {
            NavigateBack();
        }
        else if (e.Properties.IsXButton2Pressed && ViewModel.CanGoForward)
        {
            NavigateForward();
        }
    }

    private NavigationEntry? UpdateSelectedRule()
    {
        var entry = ViewModel.NavigationList
            .OrderBy(n => n.lineNumber)
            .LastOrDefault(n => n.lineNumber <= Rules.LineNumber);

        if (entry != null && entry != HighlightedRule.SelectedItem)
        {
            _dontUpdateNavigationStack = true;
            HighlightedRule.SelectedItem = entry;
            return entry;
        }
        else
        {
            return null;
        }
    }

    private int LineToOffset(int lineNumber)
    {
        int index = -1;

        for (var i = 0; i < lineNumber - 1; i++)
        {
            index = Rules.Text.IndexOf('\n', index + 1);
        }

        return index;
    }

    private int OffsetToLine(int offset)
    {
        var currentLine = 1;

        for (var i = 0; i < offset; i++)
        {
            if (Rules.Text[i] == '\n')
            {
                currentLine++;
            }
        }

        return currentLine;
    }
}