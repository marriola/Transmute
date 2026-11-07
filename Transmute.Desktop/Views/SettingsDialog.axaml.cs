// Project:     Transmute.Desktop
// Module:      Settings dialog
// Copyright:   (c) 2026 Matt Arriola
// License:     MIT

using Avalonia.Controls;
using Avalonia.Controls.ApplicationLifetimes;
using Avalonia.Controls.Primitives;
using Avalonia.Media;
using Microsoft.Extensions.DependencyInjection;
using System;
using System.Collections.Generic;
using System.Linq;
using Transmute.Desktop.Models;
using Transmute.Desktop.Services;
using Transmute.Desktop.Views;

namespace Transmute.Desktop;

public partial class SettingsDialog : Window
{
    private readonly ConfigurationService _configurationService = App.Current.Services?.GetService<ConfigurationService>()!;

    private readonly MainWindow _mainWindow;

    public List<FontFamily> Fonts { get; set; }

    public int[] FontSizes { get; private set; } = [.. Enumerable.Range(6, 19)];

    private List<ChangeMarker> _changeMarkers = [
        Models.ChangeMarker.NoChangeMarker,
        Models.ChangeMarker.UnderlineChangeMarker,
        Models.ChangeMarker.DoubleUnderlineChangeMarker,
        Models.ChangeMarker.CaretChangeMarker
    ];

    public List<string> ChangeMarkerNames { get; private set; } = [
        "No change marker",
        "Underline",
        "Double underline",
        "Caret"
    ];

    public List<string> Themes { get; private set; } = ["Default", "Light", "Dark"];

    public FontFamily SelectedRulesFont { get; set; }

    public int SelectedRulesFontSize { get; set; }
    
    public FontFamily SelectedLexiconFont { get; set; }

    public int SelectedLexiconFontSize { get; set; }

    public FontFamily SelectedGridFont { get; set; }

    public int SelectedGridFontSize { get; set; }

    public string SelectedChangeMarker { get; set; }

    public string SelectedTheme { get; set; }

    public SettingsDialog()
    {
        InitializeComponent();

        if (App.Current.ApplicationLifetime is IClassicDesktopStyleApplicationLifetime desktop
            && desktop.MainWindow is MainWindow win)
        {
            _mainWindow = win;
        }

        Fonts = FontManager.Current.SystemFonts.OrderBy(x => x.Name).ToList();
        DataContext = this;
    }

    public void SaveSettings()
    {
        _configurationService.Configuration.ChangeMarker = _changeMarkers[ChangeMarker.SelectedIndex];
        _configurationService.Configuration.SilIpaFix = SilIpaFix.IsChecked ?? false;
        _configurationService.Configuration.WordWrap = WordWrap.IsChecked ?? false;
        _mainWindow.RulesPane.SetWordWrap(_configurationService.Configuration.WordWrap);
        _configurationService.Configuration.ShowHorizontalScrollbar = ShowHorizontalScrollbar.IsChecked ?? false;
        _mainWindow.ViewModel.HorizontalScrollBarVisibility = _configurationService.Configuration.ShowHorizontalScrollbar
            ? ScrollBarVisibility.Visible
            : ScrollBarVisibility.Hidden;

        if (SelectedTheme != _configurationService.Configuration.Theme)
        {
            _configurationService.Configuration.Theme = SelectedTheme;
            _configurationService.ChangeTheme(_configurationService.Configuration.ThemeVariant);
        }

        if (SelectedRulesFont != null)
        {
            _mainWindow.RulesPane.Rules.FontFamily = SelectedRulesFont;
            _mainWindow.RulesPane.Rules.FontSize = SelectedRulesFontSize;

            _configurationService.Configuration.RulesFontFamily = SelectedRulesFont.Name;
            _configurationService.Configuration.RulesFontSize = SelectedRulesFontSize;
        }

        if (SelectedLexiconFont != null)
        {
            _mainWindow.InputPane.InputLexicon.FontFamily = SelectedLexiconFont;
            _mainWindow.InputPane.InputLexicon.FontSize = SelectedLexiconFontSize;
            _mainWindow.OutputPane.OutputLexicon.FontFamily = SelectedLexiconFont;
            _mainWindow.OutputPane.OutputLexicon.FontSize = SelectedLexiconFontSize;

            _configurationService.Configuration.LexiconFontFamily = SelectedLexiconFont.Name;
            _configurationService.Configuration.LexiconFontSize = SelectedLexiconFontSize;
        }

        if (SelectedGridFont != null)
        {
            _mainWindow.RulesPane.TransitionTableGrid.FontFamily = SelectedGridFont;
            _mainWindow.RulesPane.TransitionTableGrid.FontSize = SelectedGridFontSize;
            _mainWindow.OutputPane.LexiconChangesGrid.FontFamily = SelectedGridFont;
            _mainWindow.OutputPane.LexiconChangesGrid.FontSize = SelectedGridFontSize;

            _configurationService.Configuration.GridFontFamily = SelectedGridFont.Name;
            _configurationService.Configuration.GridFontSize = SelectedGridFontSize;
        }

        Close();
    }

    public void CancelDialog()
    {
        _mainWindow.RulesPane.Rules.FontFamily = _configurationService.Configuration.RulesFontFamily;
        _mainWindow.RulesPane.Rules.FontSize = _configurationService.Configuration.RulesFontSize;

        _mainWindow.InputPane.InputLexicon.FontFamily = _configurationService.Configuration.LexiconFontFamily;
        _mainWindow.InputPane.InputLexicon.FontSize = _configurationService.Configuration.LexiconFontSize;
        _mainWindow.OutputPane.OutputLexicon.FontFamily = _configurationService.Configuration.LexiconFontFamily;
        _mainWindow.OutputPane.OutputLexicon.FontSize = _configurationService.Configuration.LexiconFontSize;

        _mainWindow.RulesPane.TransitionTableGrid.FontFamily = _configurationService.Configuration.GridFontFamily;
        _mainWindow.RulesPane.TransitionTableGrid.FontSize = _configurationService.Configuration.GridFontSize;
        _mainWindow.OutputPane.LexiconChangesGrid.FontFamily = _configurationService.Configuration.GridFontFamily;
        _mainWindow.OutputPane.LexiconChangesGrid.FontSize = _configurationService.Configuration.GridFontSize;

        Close();
    }

    protected override void OnOpened(EventArgs e)
    {
        RulesFont.SelectedValue = _mainWindow.RulesPane.Rules.FontFamily;
        RulesFontSize.SelectedValue = (int)_mainWindow.RulesPane.Rules.FontSize;
        LexiconFont.SelectedValue = _mainWindow.InputPane.InputLexicon.FontFamily;
        LexiconFontSize.SelectedValue = (int)_mainWindow.InputPane.InputLexicon.FontSize;
        GridFont.SelectedValue = _mainWindow.RulesPane.TransitionTableGrid.FontFamily;
        GridFontSize.SelectedValue = _mainWindow.RulesPane.TransitionTableGrid.FontSize;

        if (_configurationService.Configuration.ChangeMarker is ChangeMarker changeMarker)
        {
            ChangeMarker.SelectedIndex = _changeMarkers.IndexOf(changeMarker);
        }

        Theme.SelectedValue = App.Current.RequestedThemeVariant.Key.ToString();
        ShowHorizontalScrollbar.IsChecked = _configurationService.Configuration.ShowHorizontalScrollbar;
        SilIpaFix.IsChecked = _configurationService.Configuration.SilIpaFix;
        WordWrap.IsChecked = _configurationService.Configuration.WordWrap;
    }

    private void RulesFont_SelectionChanged(object? sender, SelectionChangedEventArgs e)
    {
        _mainWindow.RulesPane.Rules.FontFamily = SelectedRulesFont;

        if (SelectedRulesFontSize != 0)
        {
            _mainWindow.RulesPane.Rules.FontSize = SelectedRulesFontSize;
        }
    }

    private void LexiconFont_SelectionChanged(object? sender, SelectionChangedEventArgs e)
    {
        _mainWindow.InputPane.InputLexicon.FontFamily = SelectedLexiconFont;
        _mainWindow.OutputPane.OutputLexicon.FontFamily = SelectedLexiconFont;

        if (SelectedLexiconFontSize != 0)
        {
            _mainWindow.InputPane.InputLexicon.FontSize = SelectedLexiconFontSize;
            _mainWindow.OutputPane.OutputLexicon.FontSize = SelectedLexiconFontSize;
        }
    }

    private void GridFont_SelectionChanged(object? sender, SelectionChangedEventArgs e)
    {
        _mainWindow.RulesPane.TransitionTableGrid.FontFamily = SelectedGridFont;
        _mainWindow.OutputPane.LexiconChangesGrid.FontFamily = SelectedGridFont;

        if (SelectedGridFontSize != 0)
        {
            _mainWindow.RulesPane.TransitionTableGrid.FontSize = SelectedGridFontSize;
            _mainWindow.OutputPane.LexiconChangesGrid.FontSize = SelectedGridFontSize;
        }
    }

    private void OK_Click(object? sender, Avalonia.Interactivity.RoutedEventArgs e)
    {
        SaveSettings();
    }

    private void Cancel_Click(object? sender, Avalonia.Interactivity.RoutedEventArgs e)
    {
        CancelDialog();
    }
}