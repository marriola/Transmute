// Project:     Transmute.Desktop
// Module:      Main window
// Copyright:   (c) 2026 Matt Arriola
// License:     MIT

using Avalonia;
using Avalonia.Controls;
using Avalonia.Controls.Primitives;
using Avalonia.Interactivity;
using Avalonia.Styling;
using Avalonia.Threading;
using Avalonia.VisualTree;
using Microsoft.Extensions.DependencyInjection;
using System;
using System.Linq;
using System.Runtime.InteropServices;
using System.Threading.Tasks;
using Transmute.Desktop.Extensions;
using Transmute.Desktop.Models;
using Transmute.Desktop.Services;
using Transmute.Desktop.ViewModels;

namespace Transmute.Desktop.Views
{
    public partial class MainWindow : Window
    {
        private readonly ConfigurationService _configurationService = App.Current.Services?.GetService<ConfigurationService>()!;

        /// <summary>
        /// HACK: The menu's GettingFocus event fires three times. When the user uses one of the Alt hotkeys to jump to one of the sections,
        /// each event needs to be cancelled to keep the focus from jumping to the menu.
        /// </summary>
        private int _didSelectTab = 0;

        private ScrollViewer _inputScroll = null;
        private ScrollViewer _outputScroll = null;

        private HelpBrowser? _helpBrowser = null;

        private Size? _previousSize;

        private PixelPoint? _previousPosition;

        private Control? _focusedEditor = null;

        private WindowState _oldWindowState;

        internal bool ShowNativeMenu => RuntimeInformation.IsOSPlatform(OSPlatform.OSX);

        internal MainWindowViewModel ViewModel => DataContext as MainWindowViewModel;

        private ColumnDefinition RulesPaneColumn => LayoutGrid.ColumnDefinitions[0];

        private ColumnDefinition InputPaneColumn => LayoutGrid.ColumnDefinitions[2];

        private ColumnDefinition OutputPaneColumn => LayoutGrid.ColumnDefinitions[4];

        private readonly DispatcherTimer _resizeTimer = new() { Interval = TimeSpan.FromMilliseconds(100) };
    
        public MainWindow()
        {
            InitializeComponent();

            if (Design.IsDesignMode)
            {
                return;
            }

            if (_configurationService.Configuration.RulesPaneWidth is double rulesPaneWidth)
            {
                RulesPaneColumn.Width = new GridLength(rulesPaneWidth, GridUnitType.Star);
            }

            if (_configurationService.Configuration.InputPaneWidth is double inputPaneWidth)
            {
                InputPaneColumn.Width = new GridLength(inputPaneWidth, GridUnitType.Star);
            }

            if (_configurationService.Configuration.OutputPaneWidth is double outputPaneWidth)
            {
                OutputPaneColumn.Width = new GridLength(outputPaneWidth, GridUnitType.Star);
            }
        }

        protected override void OnOpened(EventArgs e)
        {
            base.OnOpened(e);

            SizeChanged += Window_SizeChanged;
        }

        public async Task ApplyRules()
        {
            if (await ViewModel.ApplyRules())
            {
                return;
            }

            RulesPane.GoToError();
        }

        public async Task Exit()
        {
            Close();
        }

        public void Undo()
        {
            SwitchEditor(
                tb => tb.Undo(),
                te => te.Undo());
        }
 
        public void Redo()
        {
            SwitchEditor(
                tb => tb.Redo(),
                te => te.Redo());
        }
 
        public void Cut()
        {
            SwitchEditor(
                tb => tb.Cut(),
                te => te.Cut());
        }

        public void Copy()
        {
            SwitchEditor(
                tb => tb.Copy(),
                te => te.Copy());
        }

        public void Paste()
        {
            SwitchEditor(
                tb => tb.Paste(),
                te => te.Paste());
        }

        public void Find()
        {
            SwitchEditor(
                tb => InputPane.BeginSearch(),
                te => RulesPane.BeginSearch(),
                tb => OutputPane.BeginSearch());
        }

        public void Replace()
        {
            SwitchEditor(
                tb => RulesPane.BeginReplace(),
                te => InputPane.BeginReplace());
        }

        public void OpenHelp()
        {
            if (_helpBrowser != null)
            {
                _helpBrowser.Activate();
                return;
            }

            _helpBrowser = new();
            _helpBrowser.Show();
            _helpBrowser.Closed += (_, _) => _helpBrowser = null;
        }

        public void SelectRuleTab(string tabIndexString)
        {
            _didSelectTab = 2;
            RulesPane.SelectRuleTab(tabIndexString);
        }

        public void SelectInputLexicon()
        {
            _didSelectTab = 2;
            InputPane.InputLexicon.Focus();
        }

        public void SelectOutputTab(string tabIndexString)
        {
            _didSelectTab = 2;
            OutputPane.SelectOutputTab(tabIndexString);
        }

        public async Task PromptLine()
        {
            await RulesPane.PromptLine();
        }

        public async Task OpenSettings()
        {
            await new SettingsDialog().ShowDialog(this);
        }

        public void JumpTo()
        {
            if (_focusedEditor == RulesPane.Rules)
            {
                RulesPane.GoToSymbol();
            }
            else if (_focusedEditor == InputPane.InputLexicon)
            {
                OutputPane.GoToChanges(InputPane.InputLexicon.LineNumber - 1);
            }
            else if (_focusedEditor == OutputPane.OutputLexicon)
            {
                OutputPane.GoToChanges(OutputPane.OutputLexicon.LineNumber - 1);
            }
        }

        public void GoToLine(int lineNumber, bool showRulesTab = true)
        {
            var entry = ViewModel.RulesPaneViewModel.TransitionTables.FirstOrDefault(t => t.lineNumber == lineNumber);

            if (entry != null)
            {
                RulesPane.SelectTransitionTable(entry);
            }

            RulesPane.GoToLine(lineNumber, showRulesTab);
        }

        public void GoBack()
        {
            RulesPane.NavigateBack();
        }

        public void GoForward()
        {
            RulesPane.NavigateForward();
        }

        public async Task NewRules()
        {
            if (await RulesPane.CheckRulesDirty())
            {
                return;
            }

            await RulesPane.NewRules();
        }

        public async Task OpenRules()
        {
            if (await RulesPane.CheckRulesDirty())
            {
                return;
            }

            await RulesPane.OpenRules();
        }

        public async Task SaveRules()
        {
            await RulesPane.SaveRules();
        }

        public async Task SaveRulesAs()
        {
            await RulesPane.SaveRulesAs();
        }

        public async Task NewLexicon()
        {
            if (await InputPane.CheckLexiconDirty())
            {
                return;
            }

            await InputPane.NewLexicon();
            OutputPane.NewLexicon();
        }

        public async Task OpenLexicon()
        {
            if (await InputPane.CheckLexiconDirty())
            {
                return;
            }

            await InputPane.OpenLexicon();
            OutputPane.ViewModel.Reset();
        }

        public async Task SaveLexicon()
        {
            await InputPane.SaveLexicon();
        }

        public async Task SaveLexiconAs()
        {
            await InputPane.SaveLexiconAs();
        }

        public async Task SaveOutputLexicon()
        {
            await OutputPane.SaveOutputLexicon();
        }

        public async void UpdateToggleButton(object? sender, SelectionChangedEventArgs e)
        {
            ViewModel.RulesPaneViewModel.IsIpaInputEnabled = ViewModel.RulesPaneViewModel.InputFormat == Engine.InputFormat.IPA;
            
            if (ViewModel.RulesPaneViewModel.IsIpaInputEnabled)
            {
                ViewModel.IsIpaInputEnabled = ViewModel.WasIpaInputEnabled;
                _configurationService.Configuration.IpaInput = ViewModel.WasIpaInputEnabled;
            }
            else
            {
                ViewModel.WasIpaInputEnabled = ViewModel.IsIpaInputEnabled;
                ViewModel.IsIpaInputEnabled = false;
                _configurationService.Configuration.IpaInput = false;
            }

            _focusedEditor.Focus();
        }

        public async Task ToggleChangeMarker(ChangeMarker changeMarker)
        {
            _configurationService.Configuration.ChangeMarker = changeMarker;
        }

        public async Task ToggleTheme(string theme)
        {
            var themeVariant = theme switch
            {
                "Light" => ThemeVariant.Light,
                "Dark" => ThemeVariant.Dark,
                _ => ThemeVariant.Default
            };

            _configurationService.ChangeTheme(themeVariant);
        }

        public async Task ToggleFix()
        {
            _configurationService.Configuration.SilIpaFix = ViewModel.RulesPaneViewModel.IpaFix = !ViewModel.RulesPaneViewModel.IpaFix;
        }

        public void ToggleHorizontalScrollbar()
        {
            _configurationService.Configuration.ShowHorizontalScrollbar = !_configurationService.Configuration.ShowHorizontalScrollbar;
            SetHorizontalScrollBarVisibility();
        }

        public void ToggleWordWrap()
        {
            _configurationService.Configuration.WordWrap = !_configurationService.Configuration.WordWrap;
            RulesPane.SetWordWrap(_configurationService.Configuration.WordWrap);
        }

        public void ToggleIpaInput()
        {
            _configurationService.Configuration.IpaInput = !_configurationService.Configuration.IpaInput;
            ViewModel.IsIpaInputEnabled = _configurationService.Configuration.IpaInput;
        }

        public void Minimize()
        {
            WindowState = WindowState.Minimized;
        }

        public void FillScreen()
        {
            WindowState = WindowState == WindowState.Maximized
                ? WindowState.Normal
                : WindowState.Maximized;
        }

        public async Task CenterScreen()
        {
            if (WindowState != WindowState.Normal)
            {
                WindowState = WindowState.Normal;
                await Task.Delay(100);
            }

            var screenSize = Screens.Primary.Bounds.Size;
            var center = (screenSize.Width / 2, screenSize.Height / 2);
            var topLeft = (center.Item1 - Width / 2, center.Item2 - Height / 2);

            Position = new PixelPoint((int)topLeft.Item1, (int)topLeft.Item2);
        }

        public void FullScreen()
        {
            if (WindowState == WindowState.FullScreen)
            {
                WindowState = _oldWindowState;
            }
            else
            {
                _oldWindowState = WindowState;
                WindowState = WindowState.FullScreen;
            }
        }

        protected override void OnLoaded(RoutedEventArgs e)
        {
            base.OnLoaded(e);

            if (Design.IsDesignMode)
            {
                return;
            }

            ViewModel.IsIpaInputEnabled = _configurationService.Configuration.IpaInput;
            ViewModel.RulesPaneViewModel.IpaFix = _configurationService.Configuration.SilIpaFix;

            _resizeTimer.Tick += (sender, e) =>
            {
                _resizeTimer.Stop();

                if (WindowState == WindowState.Maximized || WindowState == WindowState.FullScreen)
                {
                    return;
                }

                _previousSize = new Size(_configurationService.Configuration.WindowWidth, _configurationService.Configuration.WindowHeight);
                _previousPosition = new PixelPoint(_configurationService.Configuration.WindowX, _configurationService.Configuration.WindowY);

                _configurationService.Configuration.WindowWidth = (int)Width;
                _configurationService.Configuration.WindowHeight = (int)Height;
                _configurationService.Configuration.WindowX = Position.X;
                _configurationService.Configuration.WindowY = Position.Y;
            };

            this.GetObservable(WindowStateProperty).Subscribe(ws =>
            {
                _configurationService.Configuration.IsFullScreen = ws == WindowState.FullScreen;

                if (ws == WindowState.FullScreen && _previousSize is not null && _previousPosition is not null)
                {
                    _configurationService.Configuration.WindowWidth = (int)_previousSize.Value.Width;
                    _configurationService.Configuration.WindowHeight = (int)_previousSize.Value.Height;
                    _configurationService.Configuration.WindowX = _previousPosition.Value.X;
                    _configurationService.Configuration.WindowY = _previousPosition.Value.Y;
                }
            });

            RulesPane.Rules.GettingFocus += (sender, e) => _focusedEditor = RulesPane.Rules;
            InputPane.InputLexicon.GettingFocus += (sender, e) => _focusedEditor = InputPane.InputLexicon;
            OutputPane.OutputLexicon.GettingFocus += (sender, e) => _focusedEditor = OutputPane.OutputLexicon;

            if (!_configurationService.IsNew)
            {
                _configurationService.ChangeTheme(_configurationService.Configuration.ThemeVariant);
                SetHorizontalScrollBarVisibility();
            }

            if ((_inputScroll = InputPane?.InputLexicon?.GetVisualDescendants()?.OfType<ScrollViewer>()?.FirstOrDefault()!) is null)
            {
                return;
            }

            _inputScroll.ScrollChanged += (sender, e) =>
            {
                _outputScroll.Offset = _inputScroll.Offset;
            };

            if ((_outputScroll = OutputPane?.OutputLexicon.GetVisualDescendants().OfType<ScrollViewer>().FirstOrDefault()!) is null)
            {
                return;
            }

            _outputScroll.ScrollChanged += (sender, e) =>
            {
                _inputScroll.Offset = _outputScroll.Offset;
            };

            RulesPane.Rules.Focus();
        }

        private void History_SelectionChanged(object? sender, SelectionChangedEventArgs e)
        {
            if (NavigationHistory.SelectedIndex < 0 || NavigationHistory.SelectedIndex >= ViewModel.RulesPaneViewModel.NavigationHistory.Count)
            {
                return;
            }

            var newLocation = ViewModel.RulesPaneViewModel.NavigationHistory[NavigationHistory.SelectedIndex];

            if (newLocation != ViewModel.RulesPaneViewModel.CurrentPosition)
            {
                ViewModel.RulesPaneViewModel.CurrentPosition = newLocation;
                RulesPane.GoToHistory(newLocation);
                BackButton?.Flyout?.Hide();
            }
        }

        private void TheMenu_Opened(object? sender, RoutedEventArgs e)
        {
            if (_didSelectTab > 0)
            {
                _didSelectTab--;
                TheMenu.Close();
            }
        }

        private void TheMenu_GettingFocus(object? sender, Avalonia.Input.FocusChangingEventArgs e)
        {
            if (_didSelectTab > 0)
            {
                e.TryCancel();
                TheMenu.Close();
            }
        }

        private void SetHorizontalScrollBarVisibility()
        {
            ViewModel.HorizontalScrollBarVisibility = _configurationService.Configuration.ShowHorizontalScrollbar ? ScrollBarVisibility.Visible : ScrollBarVisibility.Hidden;
        }

        private void Help_Clicked(object? sender, RoutedEventArgs e)
        {
            OpenHelp();
        }

        private void Help_Clicked_Native(object? sender, EventArgs e)
        {
            OpenHelp();
        }

        private void AboutTransmute_Clicked(object? sender, RoutedEventArgs e)
        {
            App.AboutTransmute();
        }

        private void AboutAvalonia_Clicked(object? sender, RoutedEventArgs e)
        {
            App.AboutAvalonia();
        }

        private async void Window_Closing(object? sender, WindowClosingEventArgs e)
        {
            if (Design.IsDesignMode || App.Current.IsShuttingDown)
            {
                return;
            }

            _helpBrowser?.Close();

            _configurationService.Configuration.IsMaximized = WindowState == WindowState.Maximized;
            _configurationService.Configuration.RulesPaneWidth = RulesPaneColumn.Width.Value;
            _configurationService.Configuration.InputPaneWidth = InputPaneColumn.Width.Value;
            _configurationService.Configuration.OutputPaneWidth = OutputPaneColumn.Width.Value;
            _configurationService.Save();

            if (!ViewModel.RulesPaneViewModel.IsRulesDirty && !ViewModel.InputPaneViewModel.IsLexiconDirty)
            {
                App.Current.Shutdown();
                return;
            }

            e.Cancel = true;

            if (await RulesPane.CheckRulesDirty() || await InputPane.CheckLexiconDirty())
            {
                return;
            }

            e.Cancel = false;
            App.Current.Shutdown();
        }

        private void Window_SizeChanged(object? sender, SizeChangedEventArgs e)
        {
            _resizeTimer.Stop();
            _resizeTimer.Start();
        }

        private void Window_PositionChanged(object? sender, PixelPointEventArgs e)
        {
            _configurationService.Configuration.WindowX = Position.X;
            _configurationService.Configuration.WindowY = Position.Y;
        }

        private void SwitchEditor(Action<TextBox> inputLexiconFn, Action<AvaloniaEdit.TextEditor> rulesFn, Action<TextBox>? outputLexiconFn = null)
        {
            if (_focusedEditor == RulesPane.Rules)
            {
                rulesFn(RulesPane.Rules);
            }
            else if (_focusedEditor == InputPane.InputLexicon)
            {
                inputLexiconFn(InputPane.InputLexicon);
            }
            else if (_focusedEditor == OutputPane.OutputLexicon && outputLexiconFn != null)
            {
                outputLexiconFn(OutputPane.OutputLexicon);
            }
        }
    }
}