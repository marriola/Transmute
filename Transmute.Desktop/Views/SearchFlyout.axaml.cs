// Project:     Transmute.Desktop
// Module:      Search flyout control for TextBox
// Copyright:   (c) 2026 Matt Arriola
// License:     MIT

using System;
using System.Threading.Tasks;
using Avalonia.Controls;
using Avalonia.Input;
using Avalonia.Interactivity;
using Avalonia.LogicalTree;
using Avalonia.Threading;
using Avalonia.VisualTree;
using Transmute.Desktop.Extensions;

namespace Transmute.Desktop.Views;

public partial class SearchFlyout : UserControl
{
    public bool IsReplaceMode
    {
        get;

        set
        {
            field = value;

            if (field)
            {
                BeginReplace();
            }
            else
            {
                CancelReplace();
            }
        }
    }

    private string SearchModel
    {
        get => DataContext as string;

        set
        {
            Dispatcher.UIThread.Post(() =>
            {
                // Use SelectedText to keep the undo stack from resetting

                _searchInput.SelectionStart = 0;
                _searchInput.SelectionEnd = SearchModel.Length;
                _searchInput.SelectedText = value;
            }, DispatcherPriority.Normal);
        }
    }

    private bool IsReplaceEnabled { get; set; }
    
    private Control _searchInput;

    private int _searchLocation = 0;

    public SearchFlyout()
    {
        InitializeComponent();
        SearchText.AddIpaComposition();
        ReplaceText.AddIpaComposition();
    }

    public void BeginReplace()
    {
        if (!IsReplaceEnabled)
        {
            return;
        }

        ReplaceTextPanel.IsVisible = true;
        btnBeginReplace.IsVisible = false;
        btnCancelReplace.IsVisible = true;

        if (SearchText.Text?.Length > 0)
        {
            ReplaceText.Clear();
            ReplaceText.Focus();
        }
        else
        {
            SearchText.Focus();
        }
    }

    public void CancelReplace()
    {
        ReplaceTextPanel.IsVisible = false;
        btnBeginReplace.IsVisible = true;
        btnCancelReplace.IsVisible = false;
        SearchText.Focus();
    }

    protected override void OnLoaded(RoutedEventArgs e)
    {
        base.OnLoaded(e);

        _searchInput = this.GetVisualParent().FindLogicalAncestorOfType<TextBox>() as Control ?? this.GetVisualParent().FindLogicalAncestorOfType<AvaloniaEdit.TextEditor>();
        IsReplaceEnabled = !_searchInput.IsReadOnly;

        if (_searchInput.SelectionStart != _searchInput.SelectionEnd)
        {
            _searchLocation = _searchInput.SelectionStart;
            SearchText.Text = SearchModel[_searchInput.SelectionStart.._searchInput.SelectionEnd];
        }
        else
        {
            _searchLocation = 0;
            SearchText.Clear();
        }

        if (IsReplaceMode)
        {
            BeginReplace();
        }
        else
        {
            CancelReplace();
        }
    }

    private async void SearchText_KeyDown(object? sender, KeyEventArgs e)
    {
        if (e.KeySymbol is null && e.Key != Key.F3)
        {
            return;
        }

        // Give the search text value time to update
        await Task.Delay(25);

        Search(
            advance: e.Key == Key.Enter || e.Key == Key.Return || e.Key == Key.F3,
            backward: e.KeyModifiers.HasFlag(KeyModifiers.Shift));
    }

    private async void ReplaceText_KeyDown(object? sender, KeyEventArgs e)
    {
        if (e.Key != Key.Return && e.Key != Key.Enter)
        {
            return;
        }

        await Task.Delay(25);

        Replace(replaceAll: e.KeyModifiers.HasFlag(KeyModifiers.Shift));
    }

    private void BeginReplace_Click(object? sender, RoutedEventArgs e)
    {
        BeginReplace();
    }

    private void CancelReplace_Click(object? sender, RoutedEventArgs e)
    {
        CancelReplace();
    }

    private void SearchBackward_Click(object? sender, RoutedEventArgs e)
    {
        Search(advance: true, backward: true);
    }

    private void SearchForward_Click(object? sender, RoutedEventArgs e)
    {
        Search(advance: true);
    }

    private void Replace_Click(object? sender, RoutedEventArgs e)
    {
        Replace();
    }

    private void ReplaceAll_Click(object? sender, RoutedEventArgs e)
    {
        Replace(true);
    }

    private void Search(bool advance = false, bool backward = false)
    {
        if (string.IsNullOrWhiteSpace(SearchText.Text) || string.IsNullOrWhiteSpace(SearchModel))
        {
            return;
        }

        if (advance)
        {
            if (backward)
            {
                _searchLocation -= SearchText.Text.Length;
                if (_searchLocation < 0)
                {
                    _searchLocation += SearchModel.Length;
                }
            }
            else
            {
                _searchLocation++;
            }
        }

        if (backward)
        {
            _searchLocation = SearchModel.LastIndexOf(SearchText.Text, _searchLocation);
        }
        else
        {
            _searchLocation = SearchModel.IndexOf(SearchText.Text, _searchLocation);
        }

        Dispatcher.UIThread.Post(() =>
        {
            if (_searchLocation == -1)
            {
                _searchLocation = 0;
                _searchInput.SelectionEnd = _searchInput.SelectionStart;
            }
            else
            {
                _searchInput.CaretIndex = _searchLocation;
                _searchInput.SelectionStart = _searchLocation;
                _searchInput.SelectionEnd = _searchLocation + SearchText.Text.Length;
                _searchInput.ScrollToLine(Math.Max(0, _searchInput.LineNumber - 1));
            }
        });
    }

    private void Replace(bool replaceAll = false)
    {
        if (SearchModel == null
            || ReplaceText?.Text == null
            || ReplaceText.Text.Length == 0)
        {
            return;
        }

        if (_searchInput.SelectionStart == _searchInput.SelectionEnd)
        {
            Search();
            return;
        }

        var caretIndex = _searchInput.CaretIndex;

        if (replaceAll)
        {
            _searchInput.SelectionStart = 0;
            _searchInput.SelectionLength = SearchModel.Length;
            _searchInput.SelectedText = SearchModel.Replace(SearchText.Text, ReplaceText.Text); 

            _searchInput.SelectionLength = 0;
            _searchInput.CaretIndex = caretIndex;
        }
        else
        {
            _searchInput.SelectedText = ReplaceText.Text;
            _searchInput.CaretIndex = caretIndex;
            Search(true);
        }
    }
}