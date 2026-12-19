// Project:     Transmute.Desktop
// Module:      IPA text editor extensions for TextBox and AvaloniaEdit
// Copyright:   (c) 2026 Matt Arriola
// License:     MIT

using Avalonia.Controls;
using Avalonia.Input;
using Avalonia.Interactivity;
using Avalonia.Threading;
using Microsoft.Extensions.DependencyInjection;
using System;
using System.Collections.Generic;
using System.Linq;
using System.Text.Json;
using Transmute.Desktop.Services;

namespace Transmute.Desktop.Extensions
{
    internal static class IpaEditorExtensions
    {
        private static readonly ConfigurationService _configurationService = App.Current.Services?.GetService<ConfigurationService>()!;

        private static readonly JsonSerializerOptions _jsonSerializerOptions = new() { TypeInfoResolver = AppJsonContext.Default };

        private static readonly Dictionary<string, string> _keyCompositions = JsonSerializer.Deserialize<Dictionary<string, string>>(Properties.Resources.KeyCompositions, _jsonSerializerOptions)!;

        private static readonly Dictionary<object, string?> _firstKey = [];

        /// <summary>
        /// Attaches keyboard and click/tap event handlers for IPA symbol composition to a <see cref="TextBox"/> or <see cref="AvaloniaEdit.TextEditor"/>.
        /// Run this before attaching any other event handlers.
        /// </summary>
        /// <param name="editor">The TextBox or AvaloniaEdit.TextEditor to add IPA symbol composition to.</param>
        /// <exception cref="ArgumentException">The method was called on an invalid target.</exception>
        internal static void AddIpaComposition(this Control editor)
        {
            switch (editor)
            {
                case TextBox textBox:
                    textBox.AddHandler(TextBox.KeyDownEvent, KeyDown, RoutingStrategies.Tunnel);
                    textBox.AddHandler(TextBox.TappedEvent, Tapped, RoutingStrategies.Tunnel);
                    break;

                case AvaloniaEdit.TextEditor textEditor:
                    textEditor.AddHandler(AvaloniaEdit.TextEditor.KeyDownEvent, KeyDown, RoutingStrategies.Tunnel);
                    textEditor.AddHandler(AvaloniaEdit.TextEditor.TappedEvent, Tapped, RoutingStrategies.Tunnel);
                    break;

                default:
                    throw new ArgumentException("Target must be either TextBox or AvaloniaEdit.TextEditor");
            }
        }

        /// <summary>
        /// Reset the key composition when the editor is tapped or clicked.
        /// </summary>
        /// <param name="sender">The text editor.</param>
        /// <param name="e">Tapped event arguments.</param>
        private static void Tapped(object? sender, TappedEventArgs e)
        {
            _firstKey.Remove(sender);
        }

        /// <summary>
        /// Handle the key down event and apply key composition if one is found.
        /// </summary>
        /// <param name="sender">The text editor.</param>
        /// <param name="e">The key event arguments.</param>
        private static void KeyDown(object? sender, KeyEventArgs e)
        {
            if (!_configurationService.Configuration.IpaInput)
            {
                return;
            }

            switch (e.Key)
            {
                case Key.Left:
                case Key.Right:
                case Key.Up:
                case Key.Down:
                case Key.Home:
                case Key.End:
                case Key.Back:
                case Key.Delete:
                case Key.Escape:
                    _firstKey.Remove(sender);
                    return;
            }

            if (e.KeySymbol is null
                || _firstKey.GetValueOrDefault(sender) is null && !_keyCompositions.Keys.Any(k => k.StartsWith(e.KeySymbol)))
            {
                return;
            }

            string combination = _firstKey.GetValueOrDefault(sender) + e.KeySymbol;

            if (_keyCompositions.TryGetValue(combination!, out var composedSymbol))
            {
                DoSubstitution(composedSymbol);
                return;
            }

            _firstKey.Remove(sender);

            if (_keyCompositions.TryGetValue(e.KeySymbol, out var composedSymbol2))
            {
                DoSubstitution(composedSymbol2);
                return;
            }

            _firstKey[sender] = e.KeySymbol;

            void DoSubstitution(string composedSymbol, int offset = 1)
            {
                var editor = sender as Control;
                var caretOffset = editor.CaretIndex;
                var firstKey = _firstKey.GetValueOrDefault(editor) ?? "";

                // why do diacritics stack instead of replacing like they should?

                var underflow = firstKey.Length > caretOffset;
                var start = Math.Max(0, caretOffset - firstKey.Length);
                var end = underflow ? firstKey.Length : caretOffset;
                var delta = composedSymbol.Length - firstKey.Length;

                if (composedSymbol == "̴" && editor.Text[start - 1] == 'l')
                {
                    start--;
                    caretOffset--;
                    composedSymbol = "ɫ";
                }

                char? diacriticBase = null;

                if (firstKey.Length > 0 && IsDiacritic(firstKey[0]) && composedSymbol != "ɫ")
                {
                    // If the previous key was a diacritic, then we can't select it. Remove the character
                    // before it as well and add it back in with the new diacritic in the next step

                    diacriticBase = editor.Text[start - 1];
                    start--;
                }

                editor.SelectionStart = start;
                editor.SelectionEnd = end;
                editor.SelectedText = diacriticBase + composedSymbol;
                editor.SelectionLength = 0;
                editor.CaretIndex = caretOffset + delta;

                _firstKey[sender] = composedSymbol;
                e.Handled = true;
            }

            bool IsDiacritic(char symbol) => symbol >= '\u0300' && symbol <= '\u036f';
        }

        extension(Control control)
        {
            internal bool IsReadOnly
            {
                get => control.SelectEditor(
                    tb => tb.IsReadOnly,
                    te => te.IsReadOnly);

                set => control.SelectEditor(
                    tb => tb.IsReadOnly = value,
                    te => te.IsReadOnly = value);
            }

            internal int SelectionStart
            {
                get => control.SelectEditor(
                    tb => tb.SelectionStart,
                    te => te.SelectionStart);

                set => control.SelectEditor(
                    tb => tb.SelectionStart = value,
                    te =>
                    {
                        te.SelectionLength = 0;
                        return te.SelectionStart = value;
                    });
            }

            internal int SelectionEnd
            {
                get => control.SelectEditor(
                    tb => tb.SelectionEnd,
                    te => te.SelectionStart + te.SelectionLength);

                set => control.SelectEditor(
                    tb => tb.SelectionEnd = value,
                    te => te.SelectionLength = Math.Max(0, value - te.SelectionStart));
            }

            internal int SelectionLength
            {
                get => control.SelectEditor(
                    tb => tb.SelectionEnd - tb.SelectionStart + 1,
                    te => te.SelectionLength);

                set => control.SelectEditor(
                    tb => tb.SelectionEnd = tb.SelectionStart + value,
                    te => te.SelectionLength = value);
            }

            internal string SelectedText
            {
                get => control.SelectEditor(
                    tb => tb.SelectedText,
                    te => te.SelectedText);

                set => control.SelectEditor(
                    tb => tb.SelectedText = value,
                    te => te.SelectedText = value);
            }

            internal string Text
            {
                get => control.SelectEditor(
                    tb => tb.Text,
                    te => te.Text);
            }

            internal int CaretIndex
            {
                get => control.SelectEditor(
                    tb => tb.CaretIndex,
                    te => te.CaretOffset);

                set => control.SelectEditor(
                    tb => tb.CaretIndex = value,
                    te => te.CaretOffset = value);
            }

            internal int LineNumber => control.SelectEditor(
                tb => tb.LineNumber,
                te => te.LineNumber);

            internal void ScrollToLine(int lineNumber) =>
                control.SelectEditor(
                    tb => tb.ScrollToLine(lineNumber),
                    te => te.ScrollToLine(lineNumber));

            internal void Undo() =>
                control.SelectEditor(
                    tb => tb.Undo(),
                    te => te.Undo());
        }

        private static T SelectEditor<T>(this Control control, Func<TextBox, T> textBoxFunc, Func<AvaloniaEdit.TextEditor, T> textEditorFunc)
        {
            return control switch
            {
                TextBox textBox => textBoxFunc(textBox),
                AvaloniaEdit.TextEditor textEditor => textEditorFunc(textEditor),
                _ => throw new ArgumentException("Must be invoked on a TextBox or TextEditor")
            };
        }

        private static void SelectEditor(this Control control, Action<TextBox> textBoxFunc, Action<AvaloniaEdit.TextEditor> textEditorFunc)
        {
            switch (control)
            {
                case TextBox textBox:
                    textBoxFunc(textBox);
                    break;
                
                case AvaloniaEdit.TextEditor textEditor:
                    textEditorFunc(textEditor);
                    break;

                default:
                    throw new ArgumentException("Must be invoked on a TextBox or TextEditor");
            }
        }
    }
}
