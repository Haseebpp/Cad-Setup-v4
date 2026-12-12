#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_UiHelpers.cs - Native Windows Clipboard, Text Editor Dialog & Debug Flag
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_UiHelpers.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API:
//   (CadSetup:NetGetClipboardText)                   -> STR or nil
//   (CadSetup:NetSetClipboardText text)              -> T or nil
//   (CadSetup:NetEditTextDialog title initialText)   -> STR or nil (Cancel)
//   (CadSetup:NetSetDebug 1|0)                       -> 1 or 0
//   (CadSetup:NetGetDebug)                           -> 1 or 0
// ==========================================================================

using System;
using System.Drawing;
using System.Threading;
using System.Windows.Forms;
using AcadApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Runtime;
using WinFont = System.Drawing.Font;
using WinFlowDirection = System.Windows.Forms.FlowDirection;

[assembly: CommandClass(typeof(CadSetup.DotNet.UiHelpers))]

namespace CadSetup.DotNet;

public class UiHelpers
{
    private const string DebugEnvVar = "CADSETUP_DEBUG";

    private static bool IsDebugEnabled() =>
        string.Equals(Environment.GetEnvironmentVariable(DebugEnvVar), "1", StringComparison.Ordinal);

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!IsDebugEnabled()) return;
        try
        {
            var ed = AcadApp.DocumentManager.MdiActiveDocument?.Editor;
            ed?.WriteMessage($"\n[CadSetup .NET DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch
        {
            // Intentional: avoid recursive failure when no active AutoCAD editor is available.
        }
    }

    private static T? RunOnSta<T>(Func<T?> action) where T : class
    {
        if (Thread.CurrentThread.GetApartmentState() == ApartmentState.STA)
            return action();

        T? result = null;
        System.Exception? captured = null;
        var thread = new Thread(() =>
        {
            try { result = action(); }
            catch (System.Exception ex) { captured = ex; }
        });
        thread.SetApartmentState(ApartmentState.STA);
        thread.Start();
        thread.Join();

        if (captured is not null)
            throw captured;
        return result;
    }

    // ----------------------------------------------------------------------
    // Process-wide .NET Debug Flag (shared across all single-file assemblies)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:NetSetDebug")]
    public ResultBuffer NetSetDebug(ResultBuffer? args)
    {
        bool enable = false;
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (int)LispDataType.Int16 && tv.Value is short s)
                    enable = s != 0;
                else if (tv.TypeCode == (int)LispDataType.Int32 && tv.Value is int i)
                    enable = i != 0;
                else if (tv.TypeCode == (int)LispDataType.T_atom)
                    enable = true;
                else if (tv.TypeCode == (int)LispDataType.Text && tv.Value is string str)
                    enable = str == "1" || str.Equals("T", StringComparison.OrdinalIgnoreCase);
                break;
            }
        }

        Environment.SetEnvironmentVariable(DebugEnvVar, enable ? "1" : "0", EnvironmentVariableTarget.Process);
        return new ResultBuffer(new TypedValue((int)LispDataType.Int16, (short)(enable ? 1 : 0)));
    }

    [LispFunction("CadSetup:NetGetDebug")]
    public ResultBuffer NetGetDebug(ResultBuffer? args)
    {
        short val = IsDebugEnabled() ? (short)1 : (short)0;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int16, val));
    }

    // ----------------------------------------------------------------------
    // Native Windows Clipboard (zero IE htmlfile COM / zero PowerShell spawn)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:NetGetClipboardText")]
    public ResultBuffer NetGetClipboardText(ResultBuffer? args)
    {
        try
        {
            string? text = RunOnSta(() =>
                Clipboard.ContainsText() ? Clipboard.GetText(TextDataFormat.UnicodeText) : null);
            if (text is null)
                return new ResultBuffer(new TypedValue((int)LispDataType.Nil));

            text = text.Replace("\r\n", "\n").Replace("\r", "\n");
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, text));
        }
        catch (System.Exception ex)
        {
            LogDebug("NetGetClipboardText", ex);
            return new ResultBuffer(new TypedValue((int)LispDataType.Nil));
        }
    }

    [LispFunction("CadSetup:NetSetClipboardText")]
    public ResultBuffer NetSetClipboardText(ResultBuffer? args)
    {
        string? text = null;
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (int)LispDataType.Text && tv.Value is string s)
                    text = s;
                break;
            }
        }

        if (text is null)
            return new ResultBuffer(new TypedValue((int)LispDataType.Nil));

        try
        {
            RunOnSta<object>(() =>
            {
                Clipboard.SetText(text, TextDataFormat.UnicodeText);
                return null;
            });
            return new ResultBuffer(new TypedValue((int)LispDataType.T_atom));
        }
        catch (System.Exception ex)
        {
            LogDebug("NetSetClipboardText", ex);
            return new ResultBuffer(new TypedValue((int)LispDataType.Nil));
        }
    }

    // ----------------------------------------------------------------------
    // Resizable WinForms Multiline Text Editor Dialog (replaces WScript+Notepad)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:NetEditTextDialog")]
    public ResultBuffer NetEditTextDialog(ResultBuffer? args)
    {
        string title = "CadSetup Text Editor";
        string initialText = string.Empty;

        if (args is not null)
        {
            int idx = 0;
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (int)LispDataType.Text && tv.Value is string s)
                {
                    if (idx == 0 && !string.IsNullOrWhiteSpace(s)) title = s;
                    else if (idx == 1) initialText = s;
                }
                idx++;
            }
        }

        try
        {
            string? edited = RunOnSta(() => ShowEditorForm(title, initialText));
            if (edited is null)
                return new ResultBuffer(new TypedValue((int)LispDataType.Nil));

            edited = edited.Replace("\r\n", "\n").Replace("\r", "\n");
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, edited));
        }
        catch (System.Exception ex)
        {
            LogDebug("NetEditTextDialog", ex);
            return new ResultBuffer(new TypedValue((int)LispDataType.Nil));
        }
    }

    private static string? ShowEditorForm(string title, string initialText)
    {
        using var form = new Form
        {
            Text = title,
            Width = 980,
            Height = 620,
            MinimumSize = new Size(640, 400),
            StartPosition = FormStartPosition.CenterScreen,
            KeyPreview = true
        };

        var txt = new TextBox
        {
            Multiline = true,
            AcceptsTab = true,
            AcceptsReturn = true,
            WordWrap = false,
            ScrollBars = ScrollBars.Both,
            Dock = DockStyle.Fill,
            Font = new WinFont("Consolas", 9.5f),
            MaxLength = 0,
            Text = initialText.Replace("\r\n", "\n").Replace("\n", Environment.NewLine)
        };

        var bottomPanel = new FlowLayoutPanel
        {
            Dock = DockStyle.Bottom,
            Height = 44,
            FlowDirection = WinFlowDirection.RightToLeft,
            Padding = new Padding(8, 7, 8, 7)
        };

        var btnCancel = new Button { Text = "Cancel", Width = 92, Height = 28, DialogResult = DialogResult.Cancel };
        var btnOk = new Button { Text = "Apply (Ctrl+Enter)", Width = 135, Height = 28, DialogResult = DialogResult.OK };
        var btnPaste = new Button { Text = "Paste Clipboard", Width = 120, Height = 28 };
        var chkWrap = new CheckBox { Text = "Word Wrap", AutoSize = true, Padding = new Padding(8, 5, 12, 0) };

        btnPaste.Click += (_, _) =>
        {
            try
            {
                if (Clipboard.ContainsText())
                    txt.Text = Clipboard.GetText(TextDataFormat.UnicodeText)
                                        .Replace("\r\n", "\n")
                                        .Replace("\n", Environment.NewLine);
            }
            catch (System.Exception ex)
            {
                LogDebug("NetEditTextDialog.Paste", ex);
            }
        };

        chkWrap.CheckedChanged += (_, _) => txt.WordWrap = chkWrap.Checked;

        form.KeyDown += (_, e) =>
        {
            if (e.Control && e.KeyCode == Keys.Enter)
            {
                e.SuppressKeyPress = true;
                form.DialogResult = DialogResult.OK;
                form.Close();
            }
            else if (e.KeyCode == Keys.Escape)
            {
                form.DialogResult = DialogResult.Cancel;
                form.Close();
            }
        };

        bottomPanel.Controls.Add(btnCancel);
        bottomPanel.Controls.Add(btnOk);
        bottomPanel.Controls.Add(btnPaste);
        bottomPanel.Controls.Add(chkWrap);

        form.Controls.Add(txt);
        form.Controls.Add(bottomPanel);
        form.CancelButton = btnCancel;

        return form.ShowDialog() == DialogResult.OK ? txt.Text : null;
    }
}
