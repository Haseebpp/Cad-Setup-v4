#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWPF=true
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_IsolateBlock.cs - Strategic Native -REFEDIT Block Navigation Engine (IB)
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_IsolateBlock.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API:
//           CadSetup:NetRefIbEnter, CadSetup:NetRefIbBeforeClose,
//           CadSetup:NetRefIbResolvePending, CadSetup:NetRefIbAfterOpen,
//           CadSetup:NetRefIbAfterCloseOne, CadSetup:NetRefIbAfterDiscard,
//           CadSetup:NetRefIbResumeBedit, CadSetup:NetRefIbPrepareExitAll,
//           CadSetup:NetRefIbFinishBeditExitAll,
//           CadSetup:NetRefIbPrepareSave, CadSetup:NetRefIbAfterSaveCmd,
//           CadSetup:NetRefIbToggleHideRest, CadSetup:NetRefIbIsHideRest,
//           CadSetup:NetRefIbGetWorkSetSs, CadSetup:NetRefIbHasStack,
//           CadSetup:NetRefIbStatus, CadSetup:NetIbPromptState
// ==========================================================================

using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text;
using Microsoft.Win32;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: ExtensionApplication(typeof(CadSetup.DotNet.IsolateBlockApp))]
[assembly: CommandClass(typeof(CadSetup.DotNet.RefEditIbCommands))]

namespace CadSetup.DotNet;

#region Extension Lifecycle

public class IsolateBlockApp : IExtensionApplication
{
    private const string TeardownSlot = "CadSetup.IsolateBlock.Teardown";
    private static Action? _ownTeardown;

    public void Initialize()
    {
        if (AppDomain.CurrentDomain.GetData(TeardownSlot) is Action prev)
        {
            prev();
        }

        RefEditIbEngine.AttachGlobalHooks();
        _ownTeardown = RefEditIbEngine.DetachGlobalHooks;
        AppDomain.CurrentDomain.SetData(TeardownSlot, _ownTeardown);
    }

    public void Terminate()
    {
        RefEditIbEngine.DetachGlobalHooks();
        if (ReferenceEquals(AppDomain.CurrentDomain.GetData(TeardownSlot), _ownTeardown))
        {
            AppDomain.CurrentDomain.SetData(TeardownSlot, null);
        }
    }
}

#endregion

#region Data Models

internal sealed class RefEditStackFrame
{
    public ObjectId RootRefId { get; set; }
    public ObjectId RefIdInParentBtr { get; set; }
    public ObjectId BtrId { get; init; }
    public string BlockName { get; init; } = string.Empty;
    public ObjectId SpaceId { get; init; }
    public Point3d? LastPickPointWcs { get; set; }
    public bool HasAttDef { get; set; }
}

internal sealed class PendingRefEditTransition
{
    public bool IsDrillInward { get; init; }
    public ObjectId OriginChildRefId { get; init; }
    public ObjectId ChildBtrId { get; init; }
    public string ChildBlockName { get; init; } = string.Empty;
    public bool ChildHasAttDef { get; init; }
    public Point3d ChildLocalPosInParent { get; init; }
    public Point3d? PickPtWcs { get; init; }
    public HashSet<ObjectId> PreExistingChildIds { get; init; } = new();
    public RefEditStackFrame? OuterSwitchFrame { get; init; }
}

internal sealed class RefEditIbSession
{
    public Database Database { get; }
    public Document Document { get; }
    public List<RefEditStackFrame> Stack { get; } = new();
    public bool HideRestOfModel { get; set; }
    public bool SuspendedForBedit { get; set; }
    public string? ActiveBeditBlockName { get; set; }
    public bool SuspendedForSave { get; set; }
    public bool ExitingAll { get; set; }
    public bool PendingRestoreDbmod { get; set; }
    public bool IsInternalCommand { get; set; }
    public List<RefEditStackFrame>? RollbackStackSnapshot { get; set; }

    public HashSet<ObjectId> UnlockedLayers { get; } = new();
    public HashSet<ObjectId> EmptyMarkerBtrIds { get; } = new();
    public int? SavedXfadeCtl { get; set; }
    public string? SavedLockObjectsReg { get; set; }
    public PendingRefEditTransition? PendingTransition { get; set; }

    public RefEditIbSession(Document doc)
    {
        Document = doc;
        Database = doc.Database;
    }

    public string BuildBreadcrumb() => string.Join(" > ", Stack.Select(f => f.BlockName));
}

#endregion

#region Native -REFEDIT IB Engine

internal static class RefEditIbEngine
{
    private const double ScaleTol = 1e-4;
    private const string TempMarkerAppName = "CADSETUP_REFIB_TMP";
    private const string MissingRegSentinel = "__MISSING__";

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[IsolateBlock DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { /* Intentional: avoid recursive failure if editor is unavailable. */ }
    }

    private const int WM_KEYDOWN = 0x0100;
    private const int WM_LBUTTONUP = 0x0202;
    private const int WM_LBUTTONDBLCLK = 0x0203;
    private const int VK_SHIFT = 0x10;
    private const int VK_CONTROL = 0x11;
    private const int VK_MENU = 0x12;
    private const int VK_S = 0x53;

    [DllImport("user32.dll")]
    private static extern short GetKeyState(int nVirtKey);

    [DllImport("user32.dll", CharSet = CharSet.Auto)]
    private static extern int GetClassName(IntPtr hWnd, StringBuilder lpClassName, int nMaxCount);

    [DllImport("user32.dll")]
    [return: MarshalAs(UnmanagedType.Bool)]
    private static extern bool IsChild(IntPtr hWndParent, IntPtr hWnd);

    private static readonly Dictionary<Database, RefEditIbSession> _sessions = new();
    private static readonly HashSet<Document> _hookedDocs = new();
    private static bool _globalHooksAttached;

    // Double-click state (supports both double-click child block to drill in, and double-click empty space to step out)
    private static bool _dblClkArmed;
    private static bool _dblClkExecuteOnIdle;
    private static bool _dblClkIsDrillIn;
    private static long _dblClkArmTickMs;
    private static Document? _dblClkDoc;
    private static System.Drawing.Point _dblClkClientPt;
    private static int _dblClkViewportNum;
    private static ObjectId _pendingDblClkChildId = ObjectId.Null;
    private static Point3d? _pendingDblClkPickWcs;

    #region Global & Document Hook Lifecycle

    public static void AttachGlobalHooks()
    {
        if (_globalHooksAttached) return;
        CoreApp.DocumentManager.DocumentCreated += OnDocumentCreated;
        CoreApp.DocumentManager.DocumentToBeDestroyed += OnDocumentToBeDestroyed;
        CoreApp.DocumentManager.DocumentActivated += OnDocumentActivated;
        CoreApp.SystemVariableChanged += OnGlobalSystemVariableChanged;
        CoreApp.PreTranslateMessage += OnPreTranslateMessage;
        CoreApp.Idle += OnApplicationIdle;

        foreach (Document doc in CoreApp.DocumentManager)
        {
            AttachDocument(doc);
        }
        _globalHooksAttached = true;
    }

    public static void DetachGlobalHooks()
    {
        if (!_globalHooksAttached) return;
        CoreApp.DocumentManager.DocumentCreated -= OnDocumentCreated;
        CoreApp.DocumentManager.DocumentToBeDestroyed -= OnDocumentToBeDestroyed;
        CoreApp.DocumentManager.DocumentActivated -= OnDocumentActivated;
        CoreApp.SystemVariableChanged -= OnGlobalSystemVariableChanged;
        CoreApp.PreTranslateMessage -= OnPreTranslateMessage;
        CoreApp.Idle -= OnApplicationIdle;
        ResetDoubleClickState();

        foreach (var doc in _hookedDocs.ToArray())
        {
            DetachDocument(doc);
        }
        _sessions.Clear();
        _globalHooksAttached = false;
    }

    private static void OnDocumentCreated(object? sender, DocumentCollectionEventArgs e)
    {
        if (e.Document is not null) AttachDocument(e.Document);
    }

    private static void OnDocumentActivated(object? sender, DocumentCollectionEventArgs e)
    {
        if (e.Document is not null) AttachDocument(e.Document);
    }

    private static void OnDocumentToBeDestroyed(object? sender, DocumentCollectionEventArgs e)
    {
        if (e.Document is null) return;
        _sessions.Remove(e.Document.Database);
        DetachDocument(e.Document);
    }

    private static void AttachDocument(Document doc)
    {
        if (doc is null || _hookedDocs.Contains(doc)) return;
        _hookedDocs.Add(doc);
        doc.CommandEnded += OnCommandFinished;
        doc.CommandCancelled += OnCommandFinished;
        doc.CommandFailed += OnCommandFinished;
        AttachPromptTracker(doc);
    }

    private static void DetachDocument(Document doc)
    {
        if (doc is null || !_hookedDocs.Remove(doc)) return;
        doc.CommandEnded -= OnCommandFinished;
        doc.CommandCancelled -= OnCommandFinished;
        doc.CommandFailed -= OnCommandFinished;
        DetachPromptTracker(doc);
    }

    #endregion

    #region Live Prompt Tracker (replaces stale LASTPROMPT for -REFEDIT automation)

    // LASTPROMPT only reflects the last *completed* command-line line, so while -REFEDIT waits at
    // "Select nesting level [Ok/Next]" it can still read "Select reference:". The LISP driver then
    // mistook the nesting prompt for a re-prompt and cancelled. These Editor events fire the moment
    // AutoCAD (including native commands) asks for input, so they always describe the live prompt.
    private static long _promptSeq;
    private static string _promptKind = string.Empty;
    private static string _promptMsg = string.Empty;

    public static (long Seq, string Kind, string Message) GetPromptState() => (_promptSeq, _promptKind, _promptMsg);

    private static void RecordPrompt(string kind, string? message, KeywordCollection? keywords)
    {
        var sb = new StringBuilder(message ?? string.Empty);
        try
        {
            if (keywords is not null && keywords.Count > 0)
            {
                sb.Append(" {");
                foreach (Keyword kw in keywords)
                    sb.Append(kw.GlobalName).Append('/').Append(kw.LocalName).Append(' ');
                sb.Append('}');
            }
        }
        catch (System.Exception ex) { LogDebug("CapturePromptKeywords", ex); }
        _promptKind = kind;
        _promptMsg = sb.ToString();
        _promptSeq++;
    }

    private static void OnPromptKeyword(object sender, PromptKeywordOptionsEventArgs e)
        => RecordPrompt("KW", e.Options?.Message, e.Options?.Keywords);

    private static void OnPromptEntity(object sender, PromptEntityOptionsEventArgs e)
        => RecordPrompt("ENT", e.Options?.Message, e.Options?.Keywords);

    private static void OnPromptNestedEntity(object sender, PromptNestedEntityOptionsEventArgs e)
        => RecordPrompt("NENT", e.Options?.Message, e.Options?.Keywords);

    private static void OnPromptPoint(object sender, PromptPointOptionsEventArgs e)
        => RecordPrompt("PT", e.Options?.Message, e.Options?.Keywords);

    private static void OnPromptSelection(object sender, PromptSelectionOptionsEventArgs e)
        => RecordPrompt("SEL", e.Options?.MessageForAdding, e.Options?.Keywords);

    private static void OnPromptString(object sender, PromptStringOptionsEventArgs e)
        => RecordPrompt("STR", e.Options?.Message, null);

    private static void AttachPromptTracker(Document doc)
    {
        try
        {
            var ed = doc.Editor;
            ed.PromptingForKeyword += OnPromptKeyword;
            ed.PromptingForEntity += OnPromptEntity;
            ed.PromptingForNestedEntity += OnPromptNestedEntity;
            ed.PromptingForPoint += OnPromptPoint;
            ed.PromptingForSelection += OnPromptSelection;
            ed.PromptingForString += OnPromptString;
        }
        catch (System.Exception ex) { LogDebug("AttachPromptTrackers", ex); }
    }

    private static void DetachPromptTracker(Document doc)
    {
        try
        {
            var ed = doc.Editor;
            ed.PromptingForKeyword -= OnPromptKeyword;
            ed.PromptingForEntity -= OnPromptEntity;
            ed.PromptingForNestedEntity -= OnPromptNestedEntity;
            ed.PromptingForPoint -= OnPromptPoint;
            ed.PromptingForSelection -= OnPromptSelection;
            ed.PromptingForString -= OnPromptString;
        }
        catch (System.Exception ex) { LogDebug("DetachPromptTrackers", ex); }
    }

    #endregion

    #region Session Registry

    public static RefEditIbSession GetOrCreateSession(Document doc)
    {
        AttachDocument(doc);
        if (!_sessions.TryGetValue(doc.Database, out var sess))
        {
            sess = new RefEditIbSession(doc);
            _sessions[doc.Database] = sess;
        }
        return sess;
    }

    public static bool TryGetSession(Database db, out RefEditIbSession sess)
        => _sessions.TryGetValue(db, out sess!);

    public static bool HasActiveSession(Database db)
        => _sessions.TryGetValue(db, out var sess) &&
           (sess.Stack.Count > 0 || sess.SuspendedForBedit || sess.SuspendedForSave);

    public static bool IsBlockEditorActive()
    {
        try
        {
            object? val = CoreApp.TryGetSystemVariable("BLOCKEDITOR");
            return val is not null && Convert.ToInt32(val) == 1;
        }
        catch { return false; }
    }

    public static bool IsRefEditActive()
    {
        try
        {
            object? val = CoreApp.TryGetSystemVariable("REFEDITNAME");
            return val is string s && !string.IsNullOrEmpty(s);
        }
        catch { return false; }
    }

    private static void OnCommandFinished(object? sender, CommandEventArgs e)
    {
        if (sender is Document doc)
            OnSystemStateChanged(doc);
    }

    private static void OnGlobalSystemVariableChanged(object? sender, Autodesk.AutoCAD.ApplicationServices.SystemVariableChangedEventArgs e)
    {
        if (e.Name is not ("BLOCKEDITOR" or "REFEDITNAME")) return;
        var doc = CoreApp.DocumentManager?.MdiActiveDocument;
        if (doc is not null)
            OnSystemStateChanged(doc);
    }

    public static void OnSystemStateChanged(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.IsInternalCommand)
            return;

        if (sess.SuspendedForBedit &&
            !IsBlockEditorActive() &&
            !IsRefEditActive() &&
            string.IsNullOrEmpty(doc.CommandInProgress))
        {
            if (sess.Stack.Count > 0)
            {
                doc.SendStringToExecute("IB-RESUME ", true, false, false);
            }
            else
            {
                CleanupSessionToRoot(sess);
            }
            return;
        }

        if (sess.Stack.Count > 0 &&
            !sess.SuspendedForBedit &&
            !sess.SuspendedForSave &&
            sess.PendingTransition is null &&
            !IsRefEditActive() &&
            string.IsNullOrEmpty(doc.CommandInProgress))
        {
            CleanupSessionToRoot(sess);
        }
    }

    #endregion

    #region Keyboard & SketchUp-Style Double-Click Hooks

    private static void ResetDoubleClickState()
    {
        _dblClkArmed = false;
        _dblClkExecuteOnIdle = false;
        _dblClkIsDrillIn = false;
        _dblClkDoc = null;
        _dblClkViewportNum = 0;
    }

    private static void OnPreTranslateMessage(object? sender, PreTranslateMessageEventArgs e)
    {
        var msg = e.Message;

        // Intercept Ctrl+S while inside an active IB -REFEDIT session so SV seamlessly saves & resumes
        if (msg.message == WM_KEYDOWN)
        {
            if (msg.wParam.ToInt64() == VK_S &&
                (GetKeyState(VK_CONTROL) & 0x8000) != 0 &&
                (GetKeyState(VK_MENU) & 0x8000) == 0 &&
                (GetKeyState(VK_SHIFT) & 0x8000) == 0)
            {
                var saveDoc = CoreApp.DocumentManager?.MdiActiveDocument;
                if (saveDoc is not null &&
                    string.IsNullOrEmpty(saveDoc.CommandInProgress) &&
                    saveDoc.Editor.IsQuiescent &&
                    IsRefEditActive() &&
                    HasActiveSession(saveDoc.Database) &&
                    IsTargetInActiveDocumentWindow(saveDoc, msg.hwnd))
                {
                    e.Handled = true;
                    saveDoc.SendStringToExecute("SV ", true, false, false);
                }
            }
            return;
        }

        if (msg.message != WM_LBUTTONDBLCLK && msg.message != WM_LBUTTONUP)
            return;

        if (msg.message == WM_LBUTTONUP)
        {
            if (_dblClkArmed)
            {
                _dblClkArmed = false;
                if ((Environment.TickCount64 - _dblClkArmTickMs) <= 1500)
                    _dblClkExecuteOnIdle = true;
                else
                    _dblClkDoc = null;
            }
            return;
        }

        // WM_LBUTTONDBLCLK
        ResetDoubleClickState();

        if ((GetKeyState(VK_SHIFT) & 0x8000) != 0 ||
            (GetKeyState(VK_CONTROL) & 0x8000) != 0 ||
            (GetKeyState(VK_MENU) & 0x8000) != 0)
        {
            return;
        }

        var doc = CoreApp.DocumentManager?.MdiActiveDocument;
        if (doc is null || !string.IsNullOrEmpty(doc.CommandInProgress))
            return;

        if (!IsRefEditActive())
            return;

        if (!IsTargetInActiveDocumentWindow(doc, msg.hwnd))
            return;

        long lp = msg.lParam.ToInt64();
        int cx = unchecked((short)(lp & 0xFFFF));
        int cy = unchecked((short)((lp >> 16) & 0xFFFF));
        var clientPt = new System.Drawing.Point(cx, cy);

        int vpNum;
        try
        {
            vpNum = doc.Editor.GetViewportNumber(clientPt);
        }
        catch
        {
            return;
        }
        if (vpNum <= 0)
            return;

        var ed = doc.Editor;
        if (!ed.IsQuiescent)
            return;

        // 1. Check if Click 1 selected or hit an entity in the active -REFEDIT working set
        ObjectId workingChildBlockId = ObjectId.Null;
        bool hasOtherWorkingEntity = false;
        Point3d? clickWcs = null;

        try
        {
            clickWcs = ed.PointToWorld(clientPt, vpNum);
        }
        catch (System.Exception ex) { LogDebug("OnDoubleClick.PointToWorld", ex); }

        var implied = ed.SelectImplied();
        if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
        {
            using var tr = doc.Database.TransactionManager.StartOpenCloseTransaction();
            var ids = implied.Value.GetObjectIds();
            if (ids.Length == 1 && IsInCurrentLongTransaction(doc, tr, ids[0]))
            {
                if (tr.GetObject(ids[0], OpenMode.ForRead) is BlockReference)
                    workingChildBlockId = ids[0];
                else
                    hasOtherWorkingEntity = true;
            }
            else if (ids.Length > 0)
            {
                hasOtherWorkingEntity = true;
            }
            tr.Commit();
        }

        if (workingChildBlockId.IsNull && !hasOtherWorkingEntity)
        {
            ClassifyWorkingEntityUnderCursor(doc, clientPt, vpNum, out workingChildBlockId, out hasOtherWorkingEntity);
        }

        // If user double-clicked a non-block working entity (e.g. MText, Text, Hatch, Dimension), let native double-click edit run
        if (hasOtherWorkingEntity)
            return;

        if (!workingChildBlockId.IsNull)
        {
            // SketchUp-style Drill-In: double-clicked a child BlockReference inside active -REFEDIT!
            // Suppress AutoCAD's default double-click dialog (REFEDIT / EATTEDIT) and trigger IB on idle.
            e.Handled = true;
            _pendingDblClkChildId = workingChildBlockId;
            _pendingDblClkPickWcs = clickWcs;
            _dblClkIsDrillIn = true;
            _dblClkArmed = true;
            _dblClkArmTickMs = Environment.TickCount64;
            _dblClkDoc = doc;
            _dblClkClientPt = clientPt;
            _dblClkViewportNum = vpNum;
            return;
        }

        // SketchUp-style Step-Out: double-clicked empty background canvas outside active working set -> trigger UN on idle
        _dblClkIsDrillIn = false;
        _dblClkArmed = true;
        _dblClkArmTickMs = Environment.TickCount64;
        _dblClkDoc = doc;
        _dblClkClientPt = clientPt;
        _dblClkViewportNum = vpNum;
    }

    private static void OnApplicationIdle(object? sender, EventArgs e)
    {
        if (_dblClkArmed && (Environment.TickCount64 - _dblClkArmTickMs) > 1500)
        {
            ResetDoubleClickState();
            return;
        }

        if (!_dblClkExecuteOnIdle)
            return;

        var doc = _dblClkDoc;
        var pt = _dblClkClientPt;
        int vpNum = _dblClkViewportNum;
        bool isDrillIn = _dblClkIsDrillIn;
        ResetDoubleClickState();

        if (doc is null || doc != CoreApp.DocumentManager?.MdiActiveDocument)
        {
            _pendingDblClkChildId = ObjectId.Null;
            _pendingDblClkPickWcs = null;
            return;
        }

        var ed = doc.Editor;
        if (!string.IsNullOrEmpty(doc.CommandInProgress) || !ed.IsQuiescent || !IsRefEditActive())
        {
            _pendingDblClkChildId = ObjectId.Null;
            _pendingDblClkPickWcs = null;
            return;
        }

        if (isDrillIn)
        {
            try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); }
            catch { /* Intentional: implied selection may be unavailable mid-command. */ }
            doc.SendStringToExecute("IB ", true, false, false);
            return;
        }

        // Stepping out: verify no working entity is under cursor when PICKFIRST=0
        try
        {
            ClassifyWorkingEntityUnderCursor(doc, pt, vpNum, out var blkId, out bool otherEnt);
            if (!blkId.IsNull || otherEnt)
                return;
        }
        catch (System.Exception ex) { LogDebug("OnDoubleClick.ClassifyWorkingEntity", ex); }

        try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); }
        catch { /* Intentional: implied selection may be unavailable mid-command. */ }
        doc.SendStringToExecute("UN ", true, false, false);
    }

    private static bool IsTargetInActiveDocumentWindow(Document doc, IntPtr targetHwnd)
    {
        if (targetHwnd == IntPtr.Zero) return false;
        try
        {
            var sb = new StringBuilder(64);
            if (GetClassName(targetHwnd, sb, sb.Capacity) <= 0)
                return false;
            string cls = sb.ToString();
            if (!cls.StartsWith("AfxFrameOrView", StringComparison.OrdinalIgnoreCase))
                return false;

            var docWindow = doc.Window;
            if (docWindow is null) return false;
            var docHwnd = docWindow.Handle;
            return docHwnd != IntPtr.Zero && (targetHwnd == docHwnd || IsChild(docHwnd, targetHwnd));
        }
        catch
        {
            return false;
        }
    }

    private static void ClassifyWorkingEntityUnderCursor(
        Document doc,
        System.Drawing.Point clientPt,
        int vpNum,
        out ObjectId childBlockId,
        out bool hasOtherWorkingEntity)
    {
        childBlockId = ObjectId.Null;
        hasOtherWorkingEntity = false;
        try
        {
            int pb = 6;
            object? pbVar = CoreApp.TryGetSystemVariable("PICKBOX");
            if (pbVar is not null) pb = Math.Clamp(Convert.ToInt32(pbVar), 3, 20);

            var ed = doc.Editor;
            var w1 = ed.PointToWorld(new System.Drawing.Point(clientPt.X - pb, clientPt.Y - pb), vpNum);
            var w2 = ed.PointToWorld(new System.Drawing.Point(clientPt.X + pb, clientPt.Y + pb), vpNum);
            var w2u = ed.CurrentUserCoordinateSystem.Inverse();
            var sel = ed.SelectCrossingWindow(w1.TransformBy(w2u), w2.TransformBy(w2u));
            if (sel.Status != PromptStatus.OK || sel.Value is not { Count: > 0 })
                return;

            using var tr = doc.Database.TransactionManager.StartOpenCloseTransaction();
            foreach (ObjectId id in sel.Value.GetObjectIds())
            {
                if (!IsInCurrentLongTransaction(doc, tr, id))
                    continue;

                if (tr.GetObject(id, OpenMode.ForRead) is BlockReference)
                {
                    childBlockId = id;
                    tr.Commit();
                    return;
                }
                hasOtherWorkingEntity = true;
            }
            tr.Commit();
        }
        catch (System.Exception ex) { LogDebug("ClassifyWorkingEntityUnderCursor", ex); }
    }

    #endregion

    #region Core IB Navigation API

    public static ResultBuffer Enter(RefEditIbSession sess)
    {
        var doc = sess.Document;
        var ed = doc.Editor;
        var db = sess.Database;

        ObjectId dblClkChildId = _pendingDblClkChildId;
        Point3d? dblClkPickWcs = _pendingDblClkPickWcs;
        _pendingDblClkChildId = ObjectId.Null;
        _pendingDblClkPickWcs = null;

        if (IsBlockEditorActive())
            return MakeResult("ERR", "[IB] Close Block Editor first (UN or BCLOSE) before using IB.");

        bool inRefEdit = IsRefEditActive();
        if (inRefEdit && sess.Stack.Count == 0)
        {
            // Try to adopt the manually started REFEDIT session if possible
            TryAdoptManualRefEditSession(sess);
        }

        ObjectId pickedRefId = ObjectId.Null;
        Point3d? userPickPtWcs = null;

        // 1. Check double-click child block target first
        if (inRefEdit && !dblClkChildId.IsNull && !dblClkChildId.IsErased)
        {
            pickedRefId = dblClkChildId;
            userPickPtWcs = dblClkPickWcs;
        }

        // 2. Check implied selection next
        if (pickedRefId.IsNull)
        {
            var implied = ed.SelectImplied();
            if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
            {
                var blockIds = FilterBlockRefs(db, implied.Value.GetObjectIds());
                try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); }
                catch { /* Intentional: clearing pre-selection is best-effort. */ }

                if (blockIds.Count == 1)
                {
                    pickedRefId = blockIds[0];
                }
                else if (blockIds.Count > 1)
                {
                    ed.WriteMessage($"\n[IB] Multiple blocks selected ({blockIds.Count}). Select a single block or Xref.");
                }
            }
        }

        // 3. Prompt interactively (single-level click only: Root -> A -> B -> C)
        if (pickedRefId.IsNull)
        {
            string promptMsg = inRefEdit && sess.Stack.Count > 0
                ? $"\n[IB L{sess.Stack.Count}: {sess.BuildBreadcrumb()}] Select child block to drill in, or outer block to switch: "
                : "\n[IB] Select block or Xref: ";

            var peo = new PromptEntityOptions(promptMsg)
            {
                AllowNone = false,
                AllowObjectOnLockedLayer = true
            };
            peo.SetRejectMessage("\n[IB] Selected object is not a block or Xref.");
            peo.AddAllowedClass(typeof(BlockReference), false);

            var per = ed.GetEntity(peo);
            if (per.Status != PromptStatus.OK || per.ObjectId.IsNull)
                return MakeResult("NOOP");

            pickedRefId = per.ObjectId;
            userPickPtWcs = per.PickedPoint.TransformBy(ed.CurrentUserCoordinateSystem);
        }

        // 4. Determine whether picked block is inside active -REFEDIT working set or outside (faded root/parent)
        bool inWorkSet = false;
        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            if (inRefEdit)
                inWorkSet = IsInCurrentLongTransaction(doc, tr, pickedRefId);
            tr.Commit();
        }

        // 5. Inspect & validate the single picked BlockReference
        if (!InspectPickedBlock(
                sess,
                pickedRefId,
                userPickPtWcs,
                inRefEdit && inWorkSet,
                out var frame,
                out bool openInBedit,
                out string beditBlockName,
                out string beditReason,
                out bool openInXopen,
                out string xopenName,
                out string errMsg))
        {
            return MakeResult("ERR", errMsg);
        }

        // 6. Handle XOPEN fallback for uneditable Xrefs
        if (openInXopen)
        {
            var kw = new PromptKeywordOptions(
                $"\nOpen external file \"{xopenName}\" directly via XOPEN? [Yes/No] <Yes>: ", "Yes No");
            kw.Keywords.Default = "Yes";
            var kRes = ed.GetKeywords(kw);
            if (kRes.Status == PromptStatus.OK && kRes.StringResult == "Yes")
            {
                if (inRefEdit)
                {
                    sess.ExitingAll = true;
                    return new ResultBuffer(
                        new TypedValue((int)LispDataType.Text, "CLOSE_TO_XOPEN"),
                        new TypedValue((int)LispDataType.Text, xopenName));
                }
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "XOPEN"),
                    new TypedValue((int)LispDataType.Text, xopenName));
            }
            return MakeResult("NOOP");
        }

        // 7. Handle BEDIT fallback for Dynamic Blocks & non-uniformly scaled / MINSERT / anonymous local blocks
        if (openInBedit)
        {
            if (!string.IsNullOrEmpty(beditReason))
                ed.WriteMessage($"\n[IB] {beditReason}");

            if (inRefEdit)
            {
                if (!inWorkSet)
                {
                    // Switched to an outer block that opens in BEDIT: clear previous stack
                    sess.Stack.Clear();
                }
                sess.SuspendedForBedit = sess.Stack.Count > 0;
                sess.ActiveBeditBlockName = beditBlockName;
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "CLOSE_TO_BEDIT"),
                    new TypedValue((int)LispDataType.Text, beditBlockName));
            }

            sess.SuspendedForBedit = false;
            sess.ActiveBeditBlockName = beditBlockName;
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "BEDIT"),
                new TypedValue((int)LispDataType.Text, beditBlockName));
        }

        // 8. Standard -REFEDIT routing: Open at Root, Drill Inward (child in workset), or Switch/Step-Back (faded outer/parent)
        if (!inRefEdit)
        {
            CaptureSysVarsIfNeeded(sess);
            sess.RollbackStackSnapshot = null;
            sess.Stack.Clear();
            sess.Stack.Add(frame);

            PrepareStackForOpen(sess);
            return BuildOpenParamsResult(sess, "OPEN_REFEDIT");
        }

        if (inWorkSet)
        {
            // Drill inward 1 level from active block into picked child BlockReference
            if (!BuildInwardPendingTransition(sess, pickedRefId, frame, userPickPtWcs, out var pending, out string pErr))
                return MakeResult("ERR", pErr);

            sess.PendingTransition = pending;
            return MakeResult("CLOSE_TO_DRILL");
        }
        else
        {
            // Clicked a faded outer block (or parent RootRef A while inside nested child B):
            // Close active -REFEDIT and open the clicked root block at Level 1!
            // If user clicked parent RootRef A while at A > B, preserve A's existing RootRef frame.
            if (sess.Stack.Count > 0 && sess.Stack[0].RootRefId == pickedRefId)
            {
                var rootFrame = sess.Stack[0];
                if (userPickPtWcs.HasValue)
                    rootFrame.LastPickPointWcs = userPickPtWcs;
                frame = rootFrame;
            }

            sess.PendingTransition = new PendingRefEditTransition
            {
                IsDrillInward = false,
                OuterSwitchFrame = frame
            };
            return MakeResult("CLOSE_TO_SWITCH");
        }
    }

    public static void PrepareBeforeClose(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess)) return;
        CleanTempMarkersBeforeClose(sess);
    }

    public static ResultBuffer? ResolvePendingAndGetOpenParams(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess))
            return null;

        var pt = sess.PendingTransition;
        sess.PendingTransition = null;
        if (pt is null)
            return MakeResult("ERR", "[IB] No pending transition to resolve.");

        sess.RollbackStackSnapshot = sess.Stack.ToList();

        if (pt.IsDrillInward)
        {
            var resolvedChildRefId = ResolveChildRefInParentBtr(sess, pt, out string resolveErr);
            if (resolvedChildRefId.IsNull)
            {
                CleanupSessionToRoot(sess);
                return MakeResult("ERR", resolveErr);
            }

            var childFrame = new RefEditStackFrame
            {
                RootRefId = ObjectId.Null,
                RefIdInParentBtr = resolvedChildRefId,
                BtrId = pt.ChildBtrId,
                BlockName = pt.ChildBlockName,
                SpaceId = sess.Stack[0].SpaceId,
                LastPickPointWcs = pt.PickPtWcs,
                HasAttDef = pt.ChildHasAttDef
            };
            sess.Stack.Add(childFrame);
        }
        else if (pt.OuterSwitchFrame is not null)
        {
            sess.Stack.Clear();
            sess.Stack.Add(pt.OuterSwitchFrame);
        }

        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "OPEN_REFEDIT");
    }

    public static ResultBuffer HandleAfterOpen(Document doc, bool ok, string? attemptTrace = null, bool allowFallback = true)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess))
            return MakeResult(ok ? "OK" : "ERR", ok ? "" : "[IB] No active session.");

        // Always strip temporary empty/assembly markers as soon as -REFEDIT finishes opening
        // so the user never sees a dummy DBPoint while editing!
        CleanTempMarkersBeforeClose(sess);
        EraseAllTrackedEmptyMarkers(sess);

        if (!ok || !IsRefEditActive())
        {
            var report = BuildFailureReport(sess, attemptTrace, allowFallback, out string fallbackBlock);

            if (sess.PendingRestoreDbmod)
            {
                try { doc.PopDbmod(); }
                catch { /* Intentional: PopDbmod throws if no matching PushDbmod is active. */ }
                sess.PendingRestoreDbmod = false;
            }

            CleanupSessionToRoot(sess);

            if (!string.IsNullOrEmpty(fallbackBlock))
            {
                sess.SuspendedForBedit = false;
                sess.ActiveBeditBlockName = fallbackBlock;
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "FALLBACK_BEDIT"),
                    new TypedValue((int)LispDataType.Text, report),
                    new TypedValue((int)LispDataType.Text, fallbackBlock));
            }

            return MakeResult("ERR", report);
        }

        sess.RollbackStackSnapshot = null;

        if (sess.PendingRestoreDbmod)
        {
            try { doc.PopDbmod(); }
            catch { /* Intentional: PopDbmod throws if no matching PushDbmod is active. */ }
            sess.PendingRestoreDbmod = false;
        }

        if (sess.Stack.Count == 0)
            return MakeResult("OK", "\n[IB] RefEdit opened.");

        var active = sess.Stack[^1];
        string hideState = sess.HideRestOfModel ? " | Hide Rest: ON" : "";
        return MakeResult("OK",
            $"\n[IB L{sess.Stack.Count}: {sess.BuildBreadcrumb()}] Editing \"{active.BlockName}\"{hideState}. UN=Step back | UNA=Exit all | IBD=Discard | IBH=Hide rest");
    }

    public static ResultBuffer? HandleAfterCloseOne(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.Stack.Count == 0)
            return null;

        if (sess.ExitingAll)
        {
            string topName = sess.Stack[^1].BlockName;
            CleanupSessionToRoot(sess);
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "ROOT"),
                new TypedValue((int)LispDataType.Text, topName));
        }

        var closed = sess.Stack[^1];
        sess.Stack.RemoveAt(sess.Stack.Count - 1);
        CleanTempMarkersInBtr(sess, closed.BtrId);

        if (sess.Stack.Count == 0)
        {
            CleanupSessionToRoot(sess);
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "ROOT"),
                new TypedValue((int)LispDataType.Text, closed.BlockName));
        }

        sess.RollbackStackSnapshot = null;
        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "REOPEN");
    }

    public static ResultBuffer? HandleAfterDiscard(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.Stack.Count == 0)
            return null;

        var closed = sess.Stack[^1];
        sess.Stack.RemoveAt(sess.Stack.Count - 1);
        CleanTempMarkersInBtr(sess, closed.BtrId);

        if (sess.Stack.Count == 0)
        {
            CleanupSessionToRoot(sess);
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "ROOT"),
                new TypedValue((int)LispDataType.Text, closed.BlockName));
        }

        sess.RollbackStackSnapshot = null;
        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "REOPEN");
    }

    public static ResultBuffer? ResumeAfterBedit(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || !sess.SuspendedForBedit)
            return null;

        sess.SuspendedForBedit = false;
        sess.ActiveBeditBlockName = null;
        if (sess.Stack.Count == 0)
        {
            CleanupSessionToRoot(sess);
            return null;
        }

        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "REOPEN");
    }

    public static bool PrepareExitAll(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess))
            return false;

        if (!IsRefEditActive())
        {
            if (sess.SuspendedForBedit || sess.SuspendedForSave || sess.Stack.Count > 0)
            {
                if (IsBlockEditorActive())
                {
                    sess.SuspendedForBedit = false;
                    sess.ExitingAll = true;
                    return true;
                }
                CleanupSessionToRoot(sess);
                return true;
            }
            return false;
        }

        if (sess.Stack.Count == 0) return false;
        sess.SuspendedForBedit = false;
        sess.ExitingAll = true;
        return true;
    }

    public static void FinishBeditExitAll(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess)) return;
        if (sess.ExitingAll && !IsRefEditActive() && !IsBlockEditorActive())
        {
            CleanupSessionToRoot(sess);
        }
    }

    public static ResultBuffer? PrepareSave(Document doc, bool pureSave)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.Stack.Count == 0)
            return null;

        CleanTempMarkersBeforeClose(sess);
        sess.SuspendedForSave = true;
        sess.PendingRestoreDbmod = pureSave;

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, "SUSPEND"),
            new TypedValue(sess.HideRestOfModel ? (int)LispDataType.T_atom : (int)LispDataType.Nil));
    }

    public static ResultBuffer? ResumeAfterSave(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || !sess.SuspendedForSave)
            return null;

        sess.SuspendedForSave = false;
        if (sess.Stack.Count == 0)
        {
            sess.PendingRestoreDbmod = false;
            CleanupSessionToRoot(sess);
            return null;
        }

        if (sess.PendingRestoreDbmod)
        {
            try
            {
                object? dbmod = CoreApp.TryGetSystemVariable("DBMOD");
                if (dbmod is not null && Convert.ToInt32(dbmod) == 0)
                    doc.PushDbmod();
                else
                    sess.PendingRestoreDbmod = false;
            }
            catch
            {
                sess.PendingRestoreDbmod = false;
            }
        }

        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "REOPEN");
    }

    public static ResultBuffer? ToggleHideRest(Document doc, out bool newState)
    {
        newState = false;
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.Stack.Count == 0)
            return null;

        newState = !sess.HideRestOfModel;
        sess.HideRestOfModel = newState;
        return new ResultBuffer(new TypedValue(newState ? (int)LispDataType.T_atom : (int)LispDataType.Nil));
    }

    public static SelectionSet? GetWorkSetSelection(Document doc)
    {
        try
        {
            var ltId = CoreApp.LongTransactionManager.CurrentLongTransactionFor(doc);
            if (ltId.IsNull) return null;

            var db = doc.Database;
            var spaceId = db.CurrentSpaceId;
            if (_sessions.TryGetValue(db, out var sess) && sess.Stack.Count > 0)
                spaceId = sess.Stack[0].SpaceId;

            var ids = new List<ObjectId>();
            using var tr = db.TransactionManager.StartOpenCloseTransaction();
            if (tr.GetObject(ltId, OpenMode.ForRead) is LongTransaction lt &&
                tr.GetObject(spaceId, OpenMode.ForRead) is BlockTableRecord space)
            {
                foreach (ObjectId id in space)
                {
                    if (!id.IsNull && !id.IsErased && lt.WorkSetHas(id, true))
                        ids.Add(id);
                }
            }
            tr.Commit();
            return ids.Count > 0 ? SelectionSet.FromObjectIds(ids.ToArray()) : null;
        }
        catch
        {
            return null;
        }
    }

    #endregion

    #region Validation, Stack Resolution & Pick-Point Computation

    private static void TryAdoptManualRefEditSession(RefEditIbSession sess)
    {
        try
        {
            string? refName = CoreApp.TryGetSystemVariable("REFEDITNAME") as string;
            if (string.IsNullOrEmpty(refName)) return;

            var db = sess.Database;
            using var tr = db.TransactionManager.StartOpenCloseTransaction();
            if (tr.GetObject(db.CurrentSpaceId, OpenMode.ForRead) is not BlockTableRecord space)
            {
                tr.Commit();
                return;
            }

            foreach (ObjectId id in space)
            {
                if (id.IsNull || id.IsErased) continue;
                if (tr.GetObject(id, OpenMode.ForRead) is not BlockReference br) continue;
                var defId = br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord;
                if (tr.GetObject(defId, OpenMode.ForRead) is BlockTableRecord btr &&
                    string.Equals(btr.Name, refName, StringComparison.OrdinalIgnoreCase))
                {
                    sess.Stack.Add(new RefEditStackFrame
                    {
                        RootRefId = id,
                        RefIdInParentBtr = ObjectId.Null,
                        BtrId = btr.ObjectId,
                        BlockName = btr.Name,
                        SpaceId = db.CurrentSpaceId,
                        LastPickPointWcs = br.Position,
                        HasAttDef = btr.HasAttributeDefinitions
                    });
                    break;
                }
            }
            tr.Commit();
        }
        catch (System.Exception ex) { LogDebug("EnsureNonEmptyWorkingPick", ex); }
    }

    private static bool InspectPickedBlock(
        RefEditIbSession sess,
        ObjectId pickedRefId,
        Point3d? userPickPtWcs,
        bool isChildInWorkSet,
        out RefEditStackFrame frame,
        out bool openInBedit,
        out string beditBlockName,
        out string beditReason,
        out bool openInXopen,
        out string xopenName,
        out string errMsg)
    {
        frame = null!;
        openInBedit = false;
        beditBlockName = string.Empty;
        beditReason = string.Empty;
        openInXopen = false;
        xopenName = string.Empty;
        errMsg = string.Empty;

        var db = sess.Database;
        using var tr = db.TransactionManager.StartOpenCloseTransaction();

        if (tr.GetObject(pickedRefId, OpenMode.ForRead) is not BlockReference br)
        {
            errMsg = "[IB] Selected object is not a block reference.";
            tr.Commit();
            return false;
        }

        var defId = br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord;
        if (tr.GetObject(defId, OpenMode.ForRead) is not BlockTableRecord btr)
        {
            errMsg = "[IB] Invalid block definition.";
            tr.Commit();
            return false;
        }

        string blkName = btr.Name;
        bool isXref = btr.IsFromExternalReference || blkName.Contains('|');

        // 1. Dynamic Blocks -> auto-fallback to BEDIT
        if (br.IsDynamicBlock)
        {
            if (isXref)
            {
                errMsg = $"[IB] Dynamic block \"{blkName}\" belongs to an Xref and cannot be edited in host BEDIT.";
                tr.Commit();
                return false;
            }
            openInBedit = true;
            beditBlockName = blkName;
            beditReason = $"Dynamic Block \"{blkName}\" -> opening in Block Editor (UN to save & return)...";
            tr.Commit();
            return true;
        }

        // 2. MINSERT or Anonymous blocks -> auto-fallback to BEDIT if local
        if (br is MInsertBlock minsert && (minsert.Columns > 1 || minsert.Rows > 1))
        {
            if (isXref)
            {
                errMsg = $"[IB] Xref MINSERT \"{blkName}\" cannot be edited in -REFEDIT.";
                tr.Commit();
                return false;
            }
            openInBedit = true;
            beditBlockName = blkName;
            beditReason = $"MINSERT array \"{blkName}\" is not supported by -REFEDIT -> opening definition in Block Editor...";
            tr.Commit();
            return true;
        }

        if (btr.IsAnonymous)
        {
            openInBedit = true;
            beditBlockName = blkName;
            beditReason = $"Anonymous block \"{blkName}\" -> opening in Block Editor...";
            tr.Commit();
            return true;
        }

        // 3. Non-uniformly scaled or sheared blocks -> BEDIT for local blocks, XOPEN prompt for Xrefs
        if (!IsUniformlyScaledTransform(br.BlockTransform))
        {
            if (btr.IsFromExternalReference)
            {
                sess.Document.Editor.WriteMessage(
                    $"\n[IB] Notice: Xref \"{blkName}\" is non-uniformly scaled and cannot open in -REFEDIT.");
                openInXopen = true;
                xopenName = blkName;
                tr.Commit();
                return true;
            }
            if (blkName.Contains('|'))
            {
                errMsg = $"[IB] Nested Xref block \"{blkName}\" is non-uniformly scaled and cannot open in -REFEDIT.";
                tr.Commit();
                return false;
            }

            openInBedit = true;
            beditBlockName = blkName;
            beditReason = $"Block \"{blkName}\" has non-uniform scale -> opening in Block Editor (UN to save & return)...";
            tr.Commit();
            return true;
        }

        // 4. External Reference validation
        if (btr.IsFromExternalReference)
        {
            if (btr.IsUnloaded || btr.XrefStatus != XrefStatus.Resolved)
            {
                errMsg = $"[IB] Xref \"{blkName}\" is unloaded or unresolved. Reload/resolve it in XREF first.";
                tr.Commit();
                return false;
            }

            var xDb = btr.GetXrefDatabase(false);
            string? xrefPath = xDb is not null ? xDb.Filename : btr.PathName;
            if (IsFileReadOnlyOrLocked(xrefPath))
            {
                errMsg = $"[IB] Xref \"{blkName}\" is read-only or locked by another session ({xrefPath}).";
                tr.Commit();
                return false;
            }

            if (xDb is not null && !xDb.XrefEditEnabled)
            {
                sess.Document.Editor.WriteMessage(
                    $"\n[IB] Notice: Xref \"{blkName}\" has XEDIT=0 disabled.");
                openInXopen = true;
                xopenName = blkName;
                tr.Commit();
                return true;
            }
        }

        // 5. Circular reference guard when drilling inward
        if (isChildInWorkSet && sess.Stack.Any(f => f.BtrId == btr.ObjectId))
        {
            errMsg = $"[IB] Circular reference detected involving block \"{blkName}\".";
            tr.Commit();
            return false;
        }

        ObjectId rootSpaceId = isChildInWorkSet && sess.Stack.Count > 0
            ? sess.Stack[0].SpaceId
            : br.BlockId;

        frame = new RefEditStackFrame
        {
            RootRefId = isChildInWorkSet ? ObjectId.Null : pickedRefId,
            RefIdInParentBtr = isChildInWorkSet ? pickedRefId : ObjectId.Null,
            BtrId = btr.ObjectId,
            BlockName = blkName,
            SpaceId = rootSpaceId,
            LastPickPointWcs = userPickPtWcs,
            HasAttDef = btr.HasAttributeDefinitions
        };

        tr.Commit();
        return true;
    }

    private static bool IsUniformlyScaledTransform(Matrix3d m)
    {
        var vx = new Vector3d(m[0, 0], m[1, 0], m[2, 0]);
        var vy = new Vector3d(m[0, 1], m[1, 1], m[2, 1]);
        var vz = new Vector3d(m[0, 2], m[1, 2], m[2, 2]);

        double sx = vx.Length, sy = vy.Length, sz = vz.Length;
        if (sx < 1e-8 || sy < 1e-8 || sz < 1e-8)
            return false;

        double avg = (sx + sy + sz) / 3.0;
        bool uniform =
            Math.Abs(sx - sy) <= ScaleTol * Math.Max(1.0, avg) &&
            Math.Abs(sy - sz) <= ScaleTol * Math.Max(1.0, avg) &&
            Math.Abs(sx - sz) <= ScaleTol * Math.Max(1.0, avg);
        if (!uniform)
            return false;

        var ux = vx / sx;
        var uy = vy / sy;
        var uz = vz / sz;
        bool ortho =
            Math.Abs(ux.DotProduct(uy)) <= ScaleTol &&
            Math.Abs(uy.DotProduct(uz)) <= ScaleTol &&
            Math.Abs(ux.DotProduct(uz)) <= ScaleTol;

        return ortho;
    }

    private static bool BuildInwardPendingTransition(
        RefEditIbSession sess,
        ObjectId pickedChildWorkId,
        RefEditStackFrame validatedChildFrame,
        Point3d? userPickPtWcs,
        out PendingRefEditTransition pending,
        out string errMsg)
    {
        pending = null!;
        errMsg = string.Empty;

        var doc = sess.Document;
        var db = sess.Database;
        using var tr = db.TransactionManager.StartOpenCloseTransaction();

        var ltId = CoreApp.LongTransactionManager.CurrentLongTransactionFor(doc);
        if (ltId.IsNull || tr.GetObject(ltId, OpenMode.ForRead) is not LongTransaction lt)
        {
            errMsg = "[IB] No active LongTransaction found for REFEDIT.";
            tr.Commit();
            return false;
        }

        var parentFrame = sess.Stack[^1];
        if (!TryComputeWorldTransform(sess.Stack, tr, out var parentWorldXform))
        {
            errMsg = "[IB] Parent reference hierarchy is no longer valid.";
            tr.Commit();
            return false;
        }

        if (tr.GetObject(pickedChildWorkId, OpenMode.ForRead) is not BlockReference childWorkBr)
        {
            errMsg = "[IB] Picked child block is no longer valid.";
            tr.Commit();
            return false;
        }

        ObjectId originChildRefId = ObjectId.Null;
        try { originChildRefId = lt.OriginObject(pickedChildWorkId); }
        catch { /* Intentional: newly added work-set entities have no OriginObject. */ }

        var preExisting = new HashSet<ObjectId>();
        if (originChildRefId.IsNull && tr.GetObject(parentFrame.BtrId, OpenMode.ForRead) is BlockTableRecord parentBtr)
        {
            foreach (ObjectId id in parentBtr)
            {
                if (tr.GetObject(id, OpenMode.ForRead) is BlockReference exBr)
                {
                    var exDef = exBr.IsDynamicBlock ? exBr.DynamicBlockTableRecord : exBr.BlockTableRecord;
                    if (exDef == validatedChildFrame.BtrId)
                        preExisting.Add(id);
                }
            }
        }

        // If user pre-selected the child block without a click point, compute a point on the child block in WCS now
        Point3d? effectivePickWcs = userPickPtWcs;
        if (!effectivePickWcs.HasValue)
        {
            try
            {
                effectivePickWcs = ComputeSamplePointOnBlockRefWcs(childWorkBr, tr);
            }
            catch (System.Exception ex) { LogDebug("PrepareNestedDrillIn.SamplePoint", ex); }
        }

        pending = new PendingRefEditTransition
        {
            IsDrillInward = true,
            OriginChildRefId = originChildRefId,
            ChildBtrId = validatedChildFrame.BtrId,
            ChildBlockName = validatedChildFrame.BlockName,
            ChildHasAttDef = validatedChildFrame.HasAttDef,
            ChildLocalPosInParent = childWorkBr.Position.TransformBy(parentWorldXform.Inverse()),
            PickPtWcs = effectivePickWcs,
            PreExistingChildIds = preExisting
        };

        tr.Commit();
        return true;
    }

    private static ObjectId ResolveChildRefInParentBtr(
        RefEditIbSession sess,
        PendingRefEditTransition pt,
        out string errMsg)
    {
        errMsg = string.Empty;
        if (!pt.OriginChildRefId.IsNull && !pt.OriginChildRefId.IsErased)
            return pt.OriginChildRefId;

        var parentFrame = sess.Stack[^1];
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();
        if (tr.GetObject(parentFrame.BtrId, OpenMode.ForRead) is not BlockTableRecord parentBtr)
        {
            errMsg = "[IB] Parent block definition no longer exists.";
            tr.Commit();
            return ObjectId.Null;
        }

        ObjectId bestNew = ObjectId.Null;
        double bestNewDist = double.MaxValue;
        ObjectId bestAny = ObjectId.Null;
        double bestAnyDist = double.MaxValue;

        foreach (ObjectId id in parentBtr)
        {
            if (tr.GetObject(id, OpenMode.ForRead) is not BlockReference br) continue;
            var defId = br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord;
            if (defId != pt.ChildBtrId) continue;

            double dist = br.Position.DistanceTo(pt.ChildLocalPosInParent);
            if (!pt.PreExistingChildIds.Contains(id) && dist < bestNewDist)
            {
                bestNewDist = dist;
                bestNew = id;
            }
            if (dist < bestAnyDist)
            {
                bestAnyDist = dist;
                bestAny = id;
            }
        }
        tr.Commit();

        var found = !bestNew.IsNull ? bestNew : bestAny;
        if (found.IsNull)
            errMsg = $"[IB] Could not locate child block \"{pt.ChildBlockName}\" inside \"{parentFrame.BlockName}\".";
        return found;
    }

    private static void CaptureSysVarsIfNeeded(RefEditIbSession sess)
    {
        try
        {
            if (sess.SavedXfadeCtl is null)
            {
                object? xf = CoreApp.TryGetSystemVariable("XFADECTL");
                int cur = xf is not null ? Convert.ToInt32(xf) : 50;
                sess.SavedXfadeCtl = cur;
                if (cur <= 0)
                    CoreApp.SetSystemVariable("XFADECTL", 50);
            }
        }
        catch (System.Exception ex) { LogDebug("ApplyRefEditFade.SetXfadeCtl", ex); }

        try
        {
            if (sess.SavedLockObjectsReg is null)
            {
                string? path = GetRefeditDialogRegSubKey();
                if (!string.IsNullOrEmpty(path))
                {
                    using var key = Microsoft.Win32.Registry.CurrentUser.CreateSubKey(path, writable: true);
                    object? curObj = key?.GetValue("LockObjects");
                    sess.SavedLockObjectsReg = curObj?.ToString() ?? MissingRegSentinel;
                    key?.SetValue("LockObjects", "1", RegistryValueKind.String);
                }
            }
        }
        catch (System.Exception ex) { LogDebug("ApplyRefEditFade.SetLockObjectsReg", ex); }
    }

    private static void RestoreSysVars(RefEditIbSession sess)
    {
        try
        {
            if (sess.SavedXfadeCtl.HasValue)
            {
                CoreApp.SetSystemVariable("XFADECTL", sess.SavedXfadeCtl.Value);
                sess.SavedXfadeCtl = null;
            }
        }
        catch (System.Exception ex) { LogDebug("RestoreRefEditFade.XfadeCtl", ex); }

        try
        {
            if (sess.SavedLockObjectsReg is not null)
            {
                string? path = GetRefeditDialogRegSubKey();
                if (!string.IsNullOrEmpty(path))
                {
                    using var key = Microsoft.Win32.Registry.CurrentUser.OpenSubKey(path, writable: true);
                    if (key is not null)
                    {
                        if (sess.SavedLockObjectsReg == MissingRegSentinel)
                            key.DeleteValue("LockObjects", throwOnMissingValue: false);
                        else
                            key.SetValue("LockObjects", sess.SavedLockObjectsReg, RegistryValueKind.String);
                    }
                }
                sess.SavedLockObjectsReg = null;
            }
        }
        catch (System.Exception ex) { LogDebug("RestoreRefEditFade.LockObjectsReg", ex); }
    }

    private static string? GetRefeditDialogRegSubKey()
    {
        try
        {
            string root = HostApplicationServices.Current.UserRegistryProductRootKey;
            string? cprofile = CoreApp.TryGetSystemVariable("CPROFILE")?.ToString();
            if (string.IsNullOrEmpty(root) || string.IsNullOrEmpty(cprofile)) return null;
            return $"{root}\\Profiles\\{cprofile}\\Dialogs\\RefeditDialog";
        }
        catch { return null; }
    }

    private static void PrepareStackForOpen(RefEditIbSession sess)
    {
        if (sess.Stack.Count == 0) return;
        CaptureSysVarsIfNeeded(sess);
        UnlockLockedLayersForStack(sess);
        EnsureTempMarkerIfNeeded(sess, sess.Stack[^1].BtrId);
    }

    private static void UnlockLockedLayersForStack(RefEditIbSession sess)
    {
        if (sess.Stack.Count == 0) return;

        var layerIds = new HashSet<ObjectId> { sess.Database.LayerZero };
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();

        if (!sess.Stack[0].RootRefId.IsNull && !sess.Stack[0].RootRefId.IsErased &&
            tr.GetObject(sess.Stack[0].RootRefId, OpenMode.ForRead) is BlockReference r0)
        {
            layerIds.Add(r0.LayerId);
        }

        for (int i = 1; i < sess.Stack.Count; i++)
        {
            var f = sess.Stack[i];
            if (!f.RefIdInParentBtr.IsNull && !f.RefIdInParentBtr.IsErased &&
                tr.GetObject(f.RefIdInParentBtr, OpenMode.ForRead) is BlockReference ri)
            {
                layerIds.Add(ri.LayerId);
            }
        }

        var visitedBtrs = new HashSet<ObjectId>();
        CollectLayerIdsRecursive(sess.Stack[^1].BtrId, tr, layerIds, visitedBtrs);

        int unlockedNow = 0;
        foreach (var lid in layerIds)
        {
            if (lid.IsNull || lid.IsErased) continue;
            if (tr.GetObject(lid, OpenMode.ForRead) is LayerTableRecord ltr && ltr.IsLocked)
            {
                ltr.UpgradeOpen();
                ltr.IsLocked = false;
                if (sess.UnlockedLayers.Add(lid))
                    unlockedNow++;
            }
        }
        tr.Commit();

        if (unlockedNow > 0)
            sess.Document.Editor.WriteMessage(
                $"\n[IB] Auto-unlocked {unlockedNow} locked layer(s) (will relock on exit to Root).");
    }

    private static void CollectLayerIdsRecursive(
        ObjectId btrId, Transaction tr, HashSet<ObjectId> layerIds, HashSet<ObjectId> visitedBtrs)
    {
        if (btrId.IsNull || btrId.IsErased || !visitedBtrs.Add(btrId)) return;
        if (tr.GetObject(btrId, OpenMode.ForRead) is not BlockTableRecord btr) return;

        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is Entity ent)
            {
                layerIds.Add(ent.LayerId);
                if (ent is BlockReference childBr)
                {
                    var childDef = childBr.IsDynamicBlock ? childBr.DynamicBlockTableRecord : childBr.BlockTableRecord;
                    CollectLayerIdsRecursive(childDef, tr, layerIds, visitedBtrs);
                }
            }
        }
    }

    private static void RelockSessionLayers(RefEditIbSession sess)
    {
        if (sess.UnlockedLayers.Count == 0) return;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();
        foreach (var lid in sess.UnlockedLayers)
        {
            if (lid.IsNull || lid.IsErased) continue;
            if (tr.GetObject(lid, OpenMode.ForRead) is LayerTableRecord ltr && !ltr.IsLocked)
            {
                ltr.UpgradeOpen();
                ltr.IsLocked = true;
            }
        }
        tr.Commit();
        sess.UnlockedLayers.Clear();
    }

    /// <summary>
    /// Ensures the target BTR has at least one direct, pickable primitive entity so -REFEDIT can
    /// select it cleanly (including 0-entity blocks and container/assembly blocks that only hold nested BlockReferences).
    /// Removed immediately in HandleAfterOpen as soon as -REFEDIT starts!
    /// </summary>
    private static void EnsureTempMarkerIfNeeded(RefEditIbSession sess, ObjectId btrId)
    {
        if (btrId.IsNull || btrId.IsErased) return;
        bool addedMarker = false;
        using (var tr = sess.Database.TransactionManager.StartOpenCloseTransaction())
        {
            if (tr.GetObject(btrId, OpenMode.ForRead) is not BlockTableRecord btr || btr.IsFromExternalReference)
            {
                tr.Commit();
                return;
            }

            bool hasDirectPickableEntity = false;
            var childBoxes = new List<Extents3d>();

            foreach (ObjectId id in btr)
            {
                if (id.IsNull || id.IsErased) continue;
                if (tr.GetObject(id, OpenMode.ForRead) is not Entity ent) continue;

                if (ent is BlockReference childBr)
                {
                    try { childBoxes.Add(childBr.GeometricExtents); }
                    catch { /* Intentional: empty block references throw eNullExtents. */ }
                    continue;
                }

                if (ent is AttributeDefinition att)
                {
                    if (!att.Invisible && sess.Stack.Count == 1)
                    {
                        hasDirectPickableEntity = true;
                        break;
                    }
                    continue;
                }

                if (ent.Visible)
                {
                    var ltr = (LayerTableRecord)tr.GetObject(ent.LayerId, OpenMode.ForRead);
                    if (!ltr.IsOff && !ltr.IsFrozen)
                    {
                        hasDirectPickableEntity = true;
                        break;
                    }
                }
            }

            if (!hasDirectPickableEntity)
            {
                var db = sess.Database;
                var rat = (RegAppTable)tr.GetObject(db.RegAppTableId, OpenMode.ForRead);
                if (!rat.Has(TempMarkerAppName))
                {
                    rat.UpgradeOpen();
                    var rec = new RegAppTableRecord { Name = TempMarkerAppName };
                    rat.Add(rec);
                    tr.AddNewlyCreatedDBObject(rec, true);
                }

                // Choose a marker position outside child block extents if possible
                Point3d markerPos = btr.Origin;
                if (childBoxes.Count > 0 && IsPointInsideAnyExtents(markerPos, childBoxes))
                {
                    double maxX = childBoxes.Max(b => b.MaxPoint.X);
                    double minY = childBoxes.Min(b => b.MinPoint.Y);
                    markerPos = new Point3d(maxX + 1.0, minY - 1.0, btr.Origin.Z);
                }

                btr.UpgradeOpen();
                var pt = new DBPoint(markerPos)
                {
                    Layer = "0",
                    XData = new ResultBuffer(
                        new TypedValue((int)DxfCode.ExtendedDataRegAppName, TempMarkerAppName),
                        new TypedValue((int)DxfCode.ExtendedDataInteger16, 1))
                };
                btr.AppendEntity(pt);
                tr.AddNewlyCreatedDBObject(pt, true);
                sess.EmptyMarkerBtrIds.Add(btrId);
                addedMarker = true;

                if (sess.Stack.Count > 0 && !sess.Stack[0].RootRefId.IsNull && !sess.Stack[0].RootRefId.IsErased &&
                    tr.GetObject(sess.Stack[0].RootRefId, OpenMode.ForWrite) is BlockReference rootBr)
                {
                    rootBr.RecordGraphicsModified(true);
                }
            }
            tr.Commit();
        }

        if (addedMarker)
        {
            try
            {
                sess.Document.TransactionManager.QueueForGraphicsFlush();
                sess.Document.Editor.UpdateScreen();
            }
            catch { /* Intentional: graphics flush is best-effort. */ }
        }
    }

    private static void CleanTempMarkersBeforeClose(RefEditIbSession sess)
    {
        if (sess.EmptyMarkerBtrIds.Count == 0) return;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();

        if (sess.Stack.Count > 0 && tr.GetObject(sess.Stack[0].SpaceId, OpenMode.ForRead) is BlockTableRecord space)
        {
            LongTransaction? lt = null;
            try
            {
                var ltId = CoreApp.LongTransactionManager.CurrentLongTransactionFor(sess.Document);
                if (!ltId.IsNull) lt = tr.GetObject(ltId, OpenMode.ForRead) as LongTransaction;
            }
            catch (System.Exception ex) { LogDebug("GetWorkingSetIds.LongTransaction", ex); }

            foreach (ObjectId id in space)
            {
                if (id.IsNull || id.IsErased) continue;
                if (lt is not null && !lt.WorkSetHas(id, true)) continue;
                if (tr.GetObject(id, OpenMode.ForRead) is Entity ent && HasTempMarkerXData(ent))
                {
                    ent.UpgradeOpen();
                    ent.Erase(true);
                }
            }
        }

        foreach (var btrId in sess.EmptyMarkerBtrIds)
            EraseMarkerXDataInBtr(btrId, tr);

        tr.Commit();
    }

    private static void CleanTempMarkersInBtr(RefEditIbSession sess, ObjectId btrId)
    {
        if (!sess.EmptyMarkerBtrIds.Remove(btrId)) return;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();
        EraseMarkerXDataInBtr(btrId, tr);
        tr.Commit();
    }

    private static void EraseAllTrackedEmptyMarkers(RefEditIbSession sess)
    {
        if (sess.EmptyMarkerBtrIds.Count == 0) return;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();
        foreach (var btrId in sess.EmptyMarkerBtrIds)
            EraseMarkerXDataInBtr(btrId, tr);
        tr.Commit();
        sess.EmptyMarkerBtrIds.Clear();
    }

    private static void EraseMarkerXDataInBtr(ObjectId btrId, Transaction tr)
    {
        if (btrId.IsNull || btrId.IsErased) return;
        if (tr.GetObject(btrId, OpenMode.ForRead) is not BlockTableRecord btr) return;
        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is Entity ent && HasTempMarkerXData(ent))
            {
                ent.UpgradeOpen();
                ent.Erase(true);
            }
        }
    }

    private static bool HasTempMarkerXData(Entity ent)
    {
        try
        {
            using var xd = ent.GetXDataForApplication(TempMarkerAppName);
            return xd is not null;
        }
        catch
        {
            return false;
        }
    }

    private static void CleanupSessionToRoot(RefEditIbSession sess)
    {
        EraseAllTrackedEmptyMarkers(sess);
        sess.Stack.Clear();
        sess.HideRestOfModel = false;
        sess.SuspendedForBedit = false;
        sess.ActiveBeditBlockName = null;
        sess.SuspendedForSave = false;
        sess.ExitingAll = false;
        sess.PendingTransition = null;
        sess.RollbackStackSnapshot = null;
        RelockSessionLayers(sess);
        RestoreSysVars(sess);
    }

    private static bool TryComputeWorldTransform(List<RefEditStackFrame> stack, Transaction tr, out Matrix3d worldXform)
    {
        worldXform = Matrix3d.Identity;
        if (stack.Count == 0) return false;

        if (stack[0].RootRefId.IsNull || stack[0].RootRefId.IsErased ||
            tr.GetObject(stack[0].RootRefId, OpenMode.ForRead) is not BlockReference r0)
            return false;

        worldXform = r0.BlockTransform;
        for (int i = 1; i < stack.Count; i++)
        {
            var id = stack[i].RefIdInParentBtr;
            if (id.IsNull || id.IsErased || tr.GetObject(id, OpenMode.ForRead) is not BlockReference ri)
                return false;
            worldXform *= ri.BlockTransform;
        }
        return true;
    }

    /// <summary>
    /// Computes an ordered list of up to 6 distinct candidate WCS pick points on the target frame
    /// so LISP can pre-verify with (nentselp pt) and open the exact nested block deterministically.
    /// </summary>
    private static List<Point3d> ComputeCandidatePickPointsWcs(RefEditIbSession sess, Transaction tr)
    {
        var results = new List<Point3d>();
        if (sess.Stack.Count == 0) return results;
        if (!TryComputeWorldTransform(sess.Stack, tr, out var worldXform)) return results;

        var targetFrame = sess.Stack[^1];

        void AddUniqueWcs(Point3d pt)
        {
            foreach (var existing in results)
            {
                if (existing.DistanceTo(pt) < 1e-4)
                    return;
            }
            results.Add(pt);
        }

        // 1. User's actual click point on this frame (if known) is always the top candidate!
        if (targetFrame.LastPickPointWcs.HasValue)
            AddUniqueWcs(targetFrame.LastPickPointWcs.Value);

        if (targetFrame.BtrId.IsNull || targetFrame.BtrId.IsErased ||
            tr.GetObject(targetFrame.BtrId, OpenMode.ForRead) is not BlockTableRecord btr)
            return results;

        Func<Point3d, bool> isInView = BuildViewVisibilityChecker(sess.Document.Editor);

        var childBoxes = new List<Extents3d>();
        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is BlockReference childBr)
            {
                try { childBoxes.Add(childBr.GeometricExtents); }
                catch { /* Intentional: empty block references throw eNullExtents. */ }
            }
        }

        var inViewOutChild = new List<Point3d>();
        var outChildOnly = new List<Point3d>();
        var inViewOnly = new List<Point3d>();
        var fallbackDirect = new List<Point3d>();
        var markerPoints = new List<Point3d>();

        void ClassifyLocalPoint(Point3d localPt, bool isMarker = false)
        {
            var wcs = localPt.TransformBy(worldXform);
            if (isMarker)
            {
                markerPoints.Add(wcs);
                return;
            }
            bool outChild = !IsPointInsideAnyExtents(localPt, childBoxes);
            bool inView = isInView(wcs);
            if (inView && outChild)
                inViewOutChild.Add(wcs);
            else if (outChild)
                outChildOnly.Add(wcs);
            else if (inView)
                inViewOnly.Add(wcs);
            else
                fallbackDirect.Add(wcs);
        }

        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is not Entity ent) continue;
            if (!ent.Visible || ent is BlockReference) continue;

            if (ent is DBPoint markerPt && HasTempMarkerXData(markerPt))
            {
                ClassifyLocalPoint(markerPt.Position, isMarker: true);
                continue;
            }

            var ltr = (LayerTableRecord)tr.GetObject(ent.LayerId, OpenMode.ForRead);
            if (ltr.IsOff || ltr.IsFrozen) continue;

            if (ent is AttributeDefinition attDef)
            {
                if (!attDef.Invisible)
                    ClassifyLocalPoint(TryGetExtentsMidpoint(attDef) ?? attDef.Position);
                continue;
            }

            if (ent is Curve curve)
            {
                try
                {
                    double start = curve.StartParam, end = curve.EndParam;
                    if (Math.Abs(end - start) > 1e-9)
                    {
                        double[] fracs = { 0.5, 0.25, 0.75, 0.15, 0.85 };
                        foreach (double f in fracs)
                        {
                            var localPt = curve.GetPointAtParameter(start + f * (end - start));
                            ClassifyLocalPoint(localPt);
                        }
                    }
                    else
                    {
                        ClassifyLocalPoint(curve.StartPoint);
                    }
                }
                catch { /* Intentional: degenerate curves may fail StartPoint/parameter queries. */ }
            }
            else if (ent is Hatch hatch)
            {
                foreach (var hPt in ExtractHatchSamplePoints(hatch))
                    ClassifyLocalPoint(hPt);
            }
            else if (ent is Solid solid)
            {
                ClassifyLocalPoint(MidPoint3d(solid.GetPointAt(0), solid.GetPointAt(1)));
            }
            else if (ent is DBPoint dbPt)
            {
                ClassifyLocalPoint(dbPt.Position);
            }
            else
            {
                var mid = TryGetExtentsMidpoint(ent);
                if (mid.HasValue)
                    ClassifyLocalPoint(mid.Value);
            }
        }

        foreach (var p in inViewOutChild) { if (results.Count < 6) AddUniqueWcs(p); }
        foreach (var p in markerPoints)   { if (results.Count < 6) AddUniqueWcs(p); }
        foreach (var p in outChildOnly)   { if (results.Count < 6) AddUniqueWcs(p); }
        foreach (var p in inViewOnly)     { if (results.Count < 6) AddUniqueWcs(p); }
        foreach (var p in fallbackDirect) { if (results.Count < 6) AddUniqueWcs(p); }

        if (results.Count == 0)
        {
            ObjectId tailRefId = sess.Stack.Count == 1 ? sess.Stack[0].RootRefId : targetFrame.RefIdInParentBtr;
            if (!tailRefId.IsNull && !tailRefId.IsErased && tr.GetObject(tailRefId, OpenMode.ForRead) is BlockReference leafBr)
            {
                var localChildPt = ComputeSamplePointOnBlockRefWcs(leafBr, tr);
                var parentOnlyXform = Matrix3d.Identity;
                if (sess.Stack.Count > 1 && TryComputeWorldTransform(sess.Stack.Take(sess.Stack.Count - 1).ToList(), tr, out var px))
                    parentOnlyXform = px;
                AddUniqueWcs(localChildPt.TransformBy(parentOnlyXform));
            }
            else
            {
                AddUniqueWcs(btr.Origin.TransformBy(worldXform));
            }
        }

        return results;
    }

    private static Point3d ComputeSamplePointOnBlockRefWcs(BlockReference br, Transaction tr)
    {
        var btr = (BlockTableRecord)tr.GetObject(br.BlockTableRecord, OpenMode.ForRead);
        var xform = br.BlockTransform;

        foreach (ObjectId subId in btr)
        {
            if (subId.IsNull || subId.IsErased) continue;
            if (tr.GetObject(subId, OpenMode.ForRead) is not Entity sub) continue;
            if (!sub.Visible || sub is AttributeDefinition) continue;

            var ltr = (LayerTableRecord)tr.GetObject(sub.LayerId, OpenMode.ForRead);
            if (ltr.IsOff || ltr.IsFrozen) continue;

            if (sub is Curve curve)
            {
                try
                {
                    double mid = 0.5 * (curve.StartParam + curve.EndParam);
                    if (curve is Autodesk.AutoCAD.DatabaseServices.Polyline pl)
                        mid = curve.StartParam + Math.Min(0.5, 0.5 * (pl.EndParam - pl.StartParam));
                    return curve.GetPointAtParameter(mid).TransformBy(xform);
                }
                catch { /* Intentional: degenerate curves may fail GetPointAtParameter. */ }
            }
            else if (sub is BlockReference childBr)
            {
                return ComputeSamplePointOnBlockRefWcs(childBr, tr).TransformBy(xform);
            }
        }

        try
        {
            var ext = br.GeometricExtents;
            return MidPoint3d(ext.MinPoint, ext.MaxPoint);
        }
        catch
        {
            return br.Position;
        }
    }

    private static Func<Point3d, bool> BuildViewVisibilityChecker(Editor ed)
    {
        try
        {
            using var view = ed.GetCurrentView();
            var planeXform = Matrix3d.WorldToPlane(new Plane(view.Target, view.ViewDirection));
            var viewTargetInPlane = view.Target.TransformBy(planeXform);
            var twistRot = Matrix3d.Rotation(-view.ViewTwist, Vector3d.ZAxis, viewTargetInPlane);
            var worldToView = twistRot * planeXform;
            double minX = view.CenterPoint.X - 0.48 * view.Width + viewTargetInPlane.X;
            double maxX = view.CenterPoint.X + 0.48 * view.Width + viewTargetInPlane.X;
            double minY = view.CenterPoint.Y - 0.48 * view.Height + viewTargetInPlane.Y;
            double maxY = view.CenterPoint.Y + 0.48 * view.Height + viewTargetInPlane.Y;
            return wcs =>
            {
                var p = wcs.TransformBy(worldToView);
                return p.X >= minX && p.X <= maxX && p.Y >= minY && p.Y <= maxY;
            };
        }
        catch
        {
            return _ => true;
        }
    }

    private static IEnumerable<Point3d> ExtractHatchSamplePoints(Hatch hatch)
    {
        var pts = new List<Point3d>();
        try
        {
            var ocsToLocal = Matrix3d.PlaneToWorld(hatch.Normal);
            double elev = hatch.Elevation;
            if (hatch.NumberOfLoops > 0)
            {
                var loop = hatch.GetLoopAt(0);
                if (loop.IsPolyline && loop.Polyline is { Count: > 0 } bv)
                {
                    var p0 = new Point3d(bv[0].Vertex.X, bv[0].Vertex.Y, elev).TransformBy(ocsToLocal);
                    pts.Add(p0);
                    if (bv.Count > 1)
                    {
                        var p1 = new Point3d(bv[1].Vertex.X, bv[1].Vertex.Y, elev).TransformBy(ocsToLocal);
                        pts.Add(MidPoint3d(p0, p1));
                    }
                }
                else if (loop.Curves is { Count: > 0 } curves)
                {
                    var c0 = curves[0];
                    var sp = c0.StartPoint;
                    pts.Add(new Point3d(sp.X, sp.Y, elev).TransformBy(ocsToLocal));
                    var mp = c0.EvaluatePoint(0.5);
                    pts.Add(new Point3d(mp.X, mp.Y, elev).TransformBy(ocsToLocal));
                }
            }
        }
        catch (System.Exception ex) { LogDebug("SampleEntityPoints.HatchLoops", ex); }

        if (pts.Count == 0)
        {
            var mid = TryGetExtentsMidpoint(hatch);
            if (mid.HasValue) pts.Add(mid.Value);
        }
        return pts;
    }

    private static Point3d MidPoint3d(Point3d a, Point3d b) =>
        new(0.5 * (a.X + b.X), 0.5 * (a.Y + b.Y), 0.5 * (a.Z + b.Z));

    private static Point3d? TryGetExtentsMidpoint(Entity ent)
    {
        try
        {
            var ext = ent.GeometricExtents;
            return MidPoint3d(ext.MinPoint, ext.MaxPoint);
        }
        catch
        {
            return null;
        }
    }

    private static bool IsPointInsideAnyExtents(Point3d pt, List<Extents3d> boxes)
    {
        const double tol = 1e-4;
        foreach (var box in boxes)
        {
            if (pt.X >= box.MinPoint.X - tol && pt.X <= box.MaxPoint.X + tol &&
                pt.Y >= box.MinPoint.Y - tol && pt.Y <= box.MaxPoint.Y + tol &&
                pt.Z >= box.MinPoint.Z - tol && pt.Z <= box.MaxPoint.Z + tol)
            {
                return true;
            }
        }
        return false;
    }

    /// <summary>
    /// Builds the open parameters tuple returned to LISP:
    /// (verb rootHandle targetRefHandle nextCount hasAtt targetName rehide breadcrumb level ptUcs1 ptUcs2 ...)
    /// </summary>
    private static ResultBuffer BuildOpenParamsResult(RefEditIbSession sess, string verb)
    {
        var ed = sess.Document.Editor;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();

        var rootFrame = sess.Stack[0];
        var targetFrame = sess.Stack[^1];
        string rootHandle = rootFrame.RootRefId.Handle.ToString();
        string targetRefHandle = sess.Stack.Count == 1
            ? rootHandle
            : targetFrame.RefIdInParentBtr.Handle.ToString();
        int nextCount = sess.Stack.Count - 1;
        int hasAtt = targetFrame.HasAttDef ? 1 : 0;

        var wcsCandidates = ComputeCandidatePickPointsWcs(sess, tr);
        var ucsMain = wcsCandidates.Count > 0
            ? ToUcs(ed, wcsCandidates[0])
            : (Point3d?)null;

        var rb = new ResultBuffer(
            new TypedValue((int)LispDataType.Text, verb),
            new TypedValue((int)LispDataType.Text, rootHandle),
            ucsMain.HasValue
                ? new TypedValue((int)LispDataType.Point3d, ucsMain.Value)
                : new TypedValue((int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Int32, nextCount),
            new TypedValue((int)LispDataType.Int32, hasAtt),
            new TypedValue((int)LispDataType.Text, targetFrame.BlockName),
            new TypedValue(sess.HideRestOfModel ? (int)LispDataType.T_atom : (int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Text, sess.BuildBreadcrumb()),
            new TypedValue((int)LispDataType.Int32, sess.Stack.Count),
            new TypedValue((int)LispDataType.Text, targetRefHandle));

        for (int i = 0; i < wcsCandidates.Count; i++)
        {
            rb.Add(new TypedValue((int)LispDataType.Point3d, ToUcs(ed, wcsCandidates[i])));
        }

        tr.Commit();
        return rb;
    }

    /// <summary>
    /// Builds one grouped, plain-language failure report:
    ///   header -> what was tried (attempt trace from LISP) -> block facts -> likely causes -> what happens next.
    /// Sets <paramref name="fallbackBlock"/> to a local block name when an automatic BEDIT fallback is safe.
    /// </summary>
    private static string BuildFailureReport(RefEditIbSession sess, string? attemptTrace, bool allowFallback, out string fallbackBlock)
    {
        fallbackBlock = string.Empty;
        var sb = new StringBuilder();
        const string Rule = "------------------------------------------------------------";

        if (sess.Stack.Count == 0)
        {
            sb.Append("[IB] In-place edit failed: no active IB stack (the session was reset by another command).");
            return sb.ToString();
        }

        var root = sess.Stack[0];
        var target = sess.Stack[^1];
        var facts = new List<string>();
        var causes = new List<string>();
        bool isXref = false, isNestedXrefName = target.BlockName.Contains('|');

        try
        {
            using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();

            if (!root.RootRefId.IsNull && !root.RootRefId.IsErased &&
                tr.GetObject(root.RootRefId, OpenMode.ForRead) is BlockReference br)
            {
                var sc = br.ScaleFactors;
                string space = tr.GetObject(br.BlockId, OpenMode.ForRead) is BlockTableRecord spBtr ? spBtr.Name : "?";
                facts.Add($"Handle {br.Handle} | Space {space} | Scale {sc.X:G6},{sc.Y:G6},{sc.Z:G6} | Nesting level {sess.Stack.Count}");

                if (tr.GetObject(br.LayerId, OpenMode.ForRead) is LayerTableRecord ltr)
                {
                    bool wasAutoUnlocked = sess.UnlockedLayers.Contains(ltr.ObjectId);
                    facts.Add($"Layer \"{ltr.Name}\": {(ltr.IsLocked ? "LOCKED" : wasAutoUnlocked ? "was locked (IB auto-unlocked it)" : "unlocked")}, " +
                              $"{(ltr.IsOff ? "OFF" : "on")}, {(ltr.IsFrozen ? "FROZEN" : "thawed")}");
                    if (ltr.IsOff || ltr.IsFrozen)
                        causes.Add($"Layer \"{ltr.Name}\" is off/frozen, so AutoCAD cannot pick the block on screen. Turn it on/thaw it.");
                }

                if (br.BlockId != sess.Database.CurrentSpaceId)
                    causes.Add($"The block lives in \"{space}\" but the current space is different. Switch to that layout/space first.");

                try
                {
                    if (!br.ExtensionDictionary.IsNull &&
                        tr.GetObject(br.ExtensionDictionary, OpenMode.ForRead) is DBDictionary xd &&
                        xd.Contains("ACAD_FILTER"))
                    {
                        causes.Add("The block is clipped (XCLIP/CLIP). Pick points inside the hidden part are ignored by -REFEDIT.");
                    }
                }
                catch (System.Exception ex) { LogDebug("BuildFailureReport.XClipCheck", ex); }
            }

            if (!target.BtrId.IsNull && !target.BtrId.IsErased &&
                tr.GetObject(target.BtrId, OpenMode.ForRead) is BlockTableRecord tBtr)
            {
                isXref = tBtr.IsFromExternalReference;
                int count = 0;
                foreach (ObjectId _ in tBtr) { count++; if (count > 9999) break; }
                facts.Add($"Definition: {(isXref ? "external reference" : isNestedXrefName ? "block inside an Xref" : "local block")}, " +
                          $"{count} object(s){(tBtr.HasAttributeDefinitions ? ", has attribute definitions" : "")}");
                if (count == 0)
                    causes.Add("The block definition is empty, so there is nothing on screen for -REFEDIT to pick.");
            }

            tr.Commit();
        }
        catch (System.Exception ex)
        {
            facts.Add($"(Could not read block facts: {ex.Message})");
        }

        bool anyRejected = attemptTrace?.IndexOf("rejected", StringComparison.OrdinalIgnoreCase) >= 0;
        bool anyWrong = attemptTrace?.IndexOf("wrong block", StringComparison.OrdinalIgnoreCase) >= 0;
        if (anyRejected)
            causes.Add("At every tried point AutoCAD found another object (or nothing) on top of this block. " +
                       "Overlapping hatches/lines or a very small on-screen size are the usual reason.");
        if (anyWrong)
            causes.Add("The pick reached a different nesting level than the one you clicked (stacked/overlapping nested blocks).");
        if (causes.Count == 0)
            causes.Add("AutoCAD's -REFEDIT refused this reference without giving a reason.");

        // Decide on an automatic, safe fallback
        string next;
        if (!isXref && !isNestedXrefName && !string.IsNullOrEmpty(target.BlockName))
        {
            if (allowFallback)
            {
                fallbackBlock = target.BlockName;
                next = $"Opening \"{target.BlockName}\" in the Block Editor instead (same edits, UN / BCLOSE to save & return).";
            }
            else
            {
                next = $"IB returned to Root. Run IB on the block again, or edit it with BEDIT \"{target.BlockName}\".";
            }
        }
        else if (isXref)
        {
            next = $"Open the Xref file directly with XOPEN (select it, or type XOPEN), or reload it via XREF and run IB again.";
        }
        else
        {
            next = "Blocks that belong to an Xref can only be edited inside the Xref file: open it with XOPEN.";
        }

        sb.Append(Rule);
        sb.Append($"\n[IB] Could not open \"{target.BlockName}\" for in-place editing (AutoCAD -REFEDIT).");
        if (!string.IsNullOrWhiteSpace(attemptTrace))
        {
            sb.Append("\n  What was tried:");
            int i = 0;
            foreach (var line in attemptTrace!.Split('\n', StringSplitOptions.RemoveEmptyEntries))
                sb.Append($"\n    {++i}. {line.Trim()}");
        }
        sb.Append("\n  Block facts:");
        foreach (var f in facts) sb.Append($"\n    - {f}");
        sb.Append(causes.Count == 1 ? "\n  Likely cause:" : "\n  Likely causes:");
        foreach (var c in causes) sb.Append($"\n    - {c}");
        sb.Append($"\n  Next: {next}");
        sb.Append('\n').Append(Rule);
        return sb.ToString();
    }

    private static List<ObjectId> FilterBlockRefs(Database db, ObjectId[] ids)
    {
        var list = new List<ObjectId>();
        using var tr = db.TransactionManager.StartOpenCloseTransaction();
        foreach (var id in ids)
        {
            if (!id.IsNull && !id.IsErased && tr.GetObject(id, OpenMode.ForRead) is BlockReference)
                list.Add(id);
        }
        tr.Commit();
        return list;
    }

    internal static bool IsInCurrentLongTransaction(Document doc, Transaction tr, ObjectId entId)
    {
        try
        {
            var ltId = CoreApp.LongTransactionManager.CurrentLongTransactionFor(doc);
            if (ltId.IsNull) return false;
            if (tr.GetObject(ltId, OpenMode.ForRead) is LongTransaction lt)
                return lt.WorkSetHas(entId, true);
        }
        catch (System.Exception ex) { LogDebug("IsInActiveWorkSet", ex); }
        return false;
    }

    private static bool IsFileReadOnlyOrLocked(string? path)
    {
        if (string.IsNullOrWhiteSpace(path)) return false;
        try
        {
            if (!File.Exists(path)) return false;
            var attr = File.GetAttributes(path);
            if ((attr & FileAttributes.ReadOnly) != 0)
                return true;
        }
        catch (System.Exception ex) { LogDebug("IsFileReadOnly", ex); }
        return false;
    }

    private static Point3d ToUcs(Editor ed, Point3d wcsPt)
    {
        try
        {
            return wcsPt.TransformBy(ed.CurrentUserCoordinateSystem.Inverse());
        }
        catch
        {
            return wcsPt;
        }
    }

    internal static ResultBuffer MakeResult(string code, string? msg = null)
    {
        if (msg is null)
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, code));
        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, code),
            new TypedValue((int)LispDataType.Text, msg));
    }

    #endregion
}

#endregion

#region LISP Function Bindings

public class RefEditIbCommands
{
    [LispFunction("CadSetup:NetRefIbEnter")]
    public ResultBuffer? NetRefIbEnter(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        var sess = RefEditIbEngine.GetOrCreateSession(doc);
        return RefEditIbEngine.Enter(sess);
    }

    [LispFunction("CadSetup:NetRefIbBeforeClose")]
    public ResultBuffer? NetRefIbBeforeClose(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is not null)
            RefEditIbEngine.PrepareBeforeClose(doc);
        return null;
    }

    [LispFunction("CadSetup:NetRefIbResolvePending")]
    public ResultBuffer? NetRefIbResolvePending(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        return doc is null ? null : RefEditIbEngine.ResolvePendingAndGetOpenParams(doc);
    }

    [LispFunction("CadSetup:NetRefIbAfterOpen")]
    public ResultBuffer? NetRefIbAfterOpen(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;

        bool ok = false;
        bool okFound = false;
        bool allowFallback = true;
        bool fallbackFound = false;
        string? trace = null;
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                bool isInt = tv.TypeCode == (short)LispDataType.Int32 || tv.TypeCode == (short)LispDataType.Int16;
                if (!okFound && isInt)
                {
                    ok = Convert.ToInt32(tv.Value) != 0;
                    okFound = true;
                }
                else if (!okFound && tv.TypeCode == (short)LispDataType.T_atom)
                {
                    ok = true;
                    okFound = true;
                }
                else if (okFound && !fallbackFound && isInt)
                {
                    allowFallback = Convert.ToInt32(tv.Value) != 0;
                    fallbackFound = true;
                }
                else if (trace is null && tv.TypeCode == (short)LispDataType.Text)
                {
                    trace = tv.Value as string;
                }
            }
        }
        return RefEditIbEngine.HandleAfterOpen(doc, ok, trace, allowFallback);
    }

    /// <summary>
    /// Returns (seq kind message) describing the prompt AutoCAD is waiting at right now.
    /// seq increases on every prompt so LISP can tell a fresh prompt from a stale one.
    /// </summary>
    [LispFunction("CadSetup:NetIbPromptState")]
    public ResultBuffer? NetIbPromptState(ResultBuffer? args)
    {
        var (seq, kind, msg) = RefEditIbEngine.GetPromptState();
        return new ResultBuffer(
            new TypedValue((int)LispDataType.Int32, (int)(seq & 0x7FFFFFFF)),
            new TypedValue((int)LispDataType.Text, kind),
            new TypedValue((int)LispDataType.Text, msg));
    }

    [LispFunction("CadSetup:NetRefIbAfterCloseOne")]
    public ResultBuffer? NetRefIbAfterCloseOne(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        return doc is null ? null : RefEditIbEngine.HandleAfterCloseOne(doc);
    }

    [LispFunction("CadSetup:NetRefIbAfterDiscard")]
    public ResultBuffer? NetRefIbAfterDiscard(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        return doc is null ? null : RefEditIbEngine.HandleAfterDiscard(doc);
    }

    [LispFunction("CadSetup:NetRefIbResumeBedit")]
    public ResultBuffer? NetRefIbResumeBedit(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        return doc is null ? null : RefEditIbEngine.ResumeAfterBedit(doc);
    }

    [LispFunction("CadSetup:NetRefIbPrepareExitAll")]
    public ResultBuffer? NetRefIbPrepareExitAll(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        return RefEditIbEngine.PrepareExitAll(doc)
            ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom))
            : null;
    }

    [LispFunction("CadSetup:NetRefIbFinishBeditExitAll")]
    public ResultBuffer? NetRefIbFinishBeditExitAll(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is not null)
            RefEditIbEngine.FinishBeditExitAll(doc);
        return null;
    }

    [LispFunction("CadSetup:NetRefIbPrepareSave")]
    public ResultBuffer? NetRefIbPrepareSave(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;

        bool pureSave = false;
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (short)LispDataType.Int32 || tv.TypeCode == (short)LispDataType.Int16)
                {
                    pureSave = Convert.ToInt32(tv.Value) != 0;
                    break;
                }
                if (tv.TypeCode == (short)LispDataType.T_atom)
                {
                    pureSave = true;
                    break;
                }
            }
        }
        return RefEditIbEngine.PrepareSave(doc, pureSave);
    }

    [LispFunction("CadSetup:NetRefIbAfterSaveCmd")]
    public ResultBuffer? NetRefIbAfterSaveCmd(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        return doc is null ? null : RefEditIbEngine.ResumeAfterSave(doc);
    }

    [LispFunction("CadSetup:NetRefIbToggleHideRest")]
    public ResultBuffer? NetRefIbToggleHideRest(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        return RefEditIbEngine.ToggleHideRest(doc, out _);
    }

    [LispFunction("CadSetup:NetRefIbIsHideRest")]
    public ResultBuffer? NetRefIbIsHideRest(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !RefEditIbEngine.TryGetSession(doc.Database, out var sess)) return null;
        return sess.HideRestOfModel && RefEditIbEngine.IsRefEditActive()
            ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom))
            : null;
    }

    [LispFunction("CadSetup:NetRefIbGetWorkSetSs")]
    public ResultBuffer? NetRefIbGetWorkSetSs(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        var ss = RefEditIbEngine.GetWorkSetSelection(doc);
        return ss is null ? null : new ResultBuffer(new TypedValue((int)LispDataType.SelectionSet, ss));
    }

    [LispFunction("CadSetup:NetRefIbHasStack")]
    public ResultBuffer? NetRefIbHasStack(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        return RefEditIbEngine.HasActiveSession(doc.Database)
            ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom))
            : null;
    }

    [LispFunction("CadSetup:NetRefIbStatus")]
    public ResultBuffer? NetRefIbStatus(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !RefEditIbEngine.TryGetSession(doc.Database, out var sess) || sess.Stack.Count == 0)
            return null;

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Int32, sess.Stack.Count),
            new TypedValue((int)LispDataType.Text, sess.BuildBreadcrumb()),
            new TypedValue(sess.HideRestOfModel ? (int)LispDataType.T_atom : (int)LispDataType.Nil),
            new TypedValue(sess.SuspendedForBedit ? (int)LispDataType.T_atom : (int)LispDataType.Nil));
    }
}

#endregion
