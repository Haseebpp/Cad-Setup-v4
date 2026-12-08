#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_KbBlockEdit.cs - In-Place -REFEDIT-Style Block Editor Engine (KB)
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_KbBlockEdit.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API:
//           CadSetup:NetKbEnter, CadSetup:NetKbSaveOne, CadSetup:NetKbSaveAll,
//           CadSetup:NetKbDiscardOne, CadSetup:NetKbAdd, CadSetup:NetKbRemove,
//           CadSetup:NetKbSetBase, CadSetup:NetKbToggleHide,
//           CadSetup:NetKbToggleFade, CadSetup:NetKbToggleLock,
//           CadSetup:NetKbHasStack, CadSetup:NetKbStatus
//
// LOCKED-LAYER STRATEGY (three tiers, fastest first):
//   1. Force-open : every direct open uses GetObject(..., forceOpenOnLockedLayer)
//                   so locked layers never block our own reads/writes and the
//                   layer table is not touched at all (zero undo noise).
//   2. Layer guard: if AutoCAD still raises eOnLockedLayer (implicit opens such
//                   as hatch boundaries, reactors, nested objects), the whole
//                   transaction is aborted and retried ONCE with every locked
//                   layer unlocked inside the transaction and relocked before
//                   commit (net zero change to the layer table).
//   3. Op cache   : blocks that needed the guard are remembered per session so
//                   their next enter/save/discard goes straight to tier 2.
//   Plus a per-frame "layer ledger": locked layers holding working-set geometry
//   are unlocked while the block is open (so you can edit it) and relocked
//   automatically on UKB / DKB / UN / UNA.
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Linq;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.Colors;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using DbViewport = Autodesk.AutoCAD.DatabaseServices.Viewport;
using AcRtException = Autodesk.AutoCAD.Runtime.Exception;

[assembly: ExtensionApplication(typeof(CadSetup.DotNet.KbBlockEditApp))]
[assembly: CommandClass(typeof(CadSetup.DotNet.KbBlockEditCommands))]

namespace CadSetup.DotNet;

#region Extension Lifecycle

public class KbBlockEditApp : IExtensionApplication
{
    private const string TeardownSlot = "CadSetup.KbBlockEdit.Teardown";
    private static Action? _ownTeardown;

    public void Initialize()
    {
        try
        {
            // Hot reload: tear down the previous build (it hands its live sessions over)
            if (AppDomain.CurrentDomain.GetData(TeardownSlot) is Action prev)
            {
                try { prev(); } catch { /* Previous build already gone */ }
            }

            KbEngine.AttachGlobalHooks();
            KbEngine.ImportHandoffState();
            _ownTeardown = KbEngine.TeardownAll;
            AppDomain.CurrentDomain.SetData(TeardownSlot, _ownTeardown);
        }
        catch (System.Exception ex)
        {
            KbEngine.SafeWrite($"\n[KB] Initialization warning: {ex.Message}");
        }
    }

    public void Terminate()
    {
        try
        {
            KbEngine.TeardownAll();
            if (ReferenceEquals(AppDomain.CurrentDomain.GetData(TeardownSlot), _ownTeardown))
            {
                AppDomain.CurrentDomain.SetData(TeardownSlot, null);
            }
        }
        catch { /* Shutting down */ }
    }
}

#endregion

#region Data Models

internal sealed class KbFrame
{
    public ObjectId SourceRefId { get; init; }
    public ObjectId BtrId { get; init; }
    public string BlockName { get; init; } = string.Empty;
    public ObjectId SpaceId { get; init; }
    public string SpaceName { get; init; } = "Model";
    public Matrix3d ForwardMatrix { get; init; }
    public Point3d OrigBasePtWcs { get; init; }
    public Point3d? CustomBasePtWcs { get; set; }
    public bool OrigRefWasVisible { get; init; } = true;
    public long Watermark { get; set; }
    public HashSet<ObjectId> WorkSetIds { get; } = new();
    public HashSet<ObjectId> AddedFromOutsideIds { get; } = new();
    public HashSet<ObjectId> ExcludedIds { get; } = new();
    /// <summary>Layers this frame unlocked so its geometry is editable; relocked on pop.</summary>
    public HashSet<ObjectId> LedgerLayerIds { get; } = new();
}

internal sealed class KbSession
{
    public Document Document { get; }
    public Database Database { get; }
    public List<KbFrame> Stack { get; } = new();
    public bool HideRest { get; set; } = false;  // KBH default: OFF (show rest)
    public bool FadeRest { get; set; } = true;   // KBF default: ON  (faded)
    public bool LockRest { get; set; } = true;   // KBL default: ON  (locked)
    public bool SuspendLock { get; set; }
    public bool IsInternalOp { get; set; }
    public short? SavedTransparencyDisplay { get; set; }

    public KbSession(Document doc)
    {
        Document = doc;
        Database = doc.Database;
    }

    public KbFrame? TopFrame => Stack.Count > 0 ? Stack[Stack.Count - 1] : null;
    public string Breadcrumb() => string.Join(" > ", Stack.Select(f => f.BlockName));
}

#endregion

#region Locked-Layer Infrastructure

/// <summary>Cached list of locked layers per database (invalidated on layer commands and after KB ops).</summary>
internal static class LayerLockCache
{
    private static readonly Dictionary<Database, List<ObjectId>> _cache = new();

    public static void Invalidate(Database db) => _cache.Remove(db);
    public static void Clear() => _cache.Clear();

    public static List<ObjectId> GetLockedLayers(Transaction tr, Database db)
    {
        if (_cache.TryGetValue(db, out var cached)) return cached;

        var list = new List<ObjectId>();
        var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
        foreach (ObjectId id in lt)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead, false) is LayerTableRecord ltr && ltr.IsLocked)
                list.Add(id);
        }
        _cache[db] = list;
        return list;
    }
}

/// <summary>Unlocks every locked layer in its own tiny committed transaction and relocks them on Dispose.</summary>
internal sealed class LayerUnlockGuard : IDisposable
{
    private readonly Database _db;
    private bool _disposed;
    public HashSet<ObjectId> Unlocked { get; } = new();
    public HashSet<ObjectId> KeepUnlocked { get; } = new();

    private LayerUnlockGuard(Database db) => _db = db;

    public static LayerUnlockGuard UnlockAll(Database db)
    {
        var guard = new LayerUnlockGuard(db);
        using var tr = db.TransactionManager.StartTransaction();
        foreach (ObjectId id in LayerLockCache.GetLockedLayers(tr, db))
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForWrite, false) is LayerTableRecord ltr && ltr.IsLocked)
            {
                ltr.IsLocked = false;
                guard.Unlocked.Add(id);
            }
        }
        tr.Commit();
        return guard;
    }

    public void Dispose()
    {
        if (_disposed) return;
        _disposed = true;
        if (Unlocked.Count == 0) return;
        try
        {
            using var tr = _db.TransactionManager.StartTransaction();
            foreach (ObjectId id in Unlocked)
            {
                if (KeepUnlocked.Contains(id) || id.IsNull || id.IsErased) continue;
                try
                {
                    if (tr.GetObject(id, OpenMode.ForWrite, false) is LayerTableRecord ltr && !ltr.IsLocked)
                        ltr.IsLocked = true;
                }
                catch { /* Never fail teardown on a purged layer */ }
            }
            tr.Commit();
        }
        catch { /* Best effort restore */ }
    }
}

/// <summary>Per-attempt context handed to transactional KB work.</summary>
internal sealed class KbOpContext
{
    public Transaction Tr { get; }
    public Database Db { get; }
    public LayerUnlockGuard? Guard { get; }
    public string Stage { get; set; } = "starting";
    public string Culprit { get; set; } = string.Empty;

    public KbOpContext(Transaction tr, Database db, LayerUnlockGuard? guard)
    {
        Tr = tr;
        Db = db;
        Guard = guard;
    }

    /// <summary>Open an object ignoring layer locks (tier 1).</summary>
    public DBObject? Force(ObjectId id, OpenMode mode)
    {
        if (id.IsNull || id.IsErased) return null;
        return Tr.GetObject(id, mode, false, true);
    }

    public void Describe(Entity ent)
    {
        try { Culprit = $"{ent.GetRXClass().DxfName} [{ent.Handle}] on layer \"{ent.Layer}\""; }
        catch { Culprit = string.Empty; }
    }

    /// <summary>Unlock a layer so it stays unlocked after commit. Returns true if it was locked.</summary>
    public bool UnlockPersistent(ObjectId layId)
    {
        if (layId.IsNull || layId.IsErased) return false;
        if (Guard is not null && Guard.Unlocked.Contains(layId))
        {
            Guard.KeepUnlocked.Add(layId);
            return true;
        }
        if (Tr.GetObject(layId, OpenMode.ForRead, false) is LayerTableRecord ltr && ltr.IsLocked)
        {
            ltr.UpgradeOpen();
            ltr.IsLocked = false;
            return true;
        }
        return false;
    }

    public void Relock(ObjectId layId)
    {
        if (layId.IsNull || layId.IsErased) return;
        try
        {
            if (Tr.GetObject(layId, OpenMode.ForWrite, false) is LayerTableRecord ltr && !ltr.IsLocked)
                ltr.IsLocked = true;
        }
        catch { /* Layer may have been purged */ }
    }
}

#endregion

#region Visual & Lock Overrules

internal sealed class KbDrawableOverrule : DrawableOverrule
{
    [ThreadStatic]
    private static int _fadedBlockDepth;

    public override bool IsApplicable(RXObject overruledSubject)
    {
        try
        {
            if (_fadedBlockDepth > 0) return true;
            return overruledSubject is Entity ent && KbEngine.IsEntityVisualOverruled(ent, out _, out _);
        }
        catch { return false; }
    }

    public override int SetAttributes(Drawable drawable, DrawableTraits traits)
    {
        int ret = base.SetAttributes(drawable, traits);
        try
        {
            if (drawable is not Entity ent || traits is not SubEntityTraits sub) return ret;
            if (_fadedBlockDepth > 0 ||
                (KbEngine.IsEntityVisualOverruled(ent, out bool hide, out bool fade) && !hide && fade))
            {
                sub.Transparency = new Transparency(KbEngine.FadeAlpha);
            }
        }
        catch { /* Never throw from graphics */ }
        return ret;
    }

    public override bool WorldDraw(Drawable drawable, WorldDraw wd)
    {
        if (drawable is not Entity ent)
            return base.WorldDraw(drawable, wd);

        try
        {
            if (_fadedBlockDepth > 0)
            {
                wd.SubEntityTraits.Transparency = new Transparency(KbEngine.FadeAlpha);
                return base.WorldDraw(drawable, wd);
            }

            if (KbEngine.IsEntityVisualOverruled(ent, out bool hide, out bool fade))
            {
                if (hide) return true; // Draw nothing -> hidden without touching the database

                if (fade)
                {
                    wd.SubEntityTraits.Transparency = new Transparency(KbEngine.FadeAlpha);
                    if (ent is BlockReference)
                    {
                        _fadedBlockDepth++;
                        try { return base.WorldDraw(drawable, wd); }
                        finally { _fadedBlockDepth--; }
                    }
                }
            }
        }
        catch { /* Fall through to default draw */ }

        return base.WorldDraw(drawable, wd);
    }

    public override void ViewportDraw(Drawable drawable, ViewportDraw vd)
    {
        try
        {
            if (drawable is Entity ent && KbEngine.IsEntityVisualOverruled(ent, out bool hide, out bool fade))
            {
                if (hide) return;
                if (fade) vd.SubEntityTraits.Transparency = new Transparency(KbEngine.FadeAlpha);
            }
        }
        catch { /* Fall through */ }
        base.ViewportDraw(drawable, vd);
    }
}

internal sealed class KbGripOverrule : GripOverrule
{
    public override bool IsApplicable(RXObject overruledSubject)
    {
        try { return overruledSubject is Entity ent && KbEngine.IsEntityLockedOutside(ent); }
        catch { return false; }
    }

    public override void GetGripPoints(Entity entity, Point3dCollection gripPoints,
        IntegerCollection snapModes, IntegerCollection geometryIds)
    {
        // Suppress grips on locked outside entities
    }

    public override void GetGripPoints(Entity entity, GripDataCollection grips, double curViewUnitSize,
        int gripSize, Vector3d curViewDir, GetGripPointsFlags bitFlags)
    {
        // Suppress grips on locked outside entities
    }
}

internal sealed class KbTransformOverrule : TransformOverrule
{
    public override bool IsApplicable(RXObject overruledSubject)
    {
        try { return overruledSubject is Entity ent && KbEngine.IsEntityLockedOutside(ent); }
        catch { return false; }
    }

    public override void TransformBy(Entity entity, Matrix3d transform)
    {
        if (KbEngine.IsSuppressed) { base.TransformBy(entity, transform); return; }
        throw new AcRtException(ErrorStatus.NotApplicable);
    }

    public override void Explode(Entity entity, DBObjectCollection entitySet)
    {
        if (KbEngine.IsSuppressed) { base.Explode(entity, entitySet); return; }
        throw new AcRtException(ErrorStatus.NotApplicable);
    }
}

internal sealed class KbObjectOverrule : ObjectOverrule
{
    public override bool IsApplicable(RXObject overruledSubject)
    {
        try { return overruledSubject is Entity ent && KbEngine.IsEntityLockedOutside(ent); }
        catch { return false; }
    }

    public override void Erase(DBObject dbObject, bool erasing)
    {
        // Never block UNDO/REDO or our own internal operations
        if (erasing && !dbObject.IsUndoing && !KbEngine.IsSuppressed)
        {
            throw new AcRtException(ErrorStatus.NotApplicable);
        }
        base.Erase(dbObject, erasing);
    }
}

#endregion

#region Core KB In-Place Engine

internal static class KbEngine
{
    private const double ScaleTol = 1e-4;
    private const double MinScale = 1e-9;
    private const string HandoffSlot = "CadSetup.KbBlockEdit.Handoff";

    private static readonly Dictionary<Database, KbSession> _sessions = new();
    private static readonly HashSet<Document> _hookedDocs = new();
    private static bool _globalHooksAttached;

    // Fast overrule lookup: top-frame SpaceId -> session (ObjectIds are process-unique).
    // Replaced atomically (never mutated) so graphics threads always read a consistent map.
    private static Dictionary<ObjectId, KbSession> _sessionBySpace = new();

    // Global overrule suppression depth while KB itself mutates the database
    private static int _internalDepth;

    // Ops (by block name) that needed the layer guard -> next time go straight to tier 2
    private static readonly HashSet<string> _guardPreferredOps = new(StringComparer.OrdinalIgnoreCase);

    private static byte _fadeAlpha = 77;

    private static KbDrawableOverrule? _drawOverrule;
    private static KbGripOverrule? _gripOverrule;
    private static KbTransformOverrule? _transformOverrule;
    private static KbObjectOverrule? _objectOverrule;
    private static bool _overrulesRegistered;

    private static readonly HashSet<string> MutatingCommands = new(StringComparer.OrdinalIgnoreCase)
    {
        "MOVE", "ERASE", "STRETCH", "ROTATE", "SCALE", "MIRROR", "EXPLODE",
        "PEDIT", "JOIN", "BREAK", "BREAKATPOINT", "OVERKILL", "CHANGE", "CHPROP",
        "GRIP_STRETCH", "GRIP_MOVE", "GRIP_ROTATE", "GRIP_SCALE", "GRIP_MIRROR",
        "V", "E", "S", "RR", "SC", "X", "JJ", "PC", "PO", "ME", "ROR", "SCR"
    };

    private static readonly HashSet<string> SaveCommands = new(StringComparer.OrdinalIgnoreCase)
    {
        "QSAVE", "SAVE", "SAVEAS"
    };

    public static bool IsSuppressed => _internalDepth > 0;
    public static byte FadeAlpha => _fadeAlpha;

    public static void SafeWrite(string msg)
    {
        try { CoreApp.DocumentManager.MdiActiveDocument?.Editor.WriteMessage(msg); }
        catch { /* No active editor */ }
    }

    /// <summary>Marks a KB-internal database operation: suppresses overrules and event tracking.</summary>
    private sealed class InternalScope : IDisposable
    {
        private readonly KbSession _session;
        private readonly bool _prev;
        private bool _disposed;

        public InternalScope(KbSession session)
        {
            _session = session;
            _prev = session.IsInternalOp;
            session.IsInternalOp = true;
            _internalDepth++;
        }

        public void Dispose()
        {
            if (_disposed) return;
            _disposed = true;
            _internalDepth = Math.Max(0, _internalDepth - 1);
            _session.IsInternalOp = _prev;
        }
    }

    #region Hook, Overrule & Hot-Reload Lifecycle

    public static void AttachGlobalHooks()
    {
        if (_globalHooksAttached) return;
        CoreApp.DocumentManager.DocumentCreated += OnDocumentCreated;
        CoreApp.DocumentManager.DocumentToBeDestroyed += OnDocumentToBeDestroyed;
        CoreApp.DocumentManager.DocumentActivated += OnDocumentActivated;

        foreach (Document doc in CoreApp.DocumentManager)
        {
            HookDocument(doc);
        }
        _globalHooksAttached = true;
    }

    public static void TeardownAll()
    {
        ExportHandoffState();
        UnregisterOverrules();

        foreach (var kv in _sessions.ToList())
        {
            RestoreTransparencyDisplay(kv.Value);
        }
        _sessions.Clear();
        _sessionBySpace = new Dictionary<ObjectId, KbSession>();
        _guardPreferredOps.Clear();
        LayerLockCache.Clear();

        foreach (var doc in _hookedDocs.ToList())
        {
            UnhookDocument(doc);
        }
        _hookedDocs.Clear();

        if (_globalHooksAttached)
        {
            try
            {
                CoreApp.DocumentManager.DocumentCreated -= OnDocumentCreated;
                CoreApp.DocumentManager.DocumentToBeDestroyed -= OnDocumentToBeDestroyed;
                CoreApp.DocumentManager.DocumentActivated -= OnDocumentActivated;
            }
            catch { /* Shutting down */ }
            _globalHooksAttached = false;
        }
    }

    /// <summary>Hands live sessions to the next build on hot reload (only shared AutoCAD/BCL types cross over).</summary>
    private static void ExportHandoffState()
    {
        try
        {
            var export = new List<object?[]>();
            foreach (var s in _sessions.Values)
            {
                if (s.Stack.Count == 0) continue;
                var frames = new List<object?[]>();
                foreach (var f in s.Stack)
                {
                    frames.Add(new object?[]
                    {
                        f.SourceRefId, f.BtrId, f.BlockName, f.SpaceId, f.SpaceName,
                        f.ForwardMatrix, f.OrigBasePtWcs,
                        f.CustomBasePtWcs.HasValue ? f.CustomBasePtWcs.Value : null,
                        f.OrigRefWasVisible, f.Watermark,
                        f.WorkSetIds.ToArray(), f.AddedFromOutsideIds.ToArray(),
                        f.ExcludedIds.ToArray(), f.LedgerLayerIds.ToArray()
                    });
                }
                export.Add(new object?[]
                {
                    s.Document, s.HideRest, s.FadeRest, s.LockRest,
                    s.SavedTransparencyDisplay.HasValue ? s.SavedTransparencyDisplay.Value : null,
                    frames
                });
            }
            AppDomain.CurrentDomain.SetData(HandoffSlot, export.Count > 0 ? export : null);
        }
        catch { /* Hand-off is best effort */ }
    }

    public static void ImportHandoffState()
    {
        try
        {
            if (AppDomain.CurrentDomain.GetData(HandoffSlot) is not List<object?[]> export) return;
            AppDomain.CurrentDomain.SetData(HandoffSlot, null);

            var liveDocs = new HashSet<Document>();
            foreach (Document d in CoreApp.DocumentManager) liveDocs.Add(d);

            int restored = 0;
            foreach (var rec in export)
            {
                if (rec.Length < 6 || rec[0] is not Document doc || !liveDocs.Contains(doc)) continue;
                if (rec[5] is not List<object?[]> frames) continue;

                var s = GetOrCreateSession(doc);
                s.HideRest = rec[1] is bool h && h;
                s.FadeRest = rec[2] is not bool f0 || f0;
                s.LockRest = rec[3] is not bool l0 || l0;
                s.SavedTransparencyDisplay = rec[4] is short st ? st : null;
                s.Stack.Clear();

                foreach (var fr in frames)
                {
                    if (fr.Length < 14) continue;
                    var frame = new KbFrame
                    {
                        SourceRefId = fr[0] is ObjectId a ? a : ObjectId.Null,
                        BtrId = fr[1] is ObjectId b ? b : ObjectId.Null,
                        BlockName = fr[2] as string ?? "?",
                        SpaceId = fr[3] is ObjectId c ? c : ObjectId.Null,
                        SpaceName = fr[4] as string ?? "Model",
                        ForwardMatrix = fr[5] is Matrix3d m ? m : Matrix3d.Identity,
                        OrigBasePtWcs = fr[6] is Point3d p ? p : Point3d.Origin,
                        OrigRefWasVisible = fr[8] is not bool v || v
                    };
                    frame.CustomBasePtWcs = fr[7] is Point3d cp ? cp : null;
                    frame.Watermark = fr[9] is long w ? w : 0;
                    if (fr[10] is ObjectId[] ws) foreach (var id in ws) if (!id.IsNull && !id.IsErased) frame.WorkSetIds.Add(id);
                    if (fr[11] is ObjectId[] ad) foreach (var id in ad) frame.AddedFromOutsideIds.Add(id);
                    if (fr[12] is ObjectId[] ex) foreach (var id in ex) frame.ExcludedIds.Add(id);
                    if (fr[13] is ObjectId[] lg) foreach (var id in lg) frame.LedgerLayerIds.Add(id);
                    s.Stack.Add(frame);
                }
                if (s.Stack.Count > 0) restored++;
            }

            RefreshFadeAlpha();
            UpdateOverruleRegistration();
            if (restored > 0)
                SafeWrite($"\n[KB] Hot reload: resumed {restored} active KB session(s).");
        }
        catch (System.Exception ex)
        {
            SafeWrite($"\n[KB] Hot reload: could not resume KB session ({ex.Message}).");
        }
    }

    private static void HookDocument(Document? doc)
    {
        if (doc is null || _hookedDocs.Contains(doc)) return;
        try
        {
            doc.Database.ObjectAppended += OnObjectAppended;
            doc.Database.ObjectReappended += OnObjectAppended;
            doc.Database.ObjectErased += OnObjectErased;
            doc.Editor.SelectionAdded += OnSelectionAdded;
            doc.CommandWillStart += OnCommandWillStart;
            doc.CommandEnded += OnCommandEnded;
            _hookedDocs.Add(doc);
        }
        catch { /* Document not ready */ }
    }

    private static void UnhookDocument(Document? doc)
    {
        if (doc is null) return;
        try
        {
            doc.Database.ObjectAppended -= OnObjectAppended;
            doc.Database.ObjectReappended -= OnObjectAppended;
            doc.Database.ObjectErased -= OnObjectErased;
            doc.Editor.SelectionAdded -= OnSelectionAdded;
            doc.CommandWillStart -= OnCommandWillStart;
            doc.CommandEnded -= OnCommandEnded;
        }
        catch { /* Document may already be disposed */ }
    }

    private static void OnDocumentCreated(object sender, DocumentCollectionEventArgs e) => HookDocument(e.Document);
    private static void OnDocumentActivated(object sender, DocumentCollectionEventArgs e) => HookDocument(e.Document);

    private static void OnDocumentToBeDestroyed(object sender, DocumentCollectionEventArgs e)
    {
        try
        {
            if (e.Document is null) return;
            if (_sessions.TryGetValue(e.Document.Database, out var sess))
            {
                RestoreTransparencyDisplay(sess);
                _sessions.Remove(e.Document.Database);
                UpdateOverruleRegistration();
            }
            LayerLockCache.Invalidate(e.Document.Database);
            UnhookDocument(e.Document);
            _hookedDocs.Remove(e.Document);
        }
        catch { /* Closing */ }
    }

    private static void RebuildSpaceIndex()
    {
        var map = new Dictionary<ObjectId, KbSession>();
        foreach (var s in _sessions.Values)
        {
            var top = s.TopFrame;
            if (top is not null && !top.SpaceId.IsNull)
                map[top.SpaceId] = s;
        }
        _sessionBySpace = map; // Atomic reference swap
    }

    private static void UpdateOverruleRegistration()
    {
        RebuildSpaceIndex();
        bool anyActive = _sessionBySpace.Count > 0;
        if (anyActive && !_overrulesRegistered) RegisterOverrules();
        else if (!anyActive && _overrulesRegistered) UnregisterOverrules();
    }

    private static void RegisterOverrules()
    {
        if (_overrulesRegistered) return;
        try
        {
            RXClass entClass = RXObject.GetClass(typeof(Entity));
            _drawOverrule = new KbDrawableOverrule();
            _gripOverrule = new KbGripOverrule();
            _transformOverrule = new KbTransformOverrule();
            _objectOverrule = new KbObjectOverrule();

            Overrule.AddOverrule(entClass, _drawOverrule, true);
            Overrule.AddOverrule(entClass, _gripOverrule, true);
            Overrule.AddOverrule(entClass, _transformOverrule, true);
            Overrule.AddOverrule(entClass, _objectOverrule, true);
            Overrule.Overruling = true;
            _overrulesRegistered = true;
        }
        catch (System.Exception ex)
        {
            SafeWrite($"\n[KB] Warning: could not register fade/lock overrules ({ex.Message}).");
            UnregisterOverrules();
        }
    }

    private static void UnregisterOverrules()
    {
        try
        {
            RXClass entClass = RXObject.GetClass(typeof(Entity));
            if (_drawOverrule is not null) Overrule.RemoveOverrule(entClass, _drawOverrule);
            if (_gripOverrule is not null) Overrule.RemoveOverrule(entClass, _gripOverrule);
            if (_transformOverrule is not null) Overrule.RemoveOverrule(entClass, _transformOverrule);
            if (_objectOverrule is not null) Overrule.RemoveOverrule(entClass, _objectOverrule);
        }
        catch { /* Ignore during shutdown */ }
        finally
        {
            _drawOverrule = null;
            _gripOverrule = null;
            _transformOverrule = null;
            _objectOverrule = null;
            _overrulesRegistered = false;
        }
    }

    #endregion

    #region Overrule Predicates & Fade Alpha (hot path - no allocations, no DB lookups)

    private static void RefreshFadeAlpha()
    {
        int xfade = 70;
        try
        {
            object val = CoreApp.GetSystemVariable("XFADECTL");
            if (val is not null)
            {
                int raw = Math.Abs(Convert.ToInt32(val));
                if (raw > 0) xfade = Math.Clamp(raw, 40, 85);
            }
        }
        catch { xfade = 70; }

        int alpha = (int)Math.Round(255.0 * (100 - xfade) / 100.0);
        _fadeAlpha = (byte)Math.Clamp(alpha, 38, 165);
    }

    /// <summary>
    /// Fast O(1) working-set membership check. Includes both tracked WorkSetIds and any entity
    /// created after the frame's Watermark (even if ObjectAppended fired before OwnerId was set).
    /// </summary>
    private static bool IsInWorkingSet(KbSession session, KbFrame top, ObjectId id)
    {
        if (top.WorkSetIds.Contains(id)) return true;
        if (id.Handle.Value > top.Watermark &&
            !top.ExcludedIds.Contains(id) &&
            !IsOwnedByLowerFrame(session, id))
        {
            return true;
        }
        return false;
    }

    public static bool IsEntityVisualOverruled(Entity ent, out bool hide, out bool fade)
    {
        hide = false;
        fade = false;
        if (_internalDepth > 0) return false;

        var index = _sessionBySpace;
        if (index.Count == 0) return false;

        ObjectId ownerId = ent.OwnerId;
        if (ownerId.IsNull || !index.TryGetValue(ownerId, out var session)) return false;
        if (session.IsInternalOp || (!session.HideRest && !session.FadeRest)) return false;

        KbFrame? top = session.TopFrame;
        if (top is null || top.SpaceId != ownerId) return false;

        ObjectId id = ent.ObjectId;
        if (id.IsNull || id == top.SourceRefId || IsInWorkingSet(session, top, id)) return false;
        if (ent is DbViewport) return false;

        hide = session.HideRest;
        fade = session.FadeRest;
        return true;
    }

    public static bool IsEntityLockedOutside(Entity ent)
    {
        if (_internalDepth > 0) return false;

        var index = _sessionBySpace;
        if (index.Count == 0) return false;

        ObjectId ownerId = ent.OwnerId;
        if (ownerId.IsNull || !index.TryGetValue(ownerId, out var session)) return false;
        if (!session.LockRest || session.SuspendLock || session.IsInternalOp) return false;

        KbFrame? top = session.TopFrame;
        if (top is null || top.SpaceId != ownerId) return false;

        ObjectId id = ent.ObjectId;
        if (id.IsNull || id == top.SourceRefId || IsInWorkingSet(session, top, id)) return false;
        return ent is not DbViewport;
    }

    private static void EnsureTransparencyDisplay(KbSession session)
    {
        if (!session.FadeRest) return;
        try
        {
            short cur = Convert.ToInt16(CoreApp.GetSystemVariable("TRANSPARENCYDISPLAY"));
            if (cur == 0)
            {
                session.SavedTransparencyDisplay ??= cur;
                CoreApp.SetSystemVariable("TRANSPARENCYDISPLAY", (short)1);
            }
        }
        catch { /* Unavailable */ }
    }

    private static void RestoreTransparencyDisplay(KbSession session)
    {
        if (!session.SavedTransparencyDisplay.HasValue) return;
        try { CoreApp.SetSystemVariable("TRANSPARENCYDISPLAY", session.SavedTransparencyDisplay.Value); }
        catch { /* Ignore */ }
        finally { session.SavedTransparencyDisplay = null; }
    }

    #endregion

    #region Database & Editor Event Handlers

    private static void OnObjectAppended(object sender, ObjectEventArgs e)
    {
        try
        {
            if (_internalDepth > 0 || sender is not Database db) return;
            if (!_sessions.TryGetValue(db, out var session) || session.IsInternalOp) return;

            KbFrame? top = session.TopFrame;
            if (top is null || e.DBObject is not Entity ent || ent is DbViewport) return;

            ObjectId id = ent.ObjectId;
            if (id.IsNull || id == top.SourceRefId) return;
            // OwnerId may still be Null when ObjectAppended fires; only reject if explicitly in another space
            if (!ent.OwnerId.IsNull && ent.OwnerId != top.SpaceId) return;
            if (top.ExcludedIds.Contains(id) || IsOwnedByLowerFrame(session, id)) return;

            if (ent.OwnerId == top.SpaceId)
            {
                top.WorkSetIds.Add(id);
            }
        }
        catch { /* Never throw from DB events */ }
    }

    private static void OnObjectErased(object sender, ObjectErasedEventArgs e)
    {
        try
        {
            if (_internalDepth > 0 || sender is not Database db) return;
            if (!_sessions.TryGetValue(db, out var session) || session.IsInternalOp) return;

            KbFrame? top = session.TopFrame;
            if (top is null) return;

            ObjectId id = e.DBObject.ObjectId;
            if (id.IsNull) return;

            if (e.Erased)
            {
                top.WorkSetIds.Remove(id);
            }
            else if (e.DBObject is Entity ent && ent is not DbViewport &&
                     ent.OwnerId == top.SpaceId && id != top.SourceRefId &&
                     !top.ExcludedIds.Contains(id) && !IsOwnedByLowerFrame(session, id) &&
                     id.Handle.Value > top.Watermark)
            {
                top.WorkSetIds.Add(id);
            }
        }
        catch { /* Never throw from DB events */ }
    }

    private static void OnSelectionAdded(object sender, SelectionAddedEventArgs e)
    {
        try
        {
            if (_internalDepth > 0 || sender is not Editor ed) return;
            Document? doc = ed.Document;
            if (doc is null || !_sessions.TryGetValue(doc.Database, out var session)) return;
            if (!session.LockRest || session.SuspendLock || session.IsInternalOp) return;

            KbFrame? top = session.TopFrame;
            if (top is null) return;

            string cmdNames = (CoreApp.GetSystemVariable("CMDNAMES") as string ?? string.Empty).Trim();
            bool shouldFilter = string.IsNullOrEmpty(cmdNames);
            if (!shouldFilter)
            {
                foreach (string part in cmdNames.Split('\'', ' ', StringSplitOptions.RemoveEmptyEntries))
                {
                    if (MutatingCommands.Contains(part)) { shouldFilter = true; break; }
                }
            }
            if (!shouldFilter) return;

            ObjectId[] added = e.AddedObjects.GetObjectIds();
            for (int i = added.Length - 1; i >= 0; i--)
            {
                ObjectId id = added[i];
                if (id.IsNull || id == top.SourceRefId) continue;
                if (!IsInWorkingSet(session, top, id)) e.Remove(i);
            }
        }
        catch { /* Never break selection */ }
    }

    private static void OnCommandWillStart(object sender, CommandEventArgs e)
    {
        try
        {
            if (sender is not Document doc) return;
            if (!_sessions.TryGetValue(doc.Database, out var session)) return;
            if (session.Stack.Count == 0 || session.IsInternalOp) return;
            if (!SaveCommands.Contains(e.GlobalCommandName)) return;

            using (doc.LockDocument())
            {
                var results = SaveAllInternal(doc);
                var saved = results.Where(r => r.Ok).Select(r => r.Message).ToList();
                var failed = results.FirstOrDefault(r => !r.Ok);
                if (saved.Count > 0)
                    doc.Editor.WriteMessage($"\n[KB] Auto-committed before {e.GlobalCommandName}: {string.Join(" -> ", saved)}.");
                if (!string.IsNullOrEmpty(failed.Message))
                    doc.Editor.WriteMessage($"\n[KB] Warning: {failed.Message}.");
            }
        }
        catch (System.Exception ex)
        {
            SafeWrite($"\n[KB] Warning: could not auto-commit before save ({ex.Message}).");
        }
    }

    private static void OnCommandEnded(object sender, CommandEventArgs e)
    {
        try
        {
            if (sender is not Document doc) return;
            string cmd = e.GlobalCommandName ?? string.Empty;

            // Any layer command may change lock states -> drop the cache (cheap, rebuilt lazily)
            if (cmd.IndexOf("LAY", StringComparison.OrdinalIgnoreCase) >= 0)
                LayerLockCache.Invalidate(doc.Database);

            if (!_sessions.TryGetValue(doc.Database, out var session)) return;
            if (session.Stack.Count == 0 || session.IsInternalOp) return;

            if (string.Equals(cmd, "U", StringComparison.OrdinalIgnoreCase) ||
                string.Equals(cmd, "UNDO", StringComparison.OrdinalIgnoreCase))
            {
                ReconcileAfterUndo(doc, session);
            }
        }
        catch { /* Never throw from command events */ }
    }

    private static void ReconcileAfterUndo(Document doc, KbSession session)
    {
        bool changed = false;
        using (var tr = doc.Database.TransactionManager.StartOpenCloseTransaction())
        {
            while (session.Stack.Count > 0)
            {
                KbFrame top = session.Stack[session.Stack.Count - 1];
                bool refVisibleAgain = !top.SourceRefId.IsNull && !top.SourceRefId.IsErased &&
                    tr.GetObject(top.SourceRefId, OpenMode.ForRead, false) is BlockReference br && br.Visible;
                bool anyLiveWorkEnt = top.WorkSetIds.Any(id => !id.IsNull && !id.IsErased);

                if (refVisibleAgain && !anyLiveWorkEnt)
                {
                    session.Stack.RemoveAt(session.Stack.Count - 1);
                    changed = true;
                }
                else break;
            }
            tr.Commit();
        }

        if (!changed) return;
        if (session.Stack.Count == 0) RestoreTransparencyDisplay(session);
        UpdateOverruleRegistration();
        LayerLockCache.Invalidate(doc.Database);
        doc.Editor.UpdateScreen();
        doc.Editor.WriteMessage(session.Stack.Count > 0
            ? $"\n[KB] Undo detected -> stepped back to L{session.Stack.Count} [{session.Breadcrumb()}]."
            : "\n[KB] Undo detected -> returned to Root.");
    }

    #endregion

    #region Helpers

    private static KbSession GetOrCreateSession(Document doc)
    {
        HookDocument(doc);
        if (!_sessions.TryGetValue(doc.Database, out var session))
        {
            session = new KbSession(doc);
            _sessions[doc.Database] = session;
        }
        return session;
    }

    public static KbSession? TryGetSession(Document? doc)
    {
        if (doc is null) return null;
        return _sessions.TryGetValue(doc.Database, out var s) && s.Stack.Count > 0 ? s : null;
    }

    private static bool IsOwnedByLowerFrame(KbSession session, ObjectId id)
    {
        for (int i = 0; i < session.Stack.Count - 1; i++)
        {
            KbFrame fr = session.Stack[i];
            if (fr.SourceRefId == id || fr.WorkSetIds.Contains(id)) return true;
        }
        return false;
    }

    private static long CurrentWatermark(Database db) => Math.Max(0, db.Handseed.Value - 1);

    private static string GetSpaceDisplayName(Transaction tr, ObjectId spaceId)
    {
        if (tr.GetObject(spaceId, OpenMode.ForRead, false) is BlockTableRecord btr)
        {
            if (!btr.LayoutId.IsNull && tr.GetObject(btr.LayoutId, OpenMode.ForRead, false) is Layout lay)
                return lay.LayoutName;
            return btr.Name;
        }
        return "Model";
    }

    private static string StageText(string stage, string culprit) =>
        string.IsNullOrEmpty(culprit) ? stage : $"{stage} ({culprit})";

    /// <summary>
    /// Runs transactional work with the three-tier locked-layer strategy:
    /// attempt 1 = force-open only (unless the op is cached as needing the guard),
    /// attempt 2 = fresh layer scan + unlock-all guard (committed outside the main transaction
    /// so DeepCloneObjects never hits open-layer lock conflicts, then restored in finally).
    /// </summary>
    private static (bool Ok, string Message) ExecuteResilient(
        KbSession session, string opKey, Func<KbOpContext, (bool Ok, string Message)> work)
    {
        Database db = session.Database;
        string lastStage = string.Empty;
        string lastCulprit = string.Empty;

        for (int attempt = 0; attempt < 2; attempt++)
        {
            bool useGuard = attempt > 0 || _guardPreferredOps.Contains(opKey);
            if (attempt > 0) LayerLockCache.Invalidate(db);

            KbOpContext? ctx = null;
            using LayerUnlockGuard? guard = useGuard ? LayerUnlockGuard.UnlockAll(db) : null;
            using var tr = db.TransactionManager.StartTransaction();
            try
            {
                ctx = new KbOpContext(tr, db, guard);

                var result = work(ctx);
                if (!result.Ok)
                {
                    tr.Abort();
                    if (guard is not null) guard.KeepUnlocked.Clear();
                    return result;
                }

                tr.Commit();

                if (attempt > 0) _guardPreferredOps.Add(opKey);
                LayerLockCache.Invalidate(db);
                return result;
            }
            catch (AcRtException ex) when (ex.ErrorStatus == ErrorStatus.OnLockedLayer)
            {
                lastStage = ctx?.Stage ?? lastStage;
                lastCulprit = ctx?.Culprit ?? lastCulprit;
                if (guard is not null) guard.KeepUnlocked.Clear();
                try { tr.Abort(); } catch { /* Already aborted */ }
                if (attempt == 0) continue; // Tier 2: retry with every locked layer unlocked
            }
            catch (System.Exception ex)
            {
                lastStage = ctx?.Stage ?? lastStage;
                lastCulprit = ctx?.Culprit ?? lastCulprit;
                if (guard is not null) guard.KeepUnlocked.Clear();
                try { tr.Abort(); } catch { /* Already aborted */ }
                return (false, $"Failed while {StageText(lastStage, lastCulprit)}: {ex.Message}");
            }
        }

        return (false, $"Locked-layer conflict while {StageText(lastStage, lastCulprit)}. Unlock that layer (LAYULK) and retry");
    }

    /// <summary>
    /// Transforms an entity from Space coordinates back to Block Definition Space with zero deformation.
    /// det > 0: apply directly. det &lt; 0 (mirrored uniform block): split into similarity + pure reflection.
    /// </summary>
    private static void TransformEntityToBlockSpace(Entity ent, Matrix3d mInv)
    {
        if (mInv.IsEqualTo(Matrix3d.Identity, new Tolerance(1e-9, 1e-9))) return;

        if (Matrix3x3Determinant(mInv) >= 0.0)
        {
            ent.TransformBy(mInv);
        }
        else
        {
            Matrix3d rMirror = Matrix3d.Mirroring(new Plane(Point3d.Origin, Vector3d.XAxis));
            ent.TransformBy(rMirror * mInv); // det > 0 similarity
            ent.TransformBy(rMirror);
        }
    }

    private static Entity GetTransformedCopySafe(Entity ent, Matrix3d mInv)
    {
        if (mInv.IsEqualTo(Matrix3d.Identity, new Tolerance(1e-9, 1e-9)))
            return (Entity)ent.Clone();

        if (Matrix3x3Determinant(mInv) >= 0.0)
            return ent.GetTransformedCopy(mInv);

        Matrix3d rMirror = Matrix3d.Mirroring(new Plane(Point3d.Origin, Vector3d.XAxis));
        Entity step1 = ent.GetTransformedCopy(rMirror * mInv);
        try
        {
            step1.TransformBy(rMirror);
            return step1;
        }
        catch
        {
            Entity step2 = step1.GetTransformedCopy(rMirror);
            step1.Dispose();
            return step2;
        }
    }

    private static double Matrix3x3Determinant(Matrix3d m)
    {
        return m[0, 0] * (m[1, 1] * m[2, 2] - m[1, 2] * m[2, 1])
             - m[0, 1] * (m[1, 0] * m[2, 2] - m[1, 2] * m[2, 0])
             + m[0, 2] * (m[1, 0] * m[2, 1] - m[1, 1] * m[2, 0]);
    }

    private static bool WouldCreateCircularReference(Transaction tr, ObjectId targetBtrId, IEnumerable<ObjectId> candidateIds)
    {
        var visited = new HashSet<ObjectId>();
        var queue = new Queue<ObjectId>();

        foreach (ObjectId id in candidateIds)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead, false, true) is BlockReference br)
            {
                ObjectId refBtr = br.DynamicBlockTableRecord.IsNull ? br.BlockTableRecord : br.DynamicBlockTableRecord;
                if (refBtr == targetBtrId) return true;
                if (!refBtr.IsNull && visited.Add(refBtr)) queue.Enqueue(refBtr);
            }
        }

        while (queue.Count > 0)
        {
            ObjectId curBtrId = queue.Dequeue();
            if (curBtrId.IsNull || curBtrId.IsErased) continue;
            if (tr.GetObject(curBtrId, OpenMode.ForRead, false) is not BlockTableRecord btr) continue;

            foreach (ObjectId subId in btr)
            {
                if (subId.IsNull || subId.IsErased) continue;
                if (tr.GetObject(subId, OpenMode.ForRead, false, true) is BlockReference subBr)
                {
                    ObjectId subBtr = subBr.DynamicBlockTableRecord.IsNull ? subBr.BlockTableRecord : subBr.DynamicBlockTableRecord;
                    if (subBtr == targetBtrId) return true;
                    if (!subBtr.IsNull && visited.Add(subBtr)) queue.Enqueue(subBtr);
                }
            }
        }
        return false;
    }

    /// <summary>Marks every reference (and parent references) of a block for graphics refresh. Force-opens, never unlocks.</summary>
    private static void RefreshAllBlockReferences(Database db, ObjectId btrId)
    {
        try
        {
            using var tr = db.TransactionManager.StartTransaction();
            var visitedBtrs = new HashSet<ObjectId> { btrId };
            var queue = new Queue<ObjectId>();
            queue.Enqueue(btrId);

            while (queue.Count > 0)
            {
                ObjectId curId = queue.Dequeue();
                if (curId.IsNull || curId.IsErased) continue;
                if (tr.GetObject(curId, OpenMode.ForRead, false) is not BlockTableRecord btr) continue;

                foreach (ObjectId refId in btr.GetBlockReferenceIds(true, false))
                {
                    if (refId.IsNull || refId.IsErased) continue;
                    try
                    {
                        if (tr.GetObject(refId, OpenMode.ForWrite, false, true) is BlockReference br)
                        {
                            br.RecordGraphicsModified(true);
                            if (!br.OwnerId.IsNull && visitedBtrs.Add(br.OwnerId))
                                queue.Enqueue(br.OwnerId);
                        }
                    }
                    catch { /* Skip inaccessible references */ }
                }
            }
            tr.Commit();
        }
        catch { /* Graphics refresh is cosmetic; the LISP side regenerates anyway */ }
    }

    private static void SyncNewEntitiesSinceWatermark(Transaction tr, KbSession session, KbFrame top)
    {
        top.WorkSetIds.RemoveWhere(id => id.IsNull || id.IsErased);
        if (tr.GetObject(top.SpaceId, OpenMode.ForRead, false) is not BlockTableRecord spaceBtr) return;

        foreach (ObjectId id in spaceBtr)
        {
            // Handle comparison first: no object is opened unless it was created during the session
            if (id.IsNull || id.IsErased || id.Handle.Value <= top.Watermark) continue;
            if (id == top.SourceRefId || top.ExcludedIds.Contains(id) || top.WorkSetIds.Contains(id)) continue;
            if (IsOwnedByLowerFrame(session, id)) continue;

            if (tr.GetObject(id, OpenMode.ForRead, false, true) is Entity ent && ent is not DbViewport)
                top.WorkSetIds.Add(id);
        }
    }

    private static string? ValidateBlockReference(
        Transaction tr, ObjectId entId, KbSession session, bool allowAlreadyInStack,
        out BlockReference? outBlkRef, out BlockTableRecord? outBtr)
    {
        outBlkRef = null;
        outBtr = null;

        if (entId.IsNull || entId.IsErased)
            return "Selected object is not a valid entity.";

        if (tr.GetObject(entId, OpenMode.ForRead, false, true) is not BlockReference br)
            return "Selected object is not a block reference.";

        if (br is MInsertBlock)
            return "Selected block is a MINSERT (array block). Explode or edit its definition in BEDIT.";

        ObjectId btrId = br.BlockTableRecord;
        if (btrId.IsNull || btrId.IsErased || tr.GetObject(btrId, OpenMode.ForRead, false) is not BlockTableRecord btr)
            return "Block definition not found.";

        string blkName = btr.Name;

        if (btr.IsFromExternalReference || btr.IsFromOverlayReference || btr.IsDependent)
            return $"\"{blkName}\" is an External Reference (Xref). Use IB or XOPEN instead.";

        if (br.IsDynamicBlock || btr.IsDynamicBlock)
            return $"\"{blkName}\" is a Dynamic Block. KB works on static blocks only (use IB or BEDIT).";

        if (blkName.StartsWith("*", StringComparison.Ordinal))
            return $"\"{blkName}\" is an anonymous system block and cannot be edited with KB.";

        if (!allowAlreadyInStack &&
            session.Stack.Any(f => string.Equals(f.BlockName, blkName, StringComparison.OrdinalIgnoreCase)))
            return $"Block \"{blkName}\" is already open in the active KB stack.";

        if (!btr.Explodable)
            return $"Block \"{blkName}\" is marked non-explodable.";

        if (br.AttributeCollection.Count > 0)
            return $"Block \"{blkName}\" contains attributes. KB works on non-attributed static blocks (use IB or BEDIT).";

        bool hasEnt = false;
        foreach (ObjectId subId in btr)
        {
            if (subId.IsNull || subId.IsErased) continue;
            hasEnt = true;
            if (tr.GetObject(subId, OpenMode.ForRead, false, true) is AttributeDefinition)
                return $"Block \"{blkName}\" contains attribute definitions (ATTDEF). Use IB or BEDIT instead.";
        }
        if (!hasEnt)
            return $"Block definition \"{blkName}\" is empty.";

        // Strict uniform-scale check (|sx| == |sy| == |sz| > 0; mirrored uniform blocks ARE allowed)
        Scale3d sc = br.ScaleFactors;
        double ax = Math.Abs(sc.X), ay = Math.Abs(sc.Y), az = Math.Abs(sc.Z);
        double maxAbs = Math.Max(ax, Math.Max(ay, az));
        double tol = ScaleTol * Math.Max(1.0, maxAbs);
        if (maxAbs < MinScale || Math.Abs(ax - ay) > tol || Math.Abs(ax - az) > tol)
            return $"Block \"{blkName}\" is non-uniformly scaled ({sc.X:0.##} x {sc.Y:0.##} x {sc.Z:0.##}). KB requires uniform scale to guarantee zero geometry deformation.";

        outBlkRef = br;
        outBtr = btr;
        return null;
    }

    private static void AfterStackChange(KbSession session)
    {
        if (session.Stack.Count == 0) RestoreTransparencyDisplay(session);
        UpdateOverruleRegistration();
        try { session.Document.Editor.UpdateScreen(); } catch { /* Cosmetic */ }
    }

    #endregion

    #region Core Operations (Enter, Save, Discard, Add, Remove, Base, Toggles)

    public static (bool Ok, string Message) Enter(Document doc, ObjectId preselectedId)
    {
        string refName = CoreApp.GetSystemVariable("REFEDITNAME") as string ?? string.Empty;
        if (!string.IsNullOrEmpty(refName))
            return (false, "Close the active RefEdit/IB session (run UN) before starting KB.");

        if (Convert.ToInt32(CoreApp.GetSystemVariable("BLOCKEDITOR") ?? 0) == 1)
            return (false, "Close the active Block Editor (run UN) before starting KB.");

        KbSession session = GetOrCreateSession(doc);
        Editor ed = doc.Editor;
        Database db = doc.Database;

        ObjectId pickedId = preselectedId;
        if (pickedId.IsNull)
        {
            bool prevSuspend = session.SuspendLock;
            session.SuspendLock = true; // Allow clicking faded outside blocks to switch
            try
            {
                string prompt = session.Stack.Count > 0
                    ? $"\n[KB L{session.Stack.Count}] Select child block to drill in (or outside block to switch): "
                    : "\n[KB] Select block to edit in-place: ";
                var peo = new PromptEntityOptions(prompt);
                peo.SetRejectMessage("\n[KB] Please select a block reference.");
                peo.AddAllowedClass(typeof(BlockReference), true);
                peo.AllowObjectOnLockedLayer = true;
                PromptEntityResult per = ed.GetEntity(peo);
                if (per.Status != PromptStatus.OK) return (false, "Cancelled.");
                pickedId = per.ObjectId;
            }
            finally
            {
                session.SuspendLock = prevSuspend;
            }
        }

        bool isSwitch = session.TopFrame is { } curTop && !IsInWorkingSet(session, curTop, pickedId);

        // Read-only pre-validation so an invalid click never closes the active session
        string preBlkName;
        string spaceName;
        using (var trVal = db.TransactionManager.StartOpenCloseTransaction())
        {
            string? err = ValidateBlockReference(trVal, pickedId, session, isSwitch, out var brVal, out var btrVal);
            if (err is not null || brVal is null || btrVal is null)
                return (false, err ?? "Invalid block reference.");
            preBlkName = btrVal.Name;
            spaceName = GetSpaceDisplayName(trVal, brVal.OwnerId);
            trVal.Commit();
        }

        string switchNote = string.Empty;
        if (isSwitch)
        {
            var saveResults = SaveAllInternal(doc);
            var failed = saveResults.FirstOrDefault(r => !r.Ok);
            if (!string.IsNullOrEmpty(failed.Message))
                return (false, $"Could not switch blocks: {failed.Message}");
            string summary = string.Join(" -> ", saveResults.Where(r => r.Ok).Select(r => r.Message));
            if (!string.IsNullOrEmpty(summary)) switchNote = $"Auto-saved ({summary}) -> ";
        }

        KbFrame? newFrame = null;
        (bool Ok, string Message) res;

        using (new InternalScope(session))
        {
            res = ExecuteResilient(session, "ENTER:" + preBlkName, ctx =>
            {
                Transaction tr = ctx.Tr;
                newFrame = null;

                // Open the source reference for WRITE first (force) so later steps never need an upgrade
                ctx.Stage = "opening block reference";
                ctx.Force(pickedId, OpenMode.ForWrite);

                ctx.Stage = "validating block";
                string? err = ValidateBlockReference(tr, pickedId, session, false, out var br, out var btr);
                if (err is not null || br is null || btr is null) return (false, err ?? "Invalid block reference.");

                ObjectId spaceId = br.OwnerId;
                if (spaceId != db.CurrentSpaceId)
                    return (false, "Selected block is not in the current space.");
                if (session.TopFrame is { } parentTop && parentTop.SpaceId != spaceId)
                    return (false, "Nested block must be in the same space as the active KB level.");

                string blkName = btr.Name;
                var frame = new KbFrame
                {
                    SourceRefId = pickedId,
                    BtrId = btr.ObjectId,
                    BlockName = blkName,
                    SpaceId = spaceId,
                    SpaceName = spaceName,
                    ForwardMatrix = br.BlockTransform * Matrix3d.Displacement(Point3d.Origin - btr.Origin),
                    OrigBasePtWcs = br.Position,
                    OrigRefWasVisible = br.Visible
                };

                ctx.Stage = $"exploding \"{blkName}\"";
                var exploded = new DBObjectCollection();
                try
                {
                    br.Explode(exploded);
                    if (exploded.Count == 0)
                        return (false, $"Exploding \"{blkName}\" produced no editable entities.");

                    ctx.Stage = "placing exploded geometry in-place";
                    var spaceBtr = (BlockTableRecord)tr.GetObject(spaceId, OpenMode.ForWrite);
                    var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
                    var layerIds = new HashSet<ObjectId>();
                    foreach (DBObject obj in exploded)
                    {
                        if (obj is not Entity ent) continue;
                        ctx.Describe(ent);
                        ObjectId newId = spaceBtr.AppendEntity(ent);
                        tr.AddNewlyCreatedDBObject(ent, true);
                        // Collect LayerId AFTER AppendEntity so it is database-resolved (not ObjectId.Null)
                        ObjectId layId = ent.LayerId;
                        if (layId.IsNull && !string.IsNullOrEmpty(ent.Layer) && lt.Has(ent.Layer))
                            layId = lt[ent.Layer];
                        if (!layId.IsNull) layerIds.Add(layId);
                        frame.WorkSetIds.Add(newId);
                    }
                    if (frame.WorkSetIds.Count == 0)
                        return (false, $"Exploding \"{blkName}\" produced no editable entities.");

                    // Layer ledger: unlock locked layers holding this block's geometry so it is editable
                    ctx.Stage = "unlocking layers of the block geometry";
                    ctx.Culprit = string.Empty;
                    foreach (ObjectId layId in layerIds)
                    {
                        if (ctx.UnlockPersistent(layId)) frame.LedgerLayerIds.Add(layId);
                    }

                    ctx.Stage = "hiding original block reference";
                    if (ctx.Force(pickedId, OpenMode.ForWrite) is BlockReference brW)
                    {
                        brW.Visible = false;
                    }

                    frame.Watermark = CurrentWatermark(db);
                    newFrame = frame;
                    return (true, string.Empty);
                }
                finally
                {
                    foreach (DBObject obj in exploded)
                    {
                        if (obj.ObjectId.IsNull)
                        {
                            try { obj.Dispose(); } catch { /* Already disposed */ }
                        }
                    }
                    exploded.Dispose();
                }
            });
        }

        if (!res.Ok || newFrame is null)
            return (false, string.IsNullOrEmpty(res.Message) ? "Failed to enter KB session." : res.Message);

        session.Stack.Add(newFrame);
        RefreshFadeAlpha();
        EnsureTransparencyDisplay(session);
        AfterStackChange(session);

        string flags = $"Fade:{(session.FadeRest ? "ON" : "OFF")} Lock:{(session.LockRest ? "ON" : "OFF")} Hide:{(session.HideRest ? "ON" : "OFF")}";
        string ledger = newFrame.LedgerLayerIds.Count > 0
            ? $" | {newFrame.LedgerLayerIds.Count} locked layer(s) unlocked for editing"
            : string.Empty;
        return (true, $"{switchNote}Editing \"{newFrame.BlockName}\" in-place ({newFrame.WorkSetIds.Count} obj) at L{session.Stack.Count} [{session.Breadcrumb()}] | {flags}{ledger}");
    }

    public static (bool Ok, string Message)? SaveOne(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return null;

        Database db = doc.Database;
        KbFrame top = session.Stack[session.Stack.Count - 1];

        if (db.CurrentSpaceId != top.SpaceId)
            return (false, $"Active KB level \"{top.BlockName}\" was started in \"{top.SpaceName}\". Switch to that space and retry");

        int savedCount = 0;
        int fallbackCount = 0;
        (bool Ok, string Message) res;

        using (new InternalScope(session))
        {
            // Pre-pass (separate read transaction): sync working set, validate circularity, and snapshot
            // existing BTR contents so ZERO objects are open in the main transaction before DeepCloneObjects!
            var oldBtrIds = new List<ObjectId>();
            List<ObjectId> liveIds;
            using (var trR = db.TransactionManager.StartOpenCloseTransaction())
            {
                if (top.BtrId.IsNull || top.BtrId.IsErased ||
                    trR.GetObject(top.BtrId, OpenMode.ForRead, false) is not BlockTableRecord btrR)
                    return (false, $"Block definition \"{top.BlockName}\" no longer exists");
                foreach (ObjectId oldId in btrR)
                {
                    if (!oldId.IsNull && !oldId.IsErased) oldBtrIds.Add(oldId);
                }

                SyncNewEntitiesSinceWatermark(trR, session, top);
                liveIds = top.WorkSetIds.Where(id => !id.IsNull && !id.IsErased).ToList();
                if (liveIds.Count == 0)
                    return (false, $"Nothing left to redefine block \"{top.BlockName}\" (all entities were deleted). Draw geometry or run DKB to discard");

                if (WouldCreateCircularReference(trR, top.BtrId, liveIds))
                    return (false, $"Cannot redefine \"{top.BlockName}\": working set contains a reference to itself");

                trR.Commit();
            }

            Matrix3d mInv = top.ForwardMatrix.Inverse();
            bool changedBase = top.CustomBasePtWcs.HasValue;
            if (changedBase)
            {
                Point3d newBaseLocal = top.CustomBasePtWcs!.Value.TransformBy(mInv);
                mInv = Matrix3d.Displacement(Point3d.Origin - newBaseLocal) * mInv;
            }

            res = ExecuteResilient(session, "SAVE:" + top.BlockName, ctx =>
            {
                Transaction tr = ctx.Tr;
                savedCount = 0;
                fallbackCount = 0;

                // DeepClone runs FIRST with ZERO objects open in tr -> 100% deadlock-free, and keeps
                // hatch boundaries, nested references, xdata, and dictionaries consistent inside the set.
                ctx.Stage = $"copying geometry into \"{top.BlockName}\"";
                var cloneIds = new ObjectIdCollection();
                foreach (ObjectId id in liveIds) cloneIds.Add(id);
                var idMap = new IdMapping();
                db.DeepCloneObjects(cloneIds, top.BtrId, idMap, false);

                var clones = new List<Entity>(liveIds.Count);
                foreach (ObjectId srcId in liveIds)
                {
                    if (!idMap.Contains(srcId)) continue;
                    IdPair pair = idMap[srcId];
                    if (!pair.IsCloned || pair.Value.IsNull || pair.Value.IsErased) continue;
                    if (ctx.Force(pair.Value, OpenMode.ForWrite) is Entity clone) clones.Add(clone);
                }
                if (clones.Count == 0)
                    return (false, $"Failed to copy edited entities into \"{top.BlockName}\"");

                // Detach hatch associativity before moving boundaries (prevents re-evaluation storms)
                ctx.Stage = "detaching hatch associativity";
                foreach (Entity clone in clones)
                {
                    if (clone is Hatch h && h.Associative)
                    {
                        ctx.Describe(clone);
                        h.Associative = false;
                    }
                }

                ctx.Stage = "transforming geometry into block space";
                BlockTableRecord? btrW = null;
                foreach (Entity clone in clones)
                {
                    ctx.Describe(clone);
                    try
                    {
                        TransformEntityToBlockSpace(clone, mInv);
                    }
                    catch (AcRtException tex) when (tex.ErrorStatus != ErrorStatus.OnLockedLayer)
                    {
                        // Entity refused the matrix (e.g. mirrored special objects): use a transformed copy
                        Entity copy = GetTransformedCopySafe(clone, mInv);
                        btrW ??= (BlockTableRecord)tr.GetObject(top.BtrId, OpenMode.ForWrite);
                        btrW.AppendEntity(copy);
                        tr.AddNewlyCreatedDBObject(copy, true);
                        clone.Erase(true);
                        fallbackCount++;
                    }
                    savedCount++;
                }
                ctx.Culprit = string.Empty;

                ctx.Stage = "removing previous block contents";
                foreach (ObjectId oldId in oldBtrIds)
                {
                    if (ctx.Force(oldId, OpenMode.ForWrite) is Entity oldEnt) oldEnt.Erase(true);
                }

                if (changedBase)
                {
                    btrW ??= (BlockTableRecord)tr.GetObject(top.BtrId, OpenMode.ForWrite);
                    btrW.Origin = Point3d.Origin;
                }

                ctx.Stage = "removing in-place working geometry";
                foreach (ObjectId srcId in liveIds)
                {
                    if (ctx.Force(srcId, OpenMode.ForWrite) is Entity srcEnt) srcEnt.Erase(true);
                }

                ctx.Stage = "restoring original block reference";
                if (ctx.Force(top.SourceRefId, OpenMode.ForWrite) is BlockReference origRef)
                {
                    if (changedBase) origRef.Position = top.CustomBasePtWcs!.Value;
                    origRef.Visible = top.OrigRefWasVisible;
                }

                ctx.Stage = "relocking layers";
                foreach (ObjectId layId in top.LedgerLayerIds) ctx.Relock(layId);

                if (session.Stack.Count > 1)
                {
                    KbFrame parent = session.Stack[session.Stack.Count - 2];
                    parent.Watermark = Math.Max(parent.Watermark, CurrentWatermark(db));
                }
                return (true, string.Empty);
            });
        }

        if (!res.Ok) return res;

        RefreshAllBlockReferences(db, top.BtrId);
        session.Stack.RemoveAt(session.Stack.Count - 1);
        AfterStackChange(session);

        string extra = fallbackCount > 0 ? $", {fallbackCount} via safe copy" : string.Empty;
        if (session.TopFrame is { } next)
            return (true, $"KB saved \"{top.BlockName}\" ({savedCount} obj{extra}) -> L{session.Stack.Count} \"{next.BlockName}\" ({session.Breadcrumb()})");
        return (true, $"KB saved \"{top.BlockName}\" ({savedCount} obj{extra}) to Root");
    }

    public static List<(bool Ok, string Message)> SaveAllInternal(Document doc)
    {
        var results = new List<(bool Ok, string Message)>();
        int guard = 64; // Hard stop against any pathological loop
        while (guard-- > 0 && _sessions.TryGetValue(doc.Database, out var session) && session.Stack.Count > 0)
        {
            var res = SaveOne(doc);
            if (!res.HasValue) break;
            results.Add(res.Value);
            if (!res.Value.Ok) break;
        }
        return results;
    }

    public static (bool Ok, string Message)? DiscardOne(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return null;

        Database db = doc.Database;
        KbFrame top = session.Stack[session.Stack.Count - 1];

        if (db.CurrentSpaceId != top.SpaceId)
            return (false, $"Active KB level \"{top.BlockName}\" was started in \"{top.SpaceName}\". Switch to that space and retry");

        int removedCount = 0;
        (bool Ok, string Message) res;

        using (new InternalScope(session))
        {
            res = ExecuteResilient(session, "DISCARD:" + top.BlockName, ctx =>
            {
                removedCount = 0;

                ctx.Stage = "collecting working geometry";
                SyncNewEntitiesSinceWatermark(ctx.Tr, session, top);

                // Objects pulled in with KBADD are returned to the drawing, never erased
                ctx.Stage = "removing working geometry";
                foreach (ObjectId id in top.WorkSetIds)
                {
                    if (id.IsNull || id.IsErased || top.AddedFromOutsideIds.Contains(id)) continue;
                    if (ctx.Force(id, OpenMode.ForWrite) is Entity ent)
                    {
                        ctx.Describe(ent);
                        ent.Erase(true);
                        removedCount++;
                    }
                }
                ctx.Culprit = string.Empty;

                ctx.Stage = "restoring original block reference";
                if (ctx.Force(top.SourceRefId, OpenMode.ForWrite) is BlockReference origRef)
                {
                    origRef.Visible = top.OrigRefWasVisible;
                }

                ctx.Stage = "relocking layers";
                foreach (ObjectId layId in top.LedgerLayerIds) ctx.Relock(layId);

                if (session.Stack.Count > 1)
                {
                    KbFrame parent = session.Stack[session.Stack.Count - 2];
                    foreach (ObjectId id in top.AddedFromOutsideIds)
                    {
                        if (!id.IsNull && !id.IsErased) parent.WorkSetIds.Add(id);
                    }
                    parent.Watermark = Math.Max(parent.Watermark, CurrentWatermark(db));
                }
                return (true, string.Empty);
            });
        }

        if (!res.Ok) return res;

        session.Stack.RemoveAt(session.Stack.Count - 1);
        AfterStackChange(session);

        if (session.TopFrame is { } next)
            return (true, $"Discarded \"{top.BlockName}\" ({removedCount} obj removed) -> L{session.Stack.Count} \"{next.BlockName}\" ({session.Breadcrumb()})");
        return (true, $"Discarded \"{top.BlockName}\" ({removedCount} obj removed) -> Root");
    }

    public static (bool Ok, string Message) AddToWorkSet(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");

        KbFrame top = session.Stack[session.Stack.Count - 1];
        if (doc.Database.CurrentSpaceId != top.SpaceId)
            return (false, $"Switch to \"{top.SpaceName}\" first.");

        Editor ed = doc.Editor;
        PromptSelectionResult psr;
        bool prevSuspend = session.SuspendLock;
        session.SuspendLock = true;
        try
        {
            var pso = new PromptSelectionOptions
            {
                MessageForAdding = $"\n[KBADD] Select outside objects to add to \"{top.BlockName}\": "
            };
            psr = ed.GetSelection(pso);
        }
        finally
        {
            session.SuspendLock = prevSuspend;
        }

        if (psr.Status != PromptStatus.OK || psr.Value is null)
            return (false, "Cancelled.");

        var candidates = psr.Value.GetObjectIds();
        int added = 0;
        int skippedSelf = 0;
        var addedIds = new List<ObjectId>();
        (bool Ok, string Message) res;

        using (new InternalScope(session))
        {
            res = ExecuteResilient(session, "ADD:" + top.BlockName, ctx =>
            {
                Transaction tr = ctx.Tr;
                added = 0;
                skippedSelf = 0;
                addedIds.Clear();
                var layerIds = new HashSet<ObjectId>();

                ctx.Stage = "validating selection";
                foreach (ObjectId id in candidates)
                {
                    if (id.IsNull || id.IsErased || id == top.SourceRefId || IsInWorkingSet(session, top, id)) continue;
                    if (session.Stack.Any(f => f.SourceRefId == id)) continue;
                    if (ctx.Force(id, OpenMode.ForRead) is not Entity ent) continue;
                    if (ent is DbViewport || ent.OwnerId != top.SpaceId) continue;

                    if (WouldCreateCircularReference(tr, top.BtrId, new[] { id }))
                    {
                        skippedSelf++;
                        continue;
                    }
                    layerIds.Add(ent.LayerId);
                    addedIds.Add(id);
                }

                ctx.Stage = "unlocking layers of added objects";
                foreach (ObjectId layId in layerIds)
                {
                    if (ctx.UnlockPersistent(layId)) top.LedgerLayerIds.Add(layId);
                }
                added = addedIds.Count;
                return (true, string.Empty);
            });
        }

        if (!res.Ok) return res;

        foreach (ObjectId id in addedIds)
        {
            for (int i = 0; i < session.Stack.Count - 1; i++) session.Stack[i].WorkSetIds.Remove(id);
            top.ExcludedIds.Remove(id);
            top.WorkSetIds.Add(id);
            top.AddedFromOutsideIds.Add(id);
        }

        try { ed.UpdateScreen(); } catch { /* Cosmetic */ }
        string warn = skippedSelf > 0 ? $" (skipped {skippedSelf} circular self-reference)" : string.Empty;
        return (true, $"Added {added} object(s) to \"{top.BlockName}\"{warn}");
    }

    public static (bool Ok, string Message) RemoveFromWorkSet(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");

        KbFrame top = session.Stack[session.Stack.Count - 1];
        if (doc.Database.CurrentSpaceId != top.SpaceId)
            return (false, $"Switch to \"{top.SpaceName}\" first.");

        Editor ed = doc.Editor;
        var pso = new PromptSelectionOptions
        {
            MessageForAdding = $"\n[KBREM] Select objects to remove from \"{top.BlockName}\" (keep in drawing): "
        };
        PromptSelectionResult psr = ed.GetSelection(pso);
        if (psr.Status != PromptStatus.OK || psr.Value is null)
            return (false, "Cancelled.");

        int removed = 0;
        KbFrame? parent = session.Stack.Count > 1 ? session.Stack[session.Stack.Count - 2] : null;
        foreach (ObjectId id in psr.Value.GetObjectIds())
        {
            if (!IsInWorkingSet(session, top, id)) continue;
            top.WorkSetIds.Remove(id);
            top.AddedFromOutsideIds.Remove(id);
            top.ExcludedIds.Add(id);
            parent?.WorkSetIds.Add(id);
            removed++;
        }

        try { ed.UpdateScreen(); } catch { /* Cosmetic */ }
        string dest = parent is not null ? $"parent \"{parent.BlockName}\"" : "main drawing";
        return (true, $"Removed {removed} object(s) from \"{top.BlockName}\" -> kept in {dest}");
    }

    public static (bool Ok, string Message) SetBasePoint(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");

        KbFrame top = session.Stack[session.Stack.Count - 1];
        if (doc.Database.CurrentSpaceId != top.SpaceId)
            return (false, $"Switch to \"{top.SpaceName}\" first.");

        Editor ed = doc.Editor;
        var ppo = new PromptPointOptions($"\n[KBB] Specify new base point for \"{top.BlockName}\" [Reset]: ", "Reset");
        PromptPointResult ppr = ed.GetPoint(ppo);

        if (ppr.Status == PromptStatus.Keyword && ppr.StringResult == "Reset")
        {
            top.CustomBasePtWcs = null;
            return (true, $"Reset base point of \"{top.BlockName}\" to original insertion point");
        }
        if (ppr.Status != PromptStatus.OK)
            return (false, "Cancelled.");

        top.CustomBasePtWcs = ppr.Value.TransformBy(ed.CurrentUserCoordinateSystem);
        return (true, $"Base point of \"{top.BlockName}\" updated (applies on UKB/UN)");
    }

    public static (bool Ok, string Message) ToggleHide(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");
        session.HideRest = !session.HideRest;
        return (true, $"Hide Rest of Model: {(session.HideRest ? "ON" : "OFF")}");
    }

    public static (bool Ok, string Message) ToggleFade(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");
        session.FadeRest = !session.FadeRest;
        if (session.FadeRest)
        {
            RefreshFadeAlpha();
            EnsureTransparencyDisplay(session);
        }
        else
        {
            RestoreTransparencyDisplay(session);
        }
        return (true, $"Fade Rest of Model: {(session.FadeRest ? "ON" : "OFF")}");
    }

    public static (bool Ok, string Message) ToggleLock(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var session) || session.Stack.Count == 0)
            return (false, "No active KB session.");
        session.LockRest = !session.LockRest;
        return (true, $"Lock Rest of Model: {(session.LockRest ? "ON" : "OFF")}");
    }

    #endregion
}

#endregion

#region AutoLISP Bridge

public class KbBlockEditCommands
{
    private static ResultBuffer MakeStatusResult(bool ok, string message)
    {
        return new ResultBuffer(
            new TypedValue((int)LispDataType.ListBegin),
            ok ? new TypedValue((int)LispDataType.T_atom) : new TypedValue((int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Text, message ?? string.Empty),
            new TypedValue((int)LispDataType.ListEnd));
    }

    private static ResultBuffer? Run(string tag, Func<Document, (bool Ok, string Message)?> op)
    {
        try
        {
            Document? doc = CoreApp.DocumentManager.MdiActiveDocument;
            if (doc is null) return null;
            var res = op(doc);
            return res.HasValue ? MakeStatusResult(res.Value.Ok, res.Value.Message) : null;
        }
        catch (System.Exception ex)
        {
            return MakeStatusResult(false, $"{tag} error: {ex.Message}");
        }
    }

    [LispFunction("CadSetup:NetKbEnter")]
    public ResultBuffer? NetKbEnter(ResultBuffer? args)
    {
        ObjectId preId = ObjectId.Null;
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (short)LispDataType.ObjectId && tv.Value is ObjectId oid)
                {
                    preId = oid;
                    break;
                }
            }
        }
        return Run("KB", doc => KbEngine.Enter(doc, preId));
    }

    [LispFunction("CadSetup:NetKbSaveOne")]
    public ResultBuffer? NetKbSaveOne(ResultBuffer? args) => Run("UKB", KbEngine.SaveOne);

    [LispFunction("CadSetup:NetKbDiscardOne")]
    public ResultBuffer? NetKbDiscardOne(ResultBuffer? args) => Run("DKB", KbEngine.DiscardOne);

    [LispFunction("CadSetup:NetKbAdd")]
    public ResultBuffer? NetKbAdd(ResultBuffer? args) => Run("KBADD", doc => KbEngine.AddToWorkSet(doc));

    [LispFunction("CadSetup:NetKbRemove")]
    public ResultBuffer? NetKbRemove(ResultBuffer? args) => Run("KBREM", doc => KbEngine.RemoveFromWorkSet(doc));

    [LispFunction("CadSetup:NetKbSetBase")]
    public ResultBuffer? NetKbSetBase(ResultBuffer? args) => Run("KBB", doc => KbEngine.SetBasePoint(doc));

    [LispFunction("CadSetup:NetKbToggleHide")]
    public ResultBuffer? NetKbToggleHide(ResultBuffer? args) => Run("KBH", doc => KbEngine.ToggleHide(doc));

    [LispFunction("CadSetup:NetKbToggleFade")]
    public ResultBuffer? NetKbToggleFade(ResultBuffer? args) => Run("KBF", doc => KbEngine.ToggleFade(doc));

    [LispFunction("CadSetup:NetKbToggleLock")]
    public ResultBuffer? NetKbToggleLock(ResultBuffer? args) => Run("KBL", doc => KbEngine.ToggleLock(doc));

    [LispFunction("CadSetup:NetKbSaveAll")]
    public ResultBuffer? NetKbSaveAll(ResultBuffer? args)
    {
        var rb = new ResultBuffer();
        try
        {
            Document? doc = CoreApp.DocumentManager.MdiActiveDocument;
            if (doc is null) return null;
            var results = KbEngine.SaveAllInternal(doc);
            if (results.Count == 0) return null;

            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var (ok, msg) in results)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(ok ? new TypedValue((int)LispDataType.T_atom) : new TypedValue((int)LispDataType.Nil));
                rb.Add(new TypedValue((int)LispDataType.Text, msg ?? string.Empty));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            var err = new ResultBuffer();
            err.Add(new TypedValue((int)LispDataType.ListBegin));
            err.Add(new TypedValue((int)LispDataType.ListBegin));
            err.Add(new TypedValue((int)LispDataType.Nil));
            err.Add(new TypedValue((int)LispDataType.Text, $"KB save error: {ex.Message}"));
            err.Add(new TypedValue((int)LispDataType.ListEnd));
            err.Add(new TypedValue((int)LispDataType.ListEnd));
            return err;
        }
    }

    [LispFunction("CadSetup:NetKbHasStack")]
    public ResultBuffer? NetKbHasStack(ResultBuffer? args)
    {
        try
        {
            return KbEngine.TryGetSession(CoreApp.DocumentManager.MdiActiveDocument) is not null
                ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom))
                : null;
        }
        catch { return null; }
    }

    [LispFunction("CadSetup:NetKbStatus")]
    public ResultBuffer? NetKbStatus(ResultBuffer? args)
    {
        try
        {
            var sess = KbEngine.TryGetSession(CoreApp.DocumentManager.MdiActiveDocument);
            if (sess?.TopFrame is not { } top) return null;

            return new ResultBuffer(
                new TypedValue((int)LispDataType.ListBegin),
                new TypedValue((int)LispDataType.Int32, sess.Stack.Count),
                new TypedValue((int)LispDataType.Text, sess.Breadcrumb()),
                new TypedValue((int)LispDataType.Text, top.SpaceName),
                sess.HideRest ? new TypedValue((int)LispDataType.T_atom) : new TypedValue((int)LispDataType.Nil),
                sess.FadeRest ? new TypedValue((int)LispDataType.T_atom) : new TypedValue((int)LispDataType.Nil),
                sess.LockRest ? new TypedValue((int)LispDataType.T_atom) : new TypedValue((int)LispDataType.Nil),
                new TypedValue((int)LispDataType.Int32, top.WorkSetIds.Count),
                new TypedValue((int)LispDataType.ListEnd));
        }
        catch { return null; }
    }
}

#endregion
