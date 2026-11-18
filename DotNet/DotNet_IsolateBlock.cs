#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWPF=true
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_IsolateBlock.cs - SketchUp-Style In-Place Block Edit Engine (IB)
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_IsolateBlock.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API (Legacy IBNET):
//           CadSetup:NetIbEnter, CadSetup:NetIbEnterHandle,
//           CadSetup:NetIbStepOut, CadSetup:NetIbExitAll,
//           CadSetup:NetIbDiscard, CadSetup:NetIbToggleHideRest,
//           CadSetup:NetIbIsActive, CadSetup:NetIbHasFrames,
//           CadSetup:NetIbResumeAfterExternal, CadSetup:NetIbStatus
// LISP API (Primary -REFEDIT IB):
//           CadSetup:NetRefIbEnter, CadSetup:NetRefIbBeforeClose,
//           CadSetup:NetRefIbResolvePending, CadSetup:NetRefIbAfterOpen,
//           CadSetup:NetRefIbAfterCloseOne, CadSetup:NetRefIbAfterDiscard,
//           CadSetup:NetRefIbResumeBedit, CadSetup:NetRefIbPrepareExitAll,
//           CadSetup:NetRefIbPrepareSave, CadSetup:NetRefIbAfterSaveCmd,
//           CadSetup:NetRefIbToggleHideRest, CadSetup:NetRefIbIsHideRest,
//           CadSetup:NetRefIbGetWorkSetSs, CadSetup:NetRefIbHasStack,
//           CadSetup:NetRefIbStatus
// ==========================================================================

using System;
using System.Collections.Generic;
using System.IO;
using System.Linq;
using System.Runtime.InteropServices;
using System.Text;
using Microsoft.Win32;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.Colors;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using DbPolyline = Autodesk.AutoCAD.DatabaseServices.Polyline;

[assembly: ExtensionApplication(typeof(CadSetup.DotNet.IsolateBlockApp))]
[assembly: CommandClass(typeof(CadSetup.DotNet.IsolateBlockCommands))]
[assembly: CommandClass(typeof(CadSetup.DotNet.RefEditIbCommands))]

namespace CadSetup.DotNet;

#region Data Models

internal sealed class OriginEntry
{
    public ObjectId OrigDefId { get; init; }
    public bool IsSplitOrConverted { get; init; }
    public bool IsProxy { get; init; }
    public ObjectId ProxyOrigDefId { get; init; }
    public ObjectId TempProxyBtrId { get; init; }
    public Matrix3d ProxyBaseWorldTransform { get; init; }
}

internal sealed class EditFrame
{
    public ObjectId TargetRefId { get; init; }
    public ObjectId TargetBtrId { get; init; }
    public string BlockName { get; init; } = string.Empty;
    public ObjectId SpaceId { get; init; }
    public Matrix3d WorldTransform { get; init; }
    public Matrix3d InverseTransform { get; init; }
    public ObjectId SentinelId { get; set; }
    public ObjectId UnlockedLayerId { get; set; }

    public HashSet<ObjectId> WorkingIds { get; } = new();
    public List<ObjectId> WorkingOrder { get; } = new();
    public HashSet<ObjectId> ModifiedIds { get; } = new();
    public HashSet<ObjectId> PreservedOrigIds { get; } = new();
    public Dictionary<ObjectId, OriginEntry> OriginMap { get; } = new();
    public Dictionary<ObjectId, List<ObjectId>> OrigToWork { get; } = new();
}

internal sealed class BlockEditSession
{
    public Database Database { get; }
    public Document Document { get; }
    public List<EditFrame> FrameStack { get; } = new();
    public bool SuspendedForExternal { get; set; }
    public bool HideRestOfModel { get; set; }
    public object? SavedTransparencyDisplay { get; set; }

    public bool IsInternalMutation { get; set; }
    public bool IsPickingForIb { get; set; }
    public bool UnauthorizedBackgroundTouched { get; set; }

    // For clean QSAVE / SAVEAS / SAVEASCOPY / CLOSE round-trip
    public List<(ObjectId SpaceId, ObjectId RootRefId, List<ObjectId> NestedOrigIds)>? PendingReopenStack { get; set; }
    public bool PendingRestoreDbmod { get; set; }

    // Transient dashed bounding box drawables currently shown
    public List<Drawable> TransientDrawables { get; } = new();

    public BlockEditSession(Document doc)
    {
        Document = doc;
        Database = doc.Database;
    }

    public EditFrame? ActiveFrame =>
        FrameStack.Count > 0 ? FrameStack[^1] : null;

    public bool IsVisuallyActive =>
        FrameStack.Count > 0 && !SuspendedForExternal && !IsBlockEditorActive() && !IsRefEditActive();

    public HashSet<ObjectId> CollectHiddenRefIds()
    {
        var set = new HashSet<ObjectId>();
        foreach (var f in FrameStack)
        {
            if (!f.TargetRefId.IsNull) set.Add(f.TargetRefId);
        }
        return set;
    }

    public string BuildBreadcrumb()
    {
        return string.Join(" > ", FrameStack.Select(f => f.BlockName));
    }

    internal static bool IsBlockEditorActive()
    {
        try
        {
            object? val = CoreApp.TryGetSystemVariable("BLOCKEDITOR");
            return val is not null && Convert.ToInt32(val) == 1;
        }
        catch { return false; }
    }

    internal static bool IsRefEditActive()
    {
        try
        {
            object? val = CoreApp.TryGetSystemVariable("REFEDITNAME");
            return val is string s && !string.IsNullOrEmpty(s);
        }
        catch { return false; }
    }
}

#endregion

#region Visual & Lock Overrules

internal sealed class IbDrawableOverrule : DrawableOverrule
{
    [ThreadStatic]
    private static int _fadingBlockDepth;

    public override bool IsApplicable(RXObject overruledSubject)
    {
        if (overruledSubject is not Entity ent) return false;
        var db = ent.Database;
        if (db is null) return false;
        return IsolateBlockEngine.TryGetActiveSession(db, out var session) && session.IsVisuallyActive;
    }

    public override int SetAttributes(Drawable drawable, DrawableTraits traits)
    {
        int res = base.SetAttributes(drawable, traits);
        if (drawable is not Entity ent) return res;

        var db = ent.Database;
        if (db is null || !IsolateBlockEngine.TryGetActiveSession(db, out var session) || !session.IsVisuallyActive)
            return res;

        var active = session.ActiveFrame;
        if (active is null) return res;

        if (_fadingBlockDepth > 0 || (ent.BlockId == active.SpaceId && !active.WorkingIds.Contains(ent.ObjectId)))
        {
            traits.Transparency = IsolateBlockEngine.GetFadeTransparency();
        }
        return res;
    }

    public override bool WorldDraw(Drawable drawable, WorldDraw wd)
    {
        if (drawable is not Entity ent)
            return base.WorldDraw(drawable, wd);

        var db = ent.Database;
        if (db is null || !IsolateBlockEngine.TryGetActiveSession(db, out var session) || !session.IsVisuallyActive)
            return base.WorldDraw(drawable, wd);

        var active = session.ActiveFrame;
        if (active is null)
            return base.WorldDraw(drawable, wd);

        // Hide original BlockReferences currently checked out in FrameStack
        if (session.CollectHiddenRefIds().Contains(ent.ObjectId))
            return true;

        bool isSpaceBackground = ent.BlockId == active.SpaceId && !active.WorkingIds.Contains(ent.ObjectId);
        if (isSpaceBackground && session.HideRestOfModel)
            return true;

        if (_fadingBlockDepth > 0 || isSpaceBackground)
        {
            wd.SubEntityTraits.Transparency = IsolateBlockEngine.GetFadeTransparency();
            if (ent is BlockReference)
            {
                _fadingBlockDepth++;
                try
                {
                    return base.WorldDraw(drawable, wd);
                }
                finally
                {
                    _fadingBlockDepth--;
                }
            }
        }

        return base.WorldDraw(drawable, wd);
    }
}

internal sealed class IbOsnapOverrule : OsnapOverrule
{
    public override bool IsApplicable(RXObject overruledSubject)
    {
        if (overruledSubject is not Entity ent) return false;
        var db = ent.Database;
        if (db is null) return false;
        return IsolateBlockEngine.TryGetActiveSession(db, out var session) && session.IsVisuallyActive;
    }

    public override void GetObjectSnapPoints(
        Entity entity, ObjectSnapModes snapMode, IntPtr gsSelectionMark,
        Point3d pickPoint, Point3d lastPoint, Matrix3d viewTransform,
        Point3dCollection snapPoints, IntegerCollection geometryIds)
    {
        if (ShouldSuppressOsnap(entity)) return;
        base.GetObjectSnapPoints(entity, snapMode, gsSelectionMark, pickPoint, lastPoint, viewTransform, snapPoints, geometryIds);
    }

    public override void GetObjectSnapPoints(
        Entity entity, ObjectSnapModes snapMode, IntPtr gsSelectionMark,
        Point3d pickPoint, Point3d lastPoint, Matrix3d viewTransform,
        Point3dCollection snapPoints, IntegerCollection geometryIds, Matrix3d insertionMat)
    {
        if (ShouldSuppressOsnap(entity)) return;
        base.GetObjectSnapPoints(entity, snapMode, gsSelectionMark, pickPoint, lastPoint, viewTransform, snapPoints, geometryIds, insertionMat);
    }

    private static bool ShouldSuppressOsnap(Entity entity)
    {
        var db = entity.Database;
        if (db is null || !IsolateBlockEngine.TryGetActiveSession(db, out var session) || !session.IsVisuallyActive)
            return false;

        if (session.CollectHiddenRefIds().Contains(entity.ObjectId))
            return true;

        var active = session.ActiveFrame;
        if (session.HideRestOfModel && active is not null &&
            entity.BlockId == active.SpaceId && !active.WorkingIds.Contains(entity.ObjectId))
        {
            return true;
        }
        return false;
    }
}

internal sealed class IbHighlightOverrule : HighlightOverrule
{
    public override bool IsApplicable(RXObject overruledSubject)
    {
        if (overruledSubject is not Entity ent) return false;
        var db = ent.Database;
        if (db is null) return false;
        return IsolateBlockEngine.TryGetActiveSession(db, out var session)
               && session.IsVisuallyActive
               && !session.IsPickingForIb;
    }

    public override void Highlight(Entity entity, FullSubentityPath subId, bool highlightAll)
    {
        var db = entity.Database;
        if (db is not null && IsolateBlockEngine.TryGetActiveSession(db, out var session)
            && session.IsVisuallyActive && !session.IsPickingForIb)
        {
            var active = session.ActiveFrame;
            if (active is not null && entity.BlockId == active.SpaceId && !active.WorkingIds.Contains(entity.ObjectId))
                return;
        }
        base.Highlight(entity, subId, highlightAll);
    }
}

#endregion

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

        IsolateBlockEngine.AttachGlobalHooks();
        _ownTeardown = IsolateBlockEngine.DetachGlobalHooks;
        AppDomain.CurrentDomain.SetData(TeardownSlot, _ownTeardown);
    }

    public void Terminate()
    {
        IsolateBlockEngine.DetachGlobalHooks();
        if (ReferenceEquals(AppDomain.CurrentDomain.GetData(TeardownSlot), _ownTeardown))
        {
            AppDomain.CurrentDomain.SetData(TeardownSlot, null);
        }
    }
}

#endregion

#region Entity Affine Transformation Engine

internal static class EntityTransformer
{
    private const double Tol = 1e-6;
    private const string ProxyAppName = "CADSETUP_IB_PROXY";

    internal readonly record struct MatrixKind(
        bool IsSingular,
        bool IsOrtho,
        bool IsUniform,
        bool IsPositiveDet,
        double AvgScale);

    public static MatrixKind Classify(Matrix3d m)
    {
        double det = m.GetDeterminant();
        if (Math.Abs(det) < 1e-12)
            return new MatrixKind(true, false, false, false, 0.0);

        var lin = LinearPart(m);
        var vx = Vector3d.XAxis.TransformBy(lin);
        var vy = Vector3d.YAxis.TransformBy(lin);
        var vz = Vector3d.ZAxis.TransformBy(lin);

        double sx = vx.Length, sy = vy.Length, sz = vz.Length;
        if (sx < 1e-9 || sy < 1e-9 || sz < 1e-9)
            return new MatrixKind(true, false, false, false, 0.0);

        bool orthoXY = Math.Abs(vx.DotProduct(vy)) <= Tol * sx * sy;
        bool orthoXZ = Math.Abs(vx.DotProduct(vz)) <= Tol * sx * sz;
        bool orthoYZ = Math.Abs(vy.DotProduct(vz)) <= Tol * sy * sz;
        bool isOrtho = orthoXY && orthoXZ && orthoYZ;

        bool isUniform = isOrtho
            && Math.Abs(sx - sy) <= Tol * Math.Max(1.0, sx)
            && Math.Abs(sy - sz) <= Tol * Math.Max(1.0, sy);

        return new MatrixKind(false, isOrtho, isUniform, det > 0.0, (sx + sy + sz) / 3.0);
    }

    public static Matrix3d LinearPart(Matrix3d m)
    {
        var arr = m.ToArray();
        arr[3] = 0.0; arr[7] = 0.0; arr[11] = 0.0;
        return new Matrix3d(arr);
    }

    /// <summary>
    /// Transforms <paramref name="src"/> by <paramref name="mat"/> into newly created entity/entities
    /// ready to append into <paramref name="destBtr"/>. Handles uniform, mirrored, non-uniformly
    /// scaled, and sheared matrices without throwing on AutoCAD TransformBy restrictions.
    /// </summary>
    public static List<Entity> CloneAndTransform(
        Entity src,
        Matrix3d mat,
        Transaction tr,
        Database db,
        bool allowProxyCreation,
        out bool exactSingle,
        out OriginEntry? proxyMeta,
        out bool untransformableReadOnly)
    {
        exactSingle = true;
        proxyMeta = null;
        untransformableReadOnly = false;

        var kind = Classify(mat);
        if (kind.IsSingular)
        {
            untransformableReadOnly = true;
            return new List<Entity>();
        }

        // Fast path: Uniform + positive determinant works natively on all AutoCAD entities
        if (kind.IsUniform && kind.IsPositiveDet)
        {
            if (src is Hatch hSrc)
            {
                // Avoid associative loops referencing external ids across block boundaries
                var clone = (Hatch)hSrc.Clone();
                clone.Associative = false;
                if (TryTransformBy(clone, mat))
                    return new List<Entity> { clone };
                clone.Dispose();
            }
            else if (src is BlockReference brSrc && allowProxyCreation)
            {
                var clone = (BlockReference)brSrc.Clone();
                if (TryTransformBy(clone, mat))
                    return new List<Entity> { clone };
                clone.Dispose();
            }
            else
            {
                var clone = (Entity)src.Clone();
                if (TryTransformBy(clone, mat))
                    return new List<Entity> { clone };
                clone.Dispose();
            }
        }

        // Reflection / Non-uniform / Shear safe path
        return TransformNonUniformOrMirror(src, mat, kind, tr, db, allowProxyCreation,
            out exactSingle, out proxyMeta, out untransformableReadOnly);
    }

    private static bool TryTransformBy(Entity ent, Matrix3d mat)
    {
        try
        {
            ent.TransformBy(mat);
            return true;
        }
        catch (Autodesk.AutoCAD.Runtime.Exception)
        {
            return false;
        }
    }

    private static List<Entity> TransformNonUniformOrMirror(
        Entity src,
        Matrix3d mat,
        MatrixKind kind,
        Transaction tr,
        Database db,
        bool allowProxyCreation,
        out bool exactSingle,
        out OriginEntry? proxyMeta,
        out bool untransformableReadOnly)
    {
        exactSingle = true;
        proxyMeta = null;
        untransformableReadOnly = false;
        var lin = LinearPart(mat);

        switch (src)
        {
            case Line line:
            {
                var copy = (Line)line.Clone();
                copy.StartPoint = line.StartPoint.TransformBy(mat);
                copy.EndPoint = line.EndPoint.TransformBy(mat);
                return new List<Entity> { copy };
            }

            case DBPoint pt:
            {
                var copy = (DBPoint)pt.Clone();
                copy.Position = pt.Position.TransformBy(mat);
                return new List<Entity> { copy };
            }

            case Ray ray:
            {
                var copy = (Ray)ray.Clone();
                copy.BasePoint = ray.BasePoint.TransformBy(mat);
                var d = ray.UnitDir.TransformBy(lin);
                if (d.Length > 1e-12) copy.UnitDir = d.GetNormal();
                return new List<Entity> { copy };
            }

            case Xline xline:
            {
                var copy = (Xline)xline.Clone();
                copy.BasePoint = xline.BasePoint.TransformBy(mat);
                var d = xline.UnitDir.TransformBy(lin);
                if (d.Length > 1e-12) copy.UnitDir = d.GetNormal();
                return new List<Entity> { copy };
            }

            case Solid solid:
            {
                var copy = (Solid)solid.Clone();
                for (short i = 0; i < 4; i++)
                    copy.SetPointAt(i, solid.GetPointAt(i).TransformBy(mat));
                return new List<Entity> { copy };
            }

            case Trace trace:
            {
                var copy = (Trace)trace.Clone();
                for (short i = 0; i < 4; i++)
                    copy.SetPointAt(i, trace.GetPointAt(i).TransformBy(mat));
                return new List<Entity> { copy };
            }

            case Face face:
            {
                var copy = (Face)face.Clone();
                for (short i = 0; i < 4; i++)
                    copy.SetVertexAt(i, face.GetVertexAt(i).TransformBy(mat));
                return new List<Entity> { copy };
            }

            case Circle circle:
            {
                var result = TransformConic(
                    circle.Center,
                    circle.Normal,
                    circle.Radius * GetOcsX(circle.Normal),
                    circle.Radius * GetOcsY(circle.Normal),
                    0.0, 2.0 * Math.PI, isClosed: true,
                    mat, lin, circle);
                return new List<Entity> { result };
            }

            case Arc arc:
            {
                var ocsX = GetOcsX(arc.Normal);
                var ocsY = GetOcsY(arc.Normal);
                double end = arc.EndAngle <= arc.StartAngle ? arc.EndAngle + 2.0 * Math.PI : arc.EndAngle;
                var result = TransformConic(
                    arc.Center, arc.Normal,
                    arc.Radius * ocsX, arc.Radius * ocsY,
                    arc.StartAngle, end, isClosed: false,
                    mat, lin, arc);
                return new List<Entity> { result };
            }

            case Ellipse ell:
            {
                double start = ell.StartParam;
                double end = ell.EndParam;
                if (!ell.Closed && end <= start) end += 2.0 * Math.PI;
                var result = TransformConic(
                    ell.Center, ell.Normal,
                    ell.MajorAxis, ell.MinorAxis,
                    start, end, ell.Closed,
                    mat, lin, ell);
                return new List<Entity> { result };
            }

            case DbPolyline pline:
                return TransformPolyline(pline, mat, lin, kind, out exactSingle);

            case Polyline2d pl2d:
            {
                var copy = (Polyline2d)pl2d.Clone();
                if (kind.IsUniform && TryTransformBy(copy, mat))
                    return new List<Entity> { copy };
                copy.Dispose();
                return TransformPolyline2dAs3dOrExploded(pl2d, mat, lin, kind, tr, out exactSingle);
            }

            case Polyline3d pl3d:
                return TransformPolyline3d(pl3d, mat, tr);

            case Spline spline:
                return new List<Entity> { TransformSpline(spline, mat) };

            case Wipeout wipeout:
                return new List<Entity> { TransformWipeout(wipeout, mat, lin) };

            case AttributeDefinition attDef:
                return new List<Entity> { TransformAttDef(attDef, mat, lin, kind, db) };

            case DBText dbText:
                return new List<Entity> { TransformDbText(dbText, mat, lin, kind, db) };

            case MText mText:
                return new List<Entity> { TransformMText(mText, mat, lin, kind) };

            case Hatch hatch:
                return new List<Entity> { TransformHatch(hatch, mat, lin, kind) };

            case BlockReference br:
                return TransformNestedBlockRef(br, mat, tr, db, allowProxyCreation, out exactSingle, out proxyMeta);

            default:
            {
                // Try native TransformBy for uniform mirrors (e.g., Region, Solid3d, Dimension, MLeader)
                var copy = (Entity)src.Clone();
                if (TryTransformBy(copy, mat))
                    return new List<Entity> { copy };
                copy.Dispose();

                // Non-uniform fallback for Dimension: keep uniform-best-fit or read-only
                if (kind.IsUniform)
                {
                    untransformableReadOnly = true;
                    return new List<Entity>();
                }
                untransformableReadOnly = true;
                return new List<Entity>();
            }
        }
    }

    private static Entity TransformConic(
        Point3d center,
        Vector3d normal,
        Vector3d u,
        Vector3d v,
        double tStart,
        double tEnd,
        bool isClosed,
        Matrix3d mat,
        Matrix3d lin,
        Entity styleSource)
    {
        var cNew = center.TransformBy(mat);
        var uP = u.TransformBy(lin);
        var vP = v.TransformBy(lin);

        // Conjugate-axis diagonalization: find theta0 where u'*cos(t) + v'*sin(t) hits extrema
        double a = uP.DotProduct(uP) - vP.DotProduct(vP);
        double b = 2.0 * uP.DotProduct(vP);
        double theta0 = 0.5 * Math.Atan2(b, a);

        double c0 = Math.Cos(theta0), s0 = Math.Sin(theta0);
        var e1 = uP * c0 + vP * s0;
        var e2 = -uP * s0 + vP * c0;

        if (e2.Length > e1.Length)
        {
            theta0 += Math.PI * 0.5;
            c0 = Math.Cos(theta0);
            s0 = Math.Sin(theta0);
            e1 = uP * c0 + vP * s0;
            e2 = -uP * s0 + vP * c0;
        }

        double majorLen = e1.Length;
        double minorLen = e2.Length;
        if (majorLen < 1e-9) majorLen = 1e-9;

        var cross = e1.CrossProduct(e2);
        var newNormal = cross.Length > 1e-12 ? cross.GetNormal() : normal;
        double ratio = Math.Min(1.0, minorLen / majorLen);

        if (1.0 - ratio < 1e-6)
        {
            // Result is circular -> produce Circle or Arc cleanly
            if (isClosed)
            {
                var c = new Circle(cNew, newNormal, majorLen);
                CopyCommonProperties(styleSource, c);
                return c;
            }
            var ocsX = GetOcsX(newNormal);
            double angOff = ocsX.GetAngleTo(e1, newNormal);
            double a1 = NormalizeAngle(tStart - theta0 + angOff);
            double a2 = NormalizeAngle(tEnd - theta0 + angOff);
            if (Math.Abs(a2 - a1) < 1e-9) a2 = a1 + 2.0 * Math.PI;
            var arc = new Arc(cNew, newNormal, majorLen, a1, a2);
            CopyCommonProperties(styleSource, arc);
            return arc;
        }

        double sParam = isClosed ? 0.0 : (tStart - theta0);
        double eParam = isClosed ? 2.0 * Math.PI : (tEnd - theta0);
        if (!isClosed && eParam <= sParam) eParam += 2.0 * Math.PI;

        var ell = new Ellipse(cNew, newNormal, e1, ratio, sParam, eParam);
        CopyCommonProperties(styleSource, ell);
        return ell;
    }

    private static List<Entity> TransformPolyline(
        DbPolyline pl, Matrix3d mat, Matrix3d lin, MatrixKind kind, out bool exactSingle)
    {
        exactSingle = true;
        int n = pl.NumberOfVertices;
        if (n == 0)
            return new List<Entity>();

        if (kind.IsUniform)
        {
            var copy = (DbPolyline)pl.Clone();
            if (TryTransformBy(copy, mat))
                return new List<Entity> { copy };
            copy.Dispose();
        }

        bool hasBulge = false;
        for (int i = 0; i < n; i++)
        {
            if (Math.Abs(pl.GetBulgeAt(i)) > 1e-9) { hasBulge = true; break; }
        }

        if (!hasBulge)
        {
            // Transform all straight vertices in 3D and test coplanarity
            var ptsWcs = new Point3d[n];
            for (int i = 0; i < n; i++)
                ptsWcs[i] = pl.GetPoint3dAt(i).TransformBy(mat);

            var oldX = GetOcsX(pl.Normal).TransformBy(lin);
            var oldY = GetOcsY(pl.Normal).TransformBy(lin);
            var cross = oldX.CrossProduct(oldY);
            var newNormal = cross.Length > 1e-12 ? cross.GetNormal() : pl.Normal;
            var worldToPlane = Matrix3d.WorldToPlane(new Plane(Point3d.Origin, newNormal));

            double elev = ptsWcs[0].TransformBy(worldToPlane).Z;
            bool planar = true;
            for (int i = 1; i < n; i++)
            {
                if (Math.Abs(ptsWcs[i].TransformBy(worldToPlane).Z - elev) > 1e-4)
                {
                    planar = false;
                    break;
                }
            }

            if (planar)
            {
                var copy = new DbPolyline(n);
                CopyCommonProperties(pl, copy);
                copy.Normal = newNormal;
                copy.Elevation = elev;
                copy.Closed = pl.Closed;
                copy.Plinegen = pl.Plinegen;
                for (int i = 0; i < n; i++)
                {
                    var p2 = ptsWcs[i].TransformBy(worldToPlane);
                    double sw = pl.GetStartWidthAt(i) * kind.AvgScale;
                    double ew = pl.GetEndWidthAt(i) * kind.AvgScale;
                    copy.AddVertexAt(i, new Point2d(p2.X, p2.Y), 0.0, sw, ew);
                }
                return new List<Entity> { copy };
            }

            // Out-of-plane shear -> Polyline3d
            var p3d = new Polyline3d(Poly3dType.SimplePoly, new Point3dCollection(ptsWcs), pl.Closed);
            CopyCommonProperties(pl, p3d);
            return new List<Entity> { p3d };
        }

        // Bulged polyline under non-uniform scale: explode temporary clone into Line + Arc -> Elliptical arcs
        exactSingle = false;
        var exploded = new DBObjectCollection();
        pl.Explode(exploded);
        var outList = new List<Entity>();
        foreach (DBObject obj in exploded)
        {
            if (obj is Entity subEnt)
            {
                var subRes = TransformNonUniformOrMirror(subEnt, mat, kind, null!, null!, false,
                    out _, out _, out _);
                outList.AddRange(subRes);
            }
            obj.Dispose();
        }
        return outList;
    }

    private static List<Entity> TransformPolyline2dAs3dOrExploded(
        Polyline2d pl2d, Matrix3d mat, Matrix3d lin, MatrixKind kind, Transaction tr, out bool exactSingle)
    {
        exactSingle = false;
        var exploded = new DBObjectCollection();
        pl2d.Explode(exploded);
        var outList = new List<Entity>();
        foreach (DBObject obj in exploded)
        {
            if (obj is Entity subEnt)
            {
                var subRes = TransformNonUniformOrMirror(subEnt, mat, kind, tr, null!, false,
                    out _, out _, out _);
                outList.AddRange(subRes);
            }
            obj.Dispose();
        }
        return outList;
    }

    private static List<Entity> TransformPolyline3d(Polyline3d pl3d, Matrix3d mat, Transaction tr)
    {
        var pts = new Point3dCollection();
        foreach (ObjectId vId in pl3d)
        {
            if (tr.GetObject(vId, OpenMode.ForRead) is PolylineVertex3d v)
                pts.Add(v.Position.TransformBy(mat));
        }
        var copy = new Polyline3d(pl3d.PolyType, pts, pl3d.Closed);
        CopyCommonProperties(pl3d, copy);
        return new List<Entity> { copy };
    }

    private static Spline TransformSpline(Spline sp, Matrix3d mat)
    {
        var nurbs = sp.NurbsData;
        var ctrlPts = new Point3dCollection();
        foreach (Point3d p in nurbs.GetControlPoints())
            ctrlPts.Add(p.TransformBy(mat));

        var weights = new DoubleCollection();
        foreach (double w in nurbs.GetWeights())
            weights.Add(w);

        var knots = new DoubleCollection();
        foreach (double k in nurbs.GetKnots())
            knots.Add(k);

        var res = new Spline(
            nurbs.Degree,
            nurbs.Rational,
            nurbs.Closed,
            nurbs.Periodic,
            ctrlPts,
            knots,
            weights,
            nurbs.ControlPointTolerance,
            nurbs.KnotTolerance);
        CopyCommonProperties(sp, res);
        return res;
    }

    private static Wipeout TransformWipeout(Wipeout wp, Matrix3d mat, Matrix3d lin)
    {
        var copy = (Wipeout)wp.Clone();
        if (TryTransformBy(copy, mat))
            return copy;
        copy.Dispose();

        // Transform boundary points manually via Orientation + GetVertices
        var verts2d = wp.GetVertices();
        var cs = wp.Orientation;
        var newOrigin = cs.Origin.TransformBy(mat);
        var newX = cs.Xaxis.TransformBy(lin);
        var newY = cs.Yaxis.TransformBy(lin);
        var cross = newX.CrossProduct(newY);
        var newNormal = cross.Length > 1e-12 ? cross.GetNormal() : Vector3d.ZAxis;
        var worldToPlane = Matrix3d.WorldToPlane(new Plane(Point3d.Origin, newNormal));
        var ptMap = wp.PixelToModelTransform;

        var polyPts = new Point2dCollection();
        foreach (Point2d px in verts2d)
        {
            var pWcs = new Point3d(px.X, px.Y, 0.0).TransformBy(ptMap).TransformBy(mat);
            var pOcs = pWcs.TransformBy(worldToPlane);
            polyPts.Add(new Point2d(pOcs.X, pOcs.Y));
        }

        var res = new Wipeout();
        CopyCommonProperties(wp, res);
        if (polyPts.Count >= 3)
            res.SetFrom(polyPts, newNormal);
        return res;
    }

    private static DBText TransformDbText(DBText txt, Matrix3d mat, Matrix3d lin, MatrixKind kind, Database? db)
    {
        var copy = (DBText)txt.Clone();
        if (kind.IsUniform && TryTransformBy(copy, mat))
            return copy;

        ComputeTransformedTextFrame(txt.Normal, txt.Rotation, mat, lin,
            out var newNormal, out double newRot, out double sx, out double sy);

        copy.Normal = newNormal;
        copy.Rotation = newRot;
        if (sy > 1e-9) copy.Height = txt.Height * sy;
        if (sx > 1e-9 && sy > 1e-9) copy.WidthFactor = txt.WidthFactor * (sx / sy);
        copy.Position = txt.Position.TransformBy(mat);
        if (!txt.IsDefaultAlignment)
        {
            copy.AlignmentPoint = txt.AlignmentPoint.TransformBy(mat);
            if (db is not null) copy.AdjustAlignment(db);
        }
        return copy;
    }

    private static AttributeDefinition TransformAttDef(AttributeDefinition att, Matrix3d mat, Matrix3d lin, MatrixKind kind, Database? db)
    {
        var copy = (AttributeDefinition)att.Clone();
        if (kind.IsUniform && TryTransformBy(copy, mat))
            return copy;

        ComputeTransformedTextFrame(att.Normal, att.Rotation, mat, lin,
            out var newNormal, out double newRot, out double sx, out double sy);

        copy.Normal = newNormal;
        copy.Rotation = newRot;
        if (sy > 1e-9) copy.Height = att.Height * sy;
        if (sx > 1e-9 && sy > 1e-9) copy.WidthFactor = att.WidthFactor * (sx / sy);
        copy.Position = att.Position.TransformBy(mat);
        if (!att.IsDefaultAlignment)
        {
            copy.AlignmentPoint = att.AlignmentPoint.TransformBy(mat);
            if (db is not null) copy.AdjustAlignment(db);
        }
        return copy;
    }

    private static AttributeReference TransformAttRef(AttributeReference ar, Matrix3d mat, Database? db)
    {
        var lin = LinearPart(mat);
        var kind = Classify(mat);
        var copy = (AttributeReference)ar.Clone();
        if (kind.IsUniform && TryTransformBy(copy, mat))
            return copy;

        ComputeTransformedTextFrame(ar.Normal, ar.Rotation, mat, lin,
            out var newNormal, out double newRot, out double sx, out double sy);

        copy.Normal = newNormal;
        copy.Rotation = newRot;
        if (sy > 1e-9) copy.Height = ar.Height * sy;
        if (sx > 1e-9 && sy > 1e-9) copy.WidthFactor = ar.WidthFactor * (sx / sy);
        copy.Position = ar.Position.TransformBy(mat);
        if (!ar.IsDefaultAlignment)
        {
            copy.AlignmentPoint = ar.AlignmentPoint.TransformBy(mat);
            if (db is not null) copy.AdjustAlignment(db);
        }
        return copy;
    }

    private static void ComputeTransformedTextFrame(
        Vector3d normal, double rotation, Matrix3d mat, Matrix3d lin,
        out Vector3d newNormal, out double newRotation, out double sx, out double sy)
    {
        var oldX = GetOcsX(normal);
        var oldY = GetOcsY(normal);
        var dirX = (Math.Cos(rotation) * oldX + Math.Sin(rotation) * oldY).TransformBy(lin);
        var dirY = (-Math.Sin(rotation) * oldX + Math.Cos(rotation) * oldY).TransformBy(lin);

        sx = dirX.Length;
        sy = dirY.Length;
        var cross = dirX.CrossProduct(dirY);
        newNormal = cross.Length > 1e-12 ? cross.GetNormal() : normal;
        var worldToPlane = Matrix3d.WorldToPlane(new Plane(Point3d.Origin, newNormal));
        var dirXOcs = dirX.TransformBy(worldToPlane);
        newRotation = Math.Atan2(dirXOcs.Y, dirXOcs.X);
    }

    private static MText TransformMText(MText mt, Matrix3d mat, Matrix3d lin, MatrixKind kind)
    {
        var copy = (MText)mt.Clone();
        if (kind.IsUniform && TryTransformBy(copy, mat))
            return copy;

        var dirX = mt.Direction;
        var dirY = mt.Normal.CrossProduct(dirX);
        if (dirY.Length < 1e-9) dirY = Vector3d.YAxis;

        var newX = dirX.TransformBy(lin);
        var newY = dirY.TransformBy(lin);
        double sx = newX.Length;
        double sy = newY.Length;
        var cross = newX.CrossProduct(newY);
        var newNormal = cross.Length > 1e-12 ? cross.GetNormal() : mt.Normal;

        copy.Location = mt.Location.TransformBy(mat);
        copy.Normal = newNormal;
        if (newX.Length > 1e-12) copy.Direction = newX.GetNormal();
        if (sy > 1e-9) copy.TextHeight = mt.TextHeight * sy;
        if (mt.Width > 0.0 && sx > 1e-9) copy.Width = mt.Width * sx;
        return copy;
    }

    private static Hatch TransformHatch(Hatch h, Matrix3d mat, Matrix3d lin, MatrixKind kind)
    {
        var copy = (Hatch)h.Clone();
        copy.Associative = false;
        if (kind.IsUniform && TryTransformBy(copy, mat))
            return copy;
        copy.Dispose();

        // Build transformed Hatch manually
        var oldOcsToWcs = Matrix3d.PlaneToWorld(h.Normal);
        var oldOriginWcs = new Point3d(0.0, 0.0, h.Elevation).TransformBy(oldOcsToWcs);
        var oldX = GetOcsX(h.Normal).TransformBy(lin);
        var oldY = GetOcsY(h.Normal).TransformBy(lin);
        var cross = oldX.CrossProduct(oldY);
        var newNormal = cross.Length > 1e-12 ? cross.GetNormal() : h.Normal;
        var newWcsToOcs = Matrix3d.WorldToPlane(new Plane(Point3d.Origin, newNormal));

        var newOriginOcs = oldOriginWcs.TransformBy(mat).TransformBy(newWcsToOcs);
        double newElev = newOriginOcs.Z;

        // 2D OCS -> 2D OCS transform helper
        Point2d MapPt2d(Point2d p)
        {
            var pW = new Point3d(p.X, p.Y, h.Elevation).TransformBy(oldOcsToWcs);
            var pNew = pW.TransformBy(mat).TransformBy(newWcsToOcs);
            return new Point2d(pNew.X, pNew.Y);
        }
        Vector2d MapVec2d(Vector2d v)
        {
            var vW = new Vector3d(v.X, v.Y, 0.0).TransformBy(oldOcsToWcs);
            var vNew = vW.TransformBy(lin).TransformBy(newWcsToOcs);
            return new Vector2d(vNew.X, vNew.Y);
        }

        var nh = new Hatch();
        CopyCommonProperties(h, nh);
        nh.Normal = newNormal;
        nh.Elevation = newElev;
        nh.Associative = false;
        nh.HatchStyle = h.HatchStyle;

        if (h.IsGradient)
        {
            nh.HatchObjectType = HatchObjectType.GradientObject;
            nh.SetGradient(h.GradientType, h.GradientName);
            nh.SetGradientColors(h.GetGradientColors());
            nh.GradientAngle = h.GradientAngle + Math.Atan2(oldX.TransformBy(newWcsToOcs).Y, oldX.TransformBy(newWcsToOcs).X);
        }
        else
        {
            nh.SetHatchPattern(h.PatternType, h.PatternName);
            if (h.PatternType != HatchPatternType.PreDefined || !string.Equals(h.PatternName, "SOLID", StringComparison.OrdinalIgnoreCase))
            {
                nh.PatternScale = Math.Max(1e-6, h.PatternScale * kind.AvgScale);
                var xProj = oldX.TransformBy(newWcsToOcs);
                nh.PatternAngle = h.PatternAngle + Math.Atan2(xProj.Y, xProj.X);
            }
        }

        int loopCount = h.NumberOfLoops;
        for (int i = 0; i < loopCount; i++)
        {
            var loop = h.GetLoopAt(i);
            if (loop.IsPolyline)
            {
                var bvs = loop.Polyline;
                bool hasBulge = false;
                for (int j = 0; j < bvs.Count; j++)
                {
                    if (Math.Abs(bvs[j].Bulge) > 1e-9) { hasBulge = true; break; }
                }

                if (!hasBulge)
                {
                    var pts = new Point2dCollection();
                    var bulges = new DoubleCollection();
                    for (int j = 0; j < bvs.Count; j++)
                    {
                        pts.Add(MapPt2d(bvs[j].Vertex));
                        bulges.Add(0.0);
                    }
                    nh.AppendLoop(loop.LoopType, pts, bulges);
                }
                else
                {
                    var edges = new Curve2dCollection();
                    var edgeTypes = new IntegerCollection();
                    int cnt = bvs.Count;
                    for (int j = 0; j < cnt; j++)
                    {
                        var a = bvs[j];
                        var bPt = bvs[(j + 1) % cnt];
                        if (Math.Abs(a.Bulge) <= 1e-9)
                        {
                            var seg = new LineSegment2d(MapPt2d(a.Vertex), MapPt2d(bPt.Vertex));
                            edges.Add(seg);
                            edgeTypes.Add(MapEdgeType(seg));
                        }
                        else
                        {
                            var ca = new CircularArc2d(a.Vertex, bPt.Vertex, a.Bulge, false);
                            var tc = TransformCurve2d(ca, MapPt2d, MapVec2d);
                            edges.Add(tc);
                            edgeTypes.Add(MapEdgeType(tc));
                        }
                    }
                    nh.AppendLoop(loop.LoopType, edges, edgeTypes);
                }
            }
            else
            {
                var edges = new Curve2dCollection();
                var edgeTypes = new IntegerCollection();
                foreach (Curve2d c in loop.Curves)
                {
                    var tc = TransformCurve2d(c, MapPt2d, MapVec2d);
                    edges.Add(tc);
                    edgeTypes.Add(MapEdgeType(tc));
                }
                nh.AppendLoop(loop.LoopType, edges, edgeTypes);
            }
        }

        try { nh.EvaluateHatch(true); } catch { /* ignore degenerate preview hatch */ }
        return nh;
    }

    private static int MapEdgeType(Curve2d c) => c switch
    {
        LineSegment2d => (int)HatchEdgeType.Line,
        CircularArc2d => (int)HatchEdgeType.CircularArc,
        EllipticalArc2d => (int)HatchEdgeType.EllipticalArc,
        _ => (int)HatchEdgeType.Spline
    };

    private static Curve2d TransformCurve2d(Curve2d c, Func<Point2d, Point2d> mapPt, Func<Vector2d, Vector2d> mapVec)
    {
        switch (c)
        {
            case LineSegment2d ls:
                return new LineSegment2d(mapPt(ls.StartPoint), mapPt(ls.EndPoint));

            case CircularArc2d ca:
            {
                var u = ca.ReferenceVector * ca.Radius;
                var v = (ca.IsClockWise ? -1.0 : 1.0) * new Vector2d(-u.Y, u.X);
                return TransformConic2d(ca.Center, u, v, ca.StartAngle, ca.EndAngle, mapPt, mapVec);
            }

            case EllipticalArc2d ea:
            {
                var u = ea.MajorAxis * ea.MajorRadius;
                var v = ea.MinorAxis * ea.MinorRadius * (ea.IsClockWise ? -1.0 : 1.0);
                return TransformConic2d(ea.Center, u, v, ea.StartAngle, ea.EndAngle, mapPt, mapVec);
            }

            case NurbCurve2d nc:
            {
                var def = nc.DefinitionData;
                var pts = new Point2dCollection();
                foreach (Point2d p in def.ControlPoints) pts.Add(mapPt(p));
                var knots = new KnotCollection();
                foreach (double k in def.Knots) knots.Add(k);
                var weights = new DoubleCollection();
                foreach (double w in def.Weights) weights.Add(w);
                return weights.Count == pts.Count
                    ? new NurbCurve2d(def.Degree, knots, pts, weights, def.Periodic)
                    : new NurbCurve2d(def.Degree, knots, pts, def.Periodic);
            }

            default:
                return (Curve2d)c.Clone();
        }
    }

    private static Curve2d TransformConic2d(
        Point2d center, Vector2d u, Vector2d v, double tStart, double tEnd,
        Func<Point2d, Point2d> mapPt, Func<Vector2d, Vector2d> mapVec)
    {
        var cNew = mapPt(center);
        var uP = mapVec(u);
        var vP = mapVec(v);

        double a = uP.DotProduct(uP) - vP.DotProduct(vP);
        double b = 2.0 * uP.DotProduct(vP);
        double theta0 = 0.5 * Math.Atan2(b, a);
        double c0 = Math.Cos(theta0), s0 = Math.Sin(theta0);
        var e1 = uP * c0 + vP * s0;
        var e2 = -uP * s0 + vP * c0;
        if (e2.Length > e1.Length)
        {
            theta0 += Math.PI * 0.5;
            c0 = Math.Cos(theta0); s0 = Math.Sin(theta0);
            e1 = uP * c0 + vP * s0;
            e2 = -uP * s0 + vP * c0;
        }

        double majorLen = Math.Max(1e-9, e1.Length);
        double minorLen = Math.Max(1e-9, e2.Length);
        double crossZ = e1.X * e2.Y - e1.Y * e2.X;
        bool flipped = crossZ < 0.0;
        var majDir = e1 / majorLen;
        var minDir = (flipped ? -e2 : e2) / minorLen;

        double sAng = flipped ? -(tEnd - theta0) : (tStart - theta0);
        double eAng = flipped ? -(tStart - theta0) : (tEnd - theta0);
        if (eAng <= sAng) eAng += 2.0 * Math.PI;

        if (Math.Abs(majorLen - minorLen) < 1e-6 * majorLen)
        {
            return new CircularArc2d(cNew, majorLen, sAng, eAng, majDir, false);
        }
        return new EllipticalArc2d(cNew, majDir, minDir, majorLen, minorLen, sAng, eAng);
    }

    private static List<Entity> TransformNestedBlockRef(
        BlockReference br,
        Matrix3d mat,
        Transaction tr,
        Database db,
        bool allowProxyCreation,
        out bool exactSingle,
        out OriginEntry? proxyMeta)
    {
        exactSingle = true;
        proxyMeta = null;

        var combined = mat * br.BlockTransform;
        var btr = (BlockTableRecord)tr.GetObject(br.BlockTableRecord, OpenMode.ForRead);
        double uf = Math.Abs(br.UnitFactor) < 1e-12 ? 1.0 : br.UnitFactor;

        if (TryDecomposeBlockTransform(combined, btr.Origin, uf, out var pos, out var normal, out var rot, out var scale))
        {
            BlockReference newRef;
            if (br is MInsertBlock mi)
            {
                newRef = new MInsertBlock(pos, br.BlockTableRecord, mi.Columns, mi.Rows, mi.ColumnSpacing, mi.RowSpacing)
                {
                    Normal = normal,
                    Rotation = rot,
                    ScaleFactors = scale
                };
            }
            else
            {
                newRef = new BlockReference(pos, br.BlockTableRecord)
                {
                    Normal = normal,
                    Rotation = rot,
                    ScaleFactors = scale
                };
            }
            CopyCommonProperties(br, newRef);

            // Preserve dynamic block properties if uniform
            if (br.IsDynamicBlock && Math.Abs(Math.Abs(scale.X) - Math.Abs(scale.Y)) < 1e-5)
            {
                CopyDynamicProperties(br, newRef);
            }

            // Clone attributes transformed into working space
            foreach (ObjectId attId in br.AttributeCollection)
            {
                if (tr.GetObject(attId, OpenMode.ForRead) is AttributeReference ar)
                {
                    var clonedAr = TransformAttRef(ar, mat, db);
                    newRef.AttributeCollection.AppendAttribute(clonedAr);
                    tr.AddNewlyCreatedDBObject(clonedAr, true);
                }
            }
            return new List<Entity> { newRef };
        }

        // Combined transform has SHEAR (e.g., rotated nested block inside non-uniformly scaled parent).
        // Create a temporary proxy BlockTableRecord displaying exact sheared geometry while retaining original def link.
        if (!allowProxyCreation || db is null || tr is null)
        {
            exactSingle = false;
            return new List<Entity>();
        }

        var proxyBtrId = CreateShearedProxyBtr(btr, br.BlockTransform, mat, tr, db);
        var proxyRef = new BlockReference(Point3d.Origin, proxyBtrId);
        CopyCommonProperties(br, proxyRef);
        TagProxyXData(proxyRef, tr, db, br.BlockTableRecord);

        proxyMeta = new OriginEntry
        {
            OrigDefId = br.ObjectId,
            IsProxy = true,
            ProxyOrigDefId = br.BlockTableRecord,
            TempProxyBtrId = proxyBtrId,
            ProxyBaseWorldTransform = combined
        };
        return new List<Entity> { proxyRef };
    }

    private static ObjectId CreateShearedProxyBtr(
        BlockTableRecord srcBtr, Matrix3d childLocalMat, Matrix3d parentMat, Transaction tr, Database db)
    {
        var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForWrite);
        string name = "*IB_PROXY_" + Guid.NewGuid().ToString("N")[..8];
        var proxyBtr = new BlockTableRecord { Name = name, Origin = Point3d.Origin };
        var proxyBtrId = bt.Add(proxyBtr);
        tr.AddNewlyCreatedDBObject(proxyBtr, true);

        PopulateShearedProxyBtr(srcBtr, proxyBtr, parentMat * childLocalMat, tr, db);
        return proxyBtrId;
    }

    internal static void PopulateShearedProxyBtr(
        BlockTableRecord srcBtr, BlockTableRecord proxyBtr, Matrix3d combined, Transaction tr, Database db)
    {
        foreach (ObjectId subId in srcBtr)
        {
            if (tr.GetObject(subId, OpenMode.ForRead) is Entity subEnt && subEnt is not AttributeDefinition)
            {
                var cloned = CloneAndTransform(subEnt, combined, tr, db, allowProxyCreation: true,
                    out _, out _, out _);
                foreach (var c in cloned)
                {
                    proxyBtr.AppendEntity(c);
                    tr.AddNewlyCreatedDBObject(c, true);
                }
            }
        }
    }

    private static void TagProxyXData(Entity ent, Transaction tr, Database db, ObjectId origBtrId)
    {
        var rat = (RegAppTable)tr.GetObject(db.RegAppTableId, OpenMode.ForRead);
        if (!rat.Has(ProxyAppName))
        {
            rat.UpgradeOpen();
            var rec = new RegAppTableRecord { Name = ProxyAppName };
            rat.Add(rec);
            tr.AddNewlyCreatedDBObject(rec, true);
        }
        ent.XData = new ResultBuffer(
            new TypedValue((int)DxfCode.ExtendedDataRegAppName, ProxyAppName),
            new TypedValue((int)DxfCode.ExtendedDataHandle, origBtrId.Handle.ToString()));
    }

    public static bool TryDecomposeBlockTransform(
        Matrix3d combined,
        Point3d btrOrigin,
        double unitFactor,
        out Point3d pos,
        out Vector3d normal,
        out double rotation,
        out Scale3d scaleFactors)
    {
        pos = btrOrigin.TransformBy(combined);
        var lin = LinearPart(combined);
        var ex = Vector3d.XAxis.TransformBy(lin);
        var ey = Vector3d.YAxis.TransformBy(lin);
        var ez = Vector3d.ZAxis.TransformBy(lin);

        double lx = ex.Length, ly = ey.Length, lz = ez.Length;
        if (lx < 1e-9 || ly < 1e-9 || lz < 1e-9)
        {
            normal = Vector3d.ZAxis;
            rotation = 0.0;
            scaleFactors = new Scale3d(1.0);
            return false;
        }

        // Check orthogonality (zero shear)
        if (Math.Abs(ex.DotProduct(ey)) > 1e-4 * lx * ly ||
            Math.Abs(ex.DotProduct(ez)) > 1e-4 * lx * lz ||
            Math.Abs(ey.DotProduct(ez)) > 1e-4 * ly * lz)
        {
            normal = Vector3d.ZAxis;
            rotation = 0.0;
            scaleFactors = new Scale3d(1.0);
            return false;
        }

        normal = ez.GetNormal();
        var w2p = Matrix3d.WorldToPlane(new Plane(Point3d.Origin, normal));
        var ex2d = ex.TransformBy(w2p);
        var ey2d = ey.TransformBy(w2p);
        double det2d = ex2d.X * ey2d.Y - ex2d.Y * ey2d.X;

        double sx = lx / unitFactor;
        double sy = ly / unitFactor;
        double sz = lz / unitFactor;

        if (det2d < 0.0)
        {
            sx = -sx;
            rotation = Math.Atan2(-ex2d.Y, -ex2d.X);
        }
        else
        {
            rotation = Math.Atan2(ex2d.Y, ex2d.X);
        }

        scaleFactors = new Scale3d(sx, sy, sz);
        return true;
    }

    private static void CopyDynamicProperties(BlockReference src, BlockReference dst)
    {
        try
        {
            var srcProps = src.DynamicBlockReferencePropertyCollection;
            var dstProps = dst.DynamicBlockReferencePropertyCollection;
            if (srcProps is null || dstProps is null) return;

            var map = new Dictionary<string, object>(StringComparer.OrdinalIgnoreCase);
            foreach (DynamicBlockReferenceProperty p in srcProps)
            {
                if (!p.ReadOnly) map[p.PropertyName] = p.Value;
            }
            foreach (DynamicBlockReferenceProperty p in dstProps)
            {
                if (!p.ReadOnly && map.TryGetValue(p.PropertyName, out var val))
                {
                    try { p.Value = val; } catch { /* ignore incompatible value */ }
                }
            }
        }
        catch { /* ignore dynamic property errors */ }
    }

    public static void CopyCommonProperties(Entity src, Entity dst)
    {
        dst.LayerId = src.LayerId;
        dst.Color = src.Color;
        dst.LinetypeId = src.LinetypeId;
        dst.LinetypeScale = src.LinetypeScale;
        dst.LineWeight = src.LineWeight;
        dst.Transparency = src.Transparency;
        dst.Visible = src.Visible;
        try { dst.PlotStyleNameId = src.PlotStyleNameId; } catch { }
        try { if (src.XData is not null) dst.XData = src.XData; } catch { }
    }

    private static Vector3d GetOcsX(Vector3d normal)
    {
        var cs = Matrix3d.PlaneToWorld(normal).CoordinateSystem3d;
        return cs.Xaxis;
    }

    private static Vector3d GetOcsY(Vector3d normal)
    {
        var cs = Matrix3d.PlaneToWorld(normal).CoordinateSystem3d;
        return cs.Yaxis;
    }

    private static double NormalizeAngle(double a)
    {
        const double twoPi = 2.0 * Math.PI;
        a %= twoPi;
        return a < 0.0 ? a + twoPi : a;
    }
}

#endregion

#region Core Isolate Block Engine

internal static class IsolateBlockEngine
{
    private const string SentinelDictName = "CADSETUP_IB_SENTINELS";

    private static readonly Dictionary<Database, BlockEditSession> _sessions = new();
    private static readonly HashSet<Document> _hookedDocs = new();

    private static IbDrawableOverrule? _drawableOverrule;
    private static IbOsnapOverrule? _osnapOverrule;
    private static IbHighlightOverrule? _highlightOverrule;
    private static bool _overrulesInstalled;
    private static bool _globalHooksAttached;

    private const int WM_KEYDOWN = 0x0100;
    private const int WM_LBUTTONUP = 0x0202;
    private const int WM_LBUTTONDBLCLK = 0x0203;
    private const int VK_SHIFT = 0x10;
    private const int VK_CONTROL = 0x11;
    private const int VK_MENU = 0x12;
    private const int VK_S = 0x53;

    [DllImport("user32.dll")]
    private static extern bool IsChild(IntPtr hWndParent, IntPtr hWnd);

    [DllImport("user32.dll")]
    private static extern short GetKeyState(int nVirtKey);

    [DllImport("user32.dll", CharSet = CharSet.Unicode)]
    private static extern int GetClassName(IntPtr hWnd, StringBuilder lpClassName, int nMaxCount);

    private static bool _dblClkExitArmed;
    private static bool _dblClkExecuteOnIdle;
    private static long _dblClkArmTickMs;
    private static Document? _dblClkDoc;
    private static System.Drawing.Point _dblClkClientPt;
    private static int _dblClkViewportNum;

    private static readonly HashSet<string> SaveCommands = new(StringComparer.OrdinalIgnoreCase)
    {
        "QSAVE", "SAVE", "SAVEAS", "SAVEASCOPY", "WBLOCK", "EXPORT", "ETRANSMIT", "DXFOUT",
        "PURGE", "-PURGE", "AUDIT"
    };

    private static readonly HashSet<string> CloseCommands = new(StringComparer.OrdinalIgnoreCase)
    {
        "CLOSE", "CLOSEALL", "QUIT", "EXIT"
    };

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
        RefEditIbEngine.ClearAllSessions();
        UninstallOverrules();
        _globalHooksAttached = false;
    }

    public static void EnsureDocumentAttached(Document doc) => AttachDocument(doc);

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
        RefEditIbEngine.RemoveDocumentSession(e.Document.Database);
        if (_sessions.TryGetValue(e.Document.Database, out var sess))
        {
            ClearTransientBox(sess);
            sess.FrameStack.Clear();
            _sessions.Remove(e.Document.Database);
            SyncOverrulesActiveState();
        }
        DetachDocument(e.Document);
    }

    private static void AttachDocument(Document doc)
    {
        if (doc is null || _hookedDocs.Contains(doc)) return;
        _hookedDocs.Add(doc);

        var db = doc.Database;
        doc.CommandWillStart += OnCommandWillStart;
        doc.CommandEnded += OnCommandFinished;
        doc.CommandCancelled += OnCommandFinished;
        doc.CommandFailed += OnCommandFinished;
        doc.BeginDocumentClose += OnBeginDocumentClose;
        doc.CloseAborted += OnCloseAborted;
        doc.Editor.SelectionAdded += OnSelectionAdded;

        db.ObjectAppended += OnObjectAppended;
        db.ObjectUnappended += OnObjectUnappended;
        db.ObjectReappended += OnObjectReappended;
        db.ObjectModified += OnObjectModified;
        db.ObjectErased += OnObjectErased;
    }

    private static void DetachDocument(Document doc)
    {
        if (doc is null || !_hookedDocs.Remove(doc)) return;

        doc.CommandWillStart -= OnCommandWillStart;
        doc.CommandEnded -= OnCommandFinished;
        doc.CommandCancelled -= OnCommandFinished;
        doc.CommandFailed -= OnCommandFinished;
        doc.BeginDocumentClose -= OnBeginDocumentClose;
        doc.CloseAborted -= OnCloseAborted;
        try { doc.Editor.SelectionAdded -= OnSelectionAdded; } catch { }

        var db = doc.Database;
        if (db is not null)
        {
            db.ObjectAppended -= OnObjectAppended;
            db.ObjectUnappended -= OnObjectUnappended;
            db.ObjectReappended -= OnObjectReappended;
            db.ObjectModified -= OnObjectModified;
            db.ObjectErased -= OnObjectErased;
        }
    }

    public static BlockEditSession GetOrCreateSession(Document doc)
    {
        AttachDocument(doc);
        if (!_sessions.TryGetValue(doc.Database, out var sess))
        {
            sess = new BlockEditSession(doc);
            _sessions[doc.Database] = sess;
        }
        return sess;
    }

    public static bool TryGetAnySession(Database db, out BlockEditSession session)
    {
        return _sessions.TryGetValue(db, out session!);
    }

    public static bool TryGetActiveSession(Database db, out BlockEditSession session)
    {
        if (_sessions.TryGetValue(db, out session!) && session.FrameStack.Count > 0)
            return true;
        session = null!;
        return false;
    }

    public static bool ClearPendingIfSuspended(Database db)
    {
        if (_sessions.TryGetValue(db, out var sess) && (sess.SuspendedForExternal || sess.PendingReopenStack is not null))
        {
            sess.PendingReopenStack = null;
            sess.SuspendedForExternal = false;
            SyncOverrulesActiveState();
            return true;
        }
        return false;
    }

    public static Transparency GetFadeTransparency()
    {
        int fade = 65;
        try
        {
            object? xfade = CoreApp.TryGetSystemVariable("XFADECTL");
            if (xfade is not null)
            {
                int val = Convert.ToInt32(xfade);
                if (val > 0) fade = Math.Clamp(val, 25, 85);
            }
        }
        catch { }

        byte alpha = (byte)Math.Clamp((int)Math.Round(255.0 * (100 - fade) / 100.0), 25, 190);
        return new Transparency(alpha);
    }

    private static void SyncOverrulesActiveState()
    {
        bool anyActive = _sessions.Values.Any(s => s.IsVisuallyActive);
        if (anyActive && !_overrulesInstalled)
        {
            _drawableOverrule = new IbDrawableOverrule();
            _osnapOverrule = new IbOsnapOverrule();
            _highlightOverrule = new IbHighlightOverrule();
            var entClass = RXObject.GetClass(typeof(Entity));
            Overrule.AddOverrule(entClass, _drawableOverrule, true);
            Overrule.AddOverrule(entClass, _osnapOverrule, true);
            Overrule.AddOverrule(entClass, _highlightOverrule, true);
            Overrule.Overruling = true;
            _overrulesInstalled = true;
        }
        else if (!anyActive && _overrulesInstalled)
        {
            UninstallOverrules();
        }
    }

    private static void UninstallOverrules()
    {
        if (!_overrulesInstalled) return;
        var entClass = RXObject.GetClass(typeof(Entity));
        if (_drawableOverrule is not null)
        {
            Overrule.RemoveOverrule(entClass, _drawableOverrule);
            _drawableOverrule.Dispose();
            _drawableOverrule = null;
        }
        if (_osnapOverrule is not null)
        {
            Overrule.RemoveOverrule(entClass, _osnapOverrule);
            _osnapOverrule.Dispose();
            _osnapOverrule = null;
        }
        if (_highlightOverrule is not null)
        {
            Overrule.RemoveOverrule(entClass, _highlightOverrule);
            _highlightOverrule.Dispose();
            _highlightOverrule = null;
        }
        _overrulesInstalled = false;
    }

    #endregion

    #region Document & Database Event Handlers

    private static void OnSelectionAdded(object sender, SelectionAddedEventArgs e)
    {
        var ed = sender as Editor;
        var doc = ed?.Document;
        if (doc is null || !TryGetActiveSession(doc.Database, out var sess)) return;
        if (!sess.IsVisuallyActive || sess.IsPickingForIb) return;

        var active = sess.ActiveFrame;
        if (active is null) return;

        var added = e.AddedObjects;
        for (int i = added.Count - 1; i >= 0; i--)
        {
            var id = added[i].ObjectId;
            if (!active.WorkingIds.Contains(id))
            {
                e.Remove(i);
            }
        }
    }

    private static void OnObjectAppended(object sender, ObjectEventArgs e)
    {
        if (sender is not Database db || !TryGetActiveSession(db, out var sess)) return;
        if (sess.IsInternalMutation || !sess.IsVisuallyActive) return;

        var active = sess.ActiveFrame;
        if (active is null || e.DBObject is not Entity ent) return;

        if (ent.BlockId == active.SpaceId)
        {
            if (active.WorkingIds.Add(ent.ObjectId))
                active.WorkingOrder.Add(ent.ObjectId);
            active.ModifiedIds.Add(ent.ObjectId);
        }
    }

    private static void OnObjectModified(object sender, ObjectEventArgs e)
    {
        if (sender is not Database db || !TryGetActiveSession(db, out var sess)) return;
        if (sess.IsInternalMutation || !sess.IsVisuallyActive) return;

        var active = sess.ActiveFrame;
        if (active is null || e.DBObject is not Entity ent) return;

        if (active.WorkingIds.Contains(ent.ObjectId))
        {
            active.ModifiedIds.Add(ent.ObjectId);
        }
        else if (ent.BlockId == active.SpaceId && !sess.CollectHiddenRefIds().Contains(ent.ObjectId))
        {
            sess.UnauthorizedBackgroundTouched = true;
        }
    }

    private static void OnObjectErased(object sender, ObjectErasedEventArgs e)
    {
        if (sender is not Database db || !TryGetActiveSession(db, out var sess)) return;
        if (sess.IsInternalMutation || !sess.IsVisuallyActive) return;

        var active = sess.ActiveFrame;
        if (active is null || e.DBObject is not Entity ent) return;

        if (active.WorkingIds.Contains(ent.ObjectId))
        {
            if (e.Erased)
            {
                active.WorkingIds.Remove(ent.ObjectId);
                active.ModifiedIds.Add(ent.ObjectId);
            }
            else
            {
                active.WorkingIds.Add(ent.ObjectId);
            }
        }
        else if (ent.BlockId == active.SpaceId && !sess.CollectHiddenRefIds().Contains(ent.ObjectId))
        {
            sess.UnauthorizedBackgroundTouched = true;
        }
    }

    private static void OnObjectUnappended(object sender, ObjectEventArgs e)
    {
        if (sender is not Database db || !TryGetActiveSession(db, out var sess)) return;
        if (sess.IsInternalMutation) return;

        // Detect UNDO past IB frame entry sentinel
        var matchIdx = sess.FrameStack.FindIndex(f => f.SentinelId == e.DBObject.ObjectId);
        if (matchIdx >= 0)
        {
            // Pop this frame and any frames above it cleanly
            for (int i = sess.FrameStack.Count - 1; i >= matchIdx; i--)
                sess.FrameStack.RemoveAt(i);
            SyncAfterExternalStateChange(sess);
        }
        else if (e.DBObject is Entity ent && sess.ActiveFrame is { } active)
        {
            active.WorkingIds.Remove(ent.ObjectId);
        }
    }

    private static void OnObjectReappended(object sender, ObjectEventArgs e)
    {
        if (sender is not Database db || !TryGetActiveSession(db, out var sess)) return;
        if (sess.IsInternalMutation) return;

        if (e.DBObject is Entity ent && sess.ActiveFrame is { } active && ent.BlockId == active.SpaceId)
        {
            if (active.WorkingIds.Add(ent.ObjectId) && !active.WorkingOrder.Contains(ent.ObjectId))
                active.WorkingOrder.Add(ent.ObjectId);
        }
    }

    private static void OnCommandWillStart(object? sender, CommandEventArgs e)
    {
        if (sender is not Document doc || !TryGetActiveSession(doc.Database, out var sess)) return;
        if (sess.IsInternalMutation) return;

        sess.UnauthorizedBackgroundTouched = false;
        string cmd = e.GlobalCommandName ?? string.Empty;

        if (SaveCommands.Contains(cmd) && !sess.SuspendedForExternal && sess.FrameStack.Count > 0)
        {
            SuspendStackToDiskClean(sess, isPureSave: cmd is "QSAVE" or "SAVE");
        }
        else if (CloseCommands.Contains(cmd) && !sess.SuspendedForExternal && sess.FrameStack.Count > 0)
        {
            SuspendStackToDiskClean(sess, isPureSave: false);
        }
    }

    private static void OnCommandFinished(object? sender, CommandEventArgs e)
    {
        if (sender is not Document doc) return;
        RefEditIbEngine.OnSystemStateChanged(doc);
        if (!_sessions.TryGetValue(doc.Database, out var sess)) return;
        if (sess.IsInternalMutation) return;

        string cmd = e.GlobalCommandName ?? string.Empty;

        // Re-open suspended stack after QSAVE / SAVEASCOPY / etc.
        if (sess.PendingReopenStack is not null && (SaveCommands.Contains(cmd)))
        {
            RestoreStackFromSuspended(sess);
            return;
        }

        // Check if BEDIT / REFEDIT finished while parent IB stack was suspended
        if (sess.SuspendedForExternal && !BlockEditSession.IsBlockEditorActive() && !BlockEditSession.IsRefEditActive())
        {
            ResumeAfterExternalEditor(sess);
            return;
        }

        if (!sess.IsVisuallyActive) return;

        if (sess.UnauthorizedBackgroundTouched)
        {
            sess.UnauthorizedBackgroundTouched = false;
            if (!string.Equals(cmd, "U", StringComparison.OrdinalIgnoreCase) &&
                !string.Equals(cmd, "UNDO", StringComparison.OrdinalIgnoreCase))
            {
                doc.Editor.WriteMessage("\n[IB] Background objects outside the active block are locked (reverting).");
                doc.SendStringToExecute("_U ", false, false, false);
            }
        }

        // Keep transient bounding box synced after user commands
        RefreshTransientBox(sess);
    }

    private static void OnBeginDocumentClose(object? sender, DocumentBeginCloseEventArgs e)
    {
        if (sender is not Document doc || !TryGetActiveSession(doc.Database, out var sess)) return;
        if (sess.FrameStack.Count > 0 && !sess.SuspendedForExternal)
        {
            SuspendStackToDiskClean(sess, isPureSave: false);
        }
    }

    private static void OnCloseAborted(object? sender, EventArgs e)
    {
        if (sender is not Document doc || !_sessions.TryGetValue(doc.Database, out var sess)) return;
        if (sess.PendingReopenStack is not null)
        {
            RestoreStackFromSuspended(sess);
        }
    }

    private static void OnGlobalSystemVariableChanged(object? sender, Autodesk.AutoCAD.ApplicationServices.SystemVariableChangedEventArgs e)
    {
        if (e.Name is not ("BLOCKEDITOR" or "REFEDITNAME")) return;
        var doc = CoreApp.DocumentManager?.MdiActiveDocument;
        if (doc is null) return;
        RefEditIbEngine.OnSystemStateChanged(doc);
        if (!TryGetAnySession(doc.Database, out var sess)) return;

        if (sess.SuspendedForExternal && !BlockEditSession.IsBlockEditorActive() && !BlockEditSession.IsRefEditActive())
        {
            ResumeAfterExternalEditor(sess);
        }
        else
        {
            SyncOverrulesActiveState();
        }
    }

    private static void ResetDoubleClickState()
    {
        _dblClkExitArmed = false;
        _dblClkExecuteOnIdle = false;
        _dblClkDoc = null;
        _dblClkViewportNum = 0;
    }

    private static void OnPreTranslateMessage(object? sender, PreTranslateMessageEventArgs e)
    {
        var msg = e.Message;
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
                    BlockEditSession.IsRefEditActive() &&
                    RefEditIbEngine.HasActiveSession(saveDoc.Database) &&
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
            if (_dblClkExitArmed)
            {
                _dblClkExitArmed = false;
                if ((Environment.TickCount64 - _dblClkArmTickMs) <= 1500)
                    _dblClkExecuteOnIdle = true;
                else
                    _dblClkDoc = null;
            }
            return;
        }

        // WM_LBUTTONDBLCLK: check if user double-clicked outside active IB / RefEdit working set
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

        bool inIb = TryGetActiveSession(doc.Database, out var sess) && sess.IsVisuallyActive;
        bool inRefEdit = BlockEditSession.IsRefEditActive();
        if (!inIb && !inRefEdit)
            return;

        if (inIb && sess!.IsPickingForIb)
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

        // If AutoCAD is quiescent AND implied selection has working objects, Click 1 hit an entity inside the block -> let native double-click run.
        var ed = doc.Editor;
        if (ed.IsQuiescent)
        {
            var implied = ed.SelectImplied();
            if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
                return;
        }

        _dblClkExitArmed = true;
        _dblClkArmTickMs = Environment.TickCount64;
        _dblClkDoc = doc;
        _dblClkClientPt = clientPt;
        _dblClkViewportNum = vpNum;
    }

    private static void OnApplicationIdle(object? sender, EventArgs e)
    {
        if (_dblClkExitArmed && (Environment.TickCount64 - _dblClkArmTickMs) > 1500)
        {
            ResetDoubleClickState();
            return;
        }

        if (!_dblClkExecuteOnIdle)
            return;

        var doc = _dblClkDoc;
        var pt = _dblClkClientPt;
        int vpNum = _dblClkViewportNum;
        ResetDoubleClickState();

        if (doc is null || doc != CoreApp.DocumentManager?.MdiActiveDocument)
            return;

        var ed = doc.Editor;
        if (!string.IsNullOrEmpty(doc.CommandInProgress) || !ed.IsQuiescent)
            return;

        bool inIb = TryGetActiveSession(doc.Database, out var sess) && sess.IsVisuallyActive;
        bool inRefEdit = BlockEditSession.IsRefEditActive();
        if (!inIb && !inRefEdit)
            return;

        // Guard for PICKFIRST=0: verify cursor is not over a working entity before stepping back
        try
        {
            object? pf = CoreApp.TryGetSystemVariable("PICKFIRST");
            if (pf is not null && Convert.ToInt32(pf) == 0 && HasWorkingEntityUnderCursor(doc, pt, vpNum))
                return;
        }
        catch { }

        try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); } catch { }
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

    private static bool HasWorkingEntityUnderCursor(Document doc, System.Drawing.Point clientPt, int vpNum)
    {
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
                return false;

            if (BlockEditSession.IsRefEditActive())
            {
                using var tr = doc.Database.TransactionManager.StartOpenCloseTransaction();
                foreach (ObjectId id in sel.Value.GetObjectIds())
                {
                    if (IsInCurrentLongTransaction(doc, tr, id))
                    {
                        tr.Commit();
                        return true;
                    }
                }
                tr.Commit();
                return false;
            }
            return true;
        }
        catch
        {
            return false;
        }
    }

    private static void SyncAfterExternalStateChange(BlockEditSession sess)
    {
        if (sess.FrameStack.Count == 0)
            sess.HideRestOfModel = false;
        SyncOverrulesActiveState();
        if (sess.FrameStack.Count == 0)
        {
            ClearTransientBox(sess);
            RestoreTransparencySysVar(sess);
        }
        else
        {
            RefreshTransientBox(sess);
        }
        try { sess.Document.Editor.Regen(); } catch { }
    }

    private static void SuspendStackToDiskClean(BlockEditSession sess, bool isPureSave)
    {
        var path = new List<(ObjectId SpaceId, ObjectId RootRefId, List<ObjectId> NestedOrigIds)>();
        if (sess.FrameStack.Count > 0)
        {
            var root = sess.FrameStack[0];
            var nested = new List<ObjectId>();
            for (int i = 1; i < sess.FrameStack.Count; i++)
            {
                var childRefId = sess.FrameStack[i].TargetRefId;
                var parent = sess.FrameStack[i - 1];
                if (parent.OriginMap.TryGetValue(childRefId, out var oe))
                    nested.Add(oe.OrigDefId);
                else
                    nested.Add(ObjectId.Null);
            }
            path.Add((root.SpaceId, root.TargetRefId, nested));
        }

        CommitAllFramesInternal(sess, out _);
        sess.PendingReopenStack = path;
        sess.PendingRestoreDbmod = isPureSave;
    }

    private static void RestoreStackFromSuspended(BlockEditSession sess)
    {
        var path = sess.PendingReopenStack;
        bool restoreDbmod = sess.PendingRestoreDbmod;
        sess.PendingReopenStack = null;
        sess.PendingRestoreDbmod = false;

        if (path is null || path.Count == 0) return;
        var (spaceId, rootRefId, nestedOrigIds) = path[0];
        if (rootRefId.IsNull || rootRefId.IsErased) return;

        try
        {
            if (restoreDbmod) sess.Document.PushDbmod();
            using (sess.Document.LockDocument())
            {
                if (EnterLocalBlockByRefId(sess, rootRefId, Matrix3d.Identity, spaceId, quiet: true, out _))
                {
                    foreach (var origChildId in nestedOrigIds)
                    {
                        var cur = sess.ActiveFrame;
                        if (cur is null || origChildId.IsNull) break;
                        if (!cur.OrigToWork.TryGetValue(origChildId, out var workList) || workList.Count == 0) break;
                        var nextWorkRefId = workList[0];
                        if (!EnterLocalBlockByRefId(sess, nextWorkRefId, Matrix3d.Identity, spaceId, quiet: true, out _))
                            break;
                    }
                }
            }
        }
        finally
        {
            if (restoreDbmod) sess.Document.PopDbmod();
        }
    }

    #endregion

    #region Target Acquisition & Routing

    public static ResultBuffer EnterInteractiveOrPreselected(BlockEditSession sess, string? forcedHandle)
    {
        var doc = sess.Document;
        var ed = doc.Editor;
        var db = doc.Database;

        // 1. Handle direct handle re-entry (e.g., after closing REFEDIT)
        if (!string.IsNullOrWhiteSpace(forcedHandle))
        {
            if (TryResolveHandle(db, forcedHandle, out var handleId))
            {
                return RoutePickedObject(sess, handleId, isNestedPick: false, containers: null, pickPtWcs: null);
            }
            return MakeResult("ERR", "[IB] Target block handle is no longer valid.");
        }

        // 2. If inside native BEDIT right now, guide cleanly
        if (BlockEditSession.IsBlockEditorActive())
        {
            ed.WriteMessage("\n[IB] Currently inside Block Editor (BEDIT). Run UN to save & exit first.");
            return MakeResult("NOOP");
        }

        // 3. If inside native REFEDIT (Xref) right now, handle switching
        if (BlockEditSession.IsRefEditActive())
        {
            return HandleEnterWhileInNativeRefEdit(sess);
        }

        // 4. Check pre-selection (Pickfirst / Double-click)
        var implied = ed.SelectImplied();
        if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
        {
            var blockIds = FilterBlockRefs(db, implied.Value.GetObjectIds());
            if (blockIds.Count == 1)
            {
                ed.SetImpliedSelection(Array.Empty<ObjectId>());
                return RoutePickedObject(sess, blockIds[0], isNestedPick: false, containers: null, pickPtWcs: null);
            }
            if (blockIds.Count > 1)
            {
                ed.WriteMessage($"\n[IB] Multiple blocks selected ({blockIds.Count}). Select a single block or Xref to edit.");
                ed.SetImpliedSelection(Array.Empty<ObjectId>());
            }
            else
            {
                ed.SetImpliedSelection(Array.Empty<ObjectId>());
            }
        }

        // 5. Interactive pick (allow clicking both working and background blocks)
        sess.IsPickingForIb = true;
        try
        {
            while (true)
            {
                string prompt = sess.FrameStack.Count > 0
                    ? $"\n[IB L{sess.FrameStack.Count}: {sess.BuildBreadcrumb()}] Select nested/other block"
                    : "\n[IB] Select block or Xref to edit";

                var peo = new PromptEntityOptions(prompt);
                peo.Keywords.Add("Deep");
                if (sess.FrameStack.Count > 0)
                {
                    peo.Keywords.Add("Up");
                    peo.Keywords.Add("Exit-all");
                    peo.Keywords.Add("Hide-rest");
                    peo.Keywords.Add("Discard");
                }
                peo.AppendKeywordsToMessage = true;
                peo.AllowNone = true;

                var per = ed.GetEntity(peo);
                if (per.Status == PromptStatus.Cancel || per.Status == PromptStatus.None)
                    return MakeResult("NOOP");

                if (per.Status == PromptStatus.Keyword)
                {
                    switch (per.StringResult)
                    {
                        case "Deep":
                            return PickDeepNestedAndRoute(sess);
                        case "Up":
                            return StepOutCommand(sess);
                        case "Exit-all":
                            return ExitAllCommand(sess);
                        case "Hide-rest":
                            ToggleHideRest(sess);
                            continue;
                        case "Discard":
                            return DiscardCommand(sess);
                    }
                    continue;
                }

                if (per.Status != PromptStatus.OK)
                    return MakeResult("NOOP");

                using (var tr = db.TransactionManager.StartOpenCloseTransaction())
                {
                    var obj = tr.GetObject(per.ObjectId, OpenMode.ForRead);
                    if (obj is BlockReference)
                    {
                        tr.Commit();
                        return RoutePickedObject(sess, per.ObjectId, isNestedPick: false, containers: null, pickPtWcs: per.PickedPoint);
                    }
                    tr.Commit();
                }

                ed.WriteMessage("\n[IB] Selected object is not a block or Xref (use [Deep] to pick inside a block).");
            }
        }
        finally
        {
            sess.IsPickingForIb = false;
        }
    }

    private static ResultBuffer PickDeepNestedAndRoute(BlockEditSession sess)
    {
        var ed = sess.Document.Editor;
        var db = sess.Database;

        var pneo = new PromptNestedEntityOptions("\n[IB Deep] Click directly on geometry inside any nested block/Xref: ")
        {
            AllowNone = true
        };
        var pner = ed.GetNestedEntity(pneo);
        if (pner.Status != PromptStatus.OK)
            return MakeResult("NOOP");

        // Build [Outermost, ..., Innermost] chain
        var containers = new List<ObjectId>(pner.GetContainers());
        containers.Reverse();

        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            var picked = tr.GetObject(pner.ObjectId, OpenMode.ForRead);
            if (picked is BlockReference && !containers.Contains(pner.ObjectId))
            {
                containers.Add(pner.ObjectId);
            }
            else if (picked is AttributeReference ar && !ar.OwnerId.IsNull && !containers.Contains(ar.OwnerId))
            {
                containers.Add(ar.OwnerId);
            }
            tr.Commit();
        }

        if (containers.Count == 0)
        {
            ed.WriteMessage("\n[IB] Picked entity is not inside any block or Xref.");
            return MakeResult("NOOP");
        }

        return RoutePickedObject(sess, containers[0], isNestedPick: true, containers: containers, pickPtWcs: pner.PickedPoint);
    }

    private static ResultBuffer HandleEnterWhileInNativeRefEdit(BlockEditSession sess)
    {
        var ed = sess.Document.Editor;
        var db = sess.Database;

        ObjectId pickedId = ObjectId.Null;
        Point3d? pickPtWcs = null;

        var implied = ed.SelectImplied();
        if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
        {
            var blocks = FilterBlockRefs(db, implied.Value.GetObjectIds());
            if (blocks.Count > 0)
            {
                pickedId = blocks[0];
                ed.SetImpliedSelection(Array.Empty<ObjectId>());
            }
        }

        if (pickedId.IsNull)
        {
            var peo = new PromptEntityOptions("\n[IB] Select nested or external block/Xref to isolate: ")
            {
                AllowNone = true
            };
            var per = ed.GetEntity(peo);
            if (per.Status != PromptStatus.OK)
                return MakeResult("NOOP");
            pickedId = per.ObjectId;
            pickPtWcs = per.PickedPoint;
        }

        using var tr = db.TransactionManager.StartOpenCloseTransaction();
        if (tr.GetObject(pickedId, OpenMode.ForRead) is not BlockReference br)
        {
            ed.WriteMessage("\n[IB] Selected object is not a block or Xref.");
            return MakeResult("NOOP");
        }

        var btrId = br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord;
        var btr = (BlockTableRecord)tr.GetObject(btrId, OpenMode.ForRead);
        bool isDyn = br.IsDynamicBlock;
        bool isXref = btr.IsFromExternalReference;
        bool hasAtt = btr.HasAttributeDefinitions;
        string dynName = btr.Name;

        // Check whether pickedId belongs to the current REFEDIT working set
        bool inWorkSet = IsInCurrentLongTransaction(sess.Document, tr, pickedId);

        if (!inWorkSet)
        {
            // Switching to an outer object outside REFEDIT: close REFEDIT and re-enter via handle
            string hnd = pickedId.Handle.ToString();
            tr.Commit();
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "REFEDIT_SWITCH_HANDLE"),
                new TypedValue((int)LispDataType.Text, hnd));
        }

        if (isDyn)
        {
            if (btr.IsFromExternalReference || dynName.Contains('|'))
            {
                tr.Commit();
                return MakeResult("ERR", $"[IB] Dynamic block \"{dynName}\" belongs to an Xref and cannot be edited in host BEDIT.");
            }
            tr.Commit();
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "REFEDIT_CLOSE_TO_BEDIT"),
                new TypedValue((int)LispDataType.Text, dynName));
        }

        // Nested block/Xref inside current REFEDIT working set: compute exact geometry pick point + nesting depth
        var ptUcs = ToUcs(ed, pickPtWcs ?? ComputeAccurateGeometryPoint(br, tr));
        int nextCount = 1; // At least 1 level below active REFEDIT host
        tr.Commit();

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, "REFEDIT_CLOSE_TO_NEXT"),
            new TypedValue((int)LispDataType.Point3d, ptUcs),
            new TypedValue((int)LispDataType.Int32, nextCount),
            new TypedValue((int)LispDataType.Int32, hasAtt ? 1 : 0));
    }

    private static ResultBuffer RoutePickedObject(
        BlockEditSession sess,
        ObjectId firstRefId,
        bool isNestedPick,
        List<ObjectId>? containers,
        Point3d? pickPtWcs)
    {
        var db = sess.Database;
        var ed = sess.Document.Editor;

        // If already inside an active IB session, determine relationship to FrameStack
        if (sess.FrameStack.Count > 0)
        {
            var active = sess.ActiveFrame!;
            if (!active.WorkingIds.Contains(firstRefId))
            {
                // User picked a block OUTSIDE current working set (sibling in parent or outer block).
                // Commit frames up to whichever frame owns firstRefId (or Root).
                int ownerIdx = -1;
                for (int i = sess.FrameStack.Count - 2; i >= 0; i--)
                {
                    if (sess.FrameStack[i].WorkingIds.Contains(firstRefId))
                    {
                        ownerIdx = i;
                        break;
                    }
                }

                while (sess.FrameStack.Count - 1 > ownerIdx)
                {
                    if (!CommitTopFrameInternal(sess, out string err))
                    {
                        return MakeResult("ERR", err);
                    }
                }
            }
        }

        // Walk container chain (single item when normal click; multi-level when [Deep])
        var chain = (isNestedPick && containers is { Count: > 0 })
            ? containers
            : new List<ObjectId> { firstRefId };

        ObjectId currentRefId = chain[0];
        for (int idx = 0; idx < chain.Count; idx++)
        {
            if (idx > 0)
            {
                var curFrame = sess.ActiveFrame;
                if (curFrame is null || !curFrame.OrigToWork.TryGetValue(chain[idx], out var workIds) || workIds.Count == 0)
                    break;
                currentRefId = workIds[0];
            }

            // Classify currentRefId
            string? btrName = null;
            bool isDyn = false;
            bool isXref = false;
            bool isUnloaded = false;
            bool isUnresolved = false;
            bool isXrefUniform = true;
            bool isXrefReadOnly = false;
            bool isXeditDisabled = false;
            bool hasAtt = false;
            string? xrefPath = null;
            ObjectId spaceId = db.CurrentSpaceId;
            Point3d safePtWcs = Point3d.Origin;
            ObjectId proxyOrigBtrId = ObjectId.Null;

            using (var tr = db.TransactionManager.StartOpenCloseTransaction())
            {
                if (tr.GetObject(currentRefId, OpenMode.ForRead) is not BlockReference br)
                    return MakeResult("ERR", "[IB] Selected object is not a block reference.");

                spaceId = br.BlockId;
                var activeFrame = sess.ActiveFrame;

                if (activeFrame is not null && activeFrame.OriginMap.TryGetValue(currentRefId, out var oe) && oe.IsProxy)
                {
                    // Drilled into a sheared nested proxy inside non-uniform parent!
                    proxyOrigBtrId = oe.ProxyOrigDefId;
                }

                var defId = !proxyOrigBtrId.IsNull
                    ? proxyOrigBtrId
                    : (br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord);

                var btr = (BlockTableRecord)tr.GetObject(defId, OpenMode.ForRead);
                btrName = btr.Name;
                isDyn = br.IsDynamicBlock;
                isXref = btr.IsFromExternalReference;
                hasAtt = btr.HasAttributeDefinitions;

                if (isXref)
                {
                    isUnloaded = btr.IsUnloaded;
                    isUnresolved = btr.XrefStatus != XrefStatus.Resolved;
                    var xKind = EntityTransformer.Classify(br.BlockTransform);
                    isXrefUniform = xKind.IsUniform;
                    var xDb = btr.GetXrefDatabase(false);
                    if (xDb is not null)
                    {
                        xrefPath = xDb.Filename;
                        isXeditDisabled = !xDb.XrefEditEnabled;
                    }
                    else
                    {
                        xrefPath = btr.PathName;
                    }
                    isXrefReadOnly = IsFileReadOnlyOrLocked(xrefPath);
                    safePtWcs = pickPtWcs ?? ComputeAccurateGeometryPoint(br, tr);
                }
                tr.Commit();
            }

            // Route by block category
            if (isXref)
            {
                if (isUnloaded || isUnresolved)
                    return MakeResult("ERR", $"[IB] Xref \"{btrName}\" is unloaded or unresolved. Reload/resolve it in XREF first.");

                if (isXrefReadOnly)
                    return MakeResult("ERR", $"[IB] Xref \"{btrName}\" is read-only or locked by another session ({xrefPath}).");

                if (!isXrefUniform || isXeditDisabled)
                {
                    string why = !isXrefUniform ? "is non-uniformly scaled" : "has XEDIT=0 disabled";
                    ed.WriteMessage($"\n[IB] Notice: AutoCAD REFEDIT blocks in-place edit because Xref \"{btrName}\" {why}.");
                    var kw = new PromptKeywordOptions($"\nOpen external file \"{btrName}\" directly via XOPEN? [Yes/No] <Yes>: ", "Yes No");
                    kw.Keywords.Default = "Yes";
                    var kRes = ed.GetKeywords(kw);
                    if (kRes.Status == PromptStatus.OK && kRes.StringResult == "Yes")
                    {
                        return new ResultBuffer(
                            new TypedValue((int)LispDataType.Text, "XOPEN"),
                            new TypedValue((int)LispDataType.Text, btrName));
                    }
                    return MakeResult("NOOP");
                }

                // If inside a local IB parent stack, commit stack cleanly before native REFEDIT, or suspend?
                // Xrefs nested inside local blocks must check out from committed parent definition
                int depthAbove = sess.FrameStack.Count;
                int nestedStepsRemaining = (chain.Count - 1) - idx;
                if (depthAbove > 0)
                {
                    var stackBackup = SnapshotPathForResume(sess);
                    CommitAllFramesInternal(sess, out _);
                    sess.PendingReopenStack = stackBackup;
                    sess.SuspendedForExternal = true;
                    SyncOverrulesActiveState();
                    return new ResultBuffer(
                        new TypedValue((int)LispDataType.Text, "REFEDIT_PT"),
                        new TypedValue((int)LispDataType.Point3d, ToUcs(ed, safePtWcs)),
                        new TypedValue((int)LispDataType.Int32, depthAbove + nestedStepsRemaining),
                        new TypedValue((int)LispDataType.Int32, hasAtt ? 1 : 0));
                }

                if (nestedStepsRemaining > 0)
                {
                    return new ResultBuffer(
                        new TypedValue((int)LispDataType.Text, "REFEDIT_PT"),
                        new TypedValue((int)LispDataType.Point3d, ToUcs(ed, safePtWcs)),
                        new TypedValue((int)LispDataType.Int32, nestedStepsRemaining),
                        new TypedValue((int)LispDataType.Int32, hasAtt ? 1 : 0));
                }

                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "REFEDIT_HANDLE"),
                    new TypedValue((int)LispDataType.Text, currentRefId.Handle.ToString()),
                    new TypedValue((int)LispDataType.Int32, hasAtt ? 1 : 0));
            }

            if (isDyn)
            {
                if (btrName!.Contains('|'))
                    return MakeResult("ERR", $"[IB] Dynamic block \"{btrName}\" belongs to an Xref and cannot be edited in host BEDIT.");

                if (sess.FrameStack.Count > 0)
                {
                    // Suspend current IB stack while BEDIT runs, so UN returns right back to parent IB frame!
                    sess.SuspendedForExternal = true;
                    ClearTransientBox(sess);
                    SyncOverrulesActiveState();
                }
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "BEDIT"),
                    new TypedValue((int)LispDataType.Text, btrName));
            }

            // Local block (Static, Non-uniform, Mirrored, MINSERT, Anonymous, Empty, or Sheared Proxy!)
            bool ok = EnterLocalBlockByRefId(
                sess,
                currentRefId,
                Matrix3d.Identity,
                spaceId,
                quiet: idx < chain.Count - 1,
                out string msg);

            if (!ok)
                return MakeResult("ERR", msg);
        }

        var final = sess.ActiveFrame;
        if (final is not null)
        {
            string info = $"\n[IB L{sess.FrameStack.Count}: {sess.BuildBreadcrumb()}] Editing \"{final.BlockName}\" ({final.WorkingIds.Count} object(s)). UN=Step back | UNA=Exit all | IBD=Discard | IBH=Hide rest";
            return MakeResult("OK", info);
        }
        return MakeResult("NOOP");
    }

    #endregion

    #region Enter / Commit / Discard Local Frame

    private static bool EnterLocalBlockByRefId(
        BlockEditSession sess,
        ObjectId targetRefId,
        Matrix3d extraTransform,
        ObjectId spaceId,
        bool quiet,
        out string message)
    {
        var db = sess.Database;
        var ed = sess.Document.Editor;

        ObjectId unlockedLayerId = ObjectId.Null;
        ObjectId targetBtrId = ObjectId.Null;
        string blkName = string.Empty;
        Matrix3d worldTransform = Matrix3d.Identity;

        // Pre-check locked layer and compute transform
        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            if (tr.GetObject(targetRefId, OpenMode.ForRead) is not BlockReference br)
            {
                message = "[IB] Target is not a block reference.";
                return false;
            }

            var active = sess.ActiveFrame;
            if (active is not null && active.OriginMap.TryGetValue(targetRefId, out var oe) && oe.IsProxy)
            {
                targetBtrId = oe.ProxyOrigDefId;
                worldTransform = extraTransform * br.BlockTransform * oe.ProxyBaseWorldTransform;
            }
            else
            {
                targetBtrId = br.BlockTableRecord;
                worldTransform = extraTransform * br.BlockTransform;
            }

            var btr = (BlockTableRecord)tr.GetObject(targetBtrId, OpenMode.ForRead);
            blkName = btr.Name;

            var kind = EntityTransformer.Classify(worldTransform);
            if (kind.IsSingular)
            {
                message = $"[IB] Block \"{blkName}\" has a zero/degenerate scale factor and cannot be edited in-place.";
                return false;
            }

            var ltr = (LayerTableRecord)tr.GetObject(br.LayerId, OpenMode.ForRead);
            if (ltr.IsLocked)
            {
                tr.Commit();
                var kw = new PromptKeywordOptions($"\n[IB] Block is on locked layer \"{ltr.Name}\". Unlock temporarily to edit? [Yes/No] <Yes>: ", "Yes No");
                kw.Keywords.Default = "Yes";
                var kRes = ed.GetKeywords(kw);
                if (kRes.Status == PromptStatus.Cancel || (kRes.Status == PromptStatus.OK && kRes.StringResult == "No"))
                {
                    message = "[IB] Cancelled (block is on a locked layer).";
                    return false;
                }
                unlockedLayerId = br.LayerId;
            }
            else
            {
                tr.Commit();
            }
        }

        sess.IsInternalMutation = true;
        try
        {
            EnsureTransparencyDisplayOn(sess);

            using var tr = db.TransactionManager.StartTransaction();
            if (!unlockedLayerId.IsNull)
            {
                var ltr = (LayerTableRecord)tr.GetObject(unlockedLayerId, OpenMode.ForWrite);
                ltr.IsLocked = false;
            }

            var destSpace = (BlockTableRecord)tr.GetObject(spaceId, OpenMode.ForWrite);
            var targetBtr = (BlockTableRecord)tr.GetObject(targetBtrId, OpenMode.ForRead);

            var frame = new EditFrame
            {
                TargetRefId = targetRefId,
                TargetBtrId = targetBtrId,
                BlockName = blkName,
                SpaceId = spaceId,
                WorldTransform = worldTransform,
                InverseTransform = worldTransform.Inverse(),
                UnlockedLayerId = unlockedLayerId
            };

            // Collect entities in exact DrawOrderTable sequence
            var orderedIds = GetDrawOrderedEntityIds(targetBtr, tr);
            int readOnlyCount = 0;

            foreach (var origId in orderedIds)
            {
                if (tr.GetObject(origId, OpenMode.ForRead) is not Entity origEnt) continue;

                var clones = EntityTransformer.CloneAndTransform(
                    origEnt, worldTransform, tr, db, allowProxyCreation: true,
                    out bool exactSingle, out var proxyMeta, out bool readOnly);

                if (readOnly)
                {
                    frame.PreservedOrigIds.Add(origId);
                    readOnlyCount++;
                    continue;
                }

                var workList = new List<ObjectId>();
                foreach (var wEnt in clones)
                {
                    var wId = destSpace.AppendEntity(wEnt);
                    tr.AddNewlyCreatedDBObject(wEnt, true);
                    frame.WorkingIds.Add(wId);
                    frame.WorkingOrder.Add(wId);
                    workList.Add(wId);

                    frame.OriginMap[wId] = proxyMeta is not null
                        ? proxyMeta
                        : new OriginEntry { OrigDefId = origId, IsSplitOrConverted = !exactSingle };
                }

                if (workList.Count > 0)
                    frame.OrigToWork[origId] = workList;
            }

            // Create undo sentinel inside the same transaction
            frame.SentinelId = CreateSentinelXrecord(db, tr);

            tr.Commit();

            sess.FrameStack.Add(frame);
            sess.SuspendedForExternal = false;
            SyncOverrulesActiveState();

            if (!quiet)
            {
                if (readOnlyCount > 0)
                    ed.WriteMessage($"\n[IB] Note: {readOnlyCount} solid/region/custom object(s) under non-uniform scale kept read-only in definition.");

                ReportSubEntityLayerNotices(db, targetBtrId);
                RefreshTransientBox(sess);
                ed.Regen();
            }

            message = "OK";
            return true;
        }
        catch (System.Exception ex)
        {
            message = $"[IB] Failed to open block \"{blkName}\": {ex.Message}";
            return false;
        }
        finally
        {
            sess.IsInternalMutation = false;
        }
    }

    public static ResultBuffer StepOutCommand(BlockEditSession sess)
    {
        if (sess.FrameStack.Count == 0)
            return new ResultBuffer();

        if (!CommitTopFrameInternal(sess, out string msg))
            return MakeResultNilErr(msg);

        return MakeResultTrue(msg);
    }

    public static ResultBuffer ExitAllCommand(BlockEditSession sess)
    {
        if (sess.PendingReopenStack is not null)
        {
            sess.PendingReopenStack = null;
            sess.SuspendedForExternal = false;
            SyncOverrulesActiveState();
        }

        if (sess.FrameStack.Count == 0)
            return new ResultBuffer();

        sess.SuspendedForExternal = false;
        if (!CommitAllFramesInternal(sess, out string msg))
            return MakeResultNilErr(msg);

        return MakeResultTrue(msg);
    }

    public static ResultBuffer DiscardCommand(BlockEditSession sess)
    {
        if (sess.FrameStack.Count == 0)
            return new ResultBuffer();

        if (!DiscardTopFrameInternal(sess, out string msg))
            return MakeResultNilErr(msg);

        return MakeResultTrue(msg);
    }

    public static bool CommitAllFramesInternal(BlockEditSession sess, out string message)
    {
        int closed = 0;
        string lastName = string.Empty;
        while (sess.FrameStack.Count > 0)
        {
            lastName = sess.FrameStack[^1].BlockName;
            if (!CommitTopFrameInternal(sess, out message))
                return false;
            closed++;
        }
        message = closed == 1
            ? $"IB saved & closed \"{lastName}\""
            : $"IB saved & closed {closed} nested level(s)";
        return true;
    }

    private static bool CommitTopFrameInternal(BlockEditSession sess, out string message)
    {
        var frame = sess.ActiveFrame;
        if (frame is null)
        {
            message = "No active IB session";
            return false;
        }

        var db = sess.Database;
        var ed = sess.Document.Editor;

        // 1. Circular self-reference check across entire active stack
        var forbiddenBtrs = new HashSet<ObjectId>(sess.FrameStack.Select(f => f.TargetBtrId));
        using (var trCheck = db.TransactionManager.StartOpenCloseTransaction())
        {
            foreach (var wId in frame.WorkingOrder)
            {
                if (!frame.WorkingIds.Contains(wId) || wId.IsNull || wId.IsErased) continue;
                if (trCheck.GetObject(wId, OpenMode.ForRead) is BlockReference br)
                {
                    var checkBtrId = frame.OriginMap.TryGetValue(wId, out var oe) && oe.IsProxy
                        ? oe.ProxyOrigDefId
                        : (br.IsDynamicBlock ? br.DynamicBlockTableRecord : br.BlockTableRecord);
                    if (CreatesCircularReference(checkBtrId, forbiddenBtrs, trCheck, new HashSet<ObjectId>()))
                    {
                        trCheck.Commit();
                        message = $"Block \"{frame.BlockName}\" cannot reference itself or a parent block in the active stack";
                        return false;
                    }
                }
            }
            trCheck.Commit();
        }

        sess.IsInternalMutation = true;
        try
        {
            using var tr = db.TransactionManager.StartTransaction();
            var targetBtr = (BlockTableRecord)tr.GetObject(frame.TargetBtrId, OpenMode.ForWrite);
            var space = (BlockTableRecord)tr.GetObject(frame.SpaceId, OpenMode.ForRead);

            // Capture current space draw order positions for DrawOrderTable reconstruction
            var spaceOrderRank = BuildDrawOrderRankMap(space, tr);

            // Track which original definition entities are preserved untouched
            var keepOrigIds = new HashSet<ObjectId>(frame.PreservedOrigIds);
            var replaceOrigIds = new HashSet<ObjectId>();
            var newDefOrder = new List<(int Rank, ObjectId DefId)>();

            // Collect surviving working entities in draw order
            var surviving = frame.WorkingOrder
                .Where(id => frame.WorkingIds.Contains(id) && !id.IsNull && !id.IsErased)
                .Distinct()
                .ToList();

            // Determine which original entities were untouched vs modified/split
            var untouchedCandidates = new Dictionary<ObjectId, List<ObjectId>>();
            foreach (var wId in surviving)
            {
                if (frame.OriginMap.TryGetValue(wId, out var oe) && !oe.IsProxy)
                {
                    if (!untouchedCandidates.TryGetValue(oe.OrigDefId, out var list))
                    {
                        list = new List<ObjectId>();
                        untouchedCandidates[oe.OrigDefId] = list;
                    }
                    list.Add(wId);
                }
            }

            foreach (var wId in surviving)
            {
                int rank = spaceOrderRank.TryGetValue(wId, out int r) ? r : int.MaxValue;
                var wEnt = tr.GetObject(wId, OpenMode.ForRead) as Entity;
                if (wEnt is null) continue;

                bool hasOrigin = frame.OriginMap.TryGetValue(wId, out var oe);

                // If untouched 1-to-1 (or all split parts still survive untouched), keep original ObjectId in targetBtr!
                if (hasOrigin && !oe!.IsProxy && !frame.ModifiedIds.Contains(wId) &&
                    !oe.OrigDefId.IsNull && !oe.OrigDefId.IsErased &&
                    frame.OrigToWork.TryGetValue(oe.OrigDefId, out var expectedWork) &&
                    untouchedCandidates.TryGetValue(oe.OrigDefId, out var group) &&
                    group.Count == expectedWork.Count &&
                    group.All(gId => !frame.ModifiedIds.Contains(gId)))
                {
                    if (keepOrigIds.Add(oe.OrigDefId))
                    {
                        newDefOrder.Add((rank, oe.OrigDefId));
                    }
                    continue;
                }

                // If sheared nested-block proxy was moved/copied without exploding
                if (hasOrigin && oe!.IsProxy && wEnt is BlockReference wProxyRef)
                {
                    var deltaWorld = wProxyRef.BlockTransform;
                    var finalWorld = deltaWorld * oe.ProxyBaseWorldTransform;
                    var finalLocal = frame.InverseTransform * finalWorld;
                    var childBtr = (BlockTableRecord)tr.GetObject(oe.ProxyOrigDefId, OpenMode.ForRead);
                    double uf = 1.0;
                    if (EntityTransformer.TryDecomposeBlockTransform(finalLocal, childBtr.Origin, uf,
                        out var pos, out var normal, out var rot, out var scale))
                    {
                        var newRef = new BlockReference(pos, oe.ProxyOrigDefId)
                        {
                            Normal = normal,
                            Rotation = rot,
                            ScaleFactors = scale
                        };
                        EntityTransformer.CopyCommonProperties(wProxyRef, newRef);
                        newRef.XData = null; // Remove proxy tag
                        var defId = targetBtr.AppendEntity(newRef);
                        tr.AddNewlyCreatedDBObject(newRef, true);
                        newDefOrder.Add((rank, defId));
                    }
                    else if (!oe.OrigDefId.IsNull && !oe.OrigDefId.IsErased && keepOrigIds.Add(oe.OrigDefId))
                    {
                        // Keep original sheared child if its transform remained valid
                        newDefOrder.Add((rank, oe.OrigDefId));
                    }
                    if (!oe.OrigDefId.IsNull) replaceOrigIds.Add(oe.OrigDefId);
                    continue;
                }

                // Inverse-transform working entity back into block definition space
                var defEntities = EntityTransformer.CloneAndTransform(
                    wEnt, frame.InverseTransform, tr, db, allowProxyCreation: false,
                    out _, out _, out _);

                foreach (var defEnt in defEntities)
                {
                    var defId = targetBtr.AppendEntity(defEnt);
                    tr.AddNewlyCreatedDBObject(defEnt, true);
                    newDefOrder.Add((rank, defId));
                }

                if (hasOrigin && !oe!.OrigDefId.IsNull)
                    replaceOrigIds.Add(oe.OrigDefId);
            }

            // Erase any original definition entities that were modified, replaced, or deleted
            var toErase = new List<ObjectId>();
            foreach (ObjectId origId in targetBtr)
            {
                if (!keepOrigIds.Contains(origId))
                    toErase.Add(origId);
            }
            foreach (var origId in toErase)
            {
                if (!origId.IsNull && !origId.IsErased)
                {
                    var obj = tr.GetObject(origId, OpenMode.ForWrite);
                    obj.Erase(true);
                }
            }

            // Rebuild DrawOrderTable inside targetBtr
            if (newDefOrder.Count > 1)
            {
                newDefOrder.Sort((a, b) => a.Rank.CompareTo(b.Rank));
                var dot = (DrawOrderTable)tr.GetObject(targetBtr.DrawOrderTableId, OpenMode.ForWrite);
                var col = new ObjectIdCollection(newDefOrder.Select(x => x.DefId).ToArray());
                try { dot.SetRelativeDrawOrder(col); } catch { }
            }

            // Erase temporary working entities and any temporary proxy BTRs
            var tempProxyBtrs = new HashSet<ObjectId>();
            foreach (var kvp in frame.OriginMap)
            {
                if (kvp.Value.IsProxy && !kvp.Value.TempProxyBtrId.IsNull)
                    tempProxyBtrs.Add(kvp.Value.TempProxyBtrId);
            }
            foreach (var wId in frame.WorkingOrder)
            {
                if (!wId.IsNull && !wId.IsErased)
                {
                    tr.GetObject(wId, OpenMode.ForWrite).Erase(true);
                }
            }
            foreach (var pbId in tempProxyBtrs)
            {
                if (!pbId.IsNull && !pbId.IsErased)
                    tr.GetObject(pbId, OpenMode.ForWrite).Erase(true);
            }

            // Erase undo sentinel
            if (!frame.SentinelId.IsNull && !frame.SentinelId.IsErased)
                tr.GetObject(frame.SentinelId, OpenMode.ForWrite).Erase(true);

            // Re-lock layer if we temporarily unlocked it
            if (!frame.UnlockedLayerId.IsNull)
            {
                var ltr = (LayerTableRecord)tr.GetObject(frame.UnlockedLayerId, OpenMode.ForWrite);
                ltr.IsLocked = true;
            }

            // Refresh all references to targetBtr across the drawing AND inside parent working frames
            RefreshAllReferencesToBtr(targetBtr, sess, tr);

            tr.Commit();

            sess.FrameStack.RemoveAt(sess.FrameStack.Count - 1);
            SyncAfterExternalStateChange(sess);

            message = sess.FrameStack.Count > 0
                ? $"Saved \"{frame.BlockName}\"; returned to \"{sess.ActiveFrame!.BlockName}\" (Level {sess.FrameStack.Count})"
                : $"Saved & closed \"{frame.BlockName}\"";
            return true;
        }
        catch (System.Exception ex)
        {
            message = $"Failed to commit \"{frame.BlockName}\": {ex.Message}";
            return false;
        }
        finally
        {
            sess.IsInternalMutation = false;
        }
    }

    private static bool DiscardTopFrameInternal(BlockEditSession sess, out string message)
    {
        var frame = sess.ActiveFrame;
        if (frame is null)
        {
            message = "No active IB session";
            return false;
        }

        var db = sess.Database;
        sess.IsInternalMutation = true;
        try
        {
            using var tr = db.TransactionManager.StartTransaction();
            var tempProxyBtrs = new HashSet<ObjectId>();
            foreach (var kvp in frame.OriginMap)
            {
                if (kvp.Value.IsProxy && !kvp.Value.TempProxyBtrId.IsNull)
                    tempProxyBtrs.Add(kvp.Value.TempProxyBtrId);
            }
            foreach (var wId in frame.WorkingOrder)
            {
                if (!wId.IsNull && !wId.IsErased)
                    tr.GetObject(wId, OpenMode.ForWrite).Erase(true);
            }
            foreach (var pbId in tempProxyBtrs)
            {
                if (!pbId.IsNull && !pbId.IsErased)
                    tr.GetObject(pbId, OpenMode.ForWrite).Erase(true);
            }
            if (!frame.SentinelId.IsNull && !frame.SentinelId.IsErased)
                tr.GetObject(frame.SentinelId, OpenMode.ForWrite).Erase(true);

            if (!frame.UnlockedLayerId.IsNull)
            {
                var ltr = (LayerTableRecord)tr.GetObject(frame.UnlockedLayerId, OpenMode.ForWrite);
                ltr.IsLocked = true;
            }

            if (!frame.TargetRefId.IsNull && !frame.TargetRefId.IsErased)
            {
                if (tr.GetObject(frame.TargetRefId, OpenMode.ForWrite) is BlockReference br)
                    br.RecordGraphicsModified(true);
            }

            tr.Commit();
            sess.FrameStack.RemoveAt(sess.FrameStack.Count - 1);
            SyncAfterExternalStateChange(sess);

            message = sess.FrameStack.Count > 0
                ? $"Discarded edits to \"{frame.BlockName}\"; returned to \"{sess.ActiveFrame!.BlockName}\""
                : $"Discarded edits to \"{frame.BlockName}\"";
            return true;
        }
        catch (System.Exception ex)
        {
            message = $"Failed to discard \"{frame.BlockName}\": {ex.Message}";
            return false;
        }
        finally
        {
            sess.IsInternalMutation = false;
        }
    }

    public static void ResumeAfterExternalEditor(BlockEditSession sess)
    {
        if (!sess.SuspendedForExternal) return;
        sess.SuspendedForExternal = false;

        if (sess.PendingReopenStack is not null)
        {
            RestoreStackFromSuspended(sess);
        }
        else if (sess.FrameStack.Count > 0)
        {
            // Refresh nested dynamic block references inside active working frame
            using (sess.Document.LockDocument())
            using (var tr = sess.Database.TransactionManager.StartTransaction())
            {
                var active = sess.ActiveFrame!;
                foreach (var wId in active.WorkingOrder)
                {
                    if (!wId.IsNull && !wId.IsErased &&
                        tr.GetObject(wId, OpenMode.ForWrite) is BlockReference br)
                    {
                        br.RecordGraphicsModified(true);
                    }
                }
                tr.Commit();
            }
            SyncAfterExternalStateChange(sess);
        }

        if (sess.ActiveFrame is { } af)
        {
            sess.Document.Editor.WriteMessage($"\n[IB] Resumed editing \"{af.BlockName}\" (Level {sess.FrameStack.Count}: {sess.BuildBreadcrumb()}).");
        }
    }

    public static bool ToggleHideRest(BlockEditSession sess)
    {
        sess.HideRestOfModel = !sess.HideRestOfModel;
        try { sess.Document.Editor.Regen(); } catch { }
        sess.Document.Editor.WriteMessage(sess.HideRestOfModel
            ? "\n[IB] Hide Rest of Model: ON (background hidden)."
            : "\n[IB] Hide Rest of Model: OFF (background dimmed).");
        return sess.HideRestOfModel;
    }

    #endregion

    #region Transient Bounding Box HUD

    private static void ClearTransientBox(BlockEditSession sess)
    {
        if (sess.TransientDrawables.Count == 0) return;
        var tm = TransientManager.CurrentTransientManager;
        var vpNums = new IntegerCollection();
        foreach (var d in sess.TransientDrawables)
        {
            try
            {
                tm.EraseTransient(d, vpNums);
                d.Dispose();
            }
            catch { }
        }
        sess.TransientDrawables.Clear();
    }

    private static void RefreshTransientBox(BlockEditSession sess)
    {
        ClearTransientBox(sess);
        var active = sess.ActiveFrame;
        if (active is null || !sess.IsVisuallyActive) return;

        var db = sess.Database;
        Point3d minLocal = new(double.MaxValue, double.MaxValue, double.MaxValue);
        Point3d maxLocal = new(double.MinValue, double.MinValue, double.MinValue);
        bool anyExtents = false;

        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            foreach (var wId in active.WorkingIds)
            {
                if (wId.IsNull || wId.IsErased) continue;
                if (tr.GetObject(wId, OpenMode.ForRead) is not Entity ent) continue;

                try
                {
                    var ext = ent.GeometricExtents;
                    foreach (var corner in GetBoxCorners(ext.MinPoint, ext.MaxPoint))
                    {
                        var lp = corner.TransformBy(active.InverseTransform);
                        minLocal = new Point3d(
                            Math.Min(minLocal.X, lp.X),
                            Math.Min(minLocal.Y, lp.Y),
                            Math.Min(minLocal.Z, lp.Z));
                        maxLocal = new Point3d(
                            Math.Max(maxLocal.X, lp.X),
                            Math.Max(maxLocal.Y, lp.Y),
                            Math.Max(maxLocal.Z, lp.Z));
                        anyExtents = true;
                    }
                }
                catch { }
            }
            tr.Commit();
        }

        if (!anyExtents)
        {
            // Empty block: show small crosshair marker at block origin
            var o = Point3d.Origin.TransformBy(active.WorldTransform);
            double r = 50.0;
            AddTransientDashLine(sess, o + new Vector3d(-r, 0, 0), o + new Vector3d(r, 0, 0), 142);
            AddTransientDashLine(sess, o + new Vector3d(0, -r, 0), o + new Vector3d(0, r, 0), 142);
            return;
        }

        double diag = minLocal.DistanceTo(maxLocal);
        double pad = Math.Max(1e-3, diag * 0.015);
        var pMin = new Point3d(minLocal.X - pad, minLocal.Y - pad, minLocal.Z);
        var pMax = new Point3d(maxLocal.X + pad, maxLocal.Y + pad, maxLocal.Z);

        bool isFlat = Math.Abs(pMax.Z - pMin.Z) < 1e-3;
        var c000 = new Point3d(pMin.X, pMin.Y, pMin.Z).TransformBy(active.WorldTransform);
        var c100 = new Point3d(pMax.X, pMin.Y, pMin.Z).TransformBy(active.WorldTransform);
        var c110 = new Point3d(pMax.X, pMax.Y, pMin.Z).TransformBy(active.WorldTransform);
        var c010 = new Point3d(pMin.X, pMax.Y, pMin.Z).TransformBy(active.WorldTransform);

        AddTransientDashedSegment(sess, c000, c100, 142);
        AddTransientDashedSegment(sess, c100, c110, 142);
        AddTransientDashedSegment(sess, c110, c010, 142);
        AddTransientDashedSegment(sess, c010, c000, 142);

        if (!isFlat)
        {
            var c001 = new Point3d(pMin.X, pMin.Y, pMax.Z).TransformBy(active.WorldTransform);
            var c101 = new Point3d(pMax.X, pMin.Y, pMax.Z).TransformBy(active.WorldTransform);
            var c111 = new Point3d(pMax.X, pMax.Y, pMax.Z).TransformBy(active.WorldTransform);
            var c011 = new Point3d(pMin.X, pMax.Y, pMax.Z).TransformBy(active.WorldTransform);

            AddTransientDashedSegment(sess, c001, c101, 142);
            AddTransientDashedSegment(sess, c101, c111, 142);
            AddTransientDashedSegment(sess, c111, c011, 142);
            AddTransientDashedSegment(sess, c011, c001, 142);
            AddTransientDashedSegment(sess, c000, c001, 142);
            AddTransientDashedSegment(sess, c100, c101, 142);
            AddTransientDashedSegment(sess, c110, c111, 142);
            AddTransientDashedSegment(sess, c010, c011, 142);
        }
    }

    private static void AddTransientDashedSegment(BlockEditSession sess, Point3d a, Point3d b, short colorIndex)
    {
        double len = a.DistanceTo(b);
        if (len < 1e-6) return;

        int segments = 24;
        var dir = (b - a) / len;
        double step = len / segments;
        double dash = step * 0.55;
        for (int i = 0; i < segments; i++)
        {
            var s = a + dir * (i * step);
            var e = a + dir * Math.Min(len, i * step + dash);
            AddTransientDashLine(sess, s, e, colorIndex);
        }
    }

    private static void AddTransientDashLine(BlockEditSession sess, Point3d a, Point3d b, short colorIndex)
    {
        var ln = new Line(a, b) { ColorIndex = colorIndex };
        TransientManager.CurrentTransientManager.AddTransient(
            ln, TransientDrawingMode.DirectTopmost, 0, new IntegerCollection());
        sess.TransientDrawables.Add(ln);
    }

    private static IEnumerable<Point3d> GetBoxCorners(Point3d min, Point3d max)
    {
        yield return new Point3d(min.X, min.Y, min.Z);
        yield return new Point3d(max.X, min.Y, min.Z);
        yield return new Point3d(max.X, max.Y, min.Z);
        yield return new Point3d(min.X, max.Y, min.Z);
        yield return new Point3d(min.X, min.Y, max.Z);
        yield return new Point3d(max.X, min.Y, max.Z);
        yield return new Point3d(max.X, max.Y, max.Z);
        yield return new Point3d(min.X, max.Y, max.Z);
    }

    #endregion

    #region Database & Geometry Utilities

    internal static List<ObjectId> FilterBlockRefs(Database db, ObjectId[] ids)
    {
        var result = new List<ObjectId>();
        using var tr = db.TransactionManager.StartOpenCloseTransaction();
        foreach (var id in ids)
        {
            if (!id.IsNull && !id.IsErased && tr.GetObject(id, OpenMode.ForRead) is BlockReference)
                result.Add(id);
        }
        tr.Commit();
        return result;
    }

    internal static bool TryResolveHandle(Database db, string handleHex, out ObjectId id)
    {
        id = ObjectId.Null;
        try
        {
            long val = Convert.ToInt64(handleHex, 16);
            return db.TryGetObjectId(new Handle(val), out id) && !id.IsNull && !id.IsErased;
        }
        catch
        {
            return false;
        }
    }

    private static bool CreatesCircularReference(
        ObjectId btrId, HashSet<ObjectId> forbidden, Transaction tr, HashSet<ObjectId> visited)
    {
        if (forbidden.Contains(btrId)) return true;
        if (!visited.Add(btrId)) return false;

        if (tr.GetObject(btrId, OpenMode.ForRead) is not BlockTableRecord btr) return false;
        foreach (ObjectId id in btr)
        {
            if (tr.GetObject(id, OpenMode.ForRead) is BlockReference subBr)
            {
                var childBtrId = subBr.IsDynamicBlock ? subBr.DynamicBlockTableRecord : subBr.BlockTableRecord;
                if (CreatesCircularReference(childBtrId, forbidden, tr, visited))
                    return true;
            }
        }
        return false;
    }

    private static List<ObjectId> GetDrawOrderedEntityIds(BlockTableRecord btr, Transaction tr)
    {
        var result = new List<ObjectId>();
        var seen = new HashSet<ObjectId>();
        try
        {
            var dot = (DrawOrderTable)tr.GetObject(btr.DrawOrderTableId, OpenMode.ForRead);
            foreach (ObjectId id in dot.GetFullDrawOrder(0))
            {
                if (!id.IsNull && !id.IsErased && seen.Add(id))
                    result.Add(id);
            }
        }
        catch { }

        foreach (ObjectId id in btr)
        {
            if (!id.IsNull && !id.IsErased && seen.Add(id))
                result.Add(id);
        }
        return result;
    }

    private static Dictionary<ObjectId, int> BuildDrawOrderRankMap(BlockTableRecord space, Transaction tr)
    {
        var map = new Dictionary<ObjectId, int>();
        try
        {
            var dot = (DrawOrderTable)tr.GetObject(space.DrawOrderTableId, OpenMode.ForRead);
            int rank = 0;
            foreach (ObjectId id in dot.GetFullDrawOrder(0))
            {
                if (!map.ContainsKey(id)) map[id] = rank++;
            }
        }
        catch { }
        return map;
    }

    private static ObjectId CreateSentinelXrecord(Database db, Transaction tr)
    {
        var nod = (DBDictionary)tr.GetObject(db.NamedObjectsDictionaryId, OpenMode.ForWrite);
        DBDictionary dict;
        if (nod.Contains(SentinelDictName))
        {
            dict = (DBDictionary)tr.GetObject(nod.GetAt(SentinelDictName), OpenMode.ForWrite);
        }
        else
        {
            dict = new DBDictionary();
            nod.SetAt(SentinelDictName, dict);
            tr.AddNewlyCreatedDBObject(dict, true);
        }

        var xrec = new Xrecord { Data = new ResultBuffer(new TypedValue((int)DxfCode.Text, "IB")) };
        string key = "F_" + Guid.NewGuid().ToString("N")[..12];
        var id = dict.SetAt(key, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
        return id;
    }

    private static void RefreshAllReferencesToBtr(BlockTableRecord btr, BlockEditSession sess, Transaction tr)
    {
        var refreshed = new HashSet<ObjectId>();
        foreach (ObjectId refId in btr.GetBlockReferenceIds(true, false))
        {
            if (refId.IsNull || refId.IsErased || !refreshed.Add(refId)) continue;
            if (tr.GetObject(refId, OpenMode.ForWrite) is BlockReference br)
                br.RecordGraphicsModified(true);
        }

        // Also update nested working references (and sheared proxies) in any parent frames
        foreach (var frame in sess.FrameStack)
        {
            foreach (var wId in frame.WorkingIds)
            {
                if (wId.IsNull || wId.IsErased) continue;
                if (frame.OriginMap.TryGetValue(wId, out var oe) && oe.IsProxy && oe.ProxyOrigDefId == btr.ObjectId)
                {
                    if (!oe.TempProxyBtrId.IsNull && !oe.TempProxyBtrId.IsErased &&
                        tr.GetObject(oe.TempProxyBtrId, OpenMode.ForWrite) is BlockTableRecord proxyBtr)
                    {
                        foreach (ObjectId pSubId in proxyBtr)
                            tr.GetObject(pSubId, OpenMode.ForWrite).Erase(true);
                        EntityTransformer.PopulateShearedProxyBtr(btr, proxyBtr, oe.ProxyBaseWorldTransform, tr, sess.Database);
                    }
                }
                if (!refreshed.Add(wId)) continue;
                if (tr.GetObject(wId, OpenMode.ForWrite) is BlockReference br &&
                    (br.BlockTableRecord == btr.ObjectId || (frame.OriginMap.TryGetValue(wId, out var oe2) && oe2.IsProxy && oe2.ProxyOrigDefId == btr.ObjectId)))
                {
                    br.RecordGraphicsModified(true);
                }
            }
        }
    }

    private static List<(ObjectId SpaceId, ObjectId RootRefId, List<ObjectId> NestedOrigIds)> SnapshotPathForResume(BlockEditSession sess)
    {
        var path = new List<(ObjectId SpaceId, ObjectId RootRefId, List<ObjectId> NestedOrigIds)>();
        if (sess.FrameStack.Count > 0)
        {
            var root = sess.FrameStack[0];
            var nested = new List<ObjectId>();
            for (int i = 1; i < sess.FrameStack.Count; i++)
            {
                var childRefId = sess.FrameStack[i].TargetRefId;
                var parent = sess.FrameStack[i - 1];
                nested.Add(parent.OriginMap.TryGetValue(childRefId, out var oe) ? oe.OrigDefId : ObjectId.Null);
            }
            path.Add((root.SpaceId, root.TargetRefId, nested));
        }
        return path;
    }

    internal static Point3d ComputeAccurateGeometryPoint(BlockReference br, Transaction tr)
    {
        var btr = (BlockTableRecord)tr.GetObject(br.BlockTableRecord, OpenMode.ForRead);
        var xform = br.BlockTransform;

        foreach (ObjectId subId in btr)
        {
            if (tr.GetObject(subId, OpenMode.ForRead) is not Entity sub) continue;
            if (!sub.Visible || sub is AttributeDefinition) continue;

            var ltr = (LayerTableRecord)tr.GetObject(sub.LayerId, OpenMode.ForRead);
            if (ltr.IsOff || ltr.IsFrozen) continue;

            if (sub is Curve curve)
            {
                try
                {
                    double mid = 0.5 * (curve.StartParam + curve.EndParam);
                    if (curve is DbPolyline pl)
                        mid = curve.StartParam + Math.Min(0.5, 0.5 * (pl.EndParam - pl.StartParam));
                    return curve.GetPointAtParameter(mid).TransformBy(xform);
                }
                catch { }
            }
            else if (sub is BlockReference nestedBr)
            {
                return ComputeAccurateGeometryPoint(nestedBr, tr).TransformBy(xform);
            }
        }

        try
        {
            var ext = br.GeometricExtents;
            return new Point3d(
                0.5 * (ext.MinPoint.X + ext.MaxPoint.X),
                0.5 * (ext.MinPoint.Y + ext.MaxPoint.Y),
                0.5 * (ext.MinPoint.Z + ext.MaxPoint.Z));
        }
        catch
        {
            return br.Position;
        }
    }

    internal static bool IsInCurrentLongTransaction(Document doc, Transaction tr, ObjectId id)
    {
        try
        {
            var ltId = CoreApp.LongTransactionManager.CurrentLongTransactionFor(doc);
            if (ltId.IsNull) return false;
            if (tr.GetObject(ltId, OpenMode.ForRead) is LongTransaction lt)
                return lt.WorkSetHas(id, true);
        }
        catch { }
        return false;
    }

    internal static bool IsFileReadOnlyOrLocked(string? filePath)
    {
        if (string.IsNullOrWhiteSpace(filePath)) return false;
        try
        {
            if (!File.Exists(filePath)) return false;
            var attrs = File.GetAttributes(filePath);
            return (attrs & FileAttributes.ReadOnly) != 0;
        }
        catch { return false; }
    }

    internal static Point3d ToUcs(Editor ed, Point3d wcsPt)
    {
        return wcsPt.TransformBy(ed.CurrentUserCoordinateSystem.Inverse());
    }

    private static void EnsureTransparencyDisplayOn(BlockEditSession sess)
    {
        try
        {
            if (sess.FrameStack.Count == 0 && sess.SavedTransparencyDisplay is null)
            {
                object? cur = CoreApp.TryGetSystemVariable("TRANSPARENCYDISPLAY");
                sess.SavedTransparencyDisplay = cur;
                if (cur is not null && Convert.ToInt32(cur) == 0)
                    CoreApp.SetSystemVariable("TRANSPARENCYDISPLAY", 1);
            }
        }
        catch { }
    }

    private static void RestoreTransparencySysVar(BlockEditSession sess)
    {
        try
        {
            if (sess.SavedTransparencyDisplay is not null)
            {
                CoreApp.SetSystemVariable("TRANSPARENCYDISPLAY", sess.SavedTransparencyDisplay);
                sess.SavedTransparencyDisplay = null;
            }
        }
        catch { }
    }

    private static void ReportSubEntityLayerNotices(Database db, ObjectId btrId)
    {
        var locked = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        var hidden = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        using var tr = db.TransactionManager.StartOpenCloseTransaction();
        if (tr.GetObject(btrId, OpenMode.ForRead) is BlockTableRecord btr)
        {
            foreach (ObjectId id in btr)
            {
                if (tr.GetObject(id, OpenMode.ForRead) is Entity ent)
                {
                    var ltr = (LayerTableRecord)tr.GetObject(ent.LayerId, OpenMode.ForRead);
                    if (ltr.IsLocked) locked.Add(ltr.Name);
                    if (ltr.IsOff || ltr.IsFrozen) hidden.Add(ltr.Name);
                }
            }
        }
        tr.Commit();

        var ed = CoreApp.DocumentManager.MdiActiveDocument?.Editor;
        if (ed is null) return;
        if (locked.Count > 0)
            ed.WriteMessage($"\n[IB] Note: Some objects inside block are on locked layer(s): {string.Join(", ", locked)}");
        if (hidden.Count > 0)
            ed.WriteMessage($"\n[IB] Note: Some objects inside block are on OFF/FROZEN layer(s): {string.Join(", ", hidden)}");
    }

    internal static ResultBuffer MakeResult(string code, string? msg = null)
    {
        return msg is null
            ? new ResultBuffer(new TypedValue((int)LispDataType.Text, code))
            : new ResultBuffer(
                new TypedValue((int)LispDataType.Text, code),
                new TypedValue((int)LispDataType.Text, msg));
    }

    private static ResultBuffer MakeResultTrue(string msg)
    {
        return new ResultBuffer(
            new TypedValue((int)LispDataType.T_atom),
            new TypedValue((int)LispDataType.Text, msg));
    }

    private static ResultBuffer MakeResultNilErr(string msg)
    {
        return new ResultBuffer(
            new TypedValue((int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Text, msg));
    }

    #endregion
}

#endregion

#region LISP API Exposure

public class IsolateBlockCommands
{
    [LispFunction("CadSetup:NetIbEnter")]
    public ResultBuffer? NetIbEnter(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;
        var sess = IsolateBlockEngine.GetOrCreateSession(doc);
        return IsolateBlockEngine.EnterInteractiveOrPreselected(sess, null);
    }

    [LispFunction("CadSetup:NetIbEnterHandle")]
    public ResultBuffer? NetIbEnterHandle(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        string? handle = null;
        foreach (TypedValue tv in args)
        {
            if (tv.TypeCode == (short)LispDataType.Text && tv.Value is string s)
            {
                handle = s.Trim();
                break;
            }
        }
        if (string.IsNullOrEmpty(handle)) return null;

        var sess = IsolateBlockEngine.GetOrCreateSession(doc);
        return IsolateBlockEngine.EnterInteractiveOrPreselected(sess, handle);
    }

    [LispFunction("CadSetup:NetIbStepOut")]
    public ResultBuffer? NetIbStepOut(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess))
            return null;
        if (sess.SuspendedForExternal) return null;

        var res = IsolateBlockEngine.StepOutCommand(sess);
        return res.Cast<TypedValue>().Any() ? res : null;
    }

    [LispFunction("CadSetup:NetIbExitAll")]
    public ResultBuffer? NetIbExitAll(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess))
        {
            if (doc is not null && IsolateBlockEngine.ClearPendingIfSuspended(doc.Database))
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.T_atom),
                    new TypedValue((int)LispDataType.Text, "IB exited all levels"));
            return null;
        }

        var res = IsolateBlockEngine.ExitAllCommand(sess);
        return res.Cast<TypedValue>().Any() ? res : null;
    }

    [LispFunction("CadSetup:NetIbDiscard")]
    public ResultBuffer? NetIbDiscard(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess))
            return null;

        var res = IsolateBlockEngine.DiscardCommand(sess);
        return res.Cast<TypedValue>().Any() ? res : null;
    }

    [LispFunction("CadSetup:NetIbToggleHideRest")]
    public ResultBuffer? NetIbToggleHideRest(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess))
            return new ResultBuffer(new TypedValue((int)LispDataType.Text, "NO_SESSION"));

        bool hidden = IsolateBlockEngine.ToggleHideRest(sess);
        return new ResultBuffer(new TypedValue(hidden ? (int)LispDataType.T_atom : (int)LispDataType.Nil));
    }

    [LispFunction("CadSetup:NetIbIsActive")]
    public ResultBuffer? NetIbIsActive(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess))
            return null;
        return sess.IsVisuallyActive ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom)) : null;
    }

    [LispFunction("CadSetup:NetIbHasFrames")]
    public ResultBuffer? NetIbHasFrames(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetAnySession(doc.Database, out var sess))
            return null;
        bool hasAny = sess.FrameStack.Count > 0 || sess.PendingReopenStack is not null || sess.SuspendedForExternal;
        return hasAny ? new ResultBuffer(new TypedValue((int)LispDataType.T_atom)) : null;
    }

    [LispFunction("CadSetup:NetIbResumeAfterExternal")]
    public ResultBuffer? NetIbResumeAfterExternal(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetAnySession(doc.Database, out var sess))
            return null;
        if (!sess.SuspendedForExternal) return null;

        IsolateBlockEngine.ResumeAfterExternalEditor(sess);
        return new ResultBuffer(
            new TypedValue((int)LispDataType.T_atom),
            new TypedValue((int)LispDataType.Text, $"Resumed IB \"{sess.ActiveFrame?.BlockName ?? ""}\""));
    }

    [LispFunction("CadSetup:NetIbStatus")]
    public ResultBuffer? NetIbStatus(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || !IsolateBlockEngine.TryGetActiveSession(doc.Database, out var sess) || sess.FrameStack.Count == 0)
            return null;

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Int32, sess.FrameStack.Count),
            new TypedValue((int)LispDataType.Text, sess.BuildBreadcrumb()),
            new TypedValue(sess.HideRestOfModel ? (int)LispDataType.T_atom : (int)LispDataType.Nil));
    }
}

#endregion

#region Native -REFEDIT IB Engine & LISP API

internal sealed class RefEditStackFrame
{
    public ObjectId RootRefId { get; set; }
    public ObjectId RefIdInParentBtr { get; set; }
    public ObjectId BtrId { get; init; }
    public string BlockName { get; init; } = string.Empty;
    public ObjectId SpaceId { get; init; }
    public Point3d? LastPickPointWcs { get; set; }
    public bool PreferLastPickPoint { get; set; }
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
    public List<(ObjectId RefIdInParentBtr, ObjectId BtrId, string BlockName, Point3d? PickPtWcs, bool HasAttDef)> TailChain { get; init; } = new();
    public List<RefEditStackFrame>? OuterSwitchChain { get; init; }
}

internal sealed class RefEditIbSession
{
    public Database Database { get; }
    public Document Document { get; }
    public List<RefEditStackFrame> Stack { get; } = new();
    public bool HideRestOfModel { get; set; }
    public bool SuspendedForBedit { get; set; }
    public bool SuspendedForSave { get; set; }
    public bool ExitingAll { get; set; }
    public bool PendingRestoreDbmod { get; set; }
    public bool IsInternalCommand { get; set; }
    public int AddedFramesPendingVerify { get; set; }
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

internal static class RefEditIbEngine
{
    private const string TempMarkerAppName = "CADSETUP_REFIB_TMP";
    private const string MissingRegSentinel = "__MISSING__";
    private static readonly Dictionary<Database, RefEditIbSession> _sessions = new();

    public static RefEditIbSession GetOrCreateSession(Document doc)
    {
        IsolateBlockEngine.EnsureDocumentAttached(doc);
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

    public static void RemoveDocumentSession(Database db)
    {
        _sessions.Remove(db);
    }

    public static void ClearAllSessions()
    {
        _sessions.Clear();
    }

    public static void OnSystemStateChanged(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || sess.IsInternalCommand)
            return;

        if (sess.SuspendedForBedit &&
            !BlockEditSession.IsBlockEditorActive() &&
            !BlockEditSession.IsRefEditActive() &&
            string.IsNullOrEmpty(doc.CommandInProgress))
        {
            doc.SendStringToExecute("IB-RESUME ", true, false, false);
            return;
        }

        if (sess.Stack.Count > 0 &&
            !sess.SuspendedForBedit &&
            !sess.SuspendedForSave &&
            sess.PendingTransition is null &&
            !BlockEditSession.IsRefEditActive() &&
            string.IsNullOrEmpty(doc.CommandInProgress))
        {
            CleanupSessionToRoot(sess);
        }
    }

    public static ResultBuffer Enter(RefEditIbSession sess)
    {
        var doc = sess.Document;
        var ed = doc.Editor;
        var db = sess.Database;

        if (BlockEditSession.IsBlockEditorActive())
            return IsolateBlockEngine.MakeResult("ERR", "[IB] Close Block Editor first (UN or BCLOSE) before using IB.");

        bool inRefEdit = BlockEditSession.IsRefEditActive();
        if (inRefEdit && sess.Stack.Count == 0)
            return IsolateBlockEngine.MakeResult("ERR", "[IB] A manual REFEDIT session is already active. Close it first (UN or REFCLOSE).");

        // 1. Check implied selection first
        List<ObjectId> pickedChain = new();
        Point3d? userPickPtWcs = null;

        var implied = ed.SelectImplied();
        if (implied.Status == PromptStatus.OK && implied.Value is { Count: > 0 })
        {
            var blockIds = IsolateBlockEngine.FilterBlockRefs(db, implied.Value.GetObjectIds());
            if (blockIds.Count == 1)
            {
                pickedChain.Add(blockIds[0]);
                try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); } catch { }
            }
            else if (blockIds.Count > 1)
            {
                ed.WriteMessage($"\n[IB] Multiple blocks selected ({blockIds.Count}). Select a single block or Xref.");
                try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); } catch { }
            }
            else
            {
                try { ed.SetImpliedSelection(Array.Empty<ObjectId>()); } catch { }
            }
        }

        // 2. Otherwise prompt interactively (supports [Deep] nested pick inside or outside)
        if (pickedChain.Count == 0)
        {
            string promptMsg = inRefEdit
                ? $"\n[IB L{sess.Stack.Count}: {sess.BuildBreadcrumb()}] Select block to enter/switch or [Deep]: "
                : "\n[IB] Select block/Xref or [Deep]: ";

            var peo = new PromptEntityOptions(promptMsg, "Deep")
            {
                AllowNone = true,
                AllowObjectOnLockedLayer = true
            };
            peo.SetRejectMessage("\nSelected object is not a block or Xref (use [Deep] for nested blocks).");
            peo.AddAllowedClass(typeof(BlockReference), false);

            var per = ed.GetEntity(peo);
            if (per.Status == PromptStatus.Keyword && per.StringResult == "Deep")
            {
                var pneo = new PromptNestedEntityOptions("\n[IB Deep] Pick any geometry inside target nested block: ")
                {
                    AllowNone = false
                };
                var pner = ed.GetNestedEntity(pneo);
                if (pner.Status != PromptStatus.OK)
                    return IsolateBlockEngine.MakeResult("NOOP");

                var containers = pner.GetContainers();
                if (containers is not null && containers.Length > 0)
                {
                    // Reverse [Innermost..Outermost] -> [Outermost..Innermost]
                    for (int i = containers.Length - 1; i >= 0; i--)
                        pickedChain.Add(containers[i]);
                }

                if (!pner.ObjectId.IsNull)
                {
                    using var trCheck = db.TransactionManager.StartOpenCloseTransaction();
                    var pickedObj = trCheck.GetObject(pner.ObjectId, OpenMode.ForRead);
                    if (pickedObj is BlockReference && !pickedChain.Contains(pner.ObjectId))
                        pickedChain.Add(pner.ObjectId);
                    else if (pickedObj is AttributeReference ar && !ar.OwnerId.IsNull && !pickedChain.Contains(ar.OwnerId))
                        pickedChain.Add(ar.OwnerId);
                    trCheck.Commit();
                }

                if (pickedChain.Count == 0)
                    return IsolateBlockEngine.MakeResult("ERR", "[IB Deep] Picked object is not inside any block.");

                userPickPtWcs = pner.PickedPoint.TransformBy(ed.CurrentUserCoordinateSystem);
            }
            else if (per.Status == PromptStatus.OK)
            {
                pickedChain.Add(per.ObjectId);
                userPickPtWcs = per.PickedPoint.TransformBy(ed.CurrentUserCoordinateSystem);
            }
            else
            {
                return IsolateBlockEngine.MakeResult("NOOP");
            }
        }

        // 3. Determine whether outermost pick is inside active -REFEDIT working set or outside (faded)
        bool inWorkSet = false;
        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            if (inRefEdit)
                inWorkSet = IsolateBlockEngine.IsInCurrentLongTransaction(doc, tr, pickedChain[0]);
            tr.Commit();
        }

        // 4. Validate chain pre-flight before closing or mutating anything
        var vRes = ValidateChain(sess, pickedChain, userPickPtWcs, inWorkSet,
            out var frames, out bool isDynamicLeaf, out string dynName,
            out bool isXopenLeaf, out string xopenName, out string errMsg);

        if (!vRes)
            return IsolateBlockEngine.MakeResult("ERR", errMsg);

        if (isXopenLeaf)
        {
            var kw = new PromptKeywordOptions(
                $"\nOpen external file \"{xopenName}\" directly via XOPEN? [Yes/No] <Yes>: ", "Yes No");
            kw.Keywords.Default = "Yes";
            var kRes = ed.GetKeywords(kw);
            if (kRes.Status == PromptStatus.OK && kRes.StringResult == "Yes")
            {
                if (inRefEdit)
                {
                    // Close active IB stack cleanly before XOPEN
                    sess.ExitingAll = true;
                    return new ResultBuffer(
                        new TypedValue((int)LispDataType.Text, "CLOSE_TO_XOPEN"),
                        new TypedValue((int)LispDataType.Text, xopenName));
                }
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "XOPEN"),
                    new TypedValue((int)LispDataType.Text, xopenName));
            }
            return IsolateBlockEngine.MakeResult("NOOP");
        }

        if (isDynamicLeaf)
        {
            if (inRefEdit)
            {
                sess.SuspendedForBedit = true;
                return new ResultBuffer(
                    new TypedValue((int)LispDataType.Text, "CLOSE_TO_BEDIT"),
                    new TypedValue((int)LispDataType.Text, dynName));
            }
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "BEDIT"),
                new TypedValue((int)LispDataType.Text, dynName));
        }

        // 5. Route open/drill/switch
        if (!inRefEdit)
        {
            CaptureSysVarsIfNeeded(sess);
            sess.RollbackStackSnapshot = null;
            sess.Stack.Clear();
            sess.Stack.AddRange(frames);
            sess.AddedFramesPendingVerify = frames.Count;

            PrepareStackForOpen(sess);
            return BuildOpenParamsResult(sess, "OPEN_REFEDIT");
        }

        if (inWorkSet)
        {
            // Drill inward from active frame into picked child (+ optional [Deep] tail)
            if (!BuildInwardPendingTransition(sess, pickedChain, frames, userPickPtWcs, out var pending, out string pErr))
                return IsolateBlockEngine.MakeResult("ERR", pErr);

            sess.PendingTransition = pending;
            return IsolateBlockEngine.MakeResult("CLOSE_TO_DRILL");
        }
        else
        {
            // Clicked a faded outer/root block while inside -REFEDIT: close current and switch cleanly!
            // Special case: if user clicked faded RootRef of the SAME parent chain while inside nested child, reopen that single root level!
            var pending = new PendingRefEditTransition
            {
                IsDrillInward = false,
                OuterSwitchChain = frames
            };
            sess.PendingTransition = pending;
            return IsolateBlockEngine.MakeResult("CLOSE_TO_SWITCH");
        }
    }

    public static void PrepareBeforeClose(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess)) return;
        if (sess.Stack.Count > 0)
            sess.Stack[^1].PreferLastPickPoint = false;
        CleanTempMarkersBeforeClose(sess);
    }

    public static ResultBuffer? ResolvePendingAndGetOpenParams(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess))
            return null;

        var pt = sess.PendingTransition;
        sess.PendingTransition = null;
        if (pt is null)
            return IsolateBlockEngine.MakeResult("ERR", "[IB] No pending transition to resolve.");

        // Save snapshot for rollback in case -REFEDIT fails on next open
        sess.RollbackStackSnapshot = sess.Stack.ToList();

        if (pt.IsDrillInward)
        {
            var resolvedChildRefId = ResolveChildRefInParentBtr(sess, pt, out string resolveErr);
            if (resolvedChildRefId.IsNull)
            {
                CleanupSessionToRoot(sess);
                return IsolateBlockEngine.MakeResult("ERR", resolveErr);
            }

            bool hasTail = pt.TailChain.Count > 0;
            var childFrame = new RefEditStackFrame
            {
                RootRefId = ObjectId.Null,
                RefIdInParentBtr = resolvedChildRefId,
                BtrId = pt.ChildBtrId,
                BlockName = pt.ChildBlockName,
                SpaceId = sess.Stack[0].SpaceId,
                LastPickPointWcs = !hasTail ? pt.PickPtWcs : null,
                PreferLastPickPoint = !hasTail && pt.PickPtWcs.HasValue,
                HasAttDef = pt.ChildHasAttDef
            };
            sess.Stack.Add(childFrame);

            for (int i = 0; i < pt.TailChain.Count; i++)
            {
                var tail = pt.TailChain[i];
                bool isLastTail = (i == pt.TailChain.Count - 1);
                sess.Stack.Add(new RefEditStackFrame
                {
                    RootRefId = ObjectId.Null,
                    RefIdInParentBtr = tail.RefIdInParentBtr,
                    BtrId = tail.BtrId,
                    BlockName = tail.BlockName,
                    SpaceId = sess.Stack[0].SpaceId,
                    LastPickPointWcs = isLastTail ? tail.PickPtWcs : null,
                    PreferLastPickPoint = isLastTail && tail.PickPtWcs.HasValue,
                    HasAttDef = tail.HasAttDef
                });
            }
            sess.AddedFramesPendingVerify = 1 + pt.TailChain.Count;
        }
        else if (pt.OuterSwitchChain is { Count: > 0 } outerChain)
        {
            sess.Stack.Clear();
            sess.Stack.AddRange(outerChain);
            sess.AddedFramesPendingVerify = outerChain.Count;
        }

        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "OPEN_REFEDIT");
    }

    public static ResultBuffer HandleAfterOpen(Document doc, bool ok)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess))
            return IsolateBlockEngine.MakeResult(ok ? "OK" : "ERR", ok ? "" : "[IB] No active session.");

        if (!ok || !BlockEditSession.IsRefEditActive())
        {
            string diag = BuildFailureDiagnostics(sess);
            EraseAllTrackedEmptyMarkers(sess);

            if (sess.PendingRestoreDbmod)
            {
                try { doc.PopDbmod(); } catch { }
                sess.PendingRestoreDbmod = false;
            }

            CleanupSessionToRoot(sess);

            return IsolateBlockEngine.MakeResult("ERR",
                $"[IB] AutoCAD -REFEDIT could not open this block (run IBNET if block has unsupported geometry/constraints). {diag}");
        }

        sess.RollbackStackSnapshot = null;
        sess.AddedFramesPendingVerify = 0;

        if (sess.PendingRestoreDbmod)
        {
            try { doc.PopDbmod(); } catch { }
            sess.PendingRestoreDbmod = false;
        }

        if (sess.Stack.Count == 0)
            return IsolateBlockEngine.MakeResult("OK", "\n[IB] RefEdit opened.");

        var active = sess.Stack[^1];
        active.PreferLastPickPoint = false;
        string hideState = sess.HideRestOfModel ? " | Hide Rest: ON" : "";
        return IsolateBlockEngine.MakeResult("OK",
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
        sess.AddedFramesPendingVerify = 0;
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
        sess.AddedFramesPendingVerify = 0;
        PrepareStackForOpen(sess);
        return BuildOpenParamsResult(sess, "REOPEN");
    }

    public static ResultBuffer? ResumeAfterBedit(Document doc)
    {
        if (!_sessions.TryGetValue(doc.Database, out var sess) || !sess.SuspendedForBedit)
            return null;

        sess.SuspendedForBedit = false;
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

        if (!BlockEditSession.IsRefEditActive())
        {
            if (sess.SuspendedForBedit || sess.SuspendedForSave || sess.Stack.Count > 0)
            {
                if (BlockEditSession.IsBlockEditorActive())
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
        if (sess.ExitingAll && !BlockEditSession.IsRefEditActive() && !BlockEditSession.IsBlockEditorActive())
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

    #region Private Helpers

    private static bool ValidateChain(
        RefEditIbSession sess,
        List<ObjectId> chain,
        Point3d? userPickPtWcs,
        bool inWorkSet,
        out List<RefEditStackFrame> frames,
        out bool isDynamicLeaf,
        out string dynName,
        out bool isXopenLeaf,
        out string xopenName,
        out string errMsg)
    {
        frames = new List<RefEditStackFrame>();
        isDynamicLeaf = false;
        dynName = string.Empty;
        isXopenLeaf = false;
        xopenName = string.Empty;
        errMsg = string.Empty;

        var db = sess.Database;
        using var tr = db.TransactionManager.StartOpenCloseTransaction();

        ObjectId rootSpaceId = db.CurrentSpaceId;
        var seenBtrs = new HashSet<ObjectId>();

        for (int i = 0; i < chain.Count; i++)
        {
            if (tr.GetObject(chain[i], OpenMode.ForRead) is not BlockReference br)
            {
                errMsg = "[IB] Selected object is not a block reference.";
                tr.Commit();
                return false;
            }

            if (i == 0)
                rootSpaceId = br.BlockId;

            if (br is MInsertBlock minsert && (minsert.Columns > 1 || minsert.Rows > 1))
            {
                errMsg = "[IB] MINSERT arrays are not supported by -REFEDIT. Run IBNET to edit in-place.";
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
            bool isLast = (i == chain.Count - 1);

            if (br.IsDynamicBlock)
            {
                if (!isLast)
                {
                    errMsg = $"[IB] Block \"{blkName}\" in chain is a Dynamic Block; select it directly to open in BEDIT.";
                    tr.Commit();
                    return false;
                }
                if (blkName.Contains('|'))
                {
                    errMsg = $"[IB] Dynamic block \"{blkName}\" belongs to an Xref and cannot be edited in host BEDIT.";
                    tr.Commit();
                    return false;
                }
                isDynamicLeaf = true;
                dynName = blkName;
                tr.Commit();
                return true;
            }

            if (btr.IsAnonymous)
            {
                errMsg = $"[IB] Anonymous block \"{blkName}\" is not supported by -REFEDIT. Run IBNET to edit in-place.";
                tr.Commit();
                return false;
            }

            var kind = EntityTransformer.Classify(br.BlockTransform);
            if (!kind.IsUniform || kind.IsSingular)
            {
                if (btr.IsFromExternalReference && isLast)
                {
                    sess.Document.Editor.WriteMessage(
                        $"\n[IB] Notice: Xref \"{blkName}\" is non-uniformly scaled and cannot open in -REFEDIT.");
                    isXopenLeaf = true;
                    xopenName = blkName;
                    tr.Commit();
                    return true;
                }
                errMsg = $"[IB] Block \"{blkName}\" is non-uniformly scaled and not supported by -REFEDIT. Run IBNET to edit in-place.";
                tr.Commit();
                return false;
            }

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
                if (IsolateBlockEngine.IsFileReadOnlyOrLocked(xrefPath))
                {
                    errMsg = $"[IB] Xref \"{blkName}\" is read-only or locked by another session ({xrefPath}).";
                    tr.Commit();
                    return false;
                }

                if (xDb is not null && !xDb.XrefEditEnabled)
                {
                    if (isLast)
                    {
                        sess.Document.Editor.WriteMessage(
                            $"\n[IB] Notice: Xref \"{blkName}\" has XEDIT=0 disabled.");
                        isXopenLeaf = true;
                        xopenName = blkName;
                        tr.Commit();
                        return true;
                    }
                    errMsg = $"[IB] Xref \"{blkName}\" in nesting chain has XEDIT=0 disabled.";
                    tr.Commit();
                    return false;
                }
            }

            if (!seenBtrs.Add(btr.ObjectId))
            {
                errMsg = $"[IB] Circular reference detected involving block \"{blkName}\".";
                tr.Commit();
                return false;
            }

            frames.Add(new RefEditStackFrame
            {
                RootRefId = (!inWorkSet && i == 0) ? chain[0] : ObjectId.Null,
                RefIdInParentBtr = (!inWorkSet && i == 0) ? ObjectId.Null : chain[i],
                BtrId = btr.ObjectId,
                BlockName = blkName,
                SpaceId = rootSpaceId,
                LastPickPointWcs = isLast ? userPickPtWcs : null,
                PreferLastPickPoint = isLast && userPickPtWcs.HasValue,
                HasAttDef = btr.HasAttributeDefinitions
            });
        }

        tr.Commit();
        return frames.Count > 0;
    }

    private static bool BuildInwardPendingTransition(
        RefEditIbSession sess,
        List<ObjectId> pickedChain,
        List<RefEditStackFrame> validatedFrames,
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

        if (tr.GetObject(pickedChain[0], OpenMode.ForRead) is not BlockReference childWorkBr)
        {
            errMsg = "[IB] Picked child is no longer valid.";
            tr.Commit();
            return false;
        }

        ObjectId originChildRefId = ObjectId.Null;
        try { originChildRefId = lt.OriginObject(pickedChain[0]); } catch { }

        var preExisting = new HashSet<ObjectId>();
        if (originChildRefId.IsNull && tr.GetObject(parentFrame.BtrId, OpenMode.ForRead) is BlockTableRecord parentBtr)
        {
            foreach (ObjectId id in parentBtr)
            {
                if (tr.GetObject(id, OpenMode.ForRead) is BlockReference exBr)
                {
                    var exDef = exBr.IsDynamicBlock ? exBr.DynamicBlockTableRecord : exBr.BlockTableRecord;
                    if (exDef == validatedFrames[0].BtrId)
                        preExisting.Add(id);
                }
            }
        }

        var tail = new List<(ObjectId RefIdInParentBtr, ObjectId BtrId, string BlockName, Point3d? PickPtWcs, bool HasAttDef)>();
        for (int i = 1; i < validatedFrames.Count; i++)
        {
            var vf = validatedFrames[i];
            tail.Add((vf.RefIdInParentBtr, vf.BtrId, vf.BlockName, vf.LastPickPointWcs, vf.HasAttDef));
        }

        pending = new PendingRefEditTransition
        {
            IsDrillInward = true,
            OriginChildRefId = originChildRefId,
            ChildBtrId = validatedFrames[0].BtrId,
            ChildBlockName = validatedFrames[0].BlockName,
            ChildHasAttDef = validatedFrames[0].HasAttDef,
            ChildLocalPosInParent = childWorkBr.Position.TransformBy(parentWorldXform.Inverse()),
            PickPtWcs = userPickPtWcs,
            PreExistingChildIds = preExisting,
            TailChain = tail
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
        catch { }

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
        catch { }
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
        catch { }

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
        catch { }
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
        EnsureTempMarkerIfEmpty(sess, sess.Stack[^1].BtrId);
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

    private static void EnsureTempMarkerIfEmpty(RefEditIbSession sess, ObjectId btrId)
    {
        if (btrId.IsNull || btrId.IsErased) return;
        bool addedMarker = false;
        using (var tr = sess.Database.TransactionManager.StartOpenCloseTransaction())
        {
            if (tr.GetObject(btrId, OpenMode.ForRead) is not BlockTableRecord btr)
            {
                tr.Commit();
                return;
            }

            bool hasVisibleEntity = false;
            foreach (ObjectId id in btr)
            {
                if (id.IsNull || id.IsErased) continue;
                if (tr.GetObject(id, OpenMode.ForRead) is Entity ent)
                {
                    if (ent is AttributeDefinition att)
                    {
                        if (!att.Invisible) { hasVisibleEntity = true; break; }
                    }
                    else if (ent.Visible)
                    {
                        var ltr = (LayerTableRecord)tr.GetObject(ent.LayerId, OpenMode.ForRead);
                        if (!ltr.IsOff && !ltr.IsFrozen)
                        {
                            hasVisibleEntity = true;
                            break;
                        }
                    }
                }
            }

            if (!hasVisibleEntity)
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

                btr.UpgradeOpen();
                var pt = new DBPoint(btr.Origin);
                pt.Layer = "0";
                pt.XData = new ResultBuffer(
                    new TypedValue((int)DxfCode.ExtendedDataRegAppName, TempMarkerAppName),
                    new TypedValue((int)DxfCode.ExtendedDataInteger16, 1));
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
            catch { }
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
            catch { }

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
        sess.SuspendedForSave = false;
        sess.ExitingAll = false;
        sess.PendingTransition = null;
        sess.RollbackStackSnapshot = null;
        sess.AddedFramesPendingVerify = 0;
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

    private static Point3d? ComputeBestNestedPickPointWcs(RefEditIbSession sess, Transaction tr)
    {
        if (sess.Stack.Count == 0) return null;
        if (!TryComputeWorldTransform(sess.Stack, tr, out var worldXform)) return null;

        var targetFrame = sess.Stack[^1];
        if (targetFrame.BtrId.IsNull || targetFrame.BtrId.IsErased ||
            tr.GetObject(targetFrame.BtrId, OpenMode.ForRead) is not BlockTableRecord btr)
            return targetFrame.LastPickPointWcs;

        // Capture active viewport view rectangle in DCS to prefer on-screen geometry points
        Func<Point3d, bool> isInView = BuildViewVisibilityChecker(sess.Document.Editor);

        // Collect child BlockReference extents inside target BTR so we avoid landing on a deeper nested block when possible
        var childBoxes = new List<Extents3d>();
        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is BlockReference childBr)
            {
                try { childBoxes.Add(childBr.GeometricExtents); } catch { }
            }
        }

        Point3d? bestInView = null;
        Point3d? bestOutChild = null;
        Point3d? firstDirect = null;
        Point3d? firstAtt = null;

        void ConsiderLocalPoint(Point3d localPt, bool isAttDef)
        {
            var wcs = localPt.TransformBy(worldXform);
            if (isAttDef)
            {
                firstAtt ??= wcs;
                return;
            }
            firstDirect ??= wcs;
            bool outChild = !IsPointInsideAnyExtents(localPt, childBoxes);
            bool inView = isInView(wcs);
            if (inView && outChild)
                bestInView ??= wcs;
            else if (outChild)
                bestOutChild ??= wcs;
            else if (inView)
                bestInView ??= wcs;
        }

        foreach (ObjectId id in btr)
        {
            if (id.IsNull || id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead) is not Entity ent) continue;
            if (!ent.Visible || ent is BlockReference) continue;

            var ltr = (LayerTableRecord)tr.GetObject(ent.LayerId, OpenMode.ForRead);
            if (ltr.IsOff || ltr.IsFrozen) continue;

            if (ent is AttributeDefinition attDef)
            {
                if (!attDef.Invisible)
                {
                    ConsiderLocalPoint(TryGetExtentsMidpoint(attDef) ?? attDef.Position, isAttDef: true);
                }
                continue;
            }

            if (ent is Curve curve)
            {
                try
                {
                    double start = curve.StartParam, end = curve.EndParam;
                    if (Math.Abs(end - start) > 1e-9)
                    {
                        double[] fracs = { 0.5, 0.25, 0.75, 0.1, 0.9 };
                        foreach (double f in fracs)
                        {
                            var localPt = curve.GetPointAtParameter(start + f * (end - start));
                            ConsiderLocalPoint(localPt, isAttDef: false);
                            if (bestInView.HasValue && !IsPointInsideAnyExtents(localPt, childBoxes) && isInView(bestInView.Value))
                                return bestInView;
                        }
                    }
                    else
                    {
                        ConsiderLocalPoint(curve.StartPoint, isAttDef: false);
                    }
                }
                catch { }
            }
            else if (ent is Hatch hatch)
            {
                foreach (var hPt in ExtractHatchSamplePoints(hatch))
                    ConsiderLocalPoint(hPt, isAttDef: false);
            }
            else if (ent is Solid solid)
            {
                ConsiderLocalPoint(MidPoint3d(solid.GetPointAt(0), solid.GetPointAt(1)), isAttDef: false);
                ConsiderLocalPoint(solid.GetPointAt(0), isAttDef: false);
            }
            else if (ent is Trace trace)
            {
                ConsiderLocalPoint(MidPoint3d(trace.GetPointAt(0), trace.GetPointAt(1)), isAttDef: false);
            }
            else if (ent is Face face)
            {
                ConsiderLocalPoint(MidPoint3d(face.GetVertexAt(0), face.GetVertexAt(1)), isAttDef: false);
            }
            else if (ent is Ray ray)
            {
                ConsiderLocalPoint(ray.BasePoint + ray.UnitDir, isAttDef: false);
            }
            else if (ent is Xline xline)
            {
                ConsiderLocalPoint(xline.BasePoint, isAttDef: false);
            }
            else if (ent is DBPoint dbPt)
            {
                ConsiderLocalPoint(dbPt.Position, isAttDef: false);
            }
            else
            {
                var mid = TryGetExtentsMidpoint(ent);
                if (mid.HasValue)
                    ConsiderLocalPoint(mid.Value, isAttDef: false);
            }
        }

        if (bestInView.HasValue) return bestInView;
        if (bestOutChild.HasValue) return bestOutChild;
        if (firstDirect.HasValue) return firstDirect;
        if (firstAtt.HasValue) return firstAtt;
        if (targetFrame.LastPickPointWcs.HasValue) return targetFrame.LastPickPointWcs.Value;

        // Target only has nested children: descend cleanly for a real point on first child
        ObjectId tailRefId = sess.Stack.Count == 1 ? sess.Stack[0].RootRefId : targetFrame.RefIdInParentBtr;
        if (!tailRefId.IsNull && !tailRefId.IsErased && tr.GetObject(tailRefId, OpenMode.ForRead) is BlockReference leafBr)
        {
            var localChildPt = IsolateBlockEngine.ComputeAccurateGeometryPoint(leafBr, tr);
            var parentOnlyXform = Matrix3d.Identity;
            if (sess.Stack.Count > 1 && TryComputeWorldTransform(sess.Stack.Take(sess.Stack.Count - 1).ToList(), tr, out var px))
                parentOnlyXform = px;
            return localChildPt.TransformBy(parentOnlyXform);
        }

        return btr.Origin.TransformBy(worldXform);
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
                        pts.Add(new Point3d(0.5 * (p0.X + p1.X), 0.5 * (p0.Y + p1.Y), 0.5 * (p0.Z + p1.Z)));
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
        catch { }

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
            return new Point3d(
                0.5 * (ext.MinPoint.X + ext.MaxPoint.X),
                0.5 * (ext.MinPoint.Y + ext.MaxPoint.Y),
                0.5 * (ext.MinPoint.Z + ext.MaxPoint.Z));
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

    private static ResultBuffer BuildOpenParamsResult(RefEditIbSession sess, string verb)
    {
        var ed = sess.Document.Editor;
        using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();

        var rootFrame = sess.Stack[0];
        var targetFrame = sess.Stack[^1];
        string rootHandle = rootFrame.RootRefId.Handle.ToString();
        int nextCount = sess.Stack.Count - 1;
        int hasAtt = targetFrame.HasAttDef ? 1 : 0;

        Point3d? wcsPt = (targetFrame.PreferLastPickPoint && targetFrame.LastPickPointWcs.HasValue)
            ? targetFrame.LastPickPointWcs.Value
            : ComputeBestNestedPickPointWcs(sess, tr);

        Point3d? ptUcs = wcsPt.HasValue ? IsolateBlockEngine.ToUcs(ed, wcsPt.Value) : null;

        tr.Commit();

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, verb),
            new TypedValue((int)LispDataType.Text, rootHandle),
            ptUcs.HasValue
                ? new TypedValue((int)LispDataType.Point3d, ptUcs.Value)
                : new TypedValue((int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Int32, nextCount),
            new TypedValue((int)LispDataType.Int32, hasAtt),
            new TypedValue((int)LispDataType.Text, targetFrame.BlockName),
            new TypedValue(sess.HideRestOfModel ? (int)LispDataType.T_atom : (int)LispDataType.Nil),
            new TypedValue((int)LispDataType.Text, sess.BuildBreadcrumb()),
            new TypedValue((int)LispDataType.Int32, sess.Stack.Count));
    }

    private static string BuildFailureDiagnostics(RefEditIbSession sess)
    {
        if (sess.Stack.Count == 0) return "[No active stack]";
        try
        {
            using var tr = sess.Database.TransactionManager.StartOpenCloseTransaction();
            var root = sess.Stack[0];
            var target = sess.Stack[^1];
            string scaleInfo = "?";
            string layerInfo = "?";
            string spaceName = "?";
            string dynInfo = "?";

            if (!root.RootRefId.IsNull && !root.RootRefId.IsErased &&
                tr.GetObject(root.RootRefId, OpenMode.ForRead) is BlockReference br)
            {
                var sc = br.ScaleFactors;
                scaleInfo = $"({sc.X:G6},{sc.Y:G6},{sc.Z:G6})";
                dynInfo = br.IsDynamicBlock.ToString();
                if (tr.GetObject(br.LayerId, OpenMode.ForRead) is LayerTableRecord ltr)
                    layerInfo = $"{ltr.Name}(Lock={ltr.IsLocked},Off={ltr.IsOff},Frz={ltr.IsFrozen})";
                if (tr.GetObject(br.BlockId, OpenMode.ForRead) is BlockTableRecord spBtr)
                    spaceName = spBtr.Name;
            }

            string btrInfo = "?";
            if (!target.BtrId.IsNull && !target.BtrId.IsErased &&
                tr.GetObject(target.BtrId, OpenMode.ForRead) is BlockTableRecord tbtr)
            {
                int cnt = 0;
                foreach (ObjectId _ in tbtr) cnt++;
                btrInfo = $"Anon={tbtr.IsAnonymous},Xref={tbtr.IsFromExternalReference},Layout={tbtr.IsLayout},Ents={cnt}";
            }
            tr.Commit();
            return $"[Ref=\"{target.BlockName}\" H={root.RootRefId.Handle} Depth={sess.Stack.Count} Space={spaceName} Scale={scaleInfo} Dyn={dynInfo} Layer={layerInfo} {btrInfo}]";
        }
        catch (System.Exception ex)
        {
            return $"[DiagErr={ex.Message}]";
        }
    }

    #endregion
}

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
        if (args is not null)
        {
            foreach (TypedValue tv in args)
            {
                if (tv.TypeCode == (short)LispDataType.Int32 || tv.TypeCode == (short)LispDataType.Int16)
                {
                    ok = Convert.ToInt32(tv.Value) != 0;
                    break;
                }
                if (tv.TypeCode == (short)LispDataType.T_atom)
                {
                    ok = true;
                    break;
                }
            }
        }
        return RefEditIbEngine.HandleAfterOpen(doc, ok);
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
        return sess.HideRestOfModel && BlockEditSession.IsRefEditActive()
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
