#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_ScA2dEngine.cs - High-Speed ACIS/B-Rep Native Projection, Single-Pass
//                         Decomposer, Planar Section Slice, Elevation Fill,
//                         Region-to-Hatch & Crash-Proof Debris Sweep Engine
// Layer   : DotNet (Level 5) for Commands\14_SolidCraftA2DProjectorLink
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_ScA2dEngine.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD & acdbmgdbrep
//            references come from Directory.Build.props)
// LISP API:
//   CadSetup:ScA2dFilterValidSolids (handleList)
//     -> (validHandles skippedCount)
//   CadSetup:ScA2dDecomposeSolids   (rootHandle treeRulesList)
//     -> (solidMetaList otherHandles skippedCount)
//   CadSetup:ScA2dSectionSlice      (solidHandles p0 xAx yAx zAx origin byLayerInt secLayer)
//     -> (cutRegionHandles bgSolidHandles skippedCount)
//   CadSetup:ScA2dColorizeSolprof   (blkName isHidInt solidHandles origin xAx yAx zAx tol)
//     -> coloredCount
//   CadSetup:ScA2dBuildElevFill     (solidHandles cutRegHandles origin xAx yAx zAx modeStr byLayerInt elevLayer)
//     -> (elevRegHandles skippedCount)
//   CadSetup:ScA2dHatchFromRegion   (regHandle patTypeInt patName scaleVal angRad)
//     -> ((hatchHandle ...) outcomeStr detailStr)
//   CadSetup:ScA2dTagDebris         (handleList) -> taggedCount
//   CadSetup:ScA2dSweepDebris       ()           -> sweptCount
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using Autodesk.AutoCAD.BoundaryRepresentation;
using Autodesk.AutoCAD.Colors;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using BrepFace = Autodesk.AutoCAD.BoundaryRepresentation.Face;
using BrepEdge = Autodesk.AutoCAD.BoundaryRepresentation.Edge;
using BrepLoop = Autodesk.AutoCAD.BoundaryRepresentation.BoundaryLoop;
using GeSurface = Autodesk.AutoCAD.Geometry.Surface;

[assembly: CommandClass(typeof(CadSetup.DotNet.ScA2dEngineCommands))]

namespace CadSetup.DotNet;

public class ScA2dEngineCommands
{
    internal const string TempDebrisXrecName = "SCA2D_TEMP_DEBRIS";
    internal const string ViewTagXrecName    = "SCA2D_VIEW_TAG";
    internal const string TempWorkLayerName  = "_SCA2D_TEMP_WORK";

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[ScA2dEngine DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { /* Avoid recursive failure when editor is unavailable. */ }
    }

    // ======================================================================
    // LISP API 1: Native ACIS Solid Pre-Validation (Zero 0xC0000005 Slivers)
    // Uses fast GeometricExtents + MassProperties.Volume (zero new Brep(s)!)
    // (CadSetup:ScA2dFilterValidSolids handleList) -> (validHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:ScA2dFilterValidSolids")]
    public ResultBuffer? ScA2dFilterValidSolids(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var top = SplitTopLevelArgs(args);
        if (top.Count < 1) return null;
        var handles = ExtractStrings(top[0]);

        var valid = new List<string>(handles.Count);
        int skipped = 0;

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            foreach (string h in handles)
            {
                if (TryResolveHandle(db, h, out ObjectId id) &&
                    tr.GetObject(id, OpenMode.ForRead, false) is Solid3d s &&
                    IsValidSolid3d(s, out _))
                {
                    valid.Add(h);
                }
                else
                {
                    skipped++;
                }
            }
            tr.Commit();
        }
        return BuildPairListResult(valid, skipped);
    }

    // ======================================================================
    // LISP API 1B: Single-Pass Native 3D Block Decomposer + Color/Provenance Baker
    // Explodes staged 3D BlockReference (or Solid3d) ONCE per build into validated
    // WCS Solid3d clones on _SCA2D_TEMP_WORK tagged SCA2D_TEMP_DEBRIS with true
    // effective colors baked BEFORE layer change, plus per-solid provenance!
    // (CadSetup:ScA2dDecomposeSolids rootHandle treeRulesList)
    //   treeRulesList: ((compName effVis effMode effOpac hideViewsCsv matOvr) ...)
    //   -> (solidMetaList otherHandles skippedCount)
    //      each solidMeta: (handle compName effMode effOpac hideCsv rgbStr origLayer minPt maxPt vol)
    // ======================================================================
    private sealed record TreeRule(string Vis, string Mode, int Opac, string HideCsv, string MatOvr);

    private sealed record DecomposedSolidInfo(
        string Handle,
        string CompName,
        string Mode,
        int Opac,
        string HideCsv,
        string RgbStr,
        string OrigLayer,
        Point3d MinPt,
        Point3d MaxPt,
        double Volume);

    [LispFunction("CadSetup:ScA2dDecomposeSolids")]
    public ResultBuffer? ScA2dDecomposeSolids(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var top = SplitTopLevelArgs(args);
        if (top.Count < 1) return null;
        string rootHandle = ExtractString(top[0], "");
        if (string.IsNullOrWhiteSpace(rootHandle)) return null;

        // Parse optional nested treeRulesList: ((compName effVis effMode effOpac hideCsv matOvr) ...)
        var rules = new Dictionary<string, TreeRule>(StringComparer.OrdinalIgnoreCase);
        if (top.Count >= 2)
        {
            foreach (var row in ExtractNestedLists(top[1]))
            {
                if (row.Count >= 4)
                {
                    string cn = ExtractString(new List<TypedValue> { row[0] }, "").Trim();
                    string vis = ExtractString(new List<TypedValue> { row[1] }, "ON").Trim().ToUpperInvariant();
                    string mode = ExtractString(new List<TypedValue> { row[2] }, "NORMAL").Trim().ToUpperInvariant();
                    int opac = Math.Clamp(ExtractInt(new List<TypedValue> { row[3] }, 100), 0, 100);
                    string hideCsv = row.Count >= 5 ? ExtractString(new List<TypedValue> { row[4] }, "-").Trim().ToUpperInvariant() : "-";
                    string matOvr = row.Count >= 6 ? ExtractString(new List<TypedValue> { row[5] }, "-").Trim() : "-";
                    if (!string.IsNullOrEmpty(cn))
                        rules[cn] = new TreeRule(vis, mode, opac, hideCsv, matOvr);
                }
            }
        }

        var db = doc.Database;
        if (!TryResolveHandle(db, rootHandle, out ObjectId rootId)) return null;

        var solidsOut = new List<DecomposedSolidInfo>();
        var othersOut = new List<string>();
        int skipped = 0;

        using (var tr = db.TransactionManager.StartTransaction())
        {
            EnsureLayerExists(db, tr, TempWorkLayerName);
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);
            var activeStack = new HashSet<ObjectId>();

            string MergeHideCsv(string a, string b)
            {
                if (string.IsNullOrWhiteSpace(a) || a == "-") return string.IsNullOrWhiteSpace(b) ? "-" : b;
                if (string.IsNullOrWhiteSpace(b) || b == "-") return a;
                if (a == "ALL" || b == "ALL") return "ALL";
                var set = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
                foreach (var s in a.Split(',')) { var t = s.Trim(); if (t.Length > 0 && t != "-") set.Add(t); }
                foreach (var s in b.Split(',')) { var t = s.Trim(); if (t.Length > 0 && t != "-") set.Add(t); }
                return set.Count == 0 ? "-" : string.Join(",", set);
            }

            void WalkEntity(
                Entity ent,
                Matrix3d parentXf,
                Color parentByBlockColor,
                string parentLayer,
                string compName,
                string inhMode,
                int inhOpac,
                string inhHide,
                string inhMatOvr,
                int depth)
            {
                if (ent.IsErased || depth > 16) return;

                Color effCol = ResolveEffectiveColorWithParent(db, tr, ent, parentByBlockColor, parentLayer);
                string effLay = string.Equals(ent.Layer, "0", StringComparison.OrdinalIgnoreCase) && !string.IsNullOrEmpty(parentLayer)
                    ? parentLayer
                    : ent.Layer;

                if (ent is BlockReference br)
                {
                    if (!br.Visible) return;
                    ObjectId btrId = br.DynamicBlockTableRecord.IsNull ? br.BlockTableRecord : br.DynamicBlockTableRecord;
                    if (btrId.IsNull || btrId.IsErased || !activeStack.Add(btrId)) return;

                    try
                    {
                        var btr = (BlockTableRecord)tr.GetObject(btrId, OpenMode.ForRead, false);
                        if (btr.IsLayout) return;

                        string bName = btr.Name;
                        string curMode = inhMode;
                        int curOpac = inhOpac;
                        string curHide = inhHide;
                        string curMat = inhMatOvr;

                        if (rules.TryGetValue(bName, out var rule))
                        {
                            if (rule.Vis == "OFF" || rule.Mode == "DISABLE") return;
                            if (rule.Mode == "REF") curMode = "REF";
                            curOpac = Math.Min(curOpac, rule.Opac);
                            curHide = MergeHideCsv(curHide, rule.HideCsv);
                            if (!string.IsNullOrWhiteSpace(rule.MatOvr) && rule.MatOvr != "-")
                                curMat = rule.MatOvr;
                        }

                        Matrix3d curXf = parentXf * br.BlockTransform;
                        foreach (ObjectId childId in btr)
                        {
                            if (childId.IsErased) continue;
                            if (tr.GetObject(childId, OpenMode.ForRead, false) is Entity childEnt)
                            {
                                WalkEntity(childEnt, curXf, effCol, effLay, bName, curMode, curOpac, curHide, curMat, depth + 1);
                            }
                        }
                    }
                    finally
                    {
                        activeStack.Remove(btrId);
                    }
                    return;
                }

                if (ent is Solid3d srcSolid)
                {
                    Solid3d? clone = null;
                    try
                    {
                        clone = srcSolid.Clone() as Solid3d;
                        if (clone is null) { skipped++; return; }
                        if (!parentXf.IsEqualTo(Matrix3d.Identity))
                            clone.TransformBy(parentXf);

                        if (!IsValidSolid3d(clone, out Extents3d bb))
                        {
                            skipped++;
                            return;
                        }

                        double vol = 1.0;
                        try { vol = Math.Max(1e-6, clone.MassProperties.Volume); } catch { }

                        clone.Layer = TempWorkLayerName;
                        clone.Color = effCol;
                        ms.AppendEntity(clone);
                        tr.AddNewlyCreatedDBObject(clone, true);
                        TagTempDebrisXrecord(tr, clone);

                        string rgbStr = ColorToRgbString(effCol);
                        string matLabel = (!string.IsNullOrWhiteSpace(inhMatOvr) && inhMatOvr != "-") ? inhMatOvr : effLay;

                        solidsOut.Add(new DecomposedSolidInfo(
                            clone.Handle.ToString(),
                            compName,
                            inhMode,
                            inhOpac,
                            inhHide,
                            rgbStr,
                            matLabel,
                            bb.MinPoint,
                            bb.MaxPoint,
                            vol));
                        clone = null; // owned by DB
                    }
                    catch (System.Exception ex)
                    {
                        LogDebug("DecomposeSolids.Solid3d", ex);
                        skipped++;
                    }
                    finally
                    {
                        clone?.Dispose();
                    }
                    return;
                }

                if (ent is Line or Autodesk.AutoCAD.DatabaseServices.Face)
                {
                    Entity? clone = null;
                    try
                    {
                        clone = ent.Clone() as Entity;
                        if (clone is not null)
                        {
                            if (!parentXf.IsEqualTo(Matrix3d.Identity))
                                clone.TransformBy(parentXf);
                            clone.Layer = TempWorkLayerName;
                            clone.Color = effCol;
                            ms.AppendEntity(clone);
                            tr.AddNewlyCreatedDBObject(clone, true);
                            TagTempDebrisXrecord(tr, clone);
                            othersOut.Add(clone.Handle.ToString());
                            clone = null;
                        }
                    }
                    catch (System.Exception ex) { LogDebug("DecomposeSolids.Wire", ex); }
                    finally { clone?.Dispose(); }
                }
            }

            if (tr.GetObject(rootId, OpenMode.ForRead, false) is Entity rootEnt)
            {
                string initName = rootEnt is BlockReference rbr
                    ? ((BlockTableRecord)tr.GetObject(rbr.DynamicBlockTableRecord.IsNull ? rbr.BlockTableRecord : rbr.DynamicBlockTableRecord, OpenMode.ForRead)).Name
                    : "Root";
                WalkEntity(rootEnt, Matrix3d.Identity, Color.FromColorIndex(ColorMethod.ByAci, 7), rootEnt.Layer, initName, "NORMAL", 100, "-", "-", 0);
            }
            tr.Commit();
        }

        var rb = new ResultBuffer();
        // 1. solidMetaList
        if (solidsOut.Count == 0)
        {
            rb.Add(new TypedValue((int)LispDataType.Nil));
        }
        else
        {
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var si in solidsOut)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, si.Handle));
                rb.Add(new TypedValue((int)LispDataType.Text, si.CompName));
                rb.Add(new TypedValue((int)LispDataType.Text, si.Mode));
                rb.Add(new TypedValue((int)LispDataType.Int32, si.Opac));
                rb.Add(new TypedValue((int)LispDataType.Text, si.HideCsv));
                rb.Add(new TypedValue((int)LispDataType.Text, si.RgbStr));
                rb.Add(new TypedValue((int)LispDataType.Text, si.OrigLayer));
                rb.Add(new TypedValue((int)LispDataType.Point3d, si.MinPt));
                rb.Add(new TypedValue((int)LispDataType.Point3d, si.MaxPt));
                rb.Add(new TypedValue((int)LispDataType.Double, si.Volume));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
        }
        // 2. otherHandles
        AppendStringList(rb, othersOut);
        // 3. skippedCount
        rb.Add(new TypedValue((int)LispDataType.Int32, skipped));
        return rb;
    }

    // ======================================================================
    // LISP API 2: Native C++ ACIS Section Cut + Background Solid Slicing
    // Full DotNet_A2dEngine.cs parity: O(1) BboxSignedRange culling,
    // keepBgPlane (-zAx), Z=0 flattening, EnsureLayerExists, zero leaks.
    // (CadSetup:ScA2dSectionSlice solidHandles p0 xAx yAx zAx origin byLayerInt secLayer)
    //   -> (cutRegionHandles bgSolidHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:ScA2dSectionSlice")]
    public ResultBuffer? ScA2dSectionSlice(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 8) return null;

        var solidHandles = ExtractStrings(topArgs[0]);
        if (!TryExtractPoint3d(topArgs[1], out Point3d p0)) return null;
        if (!TryExtractVector3d(topArgs[2], out Vector3d xAx)) return null;
        if (!TryExtractVector3d(topArgs[3], out Vector3d yAx)) return null;
        if (!TryExtractVector3d(topArgs[4], out Vector3d zAx)) return null;
        if (!TryExtractPoint3d(topArgs[5], out Point3d origin)) return null;
        bool byLayer = ExtractInt(topArgs[6], 0) != 0;
        string secLayer = ExtractString(topArgs[7], "SCA2D-SECTION");

        zAx = zAx.GetNormal();
        xAx = xAx.GetNormal();
        yAx = yAx.GetNormal();

        Matrix3d worldToBasis = BuildWorldToBasisMatrix(origin, xAx, yAx, zAx);
        var cutPlane    = new Plane(p0, zAx);
        var keepBgPlane = new Plane(p0, zAx.Negate());

        var cutHandles = new List<string>();
        var bgHandles  = new List<string>();
        int skipped    = 0;

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            EnsureLayerExists(db, tr, TempWorkLayerName);
            EnsureLayerExists(db, tr, secLayer);

            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            foreach (string h in solidHandles)
            {
                if (!TryResolveHandle(db, h, out ObjectId id) ||
                    tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d solid ||
                    !IsValidSolid3d(solid, out Extents3d bb))
                {
                    skipped++;
                    continue;
                }

                (double dMin, double dMax) = BboxSignedRange(bb, p0, zAx);
                double thick   = Math.Max(1e-4, dMax - dMin);
                double faceEps = Math.Max(0.05, 1e-3 * thick);
                Color solidCol = ResolveEffectiveColor(db, tr, solid);

                // 1. Cut-face Region (only when solid strictly straddles cut plane)
                if (dMin < -faceEps && dMax > faceEps)
                {
                    Region? finalReg = null;
                    try
                    {
                        using Region? secReg = solid.GetSection(cutPlane);
                        if (secReg is not null && !secReg.IsNull && TryGetRegionArea(secReg, out double area) && area > 1e-6)
                        {
                            finalReg = (Region)secReg.Clone();
                            finalReg.TransformBy(worldToBasis);
                            if (TryGetExtents(finalReg, out Extents3d rbb))
                            {
                                double zOff = rbb.MinPoint.Z;
                                if (Math.Abs(zOff) > 1e-9)
                                    finalReg.TransformBy(Matrix3d.Displacement(new Vector3d(0.0, 0.0, -zOff)));
                            }
                            finalReg.Layer = secLayer;
                            finalReg.Color = byLayer ? Color.FromColorIndex(ColorMethod.ByLayer, 256) : solidCol;

                            ms.AppendEntity(finalReg);
                            tr.AddNewlyCreatedDBObject(finalReg, true);
                            cutHandles.Add(finalReg.Handle.ToString());
                            finalReg = null;
                        }
                    }
                    catch (System.Exception ex) { LogDebug("ScA2dSectionSlice.GetSection", ex); }
                    finally { finalReg?.Dispose(); }
                }

                // 2. Background Solid (-zAx half ONLY; solids in front of plane dMin >= -faceEps are discarded!)
                if (dMax <= faceEps)
                {
                    Solid3d? bgClone = null;
                    try
                    {
                        bgClone = solid.Clone() as Solid3d;
                        if (bgClone is not null && IsValidSolid3d(bgClone, out _))
                        {
                            bgClone.Layer = TempWorkLayerName;
                            bgClone.Color = solidCol;
                            ms.AppendEntity(bgClone);
                            tr.AddNewlyCreatedDBObject(bgClone, true);
                            TagTempDebrisXrecord(tr, bgClone);
                            bgHandles.Add(bgClone.Handle.ToString());
                            bgClone = null;
                        }
                    }
                    catch (System.Exception ex) { LogDebug("ScA2dSectionSlice.BgClone", ex); skipped++; }
                    finally { bgClone?.Dispose(); }
                }
                else if (dMin < -faceEps && dMax > faceEps)
                {
                    Solid3d? sliced = null;
                    try
                    {
                        sliced = solid.Clone() as Solid3d;
                        if (sliced is not null)
                        {
                            using Solid3d? discarded = sliced.Slice(keepBgPlane, false);
                            if (IsValidSolid3d(sliced, out Extents3d sbb))
                            {
                                double maxSpan = Math.Max(
                                    sbb.MaxPoint.X - sbb.MinPoint.X,
                                    Math.Max(sbb.MaxPoint.Y - sbb.MinPoint.Y, sbb.MaxPoint.Z - sbb.MinPoint.Z));
                                if (maxSpan > 1e-3)
                                {
                                    sliced.Layer = TempWorkLayerName;
                                    sliced.Color = solidCol;
                                    ms.AppendEntity(sliced);
                                    tr.AddNewlyCreatedDBObject(sliced, true);
                                    TagTempDebrisXrecord(tr, sliced);
                                    bgHandles.Add(sliced.Handle.ToString());
                                    sliced = null;
                                }
                            }
                        }
                    }
                    catch (System.Exception ex) { LogDebug("ScA2dSectionSlice.Slice", ex); skipped++; }
                    finally { sliced?.Dispose(); }
                }
            }

            tr.Commit();
        }

        var rb = new ResultBuffer();
        AppendStringList(rb, cutHandles);
        AppendStringList(rb, bgHandles);
        rb.Add(new TypedValue((int)LispDataType.Int32, skipped));
        return rb;
    }

    // ======================================================================
    // LISP API 3: Single-Pass Master SOLPROF Curve Colorizer via B-Rep
    // Full DotNet_A2dEngine.cs parity: B-Rep edge projection + camera depth
    // tie-breaking + isHidden awareness + layer "0" / ByLayer normalization.
    // (CadSetup:ScA2dColorizeSolprof blkName isHidInt solidHandles origin xAx yAx zAx tol)
    //   -> coloredCount
    // ======================================================================
    [LispFunction("CadSetup:ScA2dColorizeSolprof")]
    public object? ScA2dColorizeSolprof(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 8) return new TypedValue((int)LispDataType.Int32, 0);

        string blkName   = ExtractString(topArgs[0], "");
        bool isHidden    = ExtractInt(topArgs[1], 0) != 0;
        var solidHandles = ExtractStrings(topArgs[2]);
        if (!TryExtractPoint3d(topArgs[3], out Point3d origin)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(topArgs[4], out Vector3d xAx)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(topArgs[5], out Vector3d yAx)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(topArgs[6], out Vector3d zAx)) return new TypedValue((int)LispDataType.Int32, 0);
        double tol = Math.Max(1e-3, ExtractDouble(topArgs[7], 0.5));

        if (string.IsNullOrWhiteSpace(blkName)) return new TypedValue((int)LispDataType.Int32, 0);

        xAx = xAx.GetNormal();
        yAx = yAx.GetNormal();
        zAx = zAx.GetNormal();

        int colored = 0;
        var db = doc.Database;

        using (var tr = db.TransactionManager.StartTransaction())
        {
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            if (!bt.Has(blkName))
            {
                tr.Commit();
                return new TypedValue((int)LispDataType.Int32, 0);
            }

            var solidInfos = new List<ProjectedSolidEdges>(solidHandles.Count);
            foreach (string h in solidHandles)
            {
                if (!TryResolveHandle(db, h, out ObjectId id) ||
                    tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d solid ||
                    !IsValidSolid3d(solid, out Extents3d bb))
                    continue;

                Color col = ResolveEffectiveColor(db, tr, solid);
                var info = ExtractProjectedSolidEdges(solid, bb, col, origin, xAx, yAx, zAx);
                if (info is not null) solidInfos.Add(info);
            }

            var btr = (BlockTableRecord)tr.GetObject(bt[blkName], OpenMode.ForRead);
            double tolSq = tol * tol;
            double boxPad = Math.Max(tol * 4.0, 0.25);

            foreach (ObjectId entId in btr)
            {
                if (entId.IsErased) continue;
                if (tr.GetObject(entId, OpenMode.ForWrite, false) is not Entity ent) continue;

                try
                {
                    ent.Layer = "0";
                    ent.Linetype = "ByLayer";
                }
                catch (System.Exception ex) { LogDebug("ScA2dColorizeSolprof.ResetProps", ex); }

                if (solidInfos.Count == 0) continue;

                var pts2d = SampleEntityProjected2d(ent, origin, xAx, yAx);
                if (pts2d.Count == 0) continue;

                double qMinX = pts2d[0].X, qMaxX = qMinX;
                double qMinY = pts2d[0].Y, qMaxY = qMinY;
                for (int i = 1; i < pts2d.Count; i++)
                {
                    if (pts2d[i].X < qMinX) qMinX = pts2d[i].X;
                    if (pts2d[i].X > qMaxX) qMaxX = pts2d[i].X;
                    if (pts2d[i].Y < qMinY) qMinY = pts2d[i].Y;
                    if (pts2d[i].Y > qMaxY) qMaxY = pts2d[i].Y;
                }
                Point2d midPt = pts2d[pts2d.Count / 2];

                Color? bestColor = null;
                double bestDepth = isHidden ? double.PositiveInfinity : double.NegativeInfinity;

                // Pass A: Exact projected B-Rep edge match + camera depth tie-break
                foreach (var si in solidInfos)
                {
                    if (qMaxX + tol < si.MinX || qMinX - tol > si.MaxX ||
                        qMaxY + tol < si.MinY || qMinY - tol > si.MaxY)
                        continue;

                    if (TryMatchSolidEdges(pts2d, si.Segments, tol, tolSq, out double edgeDepth))
                    {
                        bool better = isHidden ? (edgeDepth < bestDepth) : (edgeDepth > bestDepth);
                        if (bestColor is null || better)
                        {
                            bestDepth = edgeDepth;
                            bestColor = si.Color;
                        }
                    }
                }

                // Pass B: Curved silhouette / bbox containment + depth fallback
                if (bestColor is null)
                {
                    foreach (var si in solidInfos)
                    {
                        if (midPt.X >= si.MinX - boxPad && midPt.X <= si.MaxX + boxPad &&
                            midPt.Y >= si.MinY - boxPad && midPt.Y <= si.MaxY + boxPad)
                        {
                            double d = isHidden ? si.MinW : si.MaxW;
                            bool better = isHidden ? (d < bestDepth) : (d > bestDepth);
                            if (bestColor is null || better)
                            {
                                bestDepth = d;
                                bestColor = si.Color;
                            }
                        }
                    }
                }

                if (bestColor is not null)
                {
                    try
                    {
                        ent.Color = bestColor;
                        colored++;
                    }
                    catch (System.Exception ex) { LogDebug("ScA2dColorizeSolprof.SetColor", ex); }
                }
            }
            tr.Commit();
        }
        return new TypedValue((int)LispDataType.Int32, colored);
    }

    // ======================================================================
    // LISP API 4: Fast In-Memory B-Rep Elevation Fill (OCCLUDED / PAINTER)
    // Full DotNet_A2dEngine.cs parity: exact B-Rep face loops w/ holes,
    // curved convex hulls, plane-Z front-to-back sort, cut-region occluders,
    // IsFullRect O(1) culling, exact 2D ACIS BoolSubtract!
    // (CadSetup:ScA2dBuildElevFill solidHandles cutRegHandles origin xAx yAx zAx modeStr byLayerInt elevLayer)
    //   -> (elevRegHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:ScA2dBuildElevFill")]
    public ResultBuffer? ScA2dBuildElevFill(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 9) return null;

        var solidHandles  = ExtractStrings(topArgs[0]);
        var cutRegHandles = ExtractStrings(topArgs[1]);
        if (!TryExtractPoint3d(topArgs[2], out Point3d origin)) return null;
        if (!TryExtractVector3d(topArgs[3], out Vector3d xAx)) return null;
        if (!TryExtractVector3d(topArgs[4], out Vector3d yAx)) return null;
        if (!TryExtractVector3d(topArgs[5], out Vector3d zAx)) return null;
        string elevMode   = ExtractString(topArgs[6], "OCCLUDED").Trim().ToUpperInvariant();
        bool byLayer      = ExtractInt(topArgs[7], 0) != 0;
        string elevLayer  = ExtractString(topArgs[8], "SCA2D-ELEVATION");

        xAx = xAx.GetNormal();
        yAx = yAx.GetNormal();
        zAx = zAx.GetNormal();
        Matrix3d worldToBasis = BuildWorldToBasisMatrix(origin, xAx, yAx, zAx);

        var outHandles = new List<string>();
        int skipped = 0;

        var solidRecs = new List<ElevSolidRecord>();
        var cutOccluderClones = new List<OccluderEntry>();

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            EnsureLayerExists(db, tr, elevLayer);
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            try
            {
                foreach (string h in solidHandles)
                {
                    if (!TryResolveHandle(db, h, out ObjectId id) ||
                        tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d solid ||
                        !IsValidSolid3d(solid, out _))
                    {
                        skipped++;
                        continue;
                    }

                    Color col = ResolveEffectiveColor(db, tr, solid);
                    var rec = BuildSolidElevRecordInMemory(solid, col, worldToBasis);
                    if (rec is not null) solidRecs.Add(rec);
                    else skipped++;
                }

                if (elevMode != "PAINTER")
                {
                    foreach (string ch in cutRegHandles)
                    {
                        if (!TryResolveHandle(db, ch, out ObjectId cid) ||
                            tr.GetObject(cid, OpenMode.ForRead, false) is not Region cutReg ||
                            cutReg.IsNull)
                            continue;

                        if (TryGetRegionBbox2d(cutReg, out Bbox2d cbb) &&
                            TryGetRegionArea(cutReg, out double cArea) && cArea > 1e-4)
                        {
                            var clone = (Region)cutReg.Clone();
                            cutOccluderClones.Add(new OccluderEntry(clone, cbb, IsFullRect(cArea, cbb)));
                        }
                    }
                }

                var sorted = SortElevRecordsFrontToBack(solidRecs);
                var survivors = new List<(Region reg, Color col)>();

                if (elevMode == "PAINTER")
                {
                    for (int i = sorted.Count - 1; i >= 0; i--)
                    {
                        var r = sorted[i];
                        if (r.Region is not null && !r.Region.IsNull &&
                            TryGetRegionArea(r.Region, out double a) && a > 1e-4)
                        {
                            survivors.Add((r.Region, r.Color));
                            r.Region = null;
                        }
                    }
                }
                else
                {
                    var occluders = new List<OccluderEntry>(cutOccluderClones);
                    var frontToBack = new List<(Region reg, Color col)>();

                    foreach (var rec in sorted)
                    {
                        Region? cur = rec.Region;
                        if (cur is null || cur.IsNull) continue;

                        Bbox2d curBB = rec.Bbox;
                        bool curFull = rec.IsFullRect;
                        bool alive = TryGetRegionArea(cur, out double curArea) && curArea > 1e-4;

                        if (alive)
                        {
                            foreach (var occ in occluders)
                            {
                                if (!alive) break;
                                if (!BboxOverlaps(curBB, occ.Bbox, 1e-2)) continue;

                                if (occ.IsFullRect && BboxContains(occ.Bbox, curBB, 1e-2))
                                {
                                    alive = false;
                                    break;
                                }

                                Region? occCopy = null;
                                try
                                {
                                    occCopy = occ.Region.Clone() as Region;
                                    if (occCopy is not null && !occCopy.IsNull)
                                    {
                                        cur.BooleanOperation(BooleanOperationType.BoolSubtract, occCopy);
                                        occCopy.Dispose();
                                        occCopy = null;

                                        if (cur.IsNull || !TryGetRegionBbox2d(cur, out Bbox2d newBB) ||
                                            !TryGetRegionArea(cur, out double newArea) || newArea <= 1e-4)
                                        {
                                            alive = false;
                                        }
                                        else
                                        {
                                            curBB = newBB;
                                            curFull = false;
                                        }
                                    }
                                }
                                catch
                                {
                                    occCopy?.Dispose();
                                }
                            }
                        }

                        if (alive && !cur.IsNull && TryGetRegionArea(cur, out double finalArea) && finalArea > 1e-4)
                        {
                            bool finalFull = curFull || IsFullRect(finalArea, curBB);
                            occluders.Add(new OccluderEntry(cur, curBB, finalFull));
                            frontToBack.Add((cur, rec.Color));
                            rec.Region = null;
                        }
                        else
                        {
                            cur.Dispose();
                            rec.Region = null;
                        }
                    }

                    for (int i = frontToBack.Count - 1; i >= 0; i--)
                        survivors.Add(frontToBack[i]);
                }

                foreach (var (reg, col) in survivors)
                {
                    try
                    {
                        reg.Layer = elevLayer;
                        reg.Color = byLayer ? Color.FromColorIndex(ColorMethod.ByLayer, 256) : col;
                        ms.AppendEntity(reg);
                        tr.AddNewlyCreatedDBObject(reg, true);
                        outHandles.Add(reg.Handle.ToString());
                    }
                    catch
                    {
                        reg.Dispose();
                    }
                }
            }
            finally
            {
                foreach (var r in solidRecs) r.Region?.Dispose();
                foreach (var c in cutOccluderClones) c.Region.Dispose();
            }

            tr.Commit();
        }
        return BuildPairListResult(outHandles, skipped);
    }

    // ======================================================================
    // LISP API 5: Crash-Proof Native ObjectARX / B-Rep Region-to-Hatch Engine
    // Full DotNet_A2dEngine.cs parity: HPMAXLOOPS >= 200000, WCS plane align,
    // Direct -> B-Rep Face Loops -> Per-Face Loops -> SOLID fallback.
    // (CadSetup:ScA2dHatchFromRegion regHandle patTypeInt patName scaleVal angRad)
    //   -> ((hatchHandle ...) outcomeStr detailStr)
    // ======================================================================
    [LispFunction("CadSetup:ScA2dHatchFromRegion")]
    public ResultBuffer? ScA2dHatchFromRegion(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 5) return null;

        string regHandle = ExtractString(topArgs[0], "");
        int patTypeInt   = ExtractInt(topArgs[1], 1);
        string patName   = ExtractString(topArgs[2], "SOLID").Trim();
        double scaleVal  = Math.Max(1e-4, ExtractDouble(topArgs[3], 1.0));
        double angRad    = ExtractDouble(topArgs[4], 0.0);

        if (string.IsNullOrWhiteSpace(patName)) patName = "SOLID";
        bool isReqSolid = patName.Equals("SOLID", StringComparison.OrdinalIgnoreCase);

        HatchPatternType reqPatType = patTypeInt switch
        {
            0 => HatchPatternType.UserDefined,
            2 => HatchPatternType.CustomDefined,
            _ => HatchPatternType.PreDefined
        };

        EnsureHpMaxLoopsAtLeast(200000);

        var createdHandles = new List<string>();
        string outcome = "FAILED";
        string detail  = "";

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            if (!TryResolveHandle(db, regHandle, out ObjectId regId) ||
                tr.GetObject(regId, OpenMode.ForRead, false) is not Region reg ||
                reg.IsErased || reg.IsNull)
            {
                tr.Commit();
                return BuildHatchResult(createdHandles, "FAILED", "invalid or erased AcDbRegion");
            }

            if (!TryGetRegionArea(reg, out double regArea) || regArea <= 1e-6)
            {
                tr.Commit();
                return BuildHatchResult(createdHandles, "SKIPPED_TINY", "");
            }

            if (reg.BlockId.IsNull ||
                tr.GetObject(reg.BlockId, OpenMode.ForWrite, false) is not BlockTableRecord ownerBtr)
            {
                tr.Commit();
                return BuildHatchResult(createdHandles, "FAILED", "unable to open owning block");
            }

            Vector3d normal = Vector3d.ZAxis;
            double elevation = 0.0;
            try
            {
                Vector3d rn = reg.Normal;
                if (rn.Length > 1e-9)
                {
                    rn = rn.GetNormal();
                    normal = Math.Abs(rn.Z) > 0.99999 ? Vector3d.ZAxis : rn;
                }
            }
            catch { normal = Vector3d.ZAxis; }

            Matrix3d wcsToOcs = (normal == Vector3d.ZAxis)
                ? Matrix3d.Identity
                : Matrix3d.WorldToPlane(normal);

            if (TryGetExtents(reg, out Extents3d rbb))
            {
                Point3d midWcs = new Point3d(
                    0.5 * (rbb.MinPoint.X + rbb.MaxPoint.X),
                    0.5 * (rbb.MinPoint.Y + rbb.MaxPoint.Y),
                    0.5 * (rbb.MinPoint.Z + rbb.MaxPoint.Z));
                Point3d midOcs = midWcs.TransformBy(wcsToOcs);
                elevation = Math.Abs(midOcs.Z) < 1e-6 ? 0.0 : midOcs.Z;
            }

            // Strategy 1: Direct ObjectARX Hatch.AppendLoop with requested pattern
            string err1 = "", err2 = "", firstErr = "";
            if (TryBuildDirectRegionHatch(db, tr, ownerBtr, regId, normal, elevation,
                    reqPatType, patName, scaleVal, angRad, out string hDirect, out err1))
            {
                createdHandles.Add(hDirect);
                outcome = "CREATED";
            }
            else
            {
                // Strategy 2: B-Rep face loops in OCS Point2d polygons with requested pattern FIRST
                var faceLoopGroups = ExtractRegionFaceLoopsOcs(reg, wcsToOcs);
                if (faceLoopGroups.Count > 0)
                {
                    if (TryBuildBrepLoopHatch(db, tr, ownerBtr, faceLoopGroups, normal, elevation,
                            reqPatType, patName, scaleVal, angRad, out string hBrep, out err2))
                    {
                        createdHandles.Add(hBrep);
                        outcome = "CREATED";
                    }
                    else
                    {
                        // Strategy 2b: Try each B-Rep face independently with requested pattern
                        firstErr = !string.IsNullOrEmpty(err2) ? err2 : err1;
                        bool anyFallback = false;
                        foreach (var grp in faceLoopGroups)
                        {
                            var single = new List<List<List<Point2d>>> { grp };
                            if (TryBuildBrepLoopHatch(db, tr, ownerBtr, single, normal, elevation,
                                    reqPatType, patName, scaleVal, angRad, out string hFace, out string fErr))
                            {
                                createdHandles.Add(hFace);
                            }
                            else if (!isReqSolid && TryBuildBrepLoopHatch(db, tr, ownerBtr, single, normal, elevation,
                                         HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hFaceSolid, out _))
                            {
                                createdHandles.Add(hFaceSolid);
                                anyFallback = true;
                                if (string.IsNullOrEmpty(firstErr)) firstErr = fErr;
                            }
                            else if (string.IsNullOrEmpty(firstErr))
                            {
                                firstErr = !string.IsNullOrEmpty(fErr) ? fErr : err1;
                            }
                        }

                        if (createdHandles.Count > 0)
                        {
                            outcome = anyFallback ? "FALLBACK_SOLID" : "CREATED";
                            if (anyFallback && !string.IsNullOrEmpty(firstErr))
                                detail = $"pattern '{patName}' failed -> SOLID ({firstErr})";
                        }
                    }
                }

                // Strategy 3: SOLID fallback ONLY after Direct + B-Rep both failed the requested pattern
                if (createdHandles.Count == 0 && !isReqSolid)
                {
                    if (TryBuildDirectRegionHatch(db, tr, ownerBtr, regId, normal, elevation,
                            HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hDirectSolid, out _))
                    {
                        createdHandles.Add(hDirectSolid);
                        outcome = "FALLBACK_SOLID";
                        detail  = string.IsNullOrEmpty(err1) ? "" : $"pattern '{patName}' failed -> SOLID ({err1})";
                    }
                    else if (faceLoopGroups.Count > 0 && TryBuildBrepLoopHatch(db, tr, ownerBtr, faceLoopGroups, normal, elevation,
                                 HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hBrepSolid, out _))
                    {
                        createdHandles.Add(hBrepSolid);
                        outcome = "FALLBACK_SOLID";
                        detail  = string.IsNullOrEmpty(err2) ? "" : $"pattern '{patName}' failed -> SOLID ({err2})";
                    }
                    else
                    {
                        outcome = "FAILED";
                        detail  = !string.IsNullOrEmpty(firstErr) ? firstErr : (!string.IsNullOrEmpty(err1) ? err1 : "no valid closed loops");
                    }
                }
                else if (createdHandles.Count == 0)
                {
                    outcome = "FAILED";
                    detail  = !string.IsNullOrEmpty(firstErr) ? firstErr : (!string.IsNullOrEmpty(err1) ? err1 : "no valid closed loops");
                }
            }

            tr.Commit();
        }
        return BuildHatchResult(createdHandles, outcome, detail);
    }

    // ======================================================================
    // LISP API 6 & 7: Crash-Proof Temp Debris Tagging & Sweeping (S2REC)
    // Unlocks locked layers, sweeps _SCA2D_TEMP_WORK + PV-* + PH-* + tagged
    // debris, protects SCA2D_VIEW_TAG, deletes _SCA2D_SCRATCH* layouts post-commit!
    // ======================================================================
    [LispFunction("CadSetup:ScA2dTagDebris")]
    public object ScA2dTagDebris(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);
        var top = SplitTopLevelArgs(args);
        if (top.Count < 1) return new TypedValue((int)LispDataType.Int32, 0);
        var handles = ExtractStrings(top[0]);

        int tagged = 0;
        var db = doc.Database;
        using var tr = db.TransactionManager.StartTransaction();
        EnsureLayerExists(db, tr, TempWorkLayerName);
        foreach (string h in handles)
        {
            if (TryResolveHandle(db, h, out ObjectId id) &&
                tr.GetObject(id, OpenMode.ForWrite, false) is Entity ent &&
                !ent.IsErased)
            {
                TagTempDebrisXrecord(tr, ent);
                tagged++;
            }
        }
        tr.Commit();
        return new TypedValue((int)LispDataType.Int32, tagged);
    }

    [LispFunction("CadSetup:ScA2dSweepDebris")]
    public object ScA2dSweepDebris(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return new TypedValue((int)LispDataType.Int32, 0);

        int swept = 0;
        var db = doc.Database;
        var scratchNames = new List<string>();

        using (var tr = db.TransactionManager.StartTransaction())
        {
            var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
            foreach (ObjectId lid in lt)
            {
                if (lid.IsErased) continue;
                var ltr = (LayerTableRecord)tr.GetObject(lid, OpenMode.ForRead);
                if (IsTempLayerName(ltr.Name) && ltr.IsLocked)
                {
                    ltr.UpgradeOpen();
                    ltr.IsLocked = false;
                }
            }

            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForRead);

            var toErase = new List<ObjectId>();
            foreach (ObjectId entId in ms)
            {
                if (entId.IsErased) continue;
                if (tr.GetObject(entId, OpenMode.ForRead, false) is not Entity ent) continue;

                if (!HasXrecord(tr, ent, ViewTagXrecName) &&
                    (IsTempLayerName(ent.Layer) || HasXrecord(tr, ent, TempDebrisXrecName)))
                {
                    toErase.Add(entId);
                }
            }

            foreach (ObjectId entId in toErase)
            {
                try
                {
                    var ent = (Entity)tr.GetObject(entId, OpenMode.ForWrite, false);
                    if (!ent.IsErased)
                    {
                        if (lt.Has(ent.Layer))
                        {
                            var eltr = (LayerTableRecord)tr.GetObject(lt[ent.Layer], OpenMode.ForRead);
                            if (eltr.IsLocked) { eltr.UpgradeOpen(); eltr.IsLocked = false; }
                        }
                        ent.Erase(true);
                        swept++;
                    }
                }
                catch (System.Exception ex) { LogDebug("ScA2dSweepDebris.Erase", ex); }
            }

            if (db.LayoutDictionaryId.IsValid)
            {
                var layDict = (DBDictionary)tr.GetObject(db.LayoutDictionaryId, OpenMode.ForRead);
                foreach (DBDictionaryEntry entry in layDict)
                {
                    if (entry.Key.StartsWith("_SCA2D_SCRATCH", StringComparison.OrdinalIgnoreCase))
                        scratchNames.Add(entry.Key);
                }
            }

            tr.Commit();
        }

        if (scratchNames.Count > 0)
        {
            var lm = LayoutManager.Current;
            if (lm.CurrentLayout.StartsWith("_SCA2D_SCRATCH", StringComparison.OrdinalIgnoreCase))
                lm.CurrentLayout = "Model";
            foreach (string sn in scratchNames)
            {
                try
                {
                    lm.DeleteLayout(sn);
                    swept++;
                }
                catch (System.Exception ex) { LogDebug("ScA2dSweepDebris.DeleteLayout", ex); }
            }
        }

        return new TypedValue((int)LispDataType.Int32, swept);
    }

    // ======================================================================
    // INTERNAL B-REP, HATCH, ELEVATION FILL & GEOMETRY ALGORITHMS
    // ======================================================================
    private readonly record struct Bbox2d(double MinX, double MinY, double MaxX, double MaxY);

    private readonly record struct Seg2d(
        double X1, double Y1, double W1,
        double X2, double Y2, double W2,
        double MinX, double MinY, double MaxX, double MaxY);

    private sealed class ProjectedSolidEdges
    {
        public Color Color { get; }
        public double MinX, MinY, MaxX, MaxY, MinW, MaxW;
        public List<Seg2d> Segments { get; }

        public ProjectedSolidEdges(Color color, double minX, double minY, double maxX, double maxY, double minW, double maxW, List<Seg2d> segments)
        {
            Color = color;
            MinX = minX; MinY = minY; MaxX = maxX; MaxY = maxY;
            MinW = minW; MaxW = maxW;
            Segments = segments;
        }
    }

    private readonly record struct FacePlane(
        double MinX, double MinY, double MaxX, double MaxY,
        double Nx, double Ny, double Nz, double D);

    private sealed class ElevSolidRecord
    {
        public Region? Region;
        public Color Color;
        public Bbox2d Bbox;
        public bool IsFullRect;
        public double MinZ, MaxZ, MidZ;
        public List<FacePlane> Planes;

        public ElevSolidRecord(Region reg, Color col, Bbox2d bb, bool isFullRect, double minZ, double maxZ, List<FacePlane> planes)
        {
            Region = reg; Color = col; Bbox = bb; IsFullRect = isFullRect;
            MinZ = minZ; MaxZ = maxZ; MidZ = 0.5 * (minZ + maxZ); Planes = planes;
        }
    }

    private sealed class OccluderEntry
    {
        public Region Region;
        public Bbox2d Bbox;
        public bool IsFullRect;
        public OccluderEntry(Region reg, Bbox2d bb, bool isFullRect) { Region = reg; Bbox = bb; IsFullRect = isFullRect; }
    }

    private static void EnsureHpMaxLoopsAtLeast(int minLoops)
    {
        try
        {
            object? cur = CoreApp.GetSystemVariable("HPMAXLOOPS");
            if (cur is not null)
            {
                int iv = Convert.ToInt32(cur);
                if (iv > 0 && iv < minLoops)
                    CoreApp.SetSystemVariable("HPMAXLOOPS", Math.Min(10000000, minLoops));
            }
        }
        catch { }
    }

    private static bool TryBuildDirectRegionHatch(
        Database db, Transaction tr, BlockTableRecord ownerBtr, ObjectId regId,
        Vector3d normal, double elevation,
        HatchPatternType patType, string patName, double scaleVal, double angRad,
        out string handleStr, out string errMsg)
    {
        handleStr = ""; errMsg = "";
        Hatch? h = null;
        bool addedToDb = false;
        try
        {
            h = new Hatch();
            h.SetDatabaseDefaults(db);
            h.Normal = normal;
            h.Elevation = elevation;
            h.Associative = false;
            h.HatchStyle = HatchStyle.Normal;

            ownerBtr.AppendEntity(h);
            tr.AddNewlyCreatedDBObject(h, true);
            addedToDb = true;

            if (patName.Equals("SOLID", StringComparison.OrdinalIgnoreCase))
            {
                h.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");
            }
            else
            {
                // ObjectARX rule: SetHatchPattern FIRST (PatternScale/Angle throw eInvalidInput on default SOLID),
                // then set scale/angle, then re-apply SetHatchPattern so line definitions recalculate!
                h.SetHatchPattern(patType, patName);
                h.PatternScale = Math.Max(1e-4, scaleVal);
                h.PatternAngle = angRad;
                h.SetHatchPattern(patType, patName);
            }

            var ids = new ObjectIdCollection { regId };
            h.AppendLoop(HatchLoopTypes.Default, ids);
            h.EvaluateHatch(true);

            handleStr = h.Handle.ToString();
            return true;
        }
        catch (System.Exception ex)
        {
            errMsg = ex.Message;
            try
            {
                if (addedToDb && h is not null && !h.IsErased) h.Erase(true);
                else h?.Dispose();
            }
            catch { }
            return false;
        }
    }

    private static List<List<List<Point2d>>> ExtractRegionFaceLoopsOcs(Region reg, Matrix3d wcsToOcs)
    {
        var groups = new List<List<List<Point2d>>>();
        try
        {
            using var brep = new Brep(reg);
            foreach (BrepFace face in brep.Faces)
            {
                try
                {
                    var rawLoops = ExtractFaceLoopsProjected2d(face, wcsToOcs, out _);
                    var scored = new List<(List<Point2d> pts, double area)>();
                    foreach (var lp in rawLoops)
                    {
                        if (lp.Count < 3) continue;
                        double a = AbsPolygonArea2d(lp);
                        if (a > 1e-6) scored.Add((lp, a));
                    }
                    if (scored.Count > 0)
                    {
                        scored.Sort((a, b) => b.area.CompareTo(a.area));
                        groups.Add(scored.Select(x => x.pts).ToList());
                    }
                }
                catch (System.Exception ex) { LogDebug("HatchFromRegion.FaceLoops", ex); }
            }
        }
        catch (System.Exception ex) { LogDebug("HatchFromRegion.Brep", ex); }
        return groups;
    }

    private static double AbsPolygonArea2d(List<Point2d> pts)
    {
        double sum = 0.0;
        int n = pts.Count;
        for (int i = 0; i < n; i++)
        {
            Point2d a = pts[i];
            Point2d b = pts[(i + 1) % n];
            sum += a.X * b.Y - b.X * a.Y;
        }
        return Math.Abs(0.5 * sum);
    }

    private static bool TryBuildBrepLoopHatch(
        Database db, Transaction tr, BlockTableRecord ownerBtr,
        List<List<List<Point2d>>> faceLoopGroups,
        Vector3d normal, double elevation,
        HatchPatternType patType, string patName, double scaleVal, double angRad,
        out string handleStr, out string errMsg)
    {
        handleStr = ""; errMsg = "";
        Hatch? h = null;
        bool addedToDb = false;
        try
        {
            h = new Hatch();
            h.SetDatabaseDefaults(db);
            h.Normal = normal;
            h.Elevation = elevation;
            h.Associative = false;
            h.HatchStyle = HatchStyle.Normal;

            ownerBtr.AppendEntity(h);
            tr.AddNewlyCreatedDBObject(h, true);
            addedToDb = true;

            if (patName.Equals("SOLID", StringComparison.OrdinalIgnoreCase))
            {
                h.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");
            }
            else
            {
                // ObjectARX rule: SetHatchPattern FIRST, then scale/angle, then re-apply SetHatchPattern!
                h.SetHatchPattern(patType, patName);
                h.PatternScale = Math.Max(1e-4, scaleVal);
                h.PatternAngle = angRad;
                h.SetHatchPattern(patType, patName);
            }

            int loopsAppended = 0;
            foreach (var grp in faceLoopGroups)
            {
                for (int li = 0; li < grp.Count; li++)
                {
                    var lp = grp[li];
                    if (lp.Count < 3) continue;

                    var p2c = new Point2dCollection(lp.Count + 1);
                    var blg = new DoubleCollection(lp.Count + 1);
                    foreach (var p in lp) { p2c.Add(p); blg.Add(0.0); }
                    p2c.Add(lp[0]); blg.Add(0.0);

                    HatchLoopTypes lType = (li == 0) ? HatchLoopTypes.External : HatchLoopTypes.Default;
                    try
                    {
                        h.AppendLoop(lType, p2c, blg);
                        loopsAppended++;
                    }
                    catch
                    {
                        if (lType != HatchLoopTypes.Default)
                        {
                            try { h.AppendLoop(HatchLoopTypes.Default, p2c, blg); loopsAppended++; }
                            catch { }
                        }
                    }
                }
            }

            if (loopsAppended == 0)
                throw new InvalidOperationException("no valid hatch loops appended");

            h.EvaluateHatch(true);
            handleStr = h.Handle.ToString();
            return true;
        }
        catch (System.Exception ex)
        {
            errMsg = ex.Message;
            try
            {
                if (addedToDb && h is not null && !h.IsErased) h.Erase(true);
                else h?.Dispose();
            }
            catch { }
            return false;
        }
    }

    private static ResultBuffer BuildHatchResult(List<string> handles, string outcome, string detail)
    {
        var rb = new ResultBuffer();
        AppendStringList(rb, handles);
        rb.Add(new TypedValue((int)LispDataType.Text, outcome));
        rb.Add(new TypedValue((int)LispDataType.Text, detail ?? ""));
        return rb;
    }

    private static ProjectedSolidEdges? ExtractProjectedSolidEdges(
        Solid3d solid, Extents3d bb, Color col, Point3d origin, Vector3d xAx, Vector3d yAx, Vector3d zAx)
    {
        double minX = double.PositiveInfinity, maxX = double.NegativeInfinity;
        double minY = double.PositiveInfinity, maxY = double.NegativeInfinity;
        double minW = double.PositiveInfinity, maxW = double.NegativeInfinity;

        double[] xs = { bb.MinPoint.X, bb.MaxPoint.X };
        double[] ys = { bb.MinPoint.Y, bb.MaxPoint.Y };
        double[] zs = { bb.MinPoint.Z, bb.MaxPoint.Z };
        foreach (double x in xs)
            foreach (double y in ys)
                foreach (double z in zs)
                {
                    Vector3d rel = new Point3d(x, y, z) - origin;
                    double u = rel.DotProduct(xAx);
                    double v = rel.DotProduct(yAx);
                    double w = rel.DotProduct(zAx);
                    if (u < minX) minX = u; if (u > maxX) maxX = u;
                    if (v < minY) minY = v; if (v > maxY) maxY = v;
                    if (w < minW) minW = w; if (w > maxW) maxW = w;
                }

        var segments = new List<Seg2d>();
        try
        {
            using var brep = new Brep(solid);
            foreach (BrepEdge edge in brep.Edges)
            {
                try
                {
                    using Curve3d? c3d = edge.Curve;
                    if (c3d is null) continue;
                    Interval iv = c3d.GetInterval();
                    if (!iv.IsBounded) continue;

                    int nSegs = (c3d is LinearEntity3d) ? 1 : 8;
                    Point3d prev3d = c3d.EvaluatePoint(iv.LowerBound);
                    ProjectPt3d(prev3d, origin, xAx, yAx, zAx, out double px, out double py, out double pw);

                    for (int i = 1; i <= nSegs; i++)
                    {
                        double t = iv.LowerBound + (iv.UpperBound - iv.LowerBound) * i / nSegs;
                        Point3d cur3d = c3d.EvaluatePoint(t);
                        ProjectPt3d(cur3d, origin, xAx, yAx, zAx, out double cx, out double cy, out double cw);
                        double dx = cx - px, dy = cy - py;
                        if (dx * dx + dy * dy > 1e-10)
                        {
                            segments.Add(new Seg2d(
                                px, py, pw, cx, cy, cw,
                                Math.Min(px, cx), Math.Min(py, cy),
                                Math.Max(px, cx), Math.Max(py, cy)));
                        }
                        px = cx; py = cy; pw = cw;
                    }
                }
                catch (System.Exception ex) { LogDebug("SampleBrepEdges.Edge", ex); }
            }
        }
        catch (System.Exception ex) { LogDebug("SampleBrepEdges.Brep", ex); }

        return new ProjectedSolidEdges(col, minX, minY, maxX, maxY, minW, maxW, segments);
    }

    private static ElevSolidRecord? BuildSolidElevRecordInMemory(Solid3d solid, Color col, Matrix3d worldToBasis)
    {
        double minZ = double.PositiveInfinity, maxZ = double.NegativeInfinity;
        if (TryGetExtents(solid, out Extents3d sbb))
        {
            double[] xs = { sbb.MinPoint.X, sbb.MaxPoint.X };
            double[] ys = { sbb.MinPoint.Y, sbb.MaxPoint.Y };
            double[] zs = { sbb.MinPoint.Z, sbb.MaxPoint.Z };
            foreach (double x in xs)
                foreach (double y in ys)
                    foreach (double z in zs)
                    {
                        Point3d tp = new Point3d(x, y, z).TransformBy(worldToBasis);
                        if (tp.Z < minZ) minZ = tp.Z;
                        if (tp.Z > maxZ) maxZ = tp.Z;
                    }
        }
        if (double.IsInfinity(minZ)) return null;

        Region? solidReg = null;
        var planes = new List<FacePlane>();
        var seenOrthoKeys = new HashSet<string>(StringComparer.Ordinal);
        bool hasCurved = false;

        try
        {
            using var brep = new Brep(solid);
            foreach (BrepFace face in brep.Faces)
            {
                try
                {
                    using GeSurface? rawSurf = face.Surface;
                    if (rawSurf is null) continue;

                    GeSurface? geomSurf = rawSurf;
                    GeSurface? unwrapped = null;
                    if (rawSurf is ExternalBoundedSurface ebs)
                    {
                        unwrapped = ebs.BaseSurface;
                        if (unwrapped is not null) geomSurf = unwrapped;
                    }

                    try
                    {
                        if (geomSurf is PlanarEntity planar)
                        {
                            Vector3d wNorm = planar.Normal.TransformBy(worldToBasis).GetNormal();
                            if (Math.Abs(wNorm.Z) <= 1e-4) continue;

                            Point3d wPt = planar.PointOnPlane.TransformBy(worldToBasis);
                            double dVal = wNorm.X * wPt.X + wNorm.Y * wPt.Y + wNorm.Z * wPt.Z;

                            var loopPolys = ExtractFaceLoopsProjected2d(face, worldToBasis, out Bbox2d fbb);
                            if (loopPolys.Count == 0) continue;

                            planes.Add(new FacePlane(
                                fbb.MinX, fbb.MinY, fbb.MaxX, fbb.MaxY,
                                wNorm.X, wNorm.Y, wNorm.Z, dVal));

                            if (Math.Abs(wNorm.Z) > 0.9999)
                            {
                                string key = $"{Math.Round(fbb.MinX, 1)}|{Math.Round(fbb.MinY, 1)}|{Math.Round(fbb.MaxX, 1)}|{Math.Round(fbb.MaxY, 1)}";
                                if (!seenOrthoKeys.Add(key)) continue;
                            }

                            Region? faceReg = BuildRegionFromLoopsWithHoles(loopPolys);
                            if (faceReg is not null)
                                solidReg = SafeUnionRegions(solidReg, faceReg);
                        }
                        else
                        {
                            hasCurved = true;
                            var pts = SampleFaceBoundaryPoints2d(face, worldToBasis);
                            if (pts.Count >= 3)
                            {
                                var hull = ComputeConvexHull2d(pts);
                                Region? hullReg = BuildRegionFromPolygon2d(hull);
                                if (hullReg is not null)
                                    solidReg = SafeUnionRegions(solidReg, hullReg);
                            }
                        }
                    }
                    finally
                    {
                        unwrapped?.Dispose();
                    }
                }
                catch (System.Exception ex) { LogDebug("BuildSolidElevRecord.Face", ex); }
            }
        }
        catch
        {
            solidReg?.Dispose();
            return null;
        }

        if (solidReg is null || solidReg.IsNull ||
            !TryGetRegionBbox2d(solidReg, out Bbox2d regBB) ||
            !TryGetRegionArea(solidReg, out double area) || area <= 1e-5)
        {
            solidReg?.Dispose();
            return null;
        }

        bool fullRect = !hasCurved && IsFullRect(area, regBB);
        return new ElevSolidRecord(solidReg, col, regBB, fullRect, minZ, maxZ, planes);
    }

    private static List<List<Point2d>> ExtractFaceLoopsProjected2d(BrepFace face, Matrix3d worldToBasis, out Bbox2d fbb)
    {
        var loops = new List<List<Point2d>>();
        double minX = double.PositiveInfinity, maxX = double.NegativeInfinity;
        double minY = double.PositiveInfinity, maxY = double.NegativeInfinity;

        foreach (BrepLoop loop in face.Loops)
        {
            var edgeChains = new List<List<Point2d>>();
            foreach (BrepEdge edge in loop.Edges)
            {
                try
                {
                    using Curve3d? c3d = edge.Curve;
                    if (c3d is null) continue;
                    Interval iv = c3d.GetInterval();
                    if (!iv.IsBounded) continue;

                    int segs = (c3d is LinearEntity3d) ? 1 : 16;
                    var chain = new List<Point2d>(segs + 1);
                    for (int i = 0; i <= segs; i++)
                    {
                        double t = iv.LowerBound + (iv.UpperBound - iv.LowerBound) * i / segs;
                        Point3d tp = c3d.EvaluatePoint(t).TransformBy(worldToBasis);
                        var p2 = new Point2d(tp.X, tp.Y);
                        if (chain.Count == 0 || chain[chain.Count - 1].GetDistanceTo(p2) > 1e-6)
                            chain.Add(p2);
                    }
                    if (chain.Count >= 2) edgeChains.Add(chain);
                }
                catch (System.Exception ex) { LogDebug("ExtractFaceLoops.EdgeChain", ex); }
            }

            if (edgeChains.Count == 0) continue;

            var used = new bool[edgeChains.Count];
            var pts = new List<Point2d>(edgeChains[0]);
            used[0] = true;

            for (int step = 1; step < edgeChains.Count; step++)
            {
                Point2d tail = pts[pts.Count - 1];
                int bestIdx = -1;
                bool bestRev = false;
                double bestDist = double.PositiveInfinity;

                for (int j = 0; j < edgeChains.Count; j++)
                {
                    if (used[j]) continue;
                    var ch = edgeChains[j];
                    double dStart = tail.GetDistanceTo(ch[0]);
                    if (dStart < bestDist) { bestDist = dStart; bestIdx = j; bestRev = false; }
                    double dEnd = tail.GetDistanceTo(ch[ch.Count - 1]);
                    if (dEnd < bestDist) { bestDist = dEnd; bestIdx = j; bestRev = true; }
                }

                if (bestIdx < 0) break;
                used[bestIdx] = true;
                var next = edgeChains[bestIdx];
                if (bestRev)
                {
                    for (int k = next.Count - 1; k >= 0; k--)
                        if (pts[pts.Count - 1].GetDistanceTo(next[k]) > 1e-5) pts.Add(next[k]);
                }
                else
                {
                    for (int k = 0; k < next.Count; k++)
                        if (pts[pts.Count - 1].GetDistanceTo(next[k]) > 1e-5) pts.Add(next[k]);
                }
            }

            if (pts.Count > 2 && pts[0].GetDistanceTo(pts[pts.Count - 1]) <= 1e-5)
                pts.RemoveAt(pts.Count - 1);

            if (pts.Count >= 3)
            {
                foreach (var p2 in pts)
                {
                    if (p2.X < minX) minX = p2.X; if (p2.X > maxX) maxX = p2.X;
                    if (p2.Y < minY) minY = p2.Y; if (p2.Y > maxY) maxY = p2.Y;
                }
                loops.Add(pts);
            }
        }

        fbb = double.IsInfinity(minX) ? new Bbox2d(0, 0, 0, 0) : new Bbox2d(minX, minY, maxX, maxY);
        return loops;
    }

    private static List<Point2d> SampleFaceBoundaryPoints2d(BrepFace face, Matrix3d worldToBasis)
    {
        var pts = new List<Point2d>();
        foreach (BrepLoop loop in face.Loops)
        {
            foreach (BrepEdge edge in loop.Edges)
            {
                try
                {
                    using Curve3d? c3d = edge.Curve;
                    if (c3d is null) continue;
                    Interval iv = c3d.GetInterval();
                    if (!iv.IsBounded) continue;

                    int segs = (c3d is LinearEntity3d) ? 2 : 16;
                    for (int i = 0; i <= segs; i++)
                    {
                        double t = iv.LowerBound + (iv.UpperBound - iv.LowerBound) * i / segs;
                        Point3d tp = c3d.EvaluatePoint(t).TransformBy(worldToBasis);
                        pts.Add(new Point2d(tp.X, tp.Y));
                    }
                }
                catch { }
            }
        }
        return pts;
    }

    private static Region? BuildRegionFromLoopsWithHoles(List<List<Point2d>> loopPolys)
    {
        var regs = new List<(Region reg, double area, Bbox2d bb)>();
        foreach (var poly in loopPolys)
        {
            Region? r = BuildRegionFromPolygon2d(poly);
            if (r is not null && !r.IsNull && TryGetRegionArea(r, out double a) && a > 1e-5 &&
                TryGetRegionBbox2d(r, out Bbox2d rbb))
                regs.Add((r, a, rbb));
            else
                r?.Dispose();
        }

        if (regs.Count == 0) return null;
        if (regs.Count == 1) return regs[0].reg;

        regs.Sort((a, b) => b.area.CompareTo(a.area));
        int[] depths = new int[regs.Count];
        int maxDepth = 0;

        for (int i = 0; i < regs.Count; i++)
        {
            int d = 0;
            for (int j = 0; j < i; j++)
            {
                if (!BboxOverlaps(regs[i].bb, regs[j].bb, 1e-3)) continue;
                try
                {
                    using var c1 = (Region)regs[i].reg.Clone();
                    using var c2 = (Region)regs[j].reg.Clone();
                    c1.BooleanOperation(BooleanOperationType.BoolIntersect, c2);
                    if (!c1.IsNull && TryGetRegionArea(c1, out double ia) && ia > 0.85 * regs[i].area)
                        d++;
                }
                catch { }
            }
            depths[i] = d;
            if (d > maxDepth) maxDepth = d;
        }

        Region? acc = null;
        for (int d = 0; d <= maxDepth; d++)
        {
            for (int i = 0; i < regs.Count; i++)
            {
                if (depths[i] != d) continue;
                Region cur = regs[i].reg;
                if (d % 2 == 0)
                {
                    acc = SafeUnionRegions(acc, cur);
                }
                else
                {
                    if (acc is not null && !acc.IsNull)
                    {
                        try { acc.BooleanOperation(BooleanOperationType.BoolSubtract, cur); }
                        catch { }
                    }
                    cur.Dispose();
                }
            }
        }

        if (acc is null || acc.IsNull || !TryGetRegionArea(acc, out double finalA) || finalA <= 1e-5)
        {
            acc?.Dispose();
            return null;
        }
        return acc;
    }

    private static Region? BuildRegionFromPolygon2d(List<Point2d> pts)
    {
        if (pts.Count < 3) return null;
        var pl = new Polyline(pts.Count);
        for (int i = 0; i < pts.Count; i++) pl.AddVertexAt(i, pts[i], 0.0, 0.0, 0.0);
        pl.Closed = true;

        var curves = new DBObjectCollection { pl };
        try
        {
            using DBObjectCollection rawRegs = Region.CreateFromCurves(curves);
            Region? best = null;
            double bestArea = 0.0;
            foreach (DBObject obj in rawRegs)
            {
                if (obj is Region r && !r.IsNull && TryGetRegionArea(r, out double a) && a > bestArea)
                {
                    best?.Dispose();
                    best = r;
                    bestArea = a;
                }
                else obj.Dispose();
            }
            return bestArea > 1e-5 ? best : null;
        }
        catch { return null; }
        finally { pl.Dispose(); }
    }

    private static Region? SafeUnionRegions(Region? acc, Region add)
    {
        if (add.IsNull) { add.Dispose(); return acc; }
        if (acc is null || acc.IsNull) { acc?.Dispose(); return add; }
        try
        {
            acc.BooleanOperation(BooleanOperationType.BoolUnite, add);
            add.Dispose();
            if (acc.IsNull) { acc.Dispose(); return null; }
            return acc;
        }
        catch { add.Dispose(); return acc; }
    }

    private static List<Point2d> ComputeConvexHull2d(List<Point2d> pts)
    {
        if (pts.Count < 3) return pts;
        var sorted = new List<Point2d>(pts);
        sorted.Sort((a, b) => { int c = a.X.CompareTo(b.X); return c != 0 ? c : a.Y.CompareTo(b.Y); });
        static double Cross(Point2d o, Point2d a, Point2d b) => (a.X - o.X) * (b.Y - o.Y) - (a.Y - o.Y) * (b.X - o.X);

        var lower = new List<Point2d>();
        foreach (var p in sorted)
        {
            while (lower.Count >= 2 && Cross(lower[lower.Count - 2], lower[lower.Count - 1], p) <= 1e-7)
                lower.RemoveAt(lower.Count - 1);
            lower.Add(p);
        }
        var upper = new List<Point2d>();
        for (int i = sorted.Count - 1; i >= 0; i--)
        {
            var p = sorted[i];
            while (upper.Count >= 2 && Cross(upper[upper.Count - 2], upper[upper.Count - 1], p) <= 1e-7)
                upper.RemoveAt(upper.Count - 1);
            upper.Add(p);
        }
        lower.RemoveAt(lower.Count - 1);
        upper.RemoveAt(upper.Count - 1);
        lower.AddRange(upper);
        return lower;
    }

    private static List<ElevSolidRecord> SortElevRecordsFrontToBack(List<ElevSolidRecord> recs)
    {
        var sorted = new List<ElevSolidRecord>(recs.Count);
        foreach (var item in recs)
        {
            int pos = sorted.Count;
            for (int i = 0; i < sorted.Count; i++)
            {
                if (IsRecInFront(item, sorted[i])) { pos = i; break; }
            }
            sorted.Insert(pos, item);
        }
        return sorted;
    }

    private static bool IsRecInFront(ElevSolidRecord a, ElevSolidRecord b)
    {
        if (BboxOverlaps(a.Bbox, b.Bbox, 0.1) && a.MinZ < b.MaxZ + 0.1 && b.MinZ < a.MaxZ + 0.1)
        {
            double ox = 0.5 * (Math.Max(a.Bbox.MinX, b.Bbox.MinX) + Math.Min(a.Bbox.MaxX, b.Bbox.MaxX));
            double oy = 0.5 * (Math.Max(a.Bbox.MinY, b.Bbox.MinY) + Math.Min(a.Bbox.MaxY, b.Bbox.MaxY));
            double? zA = MaxFaceZAtPt(a, ox, oy);
            double? zB = MaxFaceZAtPt(b, ox, oy);
            if (zA.HasValue && zB.HasValue && Math.Abs(zA.Value - zB.Value) > 1e-2)
                return zA.Value > zB.Value;
        }
        if (Math.Abs(a.MaxZ - b.MaxZ) > 1e-2) return a.MaxZ > b.MaxZ;
        if (Math.Abs(a.MidZ - b.MidZ) > 1e-2) return a.MidZ > b.MidZ;
        return a.MinZ > b.MinZ;
    }

    private static double? MaxFaceZAtPt(ElevSolidRecord rec, double ox, double oy)
    {
        double? best = null;
        foreach (var pl in rec.Planes)
        {
            if (ox >= pl.MinX - 0.5 && ox <= pl.MaxX + 0.5 &&
                oy >= pl.MinY - 0.5 && oy <= pl.MaxY + 0.5 &&
                Math.Abs(pl.Nz) > 1e-4)
            {
                double z = (pl.D - pl.Nx * ox - pl.Ny * oy) / pl.Nz;
                if (z < rec.MinZ) z = rec.MinZ;
                if (z > rec.MaxZ) z = rec.MaxZ;
                if (!best.HasValue || z > best.Value) best = z;
            }
        }
        return best;
    }

    private static List<Point2d> SampleEntityProjected2d(Entity ent, Point3d origin, Vector3d xAx, Vector3d yAx)
    {
        var pts = new List<Point2d>(5);
        if (ent is Curve c)
        {
            try
            {
                double sp = c.StartParam;
                double ep = c.EndParam;
                int samples = (ent is Line) ? 3 : 5;
                for (int i = 0; i < samples; i++)
                {
                    double t = sp + (ep - sp) * i / (samples - 1);
                    Point3d p3 = c.GetPointAtParameter(t);
                    Vector3d rel = p3 - origin;
                    pts.Add(new Point2d(rel.DotProduct(xAx), rel.DotProduct(yAx)));
                }
                return pts;
            }
            catch (System.Exception ex) { LogDebug("SampleProjectedCurve", ex); }
        }
        if (TryGetExtents(ent, out Extents3d bb))
        {
            Point3d mid = new Point3d(
                0.5 * (bb.MinPoint.X + bb.MaxPoint.X),
                0.5 * (bb.MinPoint.Y + bb.MaxPoint.Y),
                0.5 * (bb.MinPoint.Z + bb.MaxPoint.Z));
            Vector3d rel = mid - origin;
            pts.Add(new Point2d(rel.DotProduct(xAx), rel.DotProduct(yAx)));
        }
        return pts;
    }

    private static bool TryMatchSolidEdges(
        List<Point2d> queryPts, List<Seg2d> segs, double tol, double tolSq, out double avgDepth)
    {
        avgDepth = 0.0;
        if (segs.Count == 0 || queryPts.Count == 0) return false;

        double depthSum = 0.0;
        int matchedPts = 0;

        foreach (var q in queryPts)
        {
            double bestD2 = tolSq;
            double bestW = 0.0;
            bool hit = false;

            foreach (var s in segs)
            {
                if (q.X + tol < s.MinX || q.X - tol > s.MaxX ||
                    q.Y + tol < s.MinY || q.Y - tol > s.MaxY)
                    continue;

                double dx = s.X2 - s.X1, dy = s.Y2 - s.Y1;
                double len2 = dx * dx + dy * dy;
                double t = len2 > 1e-12 ? ((q.X - s.X1) * dx + (q.Y - s.Y1) * dy) / len2 : 0.0;
                if (t < 0.0) t = 0.0; else if (t > 1.0) t = 1.0;

                double px = s.X1 + t * dx, py = s.Y1 + t * dy;
                double d2 = (q.X - px) * (q.X - px) + (q.Y - py) * (q.Y - py);
                if (d2 <= bestD2)
                {
                    bestD2 = d2;
                    bestW = s.W1 + t * (s.W2 - s.W1);
                    hit = true;
                }
            }

            if (!hit) return false;
            depthSum += bestW;
            matchedPts++;
        }

        avgDepth = depthSum / matchedPts;
        return true;
    }

    // ======================================================================
    // LOW-LEVEL ACIS, COLOR, LAYER, XRECORD & LISP MARSHALING HELPERS
    // ======================================================================
    private static bool IsValidSolid3d(Solid3d s, out Extents3d bb)
    {
        bb = default;
        try
        {
            if (s.IsErased || s.IsNull) return false;
            bb = s.GeometricExtents;
            double dx = bb.MaxPoint.X - bb.MinPoint.X;
            double dy = bb.MaxPoint.Y - bb.MinPoint.Y;
            double dz = bb.MaxPoint.Z - bb.MinPoint.Z;
            double maxDim = Math.Max(dx, Math.Max(dy, dz));
            if (double.IsNaN(maxDim) || double.IsInfinity(maxDim) || maxDim <= 1e-4 || maxDim > 1e9)
                return false;

            var mp = s.MassProperties;
            if (double.IsNaN(mp.Volume) || double.IsInfinity(mp.Volume) || mp.Volume <= 1e-6)
                return false;

            return true;
        }
        catch { return false; }
    }

    private static bool TryGetExtents(Entity ent, out Extents3d bb)
    {
        bb = default;
        try
        {
            if (ent.IsErased) return false;
            bb = ent.GeometricExtents;
            return !double.IsNaN(bb.MinPoint.X) && !double.IsNaN(bb.MaxPoint.X);
        }
        catch { return false; }
    }

    private static bool TryGetRegionArea(Region r, out double area)
    {
        area = 0.0;
        try
        {
            if (r.IsErased || r.IsNull) return false;
            area = r.Area;
            return !double.IsNaN(area) && !double.IsInfinity(area) && area > 0.0;
        }
        catch { return false; }
    }

    private static bool TryGetRegionBbox2d(Region r, out Bbox2d bb2d)
    {
        bb2d = default;
        if (!TryGetExtents(r, out Extents3d bb)) return false;
        bb2d = new Bbox2d(bb.MinPoint.X, bb.MinPoint.Y, bb.MaxPoint.X, bb.MaxPoint.Y);
        return true;
    }

    private static bool IsFullRect(double area, Bbox2d bb)
    {
        double bw = bb.MaxX - bb.MinX;
        double bh = bb.MaxY - bb.MinY;
        return bw > 1e-4 && bh > 1e-4 && area >= 0.995 * bw * bh;
    }

    private static bool BboxOverlaps(Bbox2d a, Bbox2d b, double tol) =>
        a.MinX - tol <= b.MaxX + tol && a.MaxX + tol >= b.MinX - tol &&
        a.MinY - tol <= b.MaxY + tol && a.MaxY + tol >= b.MinY - tol;

    private static bool BboxContains(Bbox2d outer, Bbox2d inner, double tol) =>
        outer.MinX - tol <= inner.MinX && outer.MaxX + tol >= inner.MaxX &&
        outer.MinY - tol <= inner.MinY && outer.MaxY + tol >= inner.MaxY;

    private static (double dMin, double dMax) BboxSignedRange(Extents3d bb, Point3d p0, Vector3d zAx)
    {
        double dMin = double.PositiveInfinity, dMax = double.NegativeInfinity;
        double[] xs = { bb.MinPoint.X, bb.MaxPoint.X };
        double[] ys = { bb.MinPoint.Y, bb.MaxPoint.Y };
        double[] zs = { bb.MinPoint.Z, bb.MaxPoint.Z };
        foreach (double x in xs)
            foreach (double y in ys)
                foreach (double z in zs)
                {
                    double d = (new Point3d(x, y, z) - p0).DotProduct(zAx);
                    if (d < dMin) dMin = d;
                    if (d > dMax) dMax = d;
                }
        return (dMin, dMax);
    }

    private static void ProjectPt3d(
        Point3d p, Point3d origin, Vector3d xAx, Vector3d yAx, Vector3d zAx,
        out double u, out double v, out double w)
    {
        Vector3d rel = p - origin;
        u = rel.DotProduct(xAx);
        v = rel.DotProduct(yAx);
        w = rel.DotProduct(zAx);
    }

    private static Matrix3d BuildWorldToBasisMatrix(Point3d origin, Vector3d xAx, Vector3d yAx, Vector3d zAx)
    {
        Vector3d o = origin.GetAsVector();
        return new Matrix3d(new double[]
        {
            xAx.X, xAx.Y, xAx.Z, -xAx.DotProduct(o),
            yAx.X, yAx.Y, yAx.Z, -yAx.DotProduct(o),
            zAx.X, zAx.Y, zAx.Z, -zAx.DotProduct(o),
            0.0,   0.0,   0.0,   1.0
        });
    }

    private static Color ResolveEffectiveColor(Database db, Transaction tr, Entity ent)
    {
        return ResolveEffectiveColorWithParent(db, tr, ent, Color.FromColorIndex(ColorMethod.ByAci, 7), ent.Layer);
    }

    private static Color ResolveEffectiveColorWithParent(
        Database db, Transaction tr, Entity ent, Color parentByBlockColor, string parentLayer)
    {
        try
        {
            Color c = ent.Color;
            if (c.ColorMethod == ColorMethod.ByBlock)
                return parentByBlockColor;
            if (c.ColorMethod == ColorMethod.ByLayer)
            {
                string targetLay = string.Equals(ent.Layer, "0", StringComparison.OrdinalIgnoreCase) && !string.IsNullOrEmpty(parentLayer)
                    ? parentLayer
                    : ent.Layer;
                var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
                if (lt.Has(targetLay))
                {
                    var ltr = (LayerTableRecord)tr.GetObject(lt[targetLay], OpenMode.ForRead);
                    return ltr.Color;
                }
            }
            return c;
        }
        catch
        {
            return Color.FromColorIndex(ColorMethod.ByAci, 7);
        }
    }

    private static string ColorToRgbString(Color col)
    {
        try
        {
            var cv = col.ColorValue;
            return $"{cv.R},{cv.G},{cv.B}";
        }
        catch { return "200,200,200"; }
    }

    private static void EnsureLayerExists(Database db, Transaction tr, string layerName)
    {
        var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
        if (lt.Has(layerName))
        {
            var ltr = (LayerTableRecord)tr.GetObject(lt[layerName], OpenMode.ForRead);
            if (ltr.IsLocked || ltr.IsOff)
            {
                ltr.UpgradeOpen();
                ltr.IsLocked = false;
                ltr.IsOff = false;
            }
            return;
        }
        lt.UpgradeOpen();
        var newLay = new LayerTableRecord
        {
            Name = layerName,
            Color = Color.FromColorIndex(ColorMethod.ByAci, 8)
        };
        lt.Add(newLay);
        tr.AddNewlyCreatedDBObject(newLay, true);
    }

    private static bool IsTempLayerName(string layName) =>
        layName.Equals(TempWorkLayerName, StringComparison.OrdinalIgnoreCase) ||
        layName.StartsWith("PV-", StringComparison.OrdinalIgnoreCase) ||
        layName.StartsWith("PH-", StringComparison.OrdinalIgnoreCase);

    private static void TagTempDebrisXrecord(Transaction tr, Entity ent)
    {
        try
        {
            if (ent.ExtensionDictionary.IsNull) ent.CreateExtensionDictionary();
            var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
            if (!extDict.Contains(TempDebrisXrecName))
            {
                var xrec = new Xrecord { Data = new ResultBuffer(new TypedValue(300, "1")) };
                extDict.SetAt(TempDebrisXrecName, xrec);
                tr.AddNewlyCreatedDBObject(xrec, true);
            }
        }
        catch (System.Exception ex) { LogDebug("TagTempDebris.WriteXrecord", ex); }
    }

    private static bool HasXrecord(Transaction tr, Entity ent, string xrecName)
    {
        try
        {
            if (ent.ExtensionDictionary.IsNull) return false;
            var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead);
            return extDict.Contains(xrecName);
        }
        catch { return false; }
    }

    private static bool TryResolveHandle(Database db, string handleStr, out ObjectId objId)
    {
        objId = ObjectId.Null;
        try
        {
            long val = Convert.ToInt64(handleStr.Trim(), 16);
            return db.TryGetObjectId(new Handle(val), out objId) && !objId.IsNull && !objId.IsErased;
        }
        catch { return false; }
    }

    private static List<List<TypedValue>> SplitTopLevelArgs(ResultBuffer rb)
    {
        var result = new List<List<TypedValue>>();
        var vals = rb.AsArray();
        int i = 0;
        while (i < vals.Length)
        {
            if (vals[i].TypeCode == (short)LispDataType.ListBegin)
            {
                var sub = new List<TypedValue>();
                int depth = 1;
                i++;
                while (i < vals.Length && depth > 0)
                {
                    if (vals[i].TypeCode == (short)LispDataType.ListBegin) depth++;
                    else if (vals[i].TypeCode == (short)LispDataType.ListEnd) depth--;
                    if (depth > 0) sub.Add(vals[i]);
                    i++;
                }
                result.Add(sub);
            }
            else if (vals[i].TypeCode == (short)LispDataType.Nil)
            {
                result.Add(new List<TypedValue>());
                i++;
            }
            else
            {
                result.Add(new List<TypedValue> { vals[i] });
                i++;
            }
        }
        return result;
    }

    private static List<List<TypedValue>> ExtractNestedLists(List<TypedValue> items)
    {
        var rows = new List<List<TypedValue>>();
        int i = 0;
        while (i < items.Count)
        {
            if (items[i].TypeCode == (short)LispDataType.ListBegin)
            {
                var row = new List<TypedValue>();
                int depth = 1;
                i++;
                while (i < items.Count && depth > 0)
                {
                    if (items[i].TypeCode == (short)LispDataType.ListBegin) depth++;
                    else if (items[i].TypeCode == (short)LispDataType.ListEnd) depth--;
                    if (depth > 0) row.Add(items[i]);
                    i++;
                }
                rows.Add(row);
            }
            else i++;
        }
        return rows;
    }

    private static List<string> ExtractStrings(List<TypedValue> items)
    {
        var res = new List<string>(items.Count);
        foreach (var tv in items)
            if (tv.TypeCode == (short)LispDataType.Text && tv.Value is string s && !string.IsNullOrWhiteSpace(s))
                res.Add(s);
        return res;
    }

    private static string ExtractString(List<TypedValue> items, string defVal) =>
        items.Count > 0 && items[0].TypeCode == (short)LispDataType.Text && items[0].Value is string s ? s : defVal;

    private static int ExtractInt(List<TypedValue> items, int defVal)
    {
        if (items.Count > 0 &&
            (items[0].TypeCode == (short)LispDataType.Int16 ||
             items[0].TypeCode == (short)LispDataType.Int32 ||
             items[0].TypeCode == (short)LispDataType.Double))
            return Convert.ToInt32(items[0].Value, CultureInfo.InvariantCulture);
        return defVal;
    }

    private static double ExtractDouble(List<TypedValue> items, double defVal)
    {
        if (items.Count > 0 &&
            (items[0].TypeCode == (short)LispDataType.Double ||
             items[0].TypeCode == (short)LispDataType.Int16 ||
             items[0].TypeCode == (short)LispDataType.Int32))
            return Convert.ToDouble(items[0].Value, CultureInfo.InvariantCulture);
        return defVal;
    }

    private static bool TryExtractPoint3d(List<TypedValue> items, out Point3d pt)
    {
        pt = Point3d.Origin;
        if (items.Count == 1 && items[0].TypeCode == (short)LispDataType.Point3d && items[0].Value is Point3d p3)
        {
            pt = p3;
            return true;
        }
        if (items.Count == 1 && items[0].TypeCode == (short)LispDataType.Point2d && items[0].Value is Point2d p2)
        {
            pt = new Point3d(p2.X, p2.Y, 0.0);
            return true;
        }
        if (items.Count >= 3)
        {
            pt = new Point3d(
                Convert.ToDouble(items[0].Value, CultureInfo.InvariantCulture),
                Convert.ToDouble(items[1].Value, CultureInfo.InvariantCulture),
                Convert.ToDouble(items[2].Value, CultureInfo.InvariantCulture));
            return true;
        }
        return false;
    }

    private static bool TryExtractVector3d(List<TypedValue> items, out Vector3d v)
    {
        if (TryExtractPoint3d(items, out Point3d p))
        {
            v = new Vector3d(p.X, p.Y, p.Z);
            return v.Length > 1e-12;
        }
        v = Vector3d.ZAxis;
        return false;
    }

    private static void AppendStringList(ResultBuffer rb, List<string> items)
    {
        if (items.Count == 0)
        {
            rb.Add(new TypedValue((int)LispDataType.Nil));
            return;
        }
        rb.Add(new TypedValue((int)LispDataType.ListBegin));
        foreach (string s in items) rb.Add(new TypedValue((int)LispDataType.Text, s));
        rb.Add(new TypedValue((int)LispDataType.ListEnd));
    }

    private static ResultBuffer BuildPairListResult(List<string> handles, int count)
    {
        var rb = new ResultBuffer();
        AppendStringList(rb, handles);
        rb.Add(new TypedValue((int)LispDataType.Int32, count));
        return rb;
    }
}
