#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_A2dEngine.cs - High-Speed ACIS/B-Rep Projection, Section, Elevation
//                       Fill & Zero-Pollution Crash-Recovery Engine for A2B
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_A2dEngine.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD & acdbmgdbrep
//            references come from Directory.Build.props)
// LISP API:
//   CadSetup:A2dFilterValidSolids (handleList)
//     -> (validHandles skippedCount)
//   CadSetup:A2dSectionSlice (solidHandles p0 xAx yAx zAx origin byLayerInt secLayer)
//     -> (cutRegionHandles bgSolidHandles skippedCount)
//   CadSetup:A2dColorizeSolprof (blkName isHidInt solidHandles origin xAx yAx zAx tol)
//     -> coloredCount
//   CadSetup:A2dBuildElevFill (solidHandles cutRegHandles origin xAx yAx zAx modeStr byLayerInt elevLayer)
//     -> (elevRegHandles skippedCount)
//   CadSetup:A2dTagTempDebris (handleList) -> taggedCount
//   CadSetup:A2dSweepTempDebris ()         -> sweptCount
//   CadSetup:A2dHatchFromRegion (regHandle patTypeInt patName scaleVal angRad)
//     -> ((hatchHandle ...) outcomeStr detailStr)
//   CadSetup:A2dInspectBlockChildren (blkHandleOrName [expandKeysList])
//     -> (looseCount ((blockName variantKey parentPath parentBlk depth hasChildren
//                      contentHash localMin localMax scaleSign
//                      worldOrigin worldNormal worldRot worldScale worldMin worldMax) ...))
//   CadSetup:A2dHashBlockDef (blkNameOrHandle)
//     -> "16HEXCHARS" or nil
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Globalization;
using System.Linq;
using System.Text;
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

[assembly: CommandClass(typeof(CadSetup.DotNet.A2dEngineCommands))]

namespace CadSetup.DotNet;

public class A2dEngineCommands
{
    internal const string TempDebrisXrecName = "A2D_TEMP_DEBRIS";
    internal const string TempWorkLayerName  = "_A2D_TEMP_WORK";

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[A2dEngine DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { /* Intentional: avoid recursive failure if editor is unavailable. */ }
    }

    // ======================================================================
    // LISP API 1: Native ACIS Solid Pre-Validation (Zero 0xC0000005 Slivers)
    // (CadSetup:A2dFilterValidSolids handleList) -> (validHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:A2dFilterValidSolids")]
    public ResultBuffer? A2dFilterValidSolids(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var handles = ParseHandleListArg(args, 0);
        var valid = new List<string>();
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
    // LISP API 2: Native C++ ACIS Section Cut + Background Solid Slicing
    // (CadSetup:A2dSectionSlice solidHandles p0 xAx yAx zAx origin byLayerInt secLayer)
    //   -> (cutRegionHandles bgSolidHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:A2dSectionSlice")]
    public ResultBuffer? A2dSectionSlice(ResultBuffer? args)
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
        string secLayer = ExtractString(topArgs[7], "A2D-SECTION");

        zAx = zAx.GetNormal();
        xAx = xAx.GetNormal();
        yAx = yAx.GetNormal();

        Matrix3d worldToBasis = BuildWorldToBasisMatrix(origin, xAx, yAx, zAx);
        var cutPlane = new Plane(p0, zAx);
        // AutoCAD Solid3d.Slice(plane, false) keeps the POSITIVE normal half;
        // background sits on the -zAx side (matching 04_A2D_Section_Engine pt1/pt2/pt3 = yAx x xAx = -zAx).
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
                    try
                    {
                        using Region? secReg = solid.GetSection(cutPlane);
                        if (secReg is not null && !secReg.IsNull && TryGetRegionArea(secReg, out double area) && area > 1e-6)
                        {
                            var finalReg = (Region)secReg.Clone();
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
                        }
                    }
                    catch
                    {
                        // Skip degenerate section face cleanly without aborting section cut
                    }
                }

                // 2. Background Solid (-zAx half) isolated on _A2D_TEMP_WORK + tagged A2D_TEMP_DEBRIS
                if (dMax <= faceEps)
                {
                    try
                    {
                        if (solid.Clone() is Solid3d bgClone && IsValidSolid3d(bgClone, out _))
                        {
                            bgClone.Layer = TempWorkLayerName;
                            bgClone.Color = solidCol;
                            ms.AppendEntity(bgClone);
                            tr.AddNewlyCreatedDBObject(bgClone, true);
                            TagTempDebrisXrecord(tr, bgClone);
                            bgHandles.Add(bgClone.Handle.ToString());
                        }
                    }
                    catch
                    {
                        skipped++;
                    }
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
                                    sliced = null; // owned by database now
                                }
                            }
                        }
                    }
                    catch
                    {
                        skipped++;
                    }
                    finally
                    {
                        sliced?.Dispose();
                    }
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
    // (CadSetup:A2dColorizeSolprof blkName isHidInt solidHandles origin xAx yAx zAx tol)
    //   -> coloredCount
    // ======================================================================
    [LispFunction("CadSetup:A2dColorizeSolprof")]
    public object? A2dColorizeSolprof(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 8) return null;

        string blkName   = ExtractString(topArgs[0], "");
        bool isHidden    = ExtractInt(topArgs[1], 0) != 0;
        var solidHandles = ExtractStrings(topArgs[2]);
        if (!TryExtractPoint3d(topArgs[3], out Point3d origin)) return null;
        if (!TryExtractVector3d(topArgs[4], out Vector3d xAx)) return null;
        if (!TryExtractVector3d(topArgs[5], out Vector3d yAx)) return null;
        if (!TryExtractVector3d(topArgs[6], out Vector3d zAx)) return null;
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

            // 1. Build in-memory 2D projected B-Rep edge + bbox index for every valid solid
            var solidInfos = new List<ProjectedSolidEdges>(solidHandles.Count);
            foreach (string h in solidHandles)
            {
                if (!TryResolveHandle(db, h, out ObjectId id) ||
                    tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d solid ||
                    !IsValidSolid3d(solid, out Extents3d bb))
                    continue;

                Color col = ResolveEffectiveColor(db, tr, solid);
                var info = ExtractProjectedSolidEdges(solid, bb, col, origin, xAx, yAx, zAx);
                if (info is not null)
                    solidInfos.Add(info);
            }

            // 2. Colorize every curve inside the master SOLPROF block definition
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
                catch (System.Exception ex) { LogDebug("ColorizeSolprof.ResetProps", ex); }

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

                // Pass A: Exact B-Rep projected edge match with exact camera-depth tie-breaking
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

                // Pass B: Curved-silhouette / fallback bbox containment + depth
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
                    catch (System.Exception ex) { LogDebug("ColorizeSolprof.SetColor", ex); }
                }
            }

            tr.Commit();
        }

        return new TypedValue((int)LispDataType.Int32, colored);
    }

    // ======================================================================
    // LISP API 4: Fast In-Memory B-Rep Elevation Fill (Zero Model Space EXPLODE!)
    // (CadSetup:A2dBuildElevFill solidHandles cutRegHandles origin xAx yAx zAx modeStr byLayerInt elevLayer)
    //   -> (elevRegHandles skippedCount)
    // ======================================================================
    [LispFunction("CadSetup:A2dBuildElevFill")]
    public ResultBuffer? A2dBuildElevFill(ResultBuffer? args)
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
        string elevMode = ExtractString(topArgs[6], "OCCLUDED").Trim().ToUpperInvariant();
        bool byLayer    = ExtractInt(topArgs[7], 0) != 0;
        string elevLayer = ExtractString(topArgs[8], "A2D-ELEVATION");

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
                // 1. Extract every solid's 2D silhouette Region strictly IN-MEMORY via acdbmgdbrep.dll!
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
                    if (rec is not null)
                        solidRecs.Add(rec);
                    else
                        skipped++;
                }

                // 2. Seed occluders with section cut-face regions (cloned in-memory, never mutating originals)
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

                // 3. Sort solids cleanly front-to-back (iterative C# sort — zero stack overflow!)
                var sorted = SortElevRecordsFrontToBack(solidRecs);

                // 4. Run OCCLUDED (exact 2D ACIS subtraction with IsNull guards) or PAINTER
                var survivors = new List<(Region reg, Color col)>();

                if (elevMode == "PAINTER")
                {
                    // Reverse to back-to-front order
                    for (int i = sorted.Count - 1; i >= 0; i--)
                    {
                        var r = sorted[i];
                        if (r.Region is not null && !r.Region.IsNull &&
                            TryGetRegionArea(r.Region, out double a) && a > 1e-4)
                        {
                            survivors.Add((r.Region, r.Color));
                            r.Region = null; // ownership transferred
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
                                    // Preserve cur safely if ACIS boolean fails on a tangent sliver
                                    occCopy?.Dispose();
                                }
                            }
                        }

                        if (alive && !cur.IsNull && TryGetRegionArea(cur, out double finalArea) && finalArea > 1e-4)
                        {
                            bool finalFull = curFull || IsFullRect(finalArea, curBB);
                            occluders.Add(new OccluderEntry(cur, curBB, finalFull));
                            frontToBack.Add((cur, rec.Color));
                            rec.Region = null; // ownership transferred
                        }
                        else
                        {
                            cur.Dispose();
                            rec.Region = null;
                        }
                    }

                    // Output back-to-front for clean DrawOrder inside block packaging
                    for (int i = frontToBack.Count - 1; i >= 0; i--)
                        survivors.Add(frontToBack[i]);
                }

                // 5. Append ONLY surviving final regions to ModelSpace on A2D-ELEVATION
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
                foreach (var r in solidRecs)
                    r.Region?.Dispose();
                foreach (var c in cutOccluderClones)
                    c.Region.Dispose();
            }

            tr.Commit();
        }

        return BuildPairListResult(outHandles, skipped);
    }

    // ======================================================================
    // LISP API 5: Temp Debris Isolation Tagging & Crash-Proof Sweeper
    // (CadSetup:A2dTagTempDebris handleList) -> taggedCount
    // (CadSetup:A2dSweepTempDebris)          -> sweptCount
    // ======================================================================
    [LispFunction("CadSetup:A2dTagTempDebris")]
    public object? A2dTagTempDebris(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);

        var handles = ParseHandleListArg(args, 0);
        int count = 0;
        var db = doc.Database;

        using (var tr = db.TransactionManager.StartTransaction())
        {
            EnsureLayerExists(db, tr, TempWorkLayerName);
            foreach (string h in handles)
            {
                if (TryResolveHandle(db, h, out ObjectId id) &&
                    tr.GetObject(id, OpenMode.ForWrite, false) is Entity ent)
                {
                    TagTempDebrisXrecord(tr, ent);
                    count++;
                }
            }
            tr.Commit();
        }
        return new TypedValue((int)LispDataType.Int32, count);
    }

    [LispFunction("CadSetup:A2dSweepTempDebris")]
    public object? A2dSweepTempDebris(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return new TypedValue((int)LispDataType.Int32, 0);

        int swept = 0;
        var db = doc.Database;

        using (var tr = db.TransactionManager.StartTransaction())
        {
            // Unlock temp / PV-* / PH-* layers first so nothing blocks deletion
            var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
            var tempLayerIds = new List<ObjectId>();
            foreach (ObjectId lid in lt)
            {
                if (lid.IsErased) continue;
                var ltr = (LayerTableRecord)tr.GetObject(lid, OpenMode.ForRead);
                string ln = ltr.Name;
                if (IsTempLayerName(ln))
                {
                    if (ltr.IsLocked)
                    {
                        ltr.UpgradeOpen();
                        ltr.IsLocked = false;
                    }
                    tempLayerIds.Add(lid);
                }
            }

            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForRead);

            var toErase = new List<ObjectId>();
            foreach (ObjectId entId in ms)
            {
                if (entId.IsErased) continue;
                if (tr.GetObject(entId, OpenMode.ForRead, false) is not Entity ent) continue;

                if (!HasXrecord(tr, ent, "A2D_VIEW_TAG") &&
                    (IsTempLayerName(ent.Layer) || HasTempDebrisTag(tr, ent)))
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
                        // Unlock entity's own layer if somehow locked
                        if (lt.Has(ent.Layer))
                        {
                            var eltr = (LayerTableRecord)tr.GetObject(lt[ent.Layer], OpenMode.ForRead);
                            if (eltr.IsLocked)
                            {
                                eltr.UpgradeOpen();
                                eltr.IsLocked = false;
                            }
                        }
                        ent.Erase(true);
                        swept++;
                    }
                }
                catch (System.Exception ex) { LogDebug("SweepTempDebris.EraseEnt", ex); }
            }

            // Collect any leaked _A2D_SCRATCH_* layout names inside read transaction,
            // then delete them AFTER tr.Commit() so LayoutManager never conflicts with tr.
            var scratchNames = new List<string>();
            if (db.LayoutDictionaryId.IsValid)
            {
                var layDict = (DBDictionary)tr.GetObject(db.LayoutDictionaryId, OpenMode.ForRead);
                foreach (DBDictionaryEntry entry in layDict)
                {
                    if (entry.Key.StartsWith("_A2D_SCRATCH", StringComparison.OrdinalIgnoreCase))
                        scratchNames.Add(entry.Key);
                }
            }

            tr.Commit();

            if (scratchNames.Count > 0)
            {
                var lm = LayoutManager.Current;
                if (lm.CurrentLayout.StartsWith("_A2D_SCRATCH", StringComparison.OrdinalIgnoreCase))
                    lm.CurrentLayout = "Model";
                foreach (string sn in scratchNames)
                {
                    try
                    {
                        lm.DeleteLayout(sn);
                        swept++;
                    }
                    catch (System.Exception ex) { LogDebug("SweepTempDebris.DeleteLayout", ex); }
                }
            }
        }

        return new TypedValue((int)LispDataType.Int32, swept);
    }

    // ======================================================================
    // LISP API 6: Crash-Proof Native ObjectARX / B-Rep Region-to-Hatch Engine
    // (CadSetup:A2dHatchFromRegion regHandle patTypeInt patName scaleVal angRad)
    //   -> ((hatchHandle ...) outcomeStr detailStr)
    //   outcomeStr: "CREATED" | "FALLBACK_SOLID" | "SKIPPED_TINY" | "FAILED"
    // Handles flipped normals, holes/islands, disjoint multi-face regions,
    // and microscopic ACIS seam gaps with ZERO temporary DB entities!
    // ======================================================================
    [LispFunction("CadSetup:A2dHatchFromRegion")]
    public ResultBuffer? A2dHatchFromRegion(ResultBuffer? args)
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

            // Determine clean hatch plane: prefer WCS +Z when region lies in XY plane (even if normal is -Z)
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

            // Strategy 1: Direct ObjectARX Hatch.AppendLoop with the Region ObjectId
            if (TryBuildDirectRegionHatch(db, tr, ownerBtr, regId, normal, elevation,
                    reqPatType, patName, scaleVal, angRad, out string hDirect, out string err1))
            {
                createdHandles.Add(hDirect);
                outcome = "CREATED";
            }
            else if (!isReqSolid && TryBuildDirectRegionHatch(db, tr, ownerBtr, regId, normal, elevation,
                         HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hDirectSolid, out _))
            {
                createdHandles.Add(hDirectSolid);
                outcome = "FALLBACK_SOLID";
                detail  = string.IsNullOrEmpty(err1) ? "" : $"pattern '{patName}' failed -> SOLID ({err1})";
            }
            else
            {
                // Strategy 2: Extract B-Rep face loops into OCS Point2d polygons (zero temp DB entities!)
                var faceLoopGroups = ExtractRegionFaceLoopsOcs(reg, wcsToOcs);
                if (faceLoopGroups.Count > 0)
                {
                    // 2a: Try all faces combined into one hatch
                    if (TryBuildBrepLoopHatch(db, tr, ownerBtr, faceLoopGroups, normal, elevation,
                            reqPatType, patName, scaleVal, angRad, out string hBrep, out string err2))
                    {
                        createdHandles.Add(hBrep);
                        outcome = "CREATED";
                    }
                    else if (!isReqSolid && TryBuildBrepLoopHatch(db, tr, ownerBtr, faceLoopGroups, normal, elevation,
                                 HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hBrepSolid, out _))
                    {
                        createdHandles.Add(hBrepSolid);
                        outcome = "FALLBACK_SOLID";
                        detail  = string.IsNullOrEmpty(err2) ? "" : $"pattern '{patName}' failed -> SOLID ({err2})";
                    }
                    else
                    {
                        // 2b: Try each B-Rep face independently so one bad island never blocks valid islands
                        bool anyFallback = false;
                        string firstErr = err2;
                        foreach (var grp in faceLoopGroups)
                        {
                            var single = new List<List<List<Point2d>>> { grp };
                            if (TryBuildBrepLoopHatch(db, tr, ownerBtr, single, normal, elevation,
                                    reqPatType, patName, scaleVal, angRad, out string hFace, out string fErr))
                            {
                                createdHandles.Add(hFace);
                            }
                            else if (!isReqSolid && TryBuildBrepLoopHatch(db, tr, ownerBtr, single, normal, elevation,
                                         HatchPatternType.PreDefined, "SOLID", 1.0, 0.0, out string hFaceSolid, out string fErr2))
                            {
                                createdHandles.Add(hFaceSolid);
                                anyFallback = true;
                                if (string.IsNullOrEmpty(firstErr)) firstErr = fErr;
                            }
                            else
                            {
                                if (string.IsNullOrEmpty(firstErr)) firstErr = !string.IsNullOrEmpty(fErr) ? fErr : err1;
                            }
                        }

                        if (createdHandles.Count > 0)
                        {
                            outcome = anyFallback ? "FALLBACK_SOLID" : "CREATED";
                            if (anyFallback && !string.IsNullOrEmpty(firstErr))
                                detail = $"pattern '{patName}' failed -> SOLID ({firstErr})";
                        }
                        else
                        {
                            outcome = "FAILED";
                            detail  = !string.IsNullOrEmpty(firstErr) ? firstErr : err1;
                        }
                    }
                }
                else
                {
                    outcome = "FAILED";
                    detail  = !string.IsNullOrEmpty(err1) ? err1 : "no valid closed B-Rep loops";
                }
            }

            tr.Commit();
        }

        return BuildHatchResult(createdHandles, outcome, detail);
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
        catch { /* Best effort across AutoCAD profiles */ }
    }

    private static bool TryBuildDirectRegionHatch(
        Database db, Transaction tr, BlockTableRecord ownerBtr, ObjectId regId,
        Vector3d normal, double elevation,
        HatchPatternType patType, string patName, double scaleVal, double angRad,
        out string handleStr, out string errMsg)
    {
        handleStr = "";
        errMsg = "";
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

            if (patName.Equals("SOLID", StringComparison.OrdinalIgnoreCase))
            {
                h.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");
            }
            else
            {
                h.PatternScale = Math.Max(1e-4, scaleVal);
                h.PatternAngle = angRad;
                h.SetHatchPattern(patType, patName);
            }

            ownerBtr.AppendEntity(h);
            tr.AddNewlyCreatedDBObject(h, true);
            addedToDb = true;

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
                        if (a > 1e-6)
                            scored.Add((lp, a));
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
        handleStr = "";
        errMsg = "";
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

            if (patName.Equals("SOLID", StringComparison.OrdinalIgnoreCase))
            {
                h.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");
            }
            else
            {
                h.PatternScale = Math.Max(1e-4, scaleVal);
                h.PatternAngle = angRad;
                h.SetHatchPattern(patType, patName);
            }

            ownerBtr.AppendEntity(h);
            tr.AddNewlyCreatedDBObject(h, true);
            addedToDb = true;

            int loopsAppended = 0;
            foreach (var grp in faceLoopGroups)
            {
                for (int li = 0; li < grp.Count; li++)
                {
                    var lp = grp[li];
                    if (lp.Count < 3) continue;

                    var p2c = new Point2dCollection(lp.Count + 1);
                    var blg = new DoubleCollection(lp.Count + 1);
                    foreach (var p in lp)
                    {
                        p2c.Add(p);
                        blg.Add(0.0);
                    }
                    // Explicitly close polyline loop for AcDbHatch::appendLoop
                    p2c.Add(lp[0]);
                    blg.Add(0.0);

                    HatchLoopTypes lType = (li == 0) ? HatchLoopTypes.External : HatchLoopTypes.Default;
                    try
                    {
                        h.AppendLoop(lType, p2c, blg);
                        loopsAppended++;
                    }
                    catch
                    {
                        // Retry inner/outer as Default if External rejects touching vertex
                        if (lType != HatchLoopTypes.Default)
                        {
                            try
                            {
                                h.AppendLoop(HatchLoopTypes.Default, p2c, blg);
                                loopsAppended++;
                            }
                            catch { /* skip degenerate sub-loop */ }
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

    // ======================================================================
    // INTERNAL DATA MODELS & B-REP / GEOMETRY ALGORITHMS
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
            Region = reg;
            Color = col;
            Bbox = bb;
            IsFullRect = isFullRect;
            MinZ = minZ;
            MaxZ = maxZ;
            MidZ = 0.5 * (minZ + maxZ);
            Planes = planes;
        }
    }

    private sealed class OccluderEntry
    {
        public Region Region;
        public Bbox2d Bbox;
        public bool IsFullRect;

        public OccluderEntry(Region reg, Bbox2d bb, bool isFullRect)
        {
            Region = reg;
            Bbox = bb;
            IsFullRect = isFullRect;
        }
    }

    private static ProjectedSolidEdges? ExtractProjectedSolidEdges(
        Solid3d solid, Extents3d bb, Color col, Point3d origin, Vector3d xAx, Vector3d yAx, Vector3d zAx)
    {
        // Project 8 corners of solid's 3D bounding box for fast AABB + depth bounds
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
                    if (u < minX) minX = u;
                    if (u > maxX) maxX = u;
                    if (v < minY) minY = v;
                    if (v > maxY) maxY = v;
                    if (w < minW) minW = w;
                    if (w > maxW) maxW = w;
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

                    // Unwrap ExternalBoundedSurface if AutoCAD wraps the underlying geometry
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
                            if (Math.Abs(wNorm.Z) <= 1e-4) continue; // edge-on planar face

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
                                if (!seenOrthoKeys.Add(key)) continue; // skip duplicate parallel back-face
                            }

                            Region? faceReg = BuildRegionFromLoopsWithHoles(loopPolys);
                            if (faceReg is not null)
                                solidReg = SafeUnionRegions(solidReg, faceReg);
                        }
                        else
                        {
                            // Curved face (cylinder, cone, fillet, torus, NURBS): fast sampled silhouette hull in memory!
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
                catch (System.Exception ex) { LogDebug("ProjectFaceSilhouettes.Face", ex); }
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
            // Sample every edge into an oriented point polyline, then chain head-to-tail!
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
                    if (chain.Count >= 2)
                        edgeChains.Add(chain);
                }
                catch (System.Exception ex) { LogDebug("ProjectFaceSilhouettes.EdgeChain", ex); }
            }

            if (edgeChains.Count == 0) continue;

            // Chain edge polylines continuously head-to-tail (handles reversed edge parameterizations cleanly)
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
                    if (p2.X < minX) minX = p2.X;
                    if (p2.X > maxX) maxX = p2.X;
                    if (p2.Y < minY) minY = p2.Y;
                    if (p2.Y > maxY) maxY = p2.Y;
                }
                loops.Add(pts);
            }
        }

        fbb = double.IsInfinity(minX)
            ? new Bbox2d(0, 0, 0, 0)
            : new Bbox2d(minX, minY, maxX, maxY);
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
                catch (System.Exception ex) { LogDebug("SampleCurve2d", ex); }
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
            {
                regs.Add((r, a, rbb));
            }
            else
            {
                r?.Dispose();
            }
        }

        if (regs.Count == 0) return null;
        if (regs.Count == 1) return regs[0].reg;

        // Sort largest -> smallest; compute even/odd nesting depth (0=outer, 1=hole, 2=island...)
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
                catch (System.Exception ex) { LogDebug("ComputeNestingDepth.BoolIntersect", ex); }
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
                        catch (System.Exception ex) { LogDebug("BuildRegionParity.BoolSubtract", ex); }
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
        for (int i = 0; i < pts.Count; i++)
            pl.AddVertexAt(i, pts[i], 0.0, 0.0, 0.0);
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
                else
                {
                    obj.Dispose();
                }
            }
            return bestArea > 1e-5 ? best : null;
        }
        catch
        {
            return null;
        }
        finally
        {
            pl.Dispose();
        }
    }

    private static Region? SafeUnionRegions(Region? acc, Region add)
    {
        if (add.IsNull) { add.Dispose(); return acc; }
        if (acc is null || acc.IsNull)
        {
            acc?.Dispose();
            return add;
        }
        try
        {
            acc.BooleanOperation(BooleanOperationType.BoolUnite, add);
            add.Dispose();
            if (acc.IsNull) { acc.Dispose(); return null; }
            return acc;
        }
        catch
        {
            add.Dispose();
            return acc;
        }
    }

    private static List<Point2d> ComputeConvexHull2d(List<Point2d> pts)
    {
        if (pts.Count < 3) return pts;
        var sorted = new List<Point2d>(pts);
        sorted.Sort((a, b) =>
        {
            int c = a.X.CompareTo(b.X);
            return c != 0 ? c : a.Y.CompareTo(b.Y);
        });

        static double Cross(Point2d o, Point2d a, Point2d b) =>
            (a.X - o.X) * (b.Y - o.Y) - (a.Y - o.Y) * (b.X - o.X);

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

    // Iterative insertion sort matching elev:rec-in-front-p (zero recursion, handles intransitive overlaps safely!)
    private static List<ElevSolidRecord> SortElevRecordsFrontToBack(List<ElevSolidRecord> recs)
    {
        var sorted = new List<ElevSolidRecord>(recs.Count);
        foreach (var item in recs)
        {
            int pos = sorted.Count;
            for (int i = 0; i < sorted.Count; i++)
            {
                if (IsRecInFront(item, sorted[i]))
                {
                    pos = i;
                    break;
                }
            }
            sorted.Insert(pos, item);
        }
        return sorted;
    }

    private static bool IsRecInFront(ElevSolidRecord a, ElevSolidRecord b)
    {
        if (BboxOverlaps(a.Bbox, b.Bbox, 0.1) &&
            a.MinZ < b.MaxZ + 0.1 && b.MinZ < a.MaxZ + 0.1)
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
                if (t < 0.0) t = 0.0;
                else if (t > 1.0) t = 1.0;

                double px = s.X1 + t * dx;
                double py = s.Y1 + t * dy;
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
    // LOW-LEVEL ACIS, COLOR, XRECORD & LISP MARSHALING HELPERS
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
        catch
        {
            return false;
        }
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
        catch
        {
            return false;
        }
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
        catch
        {
            return false;
        }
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
            0.0,   0.0,   0.0,    1.0
        });
    }

    private static Color ResolveEffectiveColor(Database db, Transaction tr, Entity ent)
    {
        try
        {
            Color c = ent.Color;
            if (c.ColorMethod == ColorMethod.ByLayer)
            {
                var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
                if (lt.Has(ent.Layer))
                {
                    var ltr = (LayerTableRecord)tr.GetObject(lt[ent.Layer], OpenMode.ForRead);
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
            if (ent.ExtensionDictionary.IsNull)
                ent.CreateExtensionDictionary();
            var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
            if (!extDict.Contains(TempDebrisXrecName))
            {
                var xrec = new Xrecord { Data = new ResultBuffer(new TypedValue(1, "1")) };
                extDict.SetAt(TempDebrisXrecName, xrec);
                tr.AddNewlyCreatedDBObject(xrec, true);
            }
        }
        catch (System.Exception ex) { LogDebug("TagTempDebris.WriteXrecord", ex); }
    }

    private static bool HasTempDebrisTag(Transaction tr, Entity ent)
        => HasXrecord(tr, ent, TempDebrisXrecName);

    private static bool HasXrecord(Transaction tr, Entity ent, string xrecName)
    {
        try
        {
            if (ent.ExtensionDictionary.IsNull) return false;
            var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead);
            return extDict.Contains(xrecName);
        }
        catch
        {
            return false;
        }
    }

    private static bool TryResolveHandle(Database db, string handleStr, out ObjectId objId)
    {
        objId = ObjectId.Null;
        try
        {
            long val = Convert.ToInt64(handleStr.Trim(), 16);
            return db.TryGetObjectId(new Handle(val), out objId) && !objId.IsNull && !objId.IsErased;
        }
        catch
        {
            return false;
        }
    }

    // ---- Structured AutoLISP ResultBuffer argument parser (supports nested lists!) ----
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

    private static List<string> ParseHandleListArg(ResultBuffer rb, int argIdx)
    {
        var top = SplitTopLevelArgs(rb);
        return argIdx < top.Count ? ExtractStrings(top[argIdx]) : new List<string>();
    }

    private static List<string> ExtractStrings(List<TypedValue> items)
    {
        var res = new List<string>(items.Count);
        foreach (var tv in items)
        {
            if (tv.TypeCode == (short)LispDataType.Text && tv.Value is string s && !string.IsNullOrWhiteSpace(s))
                res.Add(s);
        }
        return res;
    }

    private static string ExtractString(List<TypedValue> items, string defVal)
    {
        if (items.Count > 0 && items[0].TypeCode == (short)LispDataType.Text && items[0].Value is string s)
            return s;
        return defVal;
    }

    private static int ExtractInt(List<TypedValue> items, int defVal)
    {
        if (items.Count > 0 && (items[0].TypeCode == (short)LispDataType.Int16 || items[0].TypeCode == (short)LispDataType.Int32))
            return Convert.ToInt32(items[0].Value);
        return defVal;
    }

    private static double ExtractDouble(List<TypedValue> items, double defVal)
    {
        if (items.Count > 0)
        {
            if (items[0].TypeCode == (short)LispDataType.Double ||
                items[0].TypeCode == (short)LispDataType.Int16 ||
                items[0].TypeCode == (short)LispDataType.Int32)
                return Convert.ToDouble(items[0].Value);
        }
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
        if (items.Count >= 3)
        {
            pt = new Point3d(
                Convert.ToDouble(items[0].Value),
                Convert.ToDouble(items[1].Value),
                Convert.ToDouble(items[2].Value));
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
        foreach (string s in items)
            rb.Add(new TypedValue((int)LispDataType.Text, s));
        rb.Add(new TypedValue((int)LispDataType.ListEnd));
    }

    private static ResultBuffer BuildPairListResult(List<string> handles, int count)
    {
        var rb = new ResultBuffer();
        AppendStringList(rb, handles);
        rb.Add(new TypedValue((int)LispDataType.Int32, count));
        return rb;
    }

    // ======================================================================
    // LISP API 8: Read-Only Nested Block Inspector for Dismantle & Segregation
    // (CadSetup:A2dInspectBlockChildren blkHandleOrName [expandKeysList])
    //   -> (looseCount ((blockName variantKey parentPath parentBlk depth hasChildren
    //                    contentHash localMin localMax scaleSign
    //                    worldOrigin worldNormal worldRot worldScale worldMin worldMax) ...))
    // ======================================================================
    [LispFunction("CadSetup:A2dInspectBlockChildren")]
    public ResultBuffer? A2dInspectBlockChildren(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 1) return null;

        string target = ExtractString(topArgs[0], string.Empty).Trim();
        if (string.IsNullOrWhiteSpace(target)) return null;

        var expandSet = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        if (topArgs.Count >= 2)
        {
            foreach (string key in ExtractStrings(topArgs[1]))
            {
                if (!string.IsNullOrWhiteSpace(key))
                    expandSet.Add(key.Trim());
            }
        }

        var db = doc.Database;
        int looseCount = 0;
        var rows = new List<NestedBlockInstanceRow>();

        using (var tr = db.TransactionManager.StartTransaction())
        {
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            BlockTableRecord? rootBtr = null;
            Matrix3d rootXform = Matrix3d.Identity;
            string rootName = target;

            if (TryResolveHandle(db, target, out ObjectId entId) &&
                tr.GetObject(entId, OpenMode.ForRead, false) is BlockReference rootRef)
            {
                rootBtr = GetEffectiveBlockRecord(tr, rootRef);
                rootXform = rootRef.BlockTransform;
                rootName = rootBtr is not null ? rootBtr.Name : target;
            }
            else if (bt.Has(target))
            {
                rootBtr = tr.GetObject(bt[target], OpenMode.ForRead) as BlockTableRecord;
                if (rootBtr is not null) rootName = rootBtr.Name;
            }

            if (rootBtr is null || rootBtr.IsLayout)
            {
                tr.Commit();
                return null;
            }

            var extCache = new Dictionary<ObjectId, Extents3d?>();
            var hashCache = new Dictionary<ObjectId, ulong>();
            var stack = new HashSet<ObjectId> { rootBtr.ObjectId };

            CollectNestedBlockInstances(
                db, tr, rootBtr, rootXform, rootName, string.Empty, 1,
                expandSet, stack, extCache, hashCache, rows, ref looseCount);

            tr.Commit();
        }

        var rb = new ResultBuffer();
        rb.Add(new TypedValue((int)LispDataType.Int32, looseCount));
        if (rows.Count == 0)
        {
            rb.Add(new TypedValue((int)LispDataType.Nil));
        }
        else
        {
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var r in rows)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, r.BlockName));
                rb.Add(new TypedValue((int)LispDataType.Text, r.VariantKey));
                rb.Add(new TypedValue((int)LispDataType.Text, r.ParentPath));
                rb.Add(new TypedValue((int)LispDataType.Text, r.ParentBlockName));
                rb.Add(new TypedValue((int)LispDataType.Int32, r.Depth));
                rb.Add(new TypedValue((int)LispDataType.Int32, r.HasChildren ? 1 : 0));
                rb.Add(new TypedValue((int)LispDataType.Text, r.ContentHash));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.LocalMin));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.LocalMax));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.ScaleSign));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.WorldOrigin));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.WorldNormal));
                rb.Add(new TypedValue((int)LispDataType.Double, r.WorldRot));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.WorldScale));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.WorldMin));
                rb.Add(new TypedValue((int)LispDataType.Point3d, r.WorldMax));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
        }
        return rb;
    }

    // ======================================================================
    // LISP API 9: Deterministic Order-Independent Block Content Hash
    // (CadSetup:A2dHashBlockDef blkNameOrHandle) -> "16HEXCHARS" or nil
    // ======================================================================
    [LispFunction("CadSetup:A2dHashBlockDef")]
    public object? A2dHashBlockDef(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var topArgs = SplitTopLevelArgs(args);
        if (topArgs.Count < 1) return null;

        string target = ExtractString(topArgs[0], string.Empty).Trim();
        if (string.IsNullOrWhiteSpace(target)) return null;

        var db = doc.Database;
        using var tr = db.TransactionManager.StartTransaction();
        var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
        BlockTableRecord? btr = null;

        if (TryResolveHandle(db, target, out ObjectId entId) &&
            tr.GetObject(entId, OpenMode.ForRead, false) is BlockReference br)
        {
            btr = GetEffectiveBlockRecord(tr, br);
        }
        else if (bt.Has(target))
        {
            btr = tr.GetObject(bt[target], OpenMode.ForRead) as BlockTableRecord;
        }

        if (btr is null || btr.IsLayout)
        {
            tr.Commit();
            return null;
        }

        var hashCache = new Dictionary<ObjectId, ulong>();
        ulong h = ComputeBlockContentHash(db, tr, btr, new HashSet<ObjectId>(), hashCache);
        tr.Commit();
        return new TypedValue((int)LispDataType.Text, h.ToString("X16", CultureInfo.InvariantCulture));
    }

    private sealed class NestedBlockInstanceRow
    {
        public string BlockName { get; init; } = string.Empty;
        public string VariantKey { get; init; } = string.Empty;
        public string ParentPath { get; init; } = string.Empty;
        public string ParentBlockName { get; init; } = string.Empty;
        public int Depth { get; init; }
        public bool HasChildren { get; init; }
        public string ContentHash { get; init; } = string.Empty;
        public Point3d LocalMin { get; init; }
        public Point3d LocalMax { get; init; }
        public Point3d ScaleSign { get; init; }
        public Point3d WorldOrigin { get; init; }
        public Point3d WorldNormal { get; init; }
        public double WorldRot { get; init; }
        public Point3d WorldScale { get; init; }
        public Point3d WorldMin { get; init; }
        public Point3d WorldMax { get; init; }
    }

    private static BlockTableRecord? GetEffectiveBlockRecord(Transaction tr, BlockReference br)
    {
        try
        {
            ObjectId id = (br.IsDynamicBlock && !br.DynamicBlockTableRecord.IsNull)
                ? br.DynamicBlockTableRecord
                : br.BlockTableRecord;
            if (id.IsNull || id.IsErased) return null;
            return tr.GetObject(id, OpenMode.ForRead) as BlockTableRecord;
        }
        catch
        {
            return null;
        }
    }

    private static bool IsIgnorableNestedBlock(BlockTableRecord btr)
    {
        if (btr.IsLayout || btr.IsFromExternalReference) return true;
        string n = btr.Name ?? string.Empty;
        if (string.IsNullOrWhiteSpace(n)) return true;
        if (n.StartsWith("*", StringComparison.Ordinal)) return true;
        if (n.StartsWith("A2D_GVIEW", StringComparison.OrdinalIgnoreCase) ||
            n.StartsWith("A2D_GSEC", StringComparison.OrdinalIgnoreCase) ||
            n.StartsWith("A2D_GDET", StringComparison.OrdinalIgnoreCase))
            return true;
        return false;
    }

    private static bool BlockHasNestedChildren(Transaction tr, BlockTableRecord btr)
    {
        foreach (ObjectId id in btr)
        {
            if (id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead, false) is BlockReference subRef)
            {
                var subBtr = GetEffectiveBlockRecord(tr, subRef);
                if (subBtr is not null && !IsIgnorableNestedBlock(subBtr))
                    return true;
            }
        }
        return false;
    }

    private static void CollectNestedBlockInstances(
        Database db,
        Transaction tr,
        BlockTableRecord parentBtr,
        Matrix3d parentXform,
        string parentPath,
        string parentBlockName,
        int depth,
        HashSet<string> expandSet,
        HashSet<ObjectId> visiting,
        Dictionary<ObjectId, Extents3d?> extCache,
        Dictionary<ObjectId, ulong> hashCache,
        List<NestedBlockInstanceRow> rows,
        ref int looseCount)
    {
        if (depth > 16) return;

        foreach (ObjectId id in parentBtr)
        {
            if (id.IsErased) continue;
            if (tr.GetObject(id, OpenMode.ForRead, false) is not Entity ent) continue;

            if (ent is BlockReference childRef)
            {
                var childBtr = GetEffectiveBlockRecord(tr, childRef);
                if (childBtr is null || IsIgnorableNestedBlock(childBtr)) continue;
                if (visiting.Contains(childBtr.ObjectId)) continue;

                Matrix3d worldXform = parentXform * childRef.BlockTransform;
                DecomposeMatrix3d(worldXform, out Point3d wOrigin, out Vector3d wNormal, out double wRot, out Point3d wScale);

                double sgnX = wScale.X < 0.0 ? -1.0 : 1.0;
                double sgnY = wScale.Y < 0.0 ? -1.0 : 1.0;
                double sgnZ = wScale.Z < 0.0 ? -1.0 : 1.0;
                bool isMirrored = (sgnX * sgnY * sgnZ) < 0.0;

                double ax = Math.Max(1e-4, Math.Abs(wScale.X));
                double ay = Math.Max(1e-4, Math.Abs(wScale.Y));
                double az = Math.Max(1e-4, Math.Abs(wScale.Z));
                double sMin = Math.Min(ax, Math.Min(ay, az));
                double sMax = Math.Max(ax, Math.Max(ay, az));
                bool nonUniform = (sMax / sMin) > 1.02;

                string bName = childBtr.Name;
                string variantKey = bName;
                if (isMirrored)
                    variantKey += FormattableString.Invariant($"|MIR_{(sgnX < 0 ? "N" : "P")}{(sgnY < 0 ? "N" : "P")}{(sgnZ < 0 ? "N" : "P")}");
                if (nonUniform)
                    variantKey += FormattableString.Invariant($"|SCL_{Math.Round(ax, 2)}_{Math.Round(ay, 2)}_{Math.Round(az, 2)}");

                string curPath = string.IsNullOrEmpty(parentPath) ? bName : $"{parentPath}/{bName}";
                bool hasChildren = BlockHasNestedChildren(tr, childBtr);
                ulong hVal = ComputeBlockContentHash(db, tr, childBtr, new HashSet<ObjectId>(), hashCache);

                Point3d localMin = Point3d.Origin;
                Point3d localMax = Point3d.Origin;
                Point3d worldMin = wOrigin;
                Point3d worldMax = wOrigin;

                if (TryGetBlockLocalExtents(tr, childBtr, new HashSet<ObjectId>(), extCache, out Extents3d locExt))
                {
                    localMin = locExt.MinPoint;
                    localMax = locExt.MaxPoint;
                    Extents3d wExt = TransformExtents(locExt, worldXform);
                    worldMin = wExt.MinPoint;
                    worldMax = wExt.MaxPoint;
                }

                rows.Add(new NestedBlockInstanceRow
                {
                    BlockName = bName,
                    VariantKey = variantKey,
                    ParentPath = curPath,
                    ParentBlockName = parentBlockName,
                    Depth = depth,
                    HasChildren = hasChildren,
                    ContentHash = hVal.ToString("X16", CultureInfo.InvariantCulture),
                    LocalMin = localMin,
                    LocalMax = localMax,
                    ScaleSign = new Point3d(sgnX, sgnY, sgnZ),
                    WorldOrigin = wOrigin,
                    WorldNormal = new Point3d(wNormal.X, wNormal.Y, wNormal.Z),
                    WorldRot = wRot,
                    WorldScale = wScale,
                    WorldMin = worldMin,
                    WorldMax = worldMax
                });

                bool shouldExpand = hasChildren &&
                    (expandSet.Contains(variantKey) || expandSet.Contains(bName) || expandSet.Contains(curPath));
                if (shouldExpand)
                {
                    visiting.Add(childBtr.ObjectId);
                    int childLoose = 0;
                    CollectNestedBlockInstances(
                        db, tr, childBtr, worldXform, curPath, variantKey, depth + 1,
                        expandSet, visiting, extCache, hashCache, rows, ref childLoose);
                    visiting.Remove(childBtr.ObjectId);
                }
            }
            else if (depth == 1 && (ent is Solid3d || ent is Body || ent is Autodesk.AutoCAD.DatabaseServices.Surface || ent is SubDMesh || ent is Autodesk.AutoCAD.DatabaseServices.Face))
            {
                looseCount++;
            }
        }
    }

    private static bool TryGetBlockLocalExtents(
        Transaction tr,
        BlockTableRecord btr,
        HashSet<ObjectId> visiting,
        Dictionary<ObjectId, Extents3d?> cache,
        out Extents3d result)
    {
        result = default;
        if (cache.TryGetValue(btr.ObjectId, out Extents3d? cached))
        {
            if (cached.HasValue) { result = cached.Value; return true; }
            return false;
        }
        if (visiting.Contains(btr.ObjectId)) return false;

        visiting.Add(btr.ObjectId);
        bool hasAny = false;
        Extents3d acc = default;

        try
        {
            foreach (ObjectId id in btr)
            {
                if (id.IsErased) continue;
                if (tr.GetObject(id, OpenMode.ForRead, false) is not Entity ent) continue;

                if (ent is BlockReference subRef)
                {
                    var subBtr = GetEffectiveBlockRecord(tr, subRef);
                    if (subBtr is not null && !IsIgnorableNestedBlock(subBtr) &&
                        TryGetBlockLocalExtents(tr, subBtr, visiting, cache, out Extents3d subExt))
                    {
                        Extents3d tx = TransformExtents(subExt, subRef.BlockTransform);
                        if (!hasAny) { acc = tx; hasAny = true; }
                        else acc.AddExtents(tx);
                    }
                }
                else
                {
                    try
                    {
                        Extents3d eExt = ent.GeometricExtents;
                        if (!hasAny) { acc = eExt; hasAny = true; }
                        else acc.AddExtents(eExt);
                    }
                    catch { /* Skip entities without valid GeometricExtents */ }
                }
            }
        }
        finally
        {
            visiting.Remove(btr.ObjectId);
        }

        cache[btr.ObjectId] = hasAny ? acc : null;
        if (hasAny) result = acc;
        return hasAny;
    }

    private static Extents3d TransformExtents(Extents3d ext, Matrix3d xform)
    {
        double[] xs = { ext.MinPoint.X, ext.MaxPoint.X };
        double[] ys = { ext.MinPoint.Y, ext.MaxPoint.Y };
        double[] zs = { ext.MinPoint.Z, ext.MaxPoint.Z };
        bool first = true;
        Extents3d outExt = default;
        foreach (double x in xs)
            foreach (double y in ys)
                foreach (double z in zs)
                {
                    Point3d p = new Point3d(x, y, z).TransformBy(xform);
                    if (first) { outExt = new Extents3d(p, p); first = false; }
                    else outExt.AddPoint(p);
                }
        return outExt;
    }

    private static void DecomposeMatrix3d(
        Matrix3d m,
        out Point3d origin,
        out Vector3d normal,
        out double rot,
        out Point3d scale)
    {
        CoordinateSystem3d cs = m.CoordinateSystem3d;
        origin = cs.Origin;
        Vector3d vx = cs.Xaxis;
        Vector3d vy = cs.Yaxis;
        Vector3d vz = cs.Zaxis;

        double sx = vx.Length;
        double sy = vy.Length;
        double sz = vz.Length;
        if (sx < 1e-9) sx = 1.0;
        if (sy < 1e-9) sy = 1.0;
        if (sz < 1e-9) sz = 1.0;

        Vector3d ux = vx.Length > 1e-9 ? vx.GetNormal() : Vector3d.XAxis;
        Vector3d uy = vy.Length > 1e-9 ? vy.GetNormal() : Vector3d.YAxis;
        Vector3d uz = vz.Length > 1e-9 ? vz.GetNormal() : Vector3d.ZAxis;

        if (ux.CrossProduct(uy).DotProduct(uz) < 0.0)
        {
            sx = -sx;
            ux = -ux;
        }

        normal = uz;
        Matrix3d planeToWcs = Matrix3d.PlaneToWorld(normal);
        Vector3d ocsX = Vector3d.XAxis.TransformBy(planeToWcs).GetNormal();
        Vector3d ocsY = Vector3d.YAxis.TransformBy(planeToWcs).GetNormal();
        rot = Math.Atan2(ux.DotProduct(ocsY), ux.DotProduct(ocsX));
        scale = new Point3d(sx, sy, sz);
    }

    private static ulong ComputeBlockContentHash(
        Database db,
        Transaction tr,
        BlockTableRecord btr,
        HashSet<ObjectId> visiting,
        Dictionary<ObjectId, ulong> cache)
    {
        if (cache.TryGetValue(btr.ObjectId, out ulong existing)) return existing;
        if (visiting.Contains(btr.ObjectId)) return 0x9E3779B97F4A7C15UL;

        visiting.Add(btr.ObjectId);
        var sigs = new List<string>();
        try
        {
            foreach (ObjectId id in btr)
            {
                if (id.IsErased) continue;
                if (tr.GetObject(id, OpenMode.ForRead, false) is not Entity ent) continue;

                Color col = ResolveEffectiveColor(db, tr, ent);
                string colTag = col.IsByColor
                    ? FormattableString.Invariant($"RGB:{col.Red},{col.Green},{col.Blue}")
                    : FormattableString.Invariant($"ACI:{col.ColorIndex}");

                if (ent is BlockReference subRef)
                {
                    var subBtr = GetEffectiveBlockRecord(tr, subRef);
                    if (subBtr is null || IsIgnorableNestedBlock(subBtr)) continue;
                    ulong subHash = ComputeBlockContentHash(db, tr, subBtr, visiting, cache);
                    DecomposeMatrix3d(subRef.BlockTransform, out Point3d o, out Vector3d n, out double r, out Point3d s);
                    sigs.Add(FormattableString.Invariant(
                        $"BLK|{subBtr.Name}|{subHash:X16}|{Q1(o.X)},{Q1(o.Y)},{Q1(o.Z)}|{Q3(n.X)},{Q3(n.Y)},{Q3(n.Z)}|{Q3(r)}|{Q2(s.X)},{Q2(s.Y)},{Q2(s.Z)}|{colTag}"));
                }
                else
                {
                    string extTag = "NOEXT";
                    try
                    {
                        Extents3d ex = ent.GeometricExtents;
                        extTag = FormattableString.Invariant(
                            $"{Q1(ex.MinPoint.X)},{Q1(ex.MinPoint.Y)},{Q1(ex.MinPoint.Z)}:{Q1(ex.MaxPoint.X)},{Q1(ex.MaxPoint.Y)},{Q1(ex.MaxPoint.Z)}");
                    }
                    catch { /* Skip extents */ }

                    string volTag = "";
                    if (ent is Solid3d s3d)
                    {
                        try
                        {
                            var mp = s3d.MassProperties;
                            volTag = FormattableString.Invariant(
                                $"|V:{Math.Round(mp.Volume)}|C:{Q1(mp.Centroid.X)},{Q1(mp.Centroid.Y)},{Q1(mp.Centroid.Z)}");
                        }
                        catch { /* Skip mass props on degenerate solid */ }
                    }
                    sigs.Add($"{ent.GetType().Name}|{extTag}{volTag}|{colTag}");
                }
            }
        }
        finally
        {
            visiting.Remove(btr.ObjectId);
        }

        sigs.Sort(StringComparer.Ordinal);
        ulong h = 14695981039346656037UL; // FNV-1a 64-bit offset basis
        foreach (string s in sigs)
        {
            byte[] bytes = Encoding.UTF8.GetBytes(s);
            for (int i = 0; i < bytes.Length; i++)
            {
                h ^= bytes[i];
                h *= 1099511628211UL;
            }
            h ^= (byte)'\n';
            h *= 1099511628211UL;
        }
        cache[btr.ObjectId] = h;
        return h;
    }

    private static long Q1(double v) => (long)Math.Round(v * 10.0);
    private static long Q2(double v) => (long)Math.Round(v * 100.0);
    private static long Q3(double v) => (long)Math.Round(v * 1000.0);
}
