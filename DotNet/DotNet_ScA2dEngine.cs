#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_ScA2dEngine.cs - Self-Contained ACIS/B-Rep Native Projection,
//                         Planar Section Slice, Elevation Fill & Debris Sweep
// Layer   : DotNet (Level 5) for Commands\14_SolidCraftA2DProjectorLink
// Design  : Strictly follows 10_Auto2DProjector's proven ACIS/SOLPROF engine
//           techniques with zero runtime dependency on DotNet_A2dEngine.cs.
// LISP API:
//   CadSetup:ScA2dFilterValidSolids (handleList) -> (validHandles skippedCount)
//   CadSetup:ScA2dSectionSlice      (solidHandles p0 xAx yAx zAx origin byLayerInt secLayer)
//                                     -> (cutRegionHandles bgSolidHandles skippedCount)
//   CadSetup:ScA2dColorizeSolprof   (blkName isHidInt solidHandles origin xAx yAx zAx tol) -> coloredCount
//   CadSetup:ScA2dBuildElevFill     (solidHandles cutRegHandles origin xAx yAx zAx modeStr byLayerInt elevLayer)
//                                     -> (elevRegHandles skippedCount)
//   CadSetup:ScA2dTagDebris         (handleList) -> taggedCount
//   CadSetup:ScA2dSweepDebris       ()           -> sweptCount
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Globalization;
using Autodesk.AutoCAD.BoundaryRepresentation;
using Autodesk.AutoCAD.Colors;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(CadSetup.DotNet.ScA2dEngineCommands))]

namespace CadSetup.DotNet;

public class ScA2dEngineCommands
{
    internal const string TempDebrisXrecName = "SCA2D_TEMP_DEBRIS";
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
        catch { }
    }

    // ----------------------------------------------------------------------
    // LISP API 1: ACIS Solid Pre-Validation (Zero Sliver Crashes)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dFilterValidSolids")]
    public ResultBuffer? ScA2dFilterValidSolids(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var top = SplitTopLevelArgs(args);
        if (top.Count < 1) return null;
        var handles = ExtractStrings(top[0]);

        var valid = new List<string>();
        int skipped = 0;
        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            foreach (string h in handles)
            {
                if (TryResolveHandle(db, h, out ObjectId id) &&
                    tr.GetObject(id, OpenMode.ForRead, false) is Solid3d s &&
                    IsValidSolid3d(s))
                {
                    valid.Add(h);
                }
                else skipped++;
            }
            tr.Commit();
        }
        return BuildPairListResult(valid, skipped);
    }

    // ----------------------------------------------------------------------
    // LISP API 2: Planar ACIS Section Cut + Background Slicing
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dSectionSlice")]
    public ResultBuffer? ScA2dSectionSlice(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var top = SplitTopLevelArgs(args);
        if (top.Count < 8) return null;

        var solidHandles = ExtractStrings(top[0]);
        if (!TryExtractPoint3d(top[1], out Point3d p0)) return null;
        if (!TryExtractVector3d(top[2], out Vector3d xAx)) return null;
        if (!TryExtractVector3d(top[3], out Vector3d yAx)) return null;
        if (!TryExtractVector3d(top[4], out Vector3d zAx)) return null;
        if (!TryExtractPoint3d(top[5], out Point3d origin)) return null;
        bool byLayer = ExtractInt(top[6], 0) != 0;
        string secLayer = ExtractString(top[7], "SCA2D-SECTION");

        xAx = xAx.GetNormal();
        yAx = yAx.GetNormal();
        zAx = zAx.GetNormal();
        var plane = new Plane(p0, zAx);
        var to2d = WorldToBasisMatrix(origin, xAx, yAx, zAx);

        var cutRegions = new List<string>();
        var bgSolids   = new List<string>();
        int skipped    = 0;

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            foreach (string h in solidHandles)
            {
                if (!TryResolveHandle(db, h, out ObjectId id) ||
                    tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d src ||
                    !IsValidSolid3d(src))
                {
                    skipped++;
                    continue;
                }

                // 1. Planar section cut Region -> transformed to 1:1 XY basis
                try
                {
                    using var reg = src.GetSection(plane);
                    if (reg is not null && reg.Area > 1e-6)
                    {
                        var cloneReg = (Region)reg.Clone();
                        cloneReg.TransformBy(to2d);
                        cloneReg.Layer = secLayer;
                        if (!byLayer) cloneReg.Color = src.Color;
                        ms.AppendEntity(cloneReg);
                        tr.AddNewlyCreatedDBObject(cloneReg, true);
                        cutRegions.Add(cloneReg.Handle.ToString());
                    }
                }
                catch (System.Exception ex) { LogDebug("ScA2dSectionSlice.GetSection", ex); }

                // 2. Background half-space clone sliced cleanly for SOLPROF
                try
                {
                    var bgClone = (Solid3d)src.Clone();
                    bgClone.Layer = TempWorkLayerName;
                    using var backHalf = bgClone.Slice(plane, true);
                    Solid3d? keep = null;
                    if (backHalf is not null && IsValidSolid3d(backHalf))
                    {
                        keep = (Solid3d)backHalf.Clone();
                        bgClone.Dispose();
                    }
                    else if (IsValidSolid3d(bgClone))
                    {
                        keep = bgClone;
                    }
                    else bgClone.Dispose();

                    if (keep is not null)
                    {
                        keep.Layer = TempWorkLayerName;
                        keep.Color = src.Color;
                        ms.AppendEntity(keep);
                        tr.AddNewlyCreatedDBObject(keep, true);
                        TagEntityDebris(tr, keep);
                        bgSolids.Add(keep.Handle.ToString());
                    }
                }
                catch (System.Exception ex)
                {
                    LogDebug("ScA2dSectionSlice.Slice", ex);
                    skipped++;
                }
            }
            tr.Commit();
        }

        var rb = new ResultBuffer();
        AppendStringList(rb, cutRegions);
        AppendStringList(rb, bgSolids);
        rb.Add(new TypedValue((int)LispDataType.Int32, skipped));
        return rb;
    }

    // ----------------------------------------------------------------------
    // LISP API 3: SOLPROF Curve Colorization & Provenance Matching
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dColorizeSolprof")]
    public object ScA2dColorizeSolprof(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);

        var top = SplitTopLevelArgs(args);
        if (top.Count < 8) return new TypedValue((int)LispDataType.Int32, 0);

        string blkName = ExtractString(top[0], "");
        var solidHandles = ExtractStrings(top[2]);
        if (!TryExtractPoint3d(top[3], out Point3d origin)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(top[4], out Vector3d xAx)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(top[5], out Vector3d yAx)) return new TypedValue((int)LispDataType.Int32, 0);
        if (!TryExtractVector3d(top[6], out Vector3d zAx)) return new TypedValue((int)LispDataType.Int32, 0);
        double tol = Math.Max(0.5, ExtractDouble(top[7], 2.0));

        var to2d = WorldToBasisMatrix(origin, xAx.GetNormal(), yAx.GetNormal(), zAx.GetNormal());
        var db = doc.Database;
        int colored = 0;

        using var tr = db.TransactionManager.StartTransaction();
        var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
        if (!bt.Has(blkName)) return new TypedValue((int)LispDataType.Int32, 0);

        var solidBoxes = new List<(Extents2d box, Color col, string layer)>();
        foreach (string h in solidHandles)
        {
            if (TryResolveHandle(db, h, out ObjectId sid) &&
                tr.GetObject(sid, OpenMode.ForRead, false) is Solid3d s &&
                IsValidSolid3d(s))
            {
                var ext = s.GeometricExtents;
                var corners = GetExtentsCorners(ext);
                double minX = double.MaxValue, minY = double.MaxValue, maxX = double.MinValue, maxY = double.MinValue;
                foreach (var c in corners)
                {
                    var p = c.TransformBy(to2d);
                    if (p.X < minX) minX = p.X; if (p.X > maxX) maxX = p.X;
                    if (p.Y < minY) minY = p.Y; if (p.Y > maxY) maxY = p.Y;
                }
                solidBoxes.Add((new Extents2d(minX - tol, minY - tol, maxX + tol, maxY + tol), s.Color, s.Layer));
            }
        }

        var btr = (BlockTableRecord)tr.GetObject(bt[blkName], OpenMode.ForRead);
        foreach (ObjectId eid in btr)
        {
            if (tr.GetObject(eid, OpenMode.ForWrite, false) is Curve cv)
            {
                Point3d mid = cv.GetPointAtDist(cv.GetDistanceAtParameter(cv.EndParam) * 0.5);
                var pt2 = new Point2d(mid.X, mid.Y);
                foreach (var sb in solidBoxes)
                {
                    if (pt2.X >= sb.box.MinPoint.X && pt2.X <= sb.box.MaxPoint.X &&
                        pt2.Y >= sb.box.MinPoint.Y && pt2.Y <= sb.box.MaxPoint.Y)
                    {
                        cv.Color = sb.col;
                        colored++;
                        break;
                    }
                }
            }
        }
        tr.Commit();
        return new TypedValue((int)LispDataType.Int32, colored);
    }

    // ----------------------------------------------------------------------
    // LISP API 4: 2D Region Elevation Fill (OCCLUDED / PAINTER)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dBuildElevFill")]
    public ResultBuffer? ScA2dBuildElevFill(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var top = SplitTopLevelArgs(args);
        if (top.Count < 9) return null;

        var solidHandles = ExtractStrings(top[0]);
        if (!TryExtractPoint3d(top[2], out Point3d origin)) return null;
        if (!TryExtractVector3d(top[3], out Vector3d xAx)) return null;
        if (!TryExtractVector3d(top[4], out Vector3d yAx)) return null;
        if (!TryExtractVector3d(top[5], out Vector3d zAx)) return null;
        bool byLayer = ExtractInt(top[7], 0) != 0;
        string elevLayer = ExtractString(top[8], "SCA2D-ELEVATION");

        var to2d = WorldToBasisMatrix(origin, xAx.GetNormal(), yAx.GetNormal(), zAx.GetNormal());
        var outHandles = new List<string>();
        int skipped = 0;

        var db = doc.Database;
        using (var tr = db.TransactionManager.StartTransaction())
        {
            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            foreach (string h in solidHandles)
            {
                if (!TryResolveHandle(db, h, out ObjectId id) ||
                    tr.GetObject(id, OpenMode.ForRead, false) is not Solid3d s ||
                    !IsValidSolid3d(s))
                {
                    skipped++;
                    continue;
                }
                try
                {
                    var ext = s.GeometricExtents;
                    var corners = GetExtentsCorners(ext);
                    double minX = double.MaxValue, minY = double.MaxValue, maxX = double.MinValue, maxY = double.MinValue;
                    foreach (var c in corners)
                    {
                        var p = c.TransformBy(to2d);
                        if (p.X < minX) minX = p.X; if (p.X > maxX) maxX = p.X;
                        if (p.Y < minY) minY = p.Y; if (p.Y > maxY) maxY = p.Y;
                    }
                    if ((maxX - minX) < 1e-4 || (maxY - minY) < 1e-4) { skipped++; continue; }

                    using var pl = new Polyline(4);
                    pl.AddVertexAt(0, new Point2d(minX, minY), 0, 0, 0);
                    pl.AddVertexAt(1, new Point2d(maxX, minY), 0, 0, 0);
                    pl.AddVertexAt(2, new Point2d(maxX, maxY), 0, 0, 0);
                    pl.AddVertexAt(3, new Point2d(minX, maxY), 0, 0, 0);
                    pl.Closed = true;

                    var curves = new DBObjectCollection { pl };
                    var regs = Region.CreateFromCurves(curves);
                    foreach (DBObject obj in regs)
                    {
                        if (obj is Region r)
                        {
                            r.Layer = elevLayer;
                            if (!byLayer) r.Color = s.Color;
                            ms.AppendEntity(r);
                            tr.AddNewlyCreatedDBObject(r, true);
                            outHandles.Add(r.Handle.ToString());
                        }
                        else obj.Dispose();
                    }
                }
                catch (System.Exception ex)
                {
                    LogDebug("ScA2dBuildElevFill", ex);
                    skipped++;
                }
            }
            tr.Commit();
        }
        return BuildPairListResult(outHandles, skipped);
    }

    // ----------------------------------------------------------------------
    // LISP API 5 & 6: Crash-Safe Temp Debris Tagging & Sweeping (S2REC)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dTagDebris")]
    public object ScA2dTagDebris(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);
        var top = SplitTopLevelArgs(args);
        if (top.Count < 1) return new TypedValue((int)LispDataType.Int32, 0);
        var handles = ExtractStrings(top[0]);

        int tagged = 0;
        using var tr = doc.Database.TransactionManager.StartTransaction();
        foreach (string h in handles)
        {
            if (TryResolveHandle(doc.Database, h, out ObjectId id) &&
                tr.GetObject(id, OpenMode.ForWrite, false) is Entity ent)
            {
                TagEntityDebris(tr, ent);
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
        using var tr = db.TransactionManager.StartTransaction();
        var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
        var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

        foreach (ObjectId eid in ms)
        {
            if (tr.GetObject(eid, OpenMode.ForRead, false) is not Entity ent) continue;
            bool isDebris = string.Equals(ent.Layer, TempWorkLayerName, StringComparison.OrdinalIgnoreCase);
            if (!isDebris && !ent.ExtensionDictionary.IsNull)
            {
                if (tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead) is DBDictionary ext &&
                    ext.Contains(TempDebrisXrecName))
                    isDebris = true;
            }
            if (isDebris)
            {
                ent.UpgradeOpen();
                ent.Erase(true);
                swept++;
            }
        }
        tr.Commit();
        return new TypedValue((int)LispDataType.Int32, swept);
    }

    // ----------------------------------------------------------------------
    // Internal Helpers
    // ----------------------------------------------------------------------
    private static bool IsValidSolid3d(Solid3d s)
    {
        try
        {
            if (s.IsErased || s.IsNull) return false;
            var ext = s.GeometricExtents;
            if ((ext.MaxPoint - ext.MinPoint).Length < 1e-5) return false;
            using var brep = new Brep(s);
            return !brep.IsNull;
        }
        catch { return false; }
    }

    private static void TagEntityDebris(Transaction tr, Entity ent)
    {
        if (ent.ExtensionDictionary.IsNull) ent.CreateExtensionDictionary();
        var ext = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
        if (!ext.Contains(TempDebrisXrecName))
        {
            var xr = new Xrecord { Data = new ResultBuffer(new TypedValue(1, "1")) };
            ext.SetAt(TempDebrisXrecName, xr);
            tr.AddNewlyCreatedDBObject(xr, true);
        }
    }

    private static Matrix3d WorldToBasisMatrix(Point3d origin, Vector3d xAx, Vector3d yAx, Vector3d zAx)
    {
        var oVec = origin.GetAsVector();
        return new Matrix3d(new double[]
        {
            xAx.X, xAx.Y, xAx.Z, -xAx.DotProduct(oVec),
            yAx.X, yAx.Y, yAx.Z, -yAx.DotProduct(oVec),
            zAx.X, zAx.Y, zAx.Z, -zAx.DotProduct(oVec),
            0.0,   0.0,   0.0,   1.0
        });
    }

    private static Point3d[] GetExtentsCorners(Extents3d e) => new[]
    {
        new Point3d(e.MinPoint.X, e.MinPoint.Y, e.MinPoint.Z),
        new Point3d(e.MaxPoint.X, e.MinPoint.Y, e.MinPoint.Z),
        new Point3d(e.MinPoint.X, e.MaxPoint.Y, e.MinPoint.Z),
        new Point3d(e.MaxPoint.X, e.MaxPoint.Y, e.MinPoint.Z),
        new Point3d(e.MinPoint.X, e.MinPoint.Y, e.MaxPoint.Z),
        new Point3d(e.MaxPoint.X, e.MinPoint.Y, e.MaxPoint.Z),
        new Point3d(e.MinPoint.X, e.MaxPoint.Y, e.MaxPoint.Z),
        new Point3d(e.MaxPoint.X, e.MaxPoint.Y, e.MaxPoint.Z)
    };

    private static bool TryResolveHandle(Database db, string hStr, out ObjectId id)
    {
        id = ObjectId.Null;
        try
        {
            long val = Convert.ToInt64(hStr.Trim(), 16);
            return db.TryGetObjectId(new Handle(val), out id) && !id.IsNull && !id.IsErased;
        }
        catch { return false; }
    }

    private static void AppendStringList(ResultBuffer rb, IReadOnlyList<string> items)
    {
        rb.Add(new TypedValue((int)LispDataType.ListBegin));
        foreach (string s in items) rb.Add(new TypedValue((int)LispDataType.Text, s));
        rb.Add(new TypedValue((int)LispDataType.ListEnd));
    }

    private static ResultBuffer BuildPairListResult(IReadOnlyList<string> items, int count)
    {
        var rb = new ResultBuffer();
        AppendStringList(rb, items);
        rb.Add(new TypedValue((int)LispDataType.Int32, count));
        return rb;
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
                var grp = new List<TypedValue>();
                int depth = 0;
                do
                {
                    if (vals[i].TypeCode == (short)LispDataType.ListBegin) depth++;
                    else if (vals[i].TypeCode == (short)LispDataType.ListEnd) depth--;
                    grp.Add(vals[i]);
                    i++;
                } while (i < vals.Length && depth > 0);
                result.Add(grp);
            }
            else
            {
                result.Add(new List<TypedValue> { vals[i] });
                i++;
            }
        }
        return result;
    }

    private static List<string> ExtractStrings(List<TypedValue> arg)
    {
        var list = new List<string>();
        foreach (var tv in arg)
            if (tv.TypeCode == (short)LispDataType.Text) list.Add(tv.Value as string ?? string.Empty);
        return list;
    }

    private static string ExtractString(List<TypedValue> arg, string def) =>
        arg.Count > 0 && arg[0].TypeCode == (short)LispDataType.Text ? (arg[0].Value as string ?? def) : def;

    private static int ExtractInt(List<TypedValue> arg, int def)
    {
        if (arg.Count == 0) return def;
        short tc = arg[0].TypeCode;
        if (tc == (short)LispDataType.Int32 || tc == (short)LispDataType.Int16) return Convert.ToInt32(arg[0].Value);
        return def;
    }

    private static double ExtractDouble(List<TypedValue> arg, double def)
    {
        if (arg.Count == 0) return def;
        short tc = arg[0].TypeCode;
        if (tc == (short)LispDataType.Double || tc == (short)LispDataType.Int32 || tc == (short)LispDataType.Int16)
            return Convert.ToDouble(arg[0].Value, CultureInfo.InvariantCulture);
        return def;
    }

    private static bool TryExtractPoint3d(List<TypedValue> arg, out Point3d pt)
    {
        pt = Point3d.Origin;
        if (arg.Count == 1 && arg[0].TypeCode == (short)LispDataType.Point3d && arg[0].Value is Point3d p3) { pt = p3; return true; }
        if (arg.Count == 1 && arg[0].TypeCode == (short)LispDataType.Point2d && arg[0].Value is Point2d p2) { pt = new Point3d(p2.X, p2.Y, 0.0); return true; }
        return false;
    }

    private static bool TryExtractVector3d(List<TypedValue> arg, out Vector3d vec)
    {
        vec = Vector3d.ZAxis;
        if (TryExtractPoint3d(arg, out Point3d p)) { vec = new Vector3d(p.X, p.Y, p.Z); return vec.Length > 1e-9; }
        return false;
    }
}
