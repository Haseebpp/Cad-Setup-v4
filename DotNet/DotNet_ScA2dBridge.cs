#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_ScA2dBridge.cs - Self-Contained SolidCraft Archive, CLI Bundle,
//                         STEP Import, Component Tree, BOM & Table Bridge
// Layer   : DotNet (Level 5) for Commands\14_SolidCraftA2DProjectorLink
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_ScA2dBridge.cs"
// LISP API:
//   CadSetup:ScA2dSetCliPath         (cliPathOrEmpty) -> T
//   CadSetup:ScA2dSetScriptPath      (scriptPathOrEmpty) -> T
//   CadSetup:ScA2dPickFile           (title initialPathOrDir) -> path or nil
//   CadSetup:ScA2dInspectArchive     (scPath) -> ("OK" drawCnt drawList matCnt compCnt occCnt) | ("ERR" msg)
//   CadSetup:ScA2dReadDrawing        (scPath [drawingId]) -> ("OK" meta sheets views dims notes tables) | ("ERR" msg)
//   CadSetup:ScA2dReadComponentTree  (scPath) -> ("OK" groupedTreeRows) | ("ERR" msg)
//   CadSetup:ScA2dReadMaterials      (scPath [bundleJsonPath]) -> ("OK" ((matName rgbStr count) ...)) | ("ERR" msg)
//   CadSetup:ScA2dReadCadMaterials   (blkHandle) -> ("OK" ((matName rgbStr count) ...)) | ("ERR" msg)
//   CadSetup:ScA2dReadBom            (bundleJsonPath) -> ("OK" ((item name qty mat finish dims) ...)) | ("ERR" msg)
//   CadSetup:ScA2dFormatBundleInfo   (bundleJsonPath [scPath]) -> ("OK" linesList) | ("ERR" msg)
//   CadSetup:ScA2dExportBundle       (scPath [drawingId] [scriptPath] [includeScenesInt] [forceInt]) -> ("OK" ...) | ("ERR" msg)
//   CadSetup:ScA2dReadSceneAnchors   (bundleJsonPath drawingId sheetId viewScale placeX placeY msCx msCy [viewScId] [msViewW] [msViewH]) -> anchorsList
//   CadSetup:ScA2dReadSheetNotes     (scPath [drawingIdOrNil]) -> ("OK" ((sheetId text) ...)) | ("ERR" msg)
//   CadSetup:ScA2dImportOrReplaceStep(stepPath targetHandleOrNil insPtOrNil) -> ("OK" handle blkName fileName synced rev) | ("ERR" msg)
//   CadSetup:ScA2dApplyTreePreview   (blkHandle treeRulesList) -> updatedCount
//   CadSetup:ScA2dBuildTable         (title insPt textHeight layerName headers rows) -> handle or nil
//   CadSetup:ScA2dReadXrec           (handle xrecName) -> list or nil
//   CadSetup:ScA2dWriteXrec          (handle xrecName strList) -> T or nil
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.IO.Compression;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Text.Json;
using System.Windows.Forms;
using Autodesk.AutoCAD.Colors;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using Color = Autodesk.AutoCAD.Colors.Color;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(CadSetup.DotNet.ScA2dBridgeCommands))]

namespace CadSetup.DotNet;

internal sealed class ScA2dWindowOwner : IWin32Window
{
    public IntPtr Handle { get; }
    public ScA2dWindowOwner(IntPtr handle) => Handle = handle;
}

public class ScA2dBridgeCommands
{
    private const string ManifestPrefix = "SCA2D_MANIFEST_JSON:";
    private const string ScA2dLinkXrec  = "SCA2D_LINK";
    private const int    XrecChunkLen   = 200;
    private const int    MaxTreeDepth   = 16;
    private static int _stepSeq;

    private const string FileFilter =
        "SolidCraft & STEP (*.sc;*.solidcraft;*.stp;*.step)|*.sc;*.solidcraft;*.stp;*.step|" +
        "SolidCraft Files (*.sc;*.solidcraft)|*.sc;*.solidcraft|" +
        "STEP Files (*.stp;*.step)|*.stp;*.step|" +
        "All Supported 3D CAD (*.sc;*.solidcraft;*.stp;*.step;*.iges;*.igs;*.sat;*.sldprt;*.sldasm;*.ipt;*.iam)|" +
        "*.sc;*.solidcraft;*.stp;*.step;*.iges;*.igs;*.sat;*.sldprt;*.sldasm;*.ipt;*.iam|" +
        "All Files (*.*)|*.*";

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[ScA2dBridge DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { }
    }

    // ----------------------------------------------------------------------
    // LISP API 1: Configure CLI & Bundle Script Paths
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dSetCliPath")]
    public object ScA2dSetCliPath(ResultBuffer? args)
    {
        string val = GetArgString(args, 0);
        Environment.SetEnvironmentVariable("CADSETUP_SOLIDCRAFT_CLI", string.IsNullOrEmpty(val) ? null : val);
        return new TypedValue((int)LispDataType.T_atom);
    }

    [LispFunction("CadSetup:ScA2dSetScriptPath")]
    public object ScA2dSetScriptPath(ResultBuffer? args)
    {
        string val = GetArgString(args, 0);
        Environment.SetEnvironmentVariable("CADSETUP_SCA2D_EXPORT_SCRIPT", string.IsNullOrEmpty(val) ? null : val);
        return new TypedValue((int)LispDataType.T_atom);
    }

    // ----------------------------------------------------------------------
    // LISP API 2: Native File Picker (.sc / .solidcraft / .step)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dPickFile")]
    public object? ScA2dPickFile(ResultBuffer? args)
    {
        string title = GetArgString(args, 0);
        if (string.IsNullOrWhiteSpace(title)) title = "Select SolidCraft (.sc) or STEP File";
        string initial = GetArgString(args, 1);

        using var dlg = new OpenFileDialog
        {
            Title = title,
            Filter = FileFilter,
            FilterIndex = 1,
            CheckFileExists = true,
            CheckPathExists = true,
            Multiselect = false,
            RestoreDirectory = true,
            AutoUpgradeEnabled = true
        };

        if (!string.IsNullOrWhiteSpace(initial))
        {
            try
            {
                if (File.Exists(initial))
                {
                    dlg.InitialDirectory = Path.GetDirectoryName(initial) ?? string.Empty;
                    dlg.FileName = Path.GetFileName(initial);
                }
                else if (Directory.Exists(initial))
                {
                    dlg.InitialDirectory = initial;
                }
            }
            catch { }
        }

        IntPtr hwnd = IntPtr.Zero;
        try { hwnd = CoreApp.MainWindow?.Handle ?? IntPtr.Zero; } catch { }
        DialogResult res = hwnd != IntPtr.Zero ? dlg.ShowDialog(new ScA2dWindowOwner(hwnd)) : dlg.ShowDialog();
        if (res != DialogResult.OK || string.IsNullOrWhiteSpace(dlg.FileName)) return null;
        return new TypedValue((int)LispDataType.Text, dlg.FileName);
    }

    // ----------------------------------------------------------------------
    // LISP API 3: Direct .sc ZIP Archive Inspector (Zero CLI Latency)
    // (CadSetup:ScA2dInspectArchive scPath)
    //   -> ("OK" drawCount ((id name sheetCnt viewCnt dimCnt noteCnt) ...) matCnt compCnt occCnt)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dInspectArchive")]
    public ResultBuffer ScA2dInspectArchive(ResultBuffer? args)
    {
        string scPath = GetArgString(args, 0);
        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft archive not found: {scPath}");

        try
        {
            int matCnt = 0, compCnt = 0, occCnt = 0;
            var drawings = new List<(string id, string name, int sheets, int views, int dims, int notes)>();

            using var zip = ZipFile.OpenRead(scPath);
            var docEntry = zip.GetEntry("document.json");
            if (docEntry is not null)
            {
                using var docStream = docEntry.Open();
                using var docJson = JsonDocument.Parse(docStream);
                var root = docJson.RootElement;
                compCnt = CountPropArray(root, "components");
                occCnt  = CountPropArray(root, "occurrences");
                if (root.TryGetProperty("materials", out var mEl) && mEl.ValueKind == JsonValueKind.Object)
                {
                    foreach (var _ in mEl.EnumerateObject()) matCnt++;
                }
                else if (root.TryGetProperty("appearances", out var aEl) && aEl.ValueKind == JsonValueKind.Object)
                {
                    foreach (var _ in aEl.EnumerateObject()) matCnt++;
                }
            }

            foreach (var entry in zip.Entries.OrderBy(e => e.FullName, StringComparer.OrdinalIgnoreCase))
            {
                if (!entry.FullName.StartsWith("drawings/", StringComparison.OrdinalIgnoreCase) ||
                    !entry.FullName.EndsWith(".json", StringComparison.OrdinalIgnoreCase))
                    continue;

                using var st = entry.Open();
                using var jdoc = JsonDocument.Parse(st);
                var r = jdoc.RootElement;
                drawings.Add((
                    GetStr(r, "id"),
                    GetStr(r, "name"),
                    CountPropArray(r, "sheets"),
                    CountPropArray(r, "views"),
                    CountPropArray(r, "dimensions"),
                    CountPropArray(r, "notes")));
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            rb.Add(new TypedValue((int)LispDataType.Int32, drawings.Count));
            if (drawings.Count == 0)
            {
                rb.Add(new TypedValue((int)LispDataType.Nil));
            }
            else
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                foreach (var d in drawings)
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(new TypedValue((int)LispDataType.Text, d.id));
                    rb.Add(new TypedValue((int)LispDataType.Text, d.name));
                    rb.Add(new TypedValue((int)LispDataType.Int32, d.sheets));
                    rb.Add(new TypedValue((int)LispDataType.Int32, d.views));
                    rb.Add(new TypedValue((int)LispDataType.Int32, d.dims));
                    rb.Add(new TypedValue((int)LispDataType.Int32, d.notes));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.Int32, matCnt));
            rb.Add(new TypedValue((int)LispDataType.Int32, compCnt));
            rb.Add(new TypedValue((int)LispDataType.Int32, occCnt));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dInspectArchive", ex);
            return MakeErr($"Failed inspecting .sc archive: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 4: Direct .sc Drawing Reader (solidcraft-drawing/30 -> LISP)
    // (CadSetup:ScA2dReadDrawing scPath [drawingIdOrEmpty])
    //   -> ("OK" metaList sheetsList viewsList dimsCount notesCount tablesCount)
    //   View tuple (12 items; first 9 backward-compatible):
    //     (scId sheetId kind parentScId scale style placeX placeY label orientStr extraSpecStr hideBodiesCsv)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadDrawing")]
    public ResultBuffer ScA2dReadDrawing(ResultBuffer? args)
    {
        string scPath = GetArgString(args, 0);
        string wantId = GetArgString(args, 1);
        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft archive not found: {scPath}");

        try
        {
            using var zip = ZipFile.OpenRead(scPath);
            JsonDocument? matchedDoc = null;
            ZipArchiveEntry? firstEntry = null;
            bool wantFirst = string.IsNullOrWhiteSpace(wantId) ||
                             wantId.Equals("AUTO", StringComparison.OrdinalIgnoreCase) ||
                             wantId.Equals("ALL", StringComparison.OrdinalIgnoreCase);

            foreach (var entry in zip.Entries.OrderBy(e => e.FullName, StringComparer.OrdinalIgnoreCase))
            {
                if (!entry.FullName.StartsWith("drawings/", StringComparison.OrdinalIgnoreCase) ||
                    !entry.FullName.EndsWith(".json", StringComparison.OrdinalIgnoreCase))
                    continue;

                firstEntry ??= entry;
                using var st = entry.Open();
                var candidate = JsonDocument.Parse(st);
                string eid = GetStr(candidate.RootElement, "id");
                string ename = GetStr(candidate.RootElement, "name");
                if (wantFirst ||
                    string.Equals(eid, wantId, StringComparison.OrdinalIgnoreCase) ||
                    string.Equals(ename, wantId, StringComparison.OrdinalIgnoreCase) ||
                    Path.GetFileNameWithoutExtension(entry.FullName).Equals(wantId, StringComparison.OrdinalIgnoreCase))
                {
                    matchedDoc = candidate;
                    break;
                }
                candidate.Dispose();
            }

            if (matchedDoc is null && firstEntry is not null)
            {
                using var st = firstEntry.Open();
                matchedDoc = JsonDocument.Parse(st);
            }
            if (matchedDoc is null)
                return MakeErr("No drawing JSON found inside .sc archive.");

            using (matchedDoc)
            {
                var r = matchedDoc.RootElement;
                var rb = new ResultBuffer();
                rb.Add(new TypedValue((int)LispDataType.Text, "OK"));

                // 1. Meta: (id name format projection line_group text_height units)
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, GetStr(r, "id")));
                rb.Add(new TypedValue((int)LispDataType.Text, GetStr(r, "name")));
                rb.Add(new TypedValue((int)LispDataType.Text, GetStr(r, "format")));
                rb.Add(new TypedValue((int)LispDataType.Text, GetStr(r, "projection").ToUpperInvariant()));
                rb.Add(new TypedValue((int)LispDataType.Double, GetDouble(r, "line_group", 0.5)));
                rb.Add(new TypedValue((int)LispDataType.Double, GetDouble(r, "text_height", 3.5)));
                string unitStr = "mm";
                if (r.TryGetProperty("units", out var uEl) && uEl.ValueKind == JsonValueKind.Object &&
                    uEl.TryGetProperty("fixed", out var fEl) && fEl.ValueKind == JsonValueKind.Object)
                    unitStr = GetStr(fEl, "unit");
                rb.Add(new TypedValue((int)LispDataType.Text, string.IsNullOrWhiteSpace(unitStr) ? "mm" : unitStr));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));

                // 2. Sheets: ((scId name standard orient scale tbDwgNo tbRev tbTitle) ...)
                int sheetAdded = 0;
                if (r.TryGetProperty("sheets", out var shArr) && shArr.ValueKind == JsonValueKind.Array && shArr.GetArrayLength() > 0)
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    foreach (var sh in shArr.EnumerateArray())
                    {
                        string stdSize = "a3", orient = "landscape";
                        if (sh.TryGetProperty("sheet", out var sp) && sp.ValueKind == JsonValueKind.Object)
                        {
                            orient = GetStr(sp, "orientation");
                            if (sp.TryGetProperty("size", out var sz) && sz.ValueKind == JsonValueKind.Object)
                                stdSize = GetStr(sz, "standard");
                        }
                        string tbScale = "1:50", tbDwg = "-", tbRev = "0", tbTitle = GetStr(sh, "name");
                        if (sh.TryGetProperty("title_block_overrides", out var tbo) && tbo.ValueKind == JsonValueKind.Object)
                        {
                            string s1 = GetStr(tbo, "scale"); if (!string.IsNullOrWhiteSpace(s1)) tbScale = s1;
                            string s2 = GetStr(tbo, "identification_number"); if (!string.IsNullOrWhiteSpace(s2)) tbDwg = s2;
                            string s3 = GetStr(tbo, "revision"); if (!string.IsNullOrWhiteSpace(s3)) tbRev = s3;
                            string s4 = GetStr(tbo, "title"); if (!string.IsNullOrWhiteSpace(s4)) tbTitle = s4;
                        }
                        rb.Add(new TypedValue((int)LispDataType.ListBegin));
                        rb.Add(new TypedValue((int)LispDataType.Text, GetStr(sh, "id")));
                        rb.Add(new TypedValue((int)LispDataType.Text, GetStr(sh, "name")));
                        rb.Add(new TypedValue((int)LispDataType.Text, string.IsNullOrWhiteSpace(stdSize) ? "a3" : stdSize));
                        rb.Add(new TypedValue((int)LispDataType.Text, string.IsNullOrWhiteSpace(orient) ? "landscape" : orient));
                        rb.Add(new TypedValue((int)LispDataType.Text, tbScale));
                        rb.Add(new TypedValue((int)LispDataType.Text, tbDwg));
                        rb.Add(new TypedValue((int)LispDataType.Text, tbRev));
                        rb.Add(new TypedValue((int)LispDataType.Text, tbTitle));
                        rb.Add(new TypedValue((int)LispDataType.ListEnd));
                        sheetAdded++;
                    }
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                if (sheetAdded == 0) rb.Add(new TypedValue((int)LispDataType.Nil));

                // 3. Views: ((scId sheetId kind parentScId scale style placeX placeY label orientStr extraSpecStr hideBodiesCsv) ...)
                int viewAdded = 0;
                if (r.TryGetProperty("views", out var vArr) && vArr.ValueKind == JsonValueKind.Array && vArr.GetArrayLength() > 0)
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    foreach (var vw in vArr.EnumerateArray())
                    {
                        string vKind = "base", parentId = "-", orientStr = "", extraSpec = "";
                        if (vw.TryGetProperty("kind", out var kEl) && kEl.ValueKind == JsonValueKind.Object)
                        {
                            foreach (var p in kEl.EnumerateObject())
                            {
                                vKind = p.Name;
                                if (p.Value.ValueKind == JsonValueKind.Object)
                                {
                                    string pid = GetStr(p.Value, "parent");
                                    if (!string.IsNullOrWhiteSpace(pid)) parentId = pid;
                                    orientStr = ExtractViewOrientation(p.Value);
                                    extraSpec = ExtractViewExtraSpec(vKind, p.Value);
                                }
                                else if (p.Value.ValueKind == JsonValueKind.String)
                                {
                                    orientStr = p.Value.GetString() ?? "";
                                }
                                break;
                            }
                        }

                        string vScale = "1:50", vStyle = "visible";
                        if (vw.TryGetProperty("settings", out var st) && st.ValueKind == JsonValueKind.Object)
                        {
                            string sc = GetStr(st, "scale"); if (!string.IsNullOrWhiteSpace(sc)) vScale = sc;
                            string vs = GetStr(st, "visual_style"); if (!string.IsNullOrWhiteSpace(vs)) vStyle = vs;
                        }
                        double px = 0.0, py = 0.0;
                        if (vw.TryGetProperty("place", out var pl) && pl.ValueKind == JsonValueKind.Object &&
                            pl.TryGetProperty("at", out var at) && at.ValueKind == JsonValueKind.Array && at.GetArrayLength() >= 2)
                        {
                            px = ReadDoubleSafe(at[0], 0.0);
                            py = ReadDoubleSafe(at[1], 0.0);
                        }
                        string vLabel = GetStr(vw, "name");
                        if (string.IsNullOrWhiteSpace(vLabel) && vw.TryGetProperty("label", out var lb) && lb.ValueKind == JsonValueKind.Object)
                            vLabel = GetStr(lb, "name");
                        if (string.IsNullOrWhiteSpace(vLabel)) vLabel = vKind.ToUpperInvariant();

                        string hideCsv = ExtractHideBodiesCsv(vw);

                        rb.Add(new TypedValue((int)LispDataType.ListBegin));
                        rb.Add(new TypedValue((int)LispDataType.Text, GetStr(vw, "id")));
                        rb.Add(new TypedValue((int)LispDataType.Text, GetStr(vw, "sheet")));
                        rb.Add(new TypedValue((int)LispDataType.Text, vKind));
                        rb.Add(new TypedValue((int)LispDataType.Text, parentId));
                        rb.Add(new TypedValue((int)LispDataType.Text, vScale));
                        rb.Add(new TypedValue((int)LispDataType.Text, vStyle));
                        rb.Add(new TypedValue((int)LispDataType.Double, px));
                        rb.Add(new TypedValue((int)LispDataType.Double, py));
                        rb.Add(new TypedValue((int)LispDataType.Text, vLabel));
                        rb.Add(new TypedValue((int)LispDataType.Text, orientStr));
                        rb.Add(new TypedValue((int)LispDataType.Text, extraSpec));
                        rb.Add(new TypedValue((int)LispDataType.Text, hideCsv));
                        rb.Add(new TypedValue((int)LispDataType.ListEnd));
                        viewAdded++;
                    }
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                if (viewAdded == 0) rb.Add(new TypedValue((int)LispDataType.Nil));

                rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "dimensions")));
                rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "notes")));
                rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "tables")));
                return rb;
            }
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadDrawing", ex);
            return MakeErr($"Failed reading drawing JSON: {ex.Message}");
        }
    }

    private static string ExtractViewOrientation(JsonElement kindObj)
    {
        foreach (string key in new[] { "orientation", "direction", "preset", "view", "camera", "face" })
        {
            if (kindObj.TryGetProperty(key, out var prop))
            {
                if (prop.ValueKind == JsonValueKind.String)
                    return (prop.GetString() ?? "").Trim();
                if (prop.ValueKind == JsonValueKind.Object)
                {
                    foreach (var inner in prop.EnumerateObject())
                    {
                        if (inner.Value.ValueKind == JsonValueKind.String)
                            return $"{inner.Name}:{inner.Value.GetString()}";
                        return inner.Name;
                    }
                }
            }
        }
        return "";
    }

    private static string ExtractViewExtraSpec(string vKind, JsonElement kindObj)
    {
        var parts = new List<string>();
        if (vKind.Equals("section", StringComparison.OrdinalIgnoreCase))
        {
            string axis = GetStr(kindObj, "axis");
            if (!string.IsNullOrEmpty(axis)) parts.Add($"axis={axis}");
            if (kindObj.TryGetProperty("flip", out var fl) && (fl.ValueKind == JsonValueKind.True || fl.ValueKind == JsonValueKind.False))
                parts.Add($"flip={(fl.GetBoolean() ? "1" : "0")}");
            double depth = GetDouble(kindObj, "depth", double.NaN);
            if (!double.IsNaN(depth)) parts.Add($"depth={depth.ToString("0.###", CultureInfo.InvariantCulture)}");
            double ratio = GetDouble(kindObj, "ratio", double.NaN);
            if (!double.IsNaN(ratio)) parts.Add($"ratio={ratio.ToString("0.###", CultureInfo.InvariantCulture)}");
            if (kindObj.TryGetProperty("line", out var ln))
            {
                if (ln.ValueKind == JsonValueKind.Array && ln.GetArrayLength() >= 2)
                {
                    var p1 = ln[0]; var p2 = ln[1];
                    if (p1.ValueKind == JsonValueKind.Array && p1.GetArrayLength() >= 2 &&
                        p2.ValueKind == JsonValueKind.Array && p2.GetArrayLength() >= 2)
                    {
                        parts.Add(string.Format(CultureInfo.InvariantCulture, "line={0:0.###},{1:0.###},{2:0.###},{3:0.###}",
                            ReadDoubleSafe(p1[0], 0), ReadDoubleSafe(p1[1], 0), ReadDoubleSafe(p2[0], 0), ReadDoubleSafe(p2[1], 0)));
                    }
                }
                else if (ln.ValueKind == JsonValueKind.Object)
                {
                    string arrows = GetStr(ln, "arrows");
                    if (!string.IsNullOrEmpty(arrows)) parts.Add($"arrows={arrows}");
                    if (ln.TryGetProperty("points", out var pts) && pts.ValueKind == JsonValueKind.Array && pts.GetArrayLength() >= 2)
                    {
                        var p1 = pts[0]; var p2 = pts[1];
                        if (p1.ValueKind == JsonValueKind.Array && p1.GetArrayLength() >= 2 &&
                            p2.ValueKind == JsonValueKind.Array && p2.GetArrayLength() >= 2)
                        {
                            parts.Add(string.Format(CultureInfo.InvariantCulture, "line={0:0.###},{1:0.###},{2:0.###},{3:0.###}",
                                ReadDoubleSafe(p1[0], 0), ReadDoubleSafe(p1[1], 0), ReadDoubleSafe(p2[0], 0), ReadDoubleSafe(p2[1], 0)));
                        }
                    }
                }
            }
        }
        else if (vKind.Equals("detail", StringComparison.OrdinalIgnoreCase))
        {
            double rad = GetDouble(kindObj, "radius", double.NaN);
            JsonElement ctrEl = default;
            if (kindObj.TryGetProperty("center", out var c1) && c1.ValueKind == JsonValueKind.Array) ctrEl = c1;
            else if (kindObj.TryGetProperty("centre", out var c2) && c2.ValueKind == JsonValueKind.Array) ctrEl = c2;

            // SolidCraft v30 stores detail crop under boundary.circle.{centre, radius} or boundary.rect
            if (kindObj.TryGetProperty("boundary", out var bnd) && bnd.ValueKind == JsonValueKind.Object)
            {
                if (bnd.TryGetProperty("circle", out var cir) && cir.ValueKind == JsonValueKind.Object)
                {
                    if (double.IsNaN(rad)) rad = GetDouble(cir, "radius", double.NaN);
                    if (ctrEl.ValueKind != JsonValueKind.Array)
                    {
                        if (cir.TryGetProperty("centre", out var cc1) && cc1.ValueKind == JsonValueKind.Array) ctrEl = cc1;
                        else if (cir.TryGetProperty("center", out var cc2) && cc2.ValueKind == JsonValueKind.Array) ctrEl = cc2;
                    }
                }
                else if (bnd.TryGetProperty("rect", out var rct) && rct.ValueKind == JsonValueKind.Object)
                {
                    double rw = GetDouble(rct, "width", double.NaN);
                    double rh = GetDouble(rct, "height", double.NaN);
                    if (double.IsNaN(rad) && !double.IsNaN(rw) && !double.IsNaN(rh)) rad = 0.5 * Math.Max(rw, rh);
                    if (ctrEl.ValueKind != JsonValueKind.Array)
                    {
                        if (rct.TryGetProperty("centre", out var rc1) && rc1.ValueKind == JsonValueKind.Array) ctrEl = rc1;
                        else if (rct.TryGetProperty("center", out var rc2) && rc2.ValueKind == JsonValueKind.Array) ctrEl = rc2;
                    }
                }
            }

            if (!double.IsNaN(rad)) parts.Add($"radius={rad.ToString("0.###", CultureInfo.InvariantCulture)}");
            if (ctrEl.ValueKind == JsonValueKind.Array && ctrEl.GetArrayLength() >= 2)
            {
                parts.Add(string.Format(CultureInfo.InvariantCulture, "center={0:0.###},{1:0.###}",
                    ReadDoubleSafe(ctrEl[0], 0), ReadDoubleSafe(ctrEl[1], 0)));
            }
        }
        return string.Join(";", parts);
    }

    private static string ExtractHideBodiesCsv(JsonElement vw)
    {
        var list = new List<string>();
        void Collect(JsonElement el, string prop)
        {
            if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var arr) && arr.ValueKind == JsonValueKind.Array)
            {
                foreach (var it in arr.EnumerateArray())
                {
                    string s = "";
                    if (it.ValueKind == JsonValueKind.String)
                        s = (it.GetString() ?? "").Trim();
                    else if (it.ValueKind == JsonValueKind.Object)
                        s = FirstNonEmpty(GetStr(it, "body"), GetStr(it, "name"), GetStr(it, "component"));
                    if (!string.IsNullOrEmpty(s)) list.Add(s);
                }
            }
        }
        Collect(vw, "hide_bodies");
        Collect(vw, "hidden_bodies");
        Collect(vw, "hide_components");
        if (vw.TryGetProperty("settings", out var st) && st.ValueKind == JsonValueKind.Object)
        {
            Collect(st, "hide_bodies");
            Collect(st, "hidden_bodies");
            Collect(st, "hide_components");
        }
        return list.Count > 0 ? string.Join(",", list.Distinct(StringComparer.OrdinalIgnoreCase)) : "";
    }

    // ----------------------------------------------------------------------
    // LISP API 5: Grouped [xN] Component Tree Reader (document.json -> Card 5)
    // (CadSetup:ScA2dReadComponentTree scPath)
    //   -> ("OK" ((path depth displayName count compName) ...))
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadComponentTree")]
    public ResultBuffer ScA2dReadComponentTree(ResultBuffer? args)
    {
        string scPath = GetArgString(args, 0);
        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft archive not found: {scPath}");

        try
        {
            using var zip = ZipFile.OpenRead(scPath);
            var docEntry = zip.GetEntry("document.json");
            if (docEntry is null) return MakeErr("document.json not found inside .sc archive.");

            using var docStream = docEntry.Open();
            using var jdoc = JsonDocument.Parse(docStream);
            var root = jdoc.RootElement;
            string rootName = GetStr(root, "name");
            if (string.IsNullOrWhiteSpace(rootName)) rootName = Path.GetFileNameWithoutExtension(scPath);

            var compNames = new Dictionary<int, string>();
            if (root.TryGetProperty("components", out var comps) && comps.ValueKind == JsonValueKind.Array)
            {
                foreach (var c in comps.EnumerateArray())
                {
                    int cid = GetInt(c, "id");
                    string nm = GetStr(c, "name");
                    if (cid >= 0) compNames[cid] = string.IsNullOrWhiteSpace(nm) ? $"Component_{cid}" : nm;
                }
            }

            var childrenByParent = new Dictionary<int, List<(int compId, int count)>>();
            var allChildIds = new HashSet<int>();
            if (root.TryGetProperty("occurrences", out var occs) && occs.ValueKind == JsonValueKind.Array)
            {
                var counts = new Dictionary<(int parent, int comp), int>();
                var order  = new Dictionary<int, List<int>>();
                foreach (var o in occs.EnumerateArray())
                {
                    int parentId = GetInt(o, "parent");
                    int compId   = GetInt(o, "component");
                    if (parentId == compId && compId != 0) continue; // direct self-cycle guard
                    allChildIds.Add(compId);
                    var key = (parentId, compId);
                    if (!counts.ContainsKey(key))
                    {
                        counts[key] = 0;
                        if (!order.TryGetValue(parentId, out var lst))
                        {
                            lst = new List<int>();
                            order[parentId] = lst;
                        }
                        lst.Add(compId);
                    }
                    counts[key]++;
                }
                foreach (var kv in order)
                {
                    var lst = new List<(int, int)>();
                    foreach (int cid in kv.Value) lst.Add((cid, counts[(kv.Key, cid)]));
                    childrenByParent[kv.Key] = lst;
                }
            }

            // Detect root parent ID cleanly (prefer 0; fallback to top-level parent never appearing as child)
            var rootParentIds = new List<int>();
            if (childrenByParent.ContainsKey(0))
            {
                rootParentIds.Add(0);
            }
            else
            {
                foreach (int pid in childrenByParent.Keys.OrderBy(k => k))
                {
                    if (!allChildIds.Contains(pid)) rootParentIds.Add(pid);
                }
                if (rootParentIds.Count == 0 && childrenByParent.Count > 0)
                    rootParentIds.Add(childrenByParent.Keys.Min());
            }

            var rows = new List<(string path, int depth, string treeLabel, int count, string compName)>();
            rows.Add(("0", 0, rootName, 1, rootName));

            var visiting = new HashSet<int>();
            void Walk(int parentCompId, string parentPath, int depth, string indentPrefix)
            {
                if (depth > MaxTreeDepth) return;
                if (!visiting.Add(parentCompId)) return;
                try
                {
                    if (!childrenByParent.TryGetValue(parentCompId, out var kids) || kids.Count == 0) return;
                    for (int i = 0; i < kids.Count; i++)
                    {
                        var (cid, cnt) = kids[i];
                        bool isLast = (i == kids.Count - 1);
                        string path = $"{parentPath}.{i + 1}";
                        string nm = compNames.TryGetValue(cid, out var cn) ? cn : $"Comp_{cid}";
                        string badge = cnt > 1 ? $" [x{cnt}]" : string.Empty;
                        string branch = isLast ? "`- " : "|- ";
                        rows.Add((path, depth, indentPrefix + branch + nm + badge, cnt, nm));
                        Walk(cid, path, depth + 1, indentPrefix + (isLast ? "   " : "|  "));
                    }
                }
                finally
                {
                    visiting.Remove(parentCompId);
                }
            }

            foreach (int rpid in rootParentIds)
                Walk(rpid, "0", 1, "");

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var row in rows)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, row.path));
                rb.Add(new TypedValue((int)LispDataType.Int32, row.depth));
                rb.Add(new TypedValue((int)LispDataType.Text, row.treeLabel));
                rb.Add(new TypedValue((int)LispDataType.Int32, row.count));
                rb.Add(new TypedValue((int)LispDataType.Text, row.compName));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadComponentTree", ex);
            return MakeErr($"Failed reading component tree: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 5b: Read SolidCraft Materials & Active Appearances (for Card 3)
    // (CadSetup:ScA2dReadMaterials scPath [bundleJsonPathOrNil])
    //   -> ("OK" ((matName rgbStr bodyCount) ...))
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadMaterials")]
    public ResultBuffer ScA2dReadMaterials(ResultBuffer? args)
    {
        string scPath     = GetArgString(args, 0);
        string bundlePath = GetArgString(args, 1);

        if (string.IsNullOrWhiteSpace(bundlePath) && !string.IsNullOrWhiteSpace(scPath))
        {
            string? dir = Path.GetDirectoryName(scPath);
            string stem = Path.GetFileNameWithoutExtension(scPath);
            if (!string.IsNullOrWhiteSpace(dir))
            {
                string cand = Path.Combine(dir, stem + ".sca2d.json");
                if (File.Exists(cand)) bundlePath = cand;
            }
        }

        var items = new List<(string name, string rgb, int count, string hints)>();
        var seen  = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

        try
        {
            if (!string.IsNullOrWhiteSpace(bundlePath) && File.Exists(bundlePath))
            {
                using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
                if (jdoc.RootElement.TryGetProperty("data", out var data) && data.ValueKind == JsonValueKind.Object)
                {
                    if (data.TryGetProperty("appearances", out var appObj) &&
                        appObj.ValueKind == JsonValueKind.Object &&
                        appObj.TryGetProperty("in_design", out var inDes) &&
                        inDes.ValueKind == JsonValueKind.Array)
                    {
                        int idx = 0;
                        foreach (var a in inDes.EnumerateArray())
                        {
                            idx++;
                            string rawName = GetStr(a, "name");
                            string hex = GetStr(a, "color");
                            if (string.IsNullOrWhiteSpace(hex) && a.TryGetProperty("look", out var lk)) hex = GetStr(lk, "color");
                            string rgb = HexToRgbString(hex, "200,200,200");
                            int cnt = CountPropArray(a, "bodies") + CountPropArray(a, "material_bodies") +
                                      CountPropArray(a, "imported_bodies") + CountPropArray(a, "components");
                            if (cnt <= 0) cnt = 1;

                            string firstRef = FirstArrayString(a, "components");
                            if (string.IsNullOrWhiteSpace(firstRef)) firstRef = FirstArrayString(a, "bodies");
                            if (string.IsNullOrWhiteSpace(firstRef)) firstRef = FirstArrayString(a, "imported_bodies");

                            string label = rawName;
                            if (string.IsNullOrWhiteSpace(label) || label.Equals("Custom", StringComparison.OrdinalIgnoreCase))
                            {
                                string hexTag = string.IsNullOrWhiteSpace(hex) ? $"#{idx}" : hex.TrimStart('#').ToUpperInvariant();
                                label = !string.IsNullOrWhiteSpace(firstRef) ? $"{firstRef}_{hexTag}" : $"SC_Color_{hexTag}";
                            }
                            string uniq = label;
                            int suffix = 2;
                            while (!seen.Add(uniq)) uniq = $"{label}_{suffix++}";
                            items.Add((uniq, rgb, cnt, firstRef ?? ""));
                        }
                    }

                    // Fallback to data.materials when appearances.in_design is absent/empty
                    if (items.Count == 0 && data.TryGetProperty("materials", out var matsObj))
                    {
                        JsonElement matArr = default;
                        if (matsObj.ValueKind == JsonValueKind.Array) matArr = matsObj;
                        else if (matsObj.ValueKind == JsonValueKind.Object && matsObj.TryGetProperty("in_design", out var mid) && mid.ValueKind == JsonValueKind.Array)
                            matArr = mid;
                        if (matArr.ValueKind == JsonValueKind.Array)
                        {
                            foreach (var m in matArr.EnumerateArray())
                            {
                                string nm = GetStr(m, "name");
                                if (string.IsNullOrWhiteSpace(nm)) continue;
                                string hex = GetStr(m, "color");
                                string rgb = HexToRgbString(hex, "190,190,190");
                                if (seen.Add(nm)) items.Add((nm, rgb, 1, GetStr(m, "category")));
                            }
                        }
                    }
                }
            }

            if (items.Count == 0 && !string.IsNullOrWhiteSpace(scPath) && File.Exists(scPath))
            {
                using var zip = ZipFile.OpenRead(scPath);
                var docEntry = zip.GetEntry("document.json");
                if (docEntry is not null)
                {
                    using var st = docEntry.Open();
                    using var jdoc = JsonDocument.Parse(st);
                    if (jdoc.RootElement.TryGetProperty("appearances", out var apps) && apps.ValueKind == JsonValueKind.Object)
                    {
                        foreach (var prop in apps.EnumerateObject())
                        {
                            string nm = GetStr(prop.Value, "name");
                            if (string.IsNullOrWhiteSpace(nm)) nm = prop.Name;
                            string hex = GetStr(prop.Value, "color");
                            string rgb = HexToRgbString(hex, "190,190,190");
                            if (seen.Add(nm)) items.Add((nm, rgb, 1, ""));
                        }
                    }
                    if (items.Count == 0 && jdoc.RootElement.TryGetProperty("materials", out var mats) && mats.ValueKind == JsonValueKind.Object)
                    {
                        foreach (var prop in mats.EnumerateObject())
                        {
                            string nm = GetStr(prop.Value, "name");
                            if (string.IsNullOrWhiteSpace(nm)) nm = prop.Name;
                            string hex = GetStr(prop.Value, "color");
                            string rgb = HexToRgbString(hex, "190,190,190");
                            if (seen.Add(nm)) items.Add((nm, rgb, 1, ""));
                        }
                    }
                }
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            if (items.Count == 0)
            {
                rb.Add(new TypedValue((int)LispDataType.Nil));
            }
            else
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                foreach (var it in items)
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.name));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.rgb));
                    rb.Add(new TypedValue((int)LispDataType.Int32, it.count));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.hints));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadMaterials", ex);
            return MakeErr($"Failed reading materials: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 5c: Native Single-Transaction CAD Material & Color Reader
    // (Zero ByLayer COM crashes — replaces LISP vla-get-Red for Direct STEP!)
    // (CadSetup:ScA2dReadCadMaterials blkHandle)
    //   -> ("OK" ((matName rgbStr count) ...))
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadCadMaterials")]
    public ResultBuffer ScA2dReadCadMaterials(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return MakeErr("No active AutoCAD document.");
        string handle = GetArgString(args, 0);
        if (!TryResolveHandle(doc.Database, handle, out ObjectId rootId))
            return MakeErr($"Block handle not found: {handle}");

        try
        {
            // Group strictly by exact RGB so two components sharing the same RGB never create duplicate RGB rows!
            var groups = new Dictionary<string, (string name, string rgb, int count, string hints)>(StringComparer.OrdinalIgnoreCase);
            var visiting = new HashSet<ObjectId>();
            var db = doc.Database;

            static string CleanRenderMat(string? m)
            {
                if (string.IsNullOrWhiteSpace(m)) return "";
                string u = m.Trim().ToUpperInvariant();
                if (u is "BYLAYER" or "BYBLOCK" or "GLOBAL" or "STANDARD" or "DEFAULT") return "";
                return m.Trim();
            }

            using var tr = db.TransactionManager.StartTransaction();
            var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);

            void RecordSolid(Entity ent, string parentComp, Color effCol)
            {
                string rgb = ColorToRgbString(effCol);
                string lay = ent.Layer ?? "0";
                string rMat = CleanRenderMat(ent.Material);
                if (string.IsNullOrEmpty(rMat) && !string.IsNullOrEmpty(lay) && lt.Has(lay))
                {
                    try
                    {
                        var ltr = (LayerTableRecord)tr.GetObject(lt[lay], OpenMode.ForRead);
                        if (!ltr.MaterialId.IsNull && tr.GetObject(ltr.MaterialId, OpenMode.ForRead, false) is Material mObj)
                            rMat = CleanRenderMat(mObj.Name);
                    }
                    catch { }
                }
                string label = !string.IsNullOrWhiteSpace(rMat)
                    ? rMat
                    : ((!string.IsNullOrWhiteSpace(lay) && !lay.Equals("0", StringComparison.OrdinalIgnoreCase))
                        ? lay
                        : (!string.IsNullOrWhiteSpace(parentComp) ? parentComp : $"CAD_{rgb.Replace(',', '_')}"));
                string hintTok = !string.IsNullOrWhiteSpace(rMat) ? rMat : (!string.IsNullOrWhiteSpace(parentComp) ? parentComp : lay);

                if (groups.TryGetValue(rgb, out var cur))
                {
                    string h = cur.hints;
                    if (!string.IsNullOrWhiteSpace(hintTok) && !h.Contains(hintTok, StringComparison.OrdinalIgnoreCase) && h.Length < 120)
                        h = string.IsNullOrEmpty(h) ? hintTok : $"{h} {hintTok}";
                    groups[rgb] = (cur.name, cur.rgb, cur.count + 1, h);
                }
                else
                {
                    groups[rgb] = (label, rgb, 1, hintTok ?? "");
                }
            }

            void WalkBtr(ObjectId btrId, string parentComp, Color inheritedColor, int depth)
            {
                if (depth > MaxTreeDepth || !visiting.Add(btrId)) return;
                try
                {
                    if (tr.GetObject(btrId, OpenMode.ForRead, false) is not BlockTableRecord btr) return;
                    foreach (ObjectId eid in btr)
                    {
                        if (eid.IsErased) continue;
                        if (tr.GetObject(eid, OpenMode.ForRead, false) is not Entity ent) continue;

                        Color effCol = ResolveEntityColor(lt, tr, ent, inheritedColor);
                        if (ent is BlockReference childBr)
                        {
                            string childName = parentComp;
                            if (tr.GetObject(childBr.BlockTableRecord, OpenMode.ForRead, false) is BlockTableRecord cbtr)
                                childName = cbtr.Name;
                            WalkBtr(childBr.BlockTableRecord, childName, effCol, depth + 1);
                        }
                        else if (ent is Solid3d || ent is Body || ent is Autodesk.AutoCAD.DatabaseServices.Surface)
                        {
                            RecordSolid(ent, parentComp, effCol);
                        }
                    }
                }
                finally
                {
                    visiting.Remove(btrId);
                }
            }

            var rootObj = tr.GetObject(rootId, OpenMode.ForRead, false);
            if (rootObj is BlockReference rootBr)
            {
                Color rootCol = ResolveEntityColor(lt, tr, rootBr, Color.FromRgb(180, 180, 180));
                string rootNm = "";
                if (tr.GetObject(rootBr.BlockTableRecord, OpenMode.ForRead, false) is BlockTableRecord rbtr)
                    rootNm = rbtr.Name;
                WalkBtr(rootBr.BlockTableRecord, rootNm, rootCol, 0);
            }
            else if (rootObj is Solid3d || rootObj is Body || rootObj is Autodesk.AutoCAD.DatabaseServices.Surface)
            {
                var rootEnt = (Entity)rootObj;
                Color rootCol = ResolveEntityColor(lt, tr, rootEnt, Color.FromRgb(180, 180, 180));
                RecordSolid(rootEnt, "", rootCol);
            }
            tr.Commit();

            var ordered = groups.Values.OrderByDescending(g => g.count).ThenBy(g => g.name, StringComparer.OrdinalIgnoreCase).ToList();
            var usedNames = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            if (ordered.Count == 0)
            {
                rb.Add(new TypedValue((int)LispDataType.Nil));
            }
            else
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                foreach (var it in ordered)
                {
                    string nm = it.name;
                    int suffix = 2;
                    while (!usedNames.Add(nm)) nm = $"{it.name}_{suffix++}";
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(new TypedValue((int)LispDataType.Text, nm));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.rgb));
                    rb.Add(new TypedValue((int)LispDataType.Int32, it.count));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.hints));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadCadMaterials", ex);
            return MakeErr($"Failed scanning CAD materials: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 5d: Real BOM Reader from .sca2d.json
    // (CadSetup:ScA2dReadBom bundleJsonPath)
    //   -> ("OK" ((item name qty material finish dims) ...))
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadBom")]
    public ResultBuffer ScA2dReadBom(ResultBuffer? args)
    {
        string bundlePath = GetArgString(args, 0);
        if (string.IsNullOrWhiteSpace(bundlePath) || !File.Exists(bundlePath))
            return MakeErr($"Bundle JSON not found: {bundlePath}");

        try
        {
            using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
            var rows = new List<(string item, string name, string qty, string mat, string finish, string dims)>();
            if (jdoc.RootElement.TryGetProperty("data", out var data) &&
                data.TryGetProperty("bom", out var bom) &&
                bom.ValueKind == JsonValueKind.Object &&
                bom.TryGetProperty("rows", out var rArr) &&
                rArr.ValueKind == JsonValueKind.Array)
            {
                int idx = 0;
                foreach (var row in rArr.EnumerateArray())
                {
                    idx++;
                    string item = FirstNonEmpty(GetStr(row, "item"), GetStr(row, "index"), GetStr(row, "no"), idx.ToString(CultureInfo.InvariantCulture));
                    string name = FirstNonEmpty(GetStr(row, "name"), GetStr(row, "component"), GetStr(row, "part"), $"Part_{idx}");
                    string qty  = FirstNonEmpty(GetStr(row, "qty"), GetStr(row, "quantity"), GetStr(row, "count"), "1");
                    string mat  = FirstNonEmpty(GetStr(row, "material"), GetStr(row, "appearance"), "-");
                    string fin  = FirstNonEmpty(GetStr(row, "finish"), GetStr(row, "coating"), "-");
                    string dims = FirstNonEmpty(GetStr(row, "dimensions"), GetStr(row, "dims"), GetStr(row, "size"), "-");
                    if (dims == "-" && row.TryGetProperty("bbox_mm", out var bb) && bb.ValueKind == JsonValueKind.Array && bb.GetArrayLength() >= 3)
                    {
                        dims = string.Format(CultureInfo.InvariantCulture, "{0:0.#}x{1:0.#}x{2:0.#}",
                            ReadDoubleSafe(bb[0], 0), ReadDoubleSafe(bb[1], 0), ReadDoubleSafe(bb[2], 0));
                    }
                    rows.Add((item, name, qty, mat, fin, dims));
                }
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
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
                    rb.Add(new TypedValue((int)LispDataType.Text, r.item));
                    rb.Add(new TypedValue((int)LispDataType.Text, r.name));
                    rb.Add(new TypedValue((int)LispDataType.Text, r.qty));
                    rb.Add(new TypedValue((int)LispDataType.Text, r.mat));
                    rb.Add(new TypedValue((int)LispDataType.Text, r.finish));
                    rb.Add(new TypedValue((int)LispDataType.Text, r.dims));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadBom", ex);
            return MakeErr($"Failed reading BOM: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 5e: Diagnostic Sidecar Bundle Report (for S2INF / SC2D-INFO)
    // (CadSetup:ScA2dFormatBundleInfo bundleJsonPath [scPath]) -> ("OK" linesList)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dFormatBundleInfo")]
    public ResultBuffer ScA2dFormatBundleInfo(ResultBuffer? args)
    {
        string bundlePath = GetArgString(args, 0);
        string scPath = GetArgString(args, 1);
        var lines = new List<string>();
        try
        {
            if (!string.IsNullOrWhiteSpace(bundlePath) && File.Exists(bundlePath))
            {
                using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
                var r = jdoc.RootElement;
                lines.Add($"  Bundle JSON : {bundlePath}");
                lines.Add($"  Exported At : {GetStr(r, "exportedAt")} (schema v{GetInt(r, "schemaVersion")})");
                if (r.TryGetProperty("source", out var src))
                {
                    string sp = GetStr(src, "path");
                    long sz = src.TryGetProperty("sizeBytes", out var sb) && sb.TryGetInt64(out long l) ? l : 0;
                    string mt = GetStr(src, "mtimeUtc");
                    bool fresh = false;
                    if (!string.IsNullOrWhiteSpace(sp) && File.Exists(sp))
                    {
                        var fi = new FileInfo(sp);
                        fresh = fi.Length == sz && string.Equals(fi.LastWriteTimeUtc.ToString("yyyy-MM-ddTHH:mm:ss.fffZ"), mt, StringComparison.Ordinal);
                    }
                    lines.Add($"  Source .sc  : {sp} ({sz / 1024.0:0.0} KB) [{(fresh ? "CACHE FRESH" : "MODIFIED/STALE")}]");
                }
                if (r.TryGetProperty("stepExport", out var st))
                {
                    string stp = GetStr(st, "path");
                    string hash = GetStr(st, "designHash");
                    lines.Add($"  STEP File   : {stp} (hash: {(string.IsNullOrEmpty(hash) ? "-" : hash)})");
                }
                if (r.TryGetProperty("solidCraftCli", out var cli))
                    lines.Add($"  CLI Version : {FirstNonEmpty(GetStr(cli, "version"), "-")} ({GetStr(cli, "path")})");
                if (r.TryGetProperty("summary", out var sum))
                {
                    lines.Add($"  Summary     : {GetInt(sum, "drawings")} drawing(s) | {GetInt(sum, "sheets")} sheet(s) | {GetInt(sum, "views")} view(s) | {GetInt(sum, "dims")} dim(s) | {GetInt(sum, "notes")} note(s) | {GetInt(sum, "bomRows")} BOM row(s)");
                }
                bool incSc = r.TryGetProperty("includeScenes", out var isc) && isc.ValueKind == JsonValueKind.True;
                lines.Add($"  Scenes Mode : {(incSc ? "INCLUDED" : "SKIPPED (fast mode)")} | Target Drawing: {FirstNonEmpty(GetStr(r, "exportedDrawId"), "-")}");
                int warns = CountPropArray(r, "warnings");
                if (warns > 0) lines.Add($"  Warnings    : {warns}");
            }
            else if (!string.IsNullOrWhiteSpace(scPath) && File.Exists(scPath))
            {
                var fi = new FileInfo(scPath);
                lines.Add($"  Source File : {scPath} ({fi.Length / 1024.0:0.0} KB, Direct STEP / No bundle JSON)");
            }
            else
            {
                lines.Add("  No sidecar bundle JSON found for this assembly.");
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (string ln in lines) rb.Add(new TypedValue((int)LispDataType.Text, ln));
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dFormatBundleInfo", ex);
            return MakeErr($"Failed reading bundle info: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 6: Cached Headless Export + .NET 10 System.Text.Json Compaction
    // (CadSetup:ScA2dExportBundle scPath [drawingIdOrNil] [scriptPathOrNil] [includeScenesInt] [forceInt])
    //   -> ("OK" stepPath bundleJsonPath designHash scVersion drawCnt sheetCnt viewCnt dimCnt noteCnt bomCnt warnCnt)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dExportBundle")]
    public ResultBuffer ScA2dExportBundle(ResultBuffer? args)
    {
        string scPath         = GetArgString(args, 0);
        string drawId         = GetArgString(args, 1);
        string explicitScript = GetArgString(args, 2);
        bool   includeScenes  = GetArgInt(args, 3, 1) != 0;
        bool   forceExport    = GetArgInt(args, 4, 0) != 0;

        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft file not found: {scPath}");

        string fullSc = Path.GetFullPath(scPath);
        string ext = Path.GetExtension(fullSc).ToLowerInvariant();
        if (ext != ".sc" && ext != ".solidcraft")
            return MakeErr($"ScA2dExportBundle requires a SolidCraft (.sc / .solidcraft) file, got '{ext}'. Direct STEP files should use ScA2dImportOrReplaceStep.");

        var doc = CoreApp.DocumentManager.MdiActiveDocument;

        // ---- 0ms Sidecar Hash/MTime Cache Check ----
        if (!forceExport && TryReadFreshCachedBundle(fullSc, drawId, includeScenes, out ResultBuffer? cachedResult) && cachedResult is not null)
        {
            doc?.Editor?.WriteMessage($"\n[SCA2D] Cache hit for \"{Path.GetFileName(fullSc)}\" (unchanged .sc -> skipped CLI export in 0ms).");
            return cachedResult;
        }

        string? scriptPath = ResolveExportScriptPath(explicitScript);
        if (scriptPath is null)
            return MakeErr("Could not locate Commands\\14_SolidCraftA2DProjectorLink\\Scripts\\Export-ScA2dBundle.ps1.");

        string scratchDir = Path.Combine(Path.GetTempPath(), "CadSetup_ScA2dLink");
        Directory.CreateDirectory(scratchDir);
        string rawJsonPath = Path.Combine(scratchDir, $"sca2d_raw_{Guid.NewGuid():N}.json");

        doc?.Editor?.WriteMessage($"\n[SCA2D] Exporting \"{Path.GetFileName(fullSc)}\" via headless SolidCraft CLI{(includeScenes ? "" : " (fast mode: no drawing.scene)")}...");

        try
        {
            var psi = new ProcessStartInfo
            {
                FileName = "powershell.exe",
                WorkingDirectory = Path.GetDirectoryName(fullSc) ?? string.Empty,
                UseShellExecute = false,
                CreateNoWindow = true,
                RedirectStandardOutput = true,
                RedirectStandardError = true,
                StandardOutputEncoding = Encoding.UTF8,
                StandardErrorEncoding = Encoding.UTF8
            };
            psi.ArgumentList.Add("-NoProfile");
            psi.ArgumentList.Add("-NonInteractive");
            psi.ArgumentList.Add("-ExecutionPolicy");
            psi.ArgumentList.Add("Bypass");
            psi.ArgumentList.Add("-File");
            psi.ArgumentList.Add(scriptPath);
            psi.ArgumentList.Add("-InputFile");
            psi.ArgumentList.Add(fullSc);
            psi.ArgumentList.Add("-RawJsonOut");
            psi.ArgumentList.Add(rawJsonPath);

            if (!string.IsNullOrWhiteSpace(drawId) && !drawId.Equals("AUTO", StringComparison.OrdinalIgnoreCase))
            {
                psi.ArgumentList.Add("-DrawingId");
                psi.ArgumentList.Add(drawId);
            }
            if (!includeScenes)
                psi.ArgumentList.Add("-SkipDrawingScenes");

            string? cliOverride = Environment.GetEnvironmentVariable("CADSETUP_SOLIDCRAFT_CLI");
            if (!string.IsNullOrWhiteSpace(cliOverride))
            {
                psi.ArgumentList.Add("-SolidCraftCli");
                psi.ArgumentList.Add(cliOverride);
            }

            using var proc = Process.Start(psi);
            if (proc is null) return MakeErr("Failed launching powershell.exe for Export-ScA2dBundle.ps1.");
            var outTask = proc.StandardOutput.ReadToEndAsync();
            var errTask = proc.StandardError.ReadToEndAsync();
            if (!proc.WaitForExit(610_000))
            {
                try { proc.Kill(entireProcessTree: true); } catch { }
                return MakeErr("Export-ScA2dBundle.ps1 timed out after 10 minutes.");
            }

            string stdOut = outTask.GetAwaiter().GetResult();
            string stdErr = errTask.GetAwaiter().GetResult();
            string? manifestJson = ExtractManifestLine(stdOut);
            if (string.IsNullOrWhiteSpace(manifestJson))
                return MakeErr($"Export-ScA2dBundle.ps1 failed (code {proc.ExitCode}): {(string.IsNullOrWhiteSpace(stdErr) ? stdOut.Trim() : stdErr.Trim())}");

            using var mDoc = JsonDocument.Parse(manifestJson);
            var mRoot = mDoc.RootElement;
            bool ok = mRoot.TryGetProperty("ok", out var okP) && okP.ValueKind == JsonValueKind.True;
            if (!ok) return MakeErr(GetStr(mRoot, "error"));

            // Build compact .sca2d.json directly in .NET 10 System.Text.Json (zero PS 5.1 2 MB crash!)
            string stepPath = GetStr(mRoot, "stepPath");
            string bundleJsonPath = GetStr(mRoot, "bundleJsonPath");
            string resolvedDrawId = GetStr(mRoot, "drawingId");
            int drawCnt = GetInt(mRoot, "drawingCount");
            int sheetCnt = GetInt(mRoot, "sheetCount");
            int viewCnt = GetInt(mRoot, "viewCount");
            int dimCnt = GetInt(mRoot, "dimCount");
            int noteCnt = GetInt(mRoot, "noteCount");
            int warnCnt = GetInt(mRoot, "warningCount");

            string designHash = "", scVersion = "";
            int bomCnt = 0;

            BuildCompactBundleInDotNet(
                fullSc, stepPath, bundleJsonPath, rawJsonPath, mRoot,
                out designHash, out scVersion, out bomCnt);

            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, stepPath),
                new TypedValue((int)LispDataType.Text, bundleJsonPath),
                new TypedValue((int)LispDataType.Text, designHash),
                new TypedValue((int)LispDataType.Text, scVersion),
                new TypedValue((int)LispDataType.Int32, drawCnt),
                new TypedValue((int)LispDataType.Int32, sheetCnt),
                new TypedValue((int)LispDataType.Int32, viewCnt),
                new TypedValue((int)LispDataType.Int32, dimCnt),
                new TypedValue((int)LispDataType.Int32, noteCnt),
                new TypedValue((int)LispDataType.Int32, bomCnt),
                new TypedValue((int)LispDataType.Int32, warnCnt));
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dExportBundle", ex);
            return MakeErr($"Failed building bundle: {ex.Message}");
        }
        finally
        {
            try { if (File.Exists(rawJsonPath)) File.Delete(rawJsonPath); } catch { }
        }
    }

    private static bool TryReadFreshCachedBundle(
        string fullSc, string wantDrawId, bool needScenes, out ResultBuffer? result)
    {
        result = null;
        try
        {
            string? dir = Path.GetDirectoryName(fullSc);
            string stem = Path.GetFileNameWithoutExtension(fullSc);
            if (string.IsNullOrWhiteSpace(dir)) return false;

            string bundlePath = Path.Combine(dir, stem + ".sca2d.json");
            string stepPath = Path.Combine(dir, stem + ".step");
            if (!File.Exists(bundlePath) || !File.Exists(stepPath) || new FileInfo(stepPath).Length == 0)
                return false;

            var fi = new FileInfo(fullSc);
            string curMtime = fi.LastWriteTimeUtc.ToString("yyyy-MM-ddTHH:mm:ss.fffZ");

            using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
            var r = jdoc.RootElement;
            if (!r.TryGetProperty("source", out var src) || src.ValueKind != JsonValueKind.Object) return false;
            long cachedSz = src.TryGetProperty("sizeBytes", out var szEl) && szEl.TryGetInt64(out long l) ? l : -1;
            string cachedMt = GetStr(src, "mtimeUtc");
            if (cachedSz != fi.Length || !string.Equals(cachedMt, curMtime, StringComparison.Ordinal))
                return false;

            bool cachedScenes = r.TryGetProperty("includeScenes", out var isc) && isc.ValueKind == JsonValueKind.True;
            if (needScenes && !cachedScenes) return false;

            string cachedDrawId = GetStr(r, "exportedDrawId");
            bool wantSpecific = !string.IsNullOrWhiteSpace(wantDrawId) &&
                                !wantDrawId.Equals("AUTO", StringComparison.OrdinalIgnoreCase);
            if (wantSpecific && !string.Equals(cachedDrawId, wantDrawId, StringComparison.OrdinalIgnoreCase))
                return false;

            string hash = r.TryGetProperty("stepExport", out var se) ? GetStr(se, "designHash") : "";
            string ver = r.TryGetProperty("solidCraftCli", out var cli) ? GetStr(cli, "version") : "";
            int dCnt = 0, sCnt = 0, vCnt = 0, dimCnt = 0, nCnt = 0, bCnt = 0;
            if (r.TryGetProperty("summary", out var sum) && sum.ValueKind == JsonValueKind.Object)
            {
                dCnt = GetInt(sum, "drawings");
                sCnt = GetInt(sum, "sheets");
                vCnt = GetInt(sum, "views");
                dimCnt = GetInt(sum, "dims");
                nCnt = GetInt(sum, "notes");
                bCnt = GetInt(sum, "bomRows");
            }
            int wCnt = CountPropArray(r, "warnings");

            result = new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, stepPath),
                new TypedValue((int)LispDataType.Text, bundlePath),
                new TypedValue((int)LispDataType.Text, hash),
                new TypedValue((int)LispDataType.Text, ver),
                new TypedValue((int)LispDataType.Int32, dCnt),
                new TypedValue((int)LispDataType.Int32, sCnt),
                new TypedValue((int)LispDataType.Int32, vCnt),
                new TypedValue((int)LispDataType.Int32, dimCnt),
                new TypedValue((int)LispDataType.Int32, nCnt),
                new TypedValue((int)LispDataType.Int32, bCnt),
                new TypedValue((int)LispDataType.Int32, wCnt));
            return true;
        }
        catch (System.Exception ex)
        {
            LogDebug("TryReadFreshCachedBundle", ex);
            return false;
        }
    }

    private static void BuildCompactBundleInDotNet(
        string fullSc, string stepPath, string bundleJsonPath, string rawJsonPath, JsonElement manifest,
        out string designHash, out string scVersion, out int bomRowCount)
    {
        designHash = string.Empty;
        scVersion = string.Empty;
        bomRowCount = 0;

        JsonDocument? rawDoc = null;
        try
        {
            if (File.Exists(rawJsonPath) && new FileInfo(rawJsonPath).Length > 0)
            {
                using var fs = File.OpenRead(rawJsonPath);
                rawDoc = JsonDocument.Parse(fs);
            }

            var results = new List<JsonElement>();
            if (rawDoc is not null)
            {
                var rr = rawDoc.RootElement;
                if (rr.ValueKind == JsonValueKind.Array)
                {
                    foreach (var el in rr.EnumerateArray()) results.Add(el);
                }
                else if (rr.ValueKind == JsonValueKind.Object && rr.TryGetProperty("results", out var resArr) && resArr.ValueKind == JsonValueKind.Array)
                {
                    foreach (var el in resArr.EnumerateArray()) results.Add(el);
                }
            }

            if (results.Count > 0 && results[0].ValueKind == JsonValueKind.Object &&
                results[0].TryGetProperty("stamp", out var stamp) && stamp.ValueKind == JsonValueKind.Object)
            {
                designHash = GetStr(stamp, "design_hash");
                scVersion  = GetStr(stamp, "version");
            }

            var recipeKeys = new List<string>();
            if (manifest.TryGetProperty("recipeKeys", out var rkArr) && rkArr.ValueKind == JsonValueKind.Array)
            {
                foreach (var k in rkArr.EnumerateArray())
                    if (k.ValueKind == JsonValueKind.String) recipeKeys.Add(k.GetString() ?? "");
            }

            // Count BOM rows if present
            for (int i = 0; i < recipeKeys.Count; i++)
            {
                if (recipeKeys[i].Equals("bom", StringComparison.OrdinalIgnoreCase) && i + 1 < results.Count)
                {
                    bomRowCount = CountPropArray(results[i + 1], "rows");
                    break;
                }
            }

            // Group scene bindings by drawingId -> sheetId -> resultIndex
            var scenesByDrawing = new Dictionary<string, List<(string sheetId, int resIdx)>>(StringComparer.OrdinalIgnoreCase);
            if (manifest.TryGetProperty("sceneBindings", out var sbArr) && sbArr.ValueKind == JsonValueKind.Array)
            {
                foreach (var sb in sbArr.EnumerateArray())
                {
                    string dId = GetStr(sb, "drawingId");
                    string sId = GetStr(sb, "sheetId");
                    int rIdx = GetInt(sb, "resultIndex");
                    if (string.IsNullOrEmpty(dId) || string.IsNullOrEmpty(sId)) continue;
                    if (!scenesByDrawing.TryGetValue(dId, out var lst))
                    {
                        lst = new List<(string, int)>();
                        scenesByDrawing[dId] = lst;
                    }
                    lst.Add((sId, rIdx));
                }
            }

            string? destDir = Path.GetDirectoryName(bundleJsonPath);
            if (!string.IsNullOrWhiteSpace(destDir)) Directory.CreateDirectory(destDir);
            string tempOut = Path.Combine(destDir ?? Path.GetTempPath(),
                $"{Path.GetFileNameWithoutExtension(bundleJsonPath)}.__sca2d_tmp_{Guid.NewGuid():N}.json");

            var fi = new FileInfo(fullSc);
            long stepBytes = File.Exists(stepPath) ? new FileInfo(stepPath).Length : 0;
            bool incScenes = manifest.TryGetProperty("includeScenes", out var iscEl) && iscEl.ValueKind == JsonValueKind.True;

            using (var outFs = File.Create(tempOut))
            using (var w = new Utf8JsonWriter(outFs, new JsonWriterOptions { Indented = false }))
            {
                w.WriteStartObject();
                w.WriteNumber("schemaVersion", 2);
                w.WriteString("exportedAt", DateTimeOffset.Now.ToString("yyyy-MM-ddTHH:mm:sszzz", CultureInfo.InvariantCulture));

                w.WriteStartObject("source");
                w.WriteString("path", fullSc);
                w.WriteString("fileName", fi.Name);
                w.WriteNumber("sizeBytes", fi.Length);
                w.WriteString("mtimeUtc", fi.LastWriteTimeUtc.ToString("yyyy-MM-ddTHH:mm:ss.fffZ"));
                w.WriteEndObject();

                w.WriteStartObject("solidCraftCli");
                w.WriteString("path", GetStr(manifest, "cliPath"));
                w.WriteString("version", scVersion);
                w.WriteEndObject();

                w.WriteStartObject("stepExport");
                w.WriteString("path", stepPath);
                w.WriteNumber("bytes", stepBytes);
                w.WriteString("designHash", designHash);
                w.WriteEndObject();

                w.WriteString("exportedDrawId", GetStr(manifest, "drawingId"));
                w.WriteBoolean("includeScenes", incScenes);

                w.WritePropertyName("warnings");
                if (manifest.TryGetProperty("warnings", out var wArr) && wArr.ValueKind == JsonValueKind.Array)
                    wArr.WriteTo(w);
                else
                {
                    w.WriteStartArray();
                    w.WriteEndArray();
                }

                w.WriteStartObject("summary");
                w.WriteNumber("drawings", GetInt(manifest, "drawingCount"));
                w.WriteNumber("sheets", GetInt(manifest, "sheetCount"));
                w.WriteNumber("views", GetInt(manifest, "viewCount"));
                w.WriteNumber("dims", GetInt(manifest, "dimCount"));
                w.WriteNumber("notes", GetInt(manifest, "noteCount"));
                w.WriteNumber("bomRows", bomRowCount);
                w.WriteEndObject();

                w.WriteStartObject("data");
                for (int i = 0; i < recipeKeys.Count; i++)
                {
                    string key = recipeKeys[i];
                    if (string.IsNullOrWhiteSpace(key)) continue;
                    w.WritePropertyName(key);
                    int idx = i + 1;
                    if (idx < results.Count) results[idx].WriteTo(w);
                    else w.WriteNullValue();
                }
                w.WriteEndObject();

                w.WriteStartObject("drawingScenes");
                foreach (var kv in scenesByDrawing)
                {
                    w.WriteStartObject(kv.Key);
                    foreach (var (sheetId, rIdx) in kv.Value)
                    {
                        if (rIdx >= 0 && rIdx < results.Count)
                        {
                            w.WritePropertyName(sheetId);
                            WriteCompactScene(w, results[rIdx]);
                        }
                    }
                    w.WriteEndObject();
                }
                w.WriteEndObject();

                w.WriteEndObject();
            }

            AtomicReplaceFile(tempOut, bundleJsonPath);
        }
        finally
        {
            rawDoc?.Dispose();
        }
    }

    private static void WriteCompactScene(Utf8JsonWriter w, JsonElement sceneResult)
    {
        if (sceneResult.ValueKind != JsonValueKind.Object ||
            !sceneResult.TryGetProperty("scene", out var sc) ||
            sc.ValueKind != JsonValueKind.Object)
        {
            w.WriteNullValue();
            return;
        }

        w.WriteStartObject();
        if (sc.TryGetProperty("size_mm", out var sz))
        {
            w.WritePropertyName("size_mm");
            sz.WriteTo(w);
        }

        w.WriteStartArray("groups");
        if (sc.TryGetProperty("groups", out var groups) && groups.ValueKind == JsonValueKind.Array)
        {
            foreach (var g in groups.EnumerateArray())
            {
                string k = GetStr(g, "kind");
                if (k != "view" && k != "dimension" && k != "note" && k != "parts_list" && k != "revision_table")
                    continue;

                double minX = double.PositiveInfinity, maxX = double.NegativeInfinity;
                double minY = double.PositiveInfinity, maxY = double.NegativeInfinity;
                bool hasPt = false;
                var strokes = new List<(double ax, double ay, double bx, double by)>();
                var arrowTips = new List<(double x, double y)>();
                var texts = new List<(double x, double y, double ang, string txt)>();

                void AddPt(double x, double y)
                {
                    if (!hasPt) { minX = maxX = x; minY = maxY = y; hasPt = true; }
                    else
                    {
                        if (x < minX) minX = x; if (x > maxX) maxX = x;
                        if (y < minY) minY = y; if (y > maxY) maxY = y;
                    }
                }

                if (g.TryGetProperty("items", out var items) && items.ValueKind == JsonValueKind.Array)
                {
                    foreach (var it in items.EnumerateArray())
                    {
                        string ik = GetStr(it, "kind");
                        if (ik == "stroke" && it.TryGetProperty("path", out var path) && path.ValueKind == JsonValueKind.Array)
                        {
                            foreach (var seg in path.EnumerateArray())
                            {
                                string stype = GetStr(seg, "type");
                                if (stype == "line" &&
                                    seg.TryGetProperty("a", out var pa) && pa.ValueKind == JsonValueKind.Array && pa.GetArrayLength() >= 2 &&
                                    seg.TryGetProperty("b", out var pb) && pb.ValueKind == JsonValueKind.Array && pb.GetArrayLength() >= 2)
                                {
                                    double ax = ReadDoubleSafe(pa[0], 0), ay = ReadDoubleSafe(pa[1], 0);
                                    double bx = ReadDoubleSafe(pb[0], 0), by = ReadDoubleSafe(pb[1], 0);
                                    AddPt(ax, ay); AddPt(bx, by);
                                    if (k != "view") strokes.Add((ax, ay, bx, by));
                                }
                                else if (stype == "arc" &&
                                         seg.TryGetProperty("center", out var pc) && pc.ValueKind == JsonValueKind.Array && pc.GetArrayLength() >= 2)
                                {
                                    double r = GetDouble(seg, "radius", 0);
                                    double cx = ReadDoubleSafe(pc[0], 0), cy = ReadDoubleSafe(pc[1], 0);
                                    AddPt(cx - r, cy - r); AddPt(cx + r, cy + r);
                                }
                            }
                        }
                        else if (ik == "fill" && (k == "dimension" || k == "note") &&
                                 it.TryGetProperty("region", out var reg) && reg.ValueKind == JsonValueKind.Object &&
                                 reg.TryGetProperty("outer", out var outr) && outr.ValueKind == JsonValueKind.Object &&
                                 outr.TryGetProperty("segs", out var segs) && segs.ValueKind == JsonValueKind.Array && segs.GetArrayLength() > 0)
                        {
                            var firstSeg = segs[0];
                            if (firstSeg.TryGetProperty("a", out var tip) && tip.ValueKind == JsonValueKind.Array && tip.GetArrayLength() >= 2)
                            {
                                double tx = ReadDoubleSafe(tip[0], 0), ty = ReadDoubleSafe(tip[1], 0);
                                AddPt(tx, ty);
                                arrowTips.Add((tx, ty));
                            }
                        }
                        else if (ik == "text" &&
                                 it.TryGetProperty("origin", out var org) && org.ValueKind == JsonValueKind.Array && org.GetArrayLength() >= 2)
                        {
                            double tx = ReadDoubleSafe(org[0], 0), ty = ReadDoubleSafe(org[1], 0);
                            AddPt(tx, ty);
                            texts.Add((tx, ty, GetDouble(it, "angle", 0.0), GetStr(it, "text")));
                        }
                    }
                }

                w.WriteStartObject();
                w.WriteString("kind", k);
                w.WriteString("object", GetStr(g, "object"));

                if (hasPt)
                {
                    w.WriteStartObject("bbox");
                    w.WriteStartArray("min"); w.WriteNumberValue(minX); w.WriteNumberValue(minY); w.WriteEndArray();
                    w.WriteStartArray("max"); w.WriteNumberValue(maxX); w.WriteNumberValue(maxY); w.WriteEndArray();
                    w.WriteStartArray("center"); w.WriteNumberValue((minX + maxX) * 0.5); w.WriteNumberValue((minY + maxY) * 0.5); w.WriteEndArray();
                    w.WriteEndObject();
                }
                else
                {
                    w.WriteNull("bbox");
                }

                w.WriteStartArray("strokes");
                foreach (var s in strokes)
                {
                    w.WriteStartObject();
                    w.WriteStartArray("a"); w.WriteNumberValue(s.ax); w.WriteNumberValue(s.ay); w.WriteEndArray();
                    w.WriteStartArray("b"); w.WriteNumberValue(s.bx); w.WriteNumberValue(s.by); w.WriteEndArray();
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                w.WriteStartArray("arrowTips");
                foreach (var tip in arrowTips)
                {
                    w.WriteStartArray(); w.WriteNumberValue(tip.x); w.WriteNumberValue(tip.y); w.WriteEndArray();
                }
                w.WriteEndArray();

                w.WriteStartArray("texts");
                foreach (var t in texts)
                {
                    w.WriteStartObject();
                    w.WriteStartArray("origin"); w.WriteNumberValue(t.x); w.WriteNumberValue(t.y); w.WriteEndArray();
                    w.WriteNumber("angle", t.ang);
                    w.WriteString("text", t.txt);
                    w.WriteEndObject();
                }
                w.WriteEndArray();

                w.WriteEndObject();
            }
        }
        w.WriteEndArray();
        w.WriteEndObject();
    }

    // ----------------------------------------------------------------------
    // LISP API 7: Exact Inverse-Scaled drawing.scene Anchor Reader
    // (CadSetup:ScA2dReadSceneAnchors bundleJsonPath drawingId sheetId viewScale placeX placeY msCx msCy [viewScId] [msViewW] [msViewH])
    //   -> ((kind object arrowTipsPts textOriginPt textStr) ...) or nil
    //   Fixes:
    //     - Strict sheetId matching (never falls back to SHT_01 when sheetId is specified!)
    //     - Matches target view group by exact ID OR nearest view bbox center to (placeX, placeY)
    //     - Uses matched view's actual bbox.center as exact (vcx, vcy) so dims lock millimeter-exact!
    //     - Voronoi nearest-view ownership prevents cross-view dim duplication on multi-view sheets!
    //     - Filters out sheet-level General Notes & duplicate "SCALE 1:" view titles (routed via ScA2dReadSheetNotes)
    //     - Auto-rotates 90 deg when SolidCraft view is vertical while AutoCAD view is horizontal
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadSceneAnchors")]
    public ResultBuffer? ScA2dReadSceneAnchors(ResultBuffer? args)
    {
        if (args is null) return null;
        string bundlePath = GetArgString(args, 0);
        string drawId     = GetArgString(args, 1);
        string sheetId    = GetArgString(args, 2);
        double scale      = GetArgDouble(args, 3, 1.0);
        double placeX     = GetArgDouble(args, 4, 0.0);
        double placeY     = GetArgDouble(args, 5, 0.0);
        double mcx        = GetArgDouble(args, 6, 0.0);
        double mcy        = GetArgDouble(args, 7, 0.0);
        string viewScId   = GetArgString(args, 8);
        double msViewW    = GetArgDouble(args, 9, 0.0);
        double msViewH    = GetArgDouble(args, 10, 0.0);

        if (string.IsNullOrWhiteSpace(bundlePath) || !File.Exists(bundlePath) || scale <= 1e-9)
            return null;

        try
        {
            using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
            if (!jdoc.RootElement.TryGetProperty("drawingScenes", out var scenes) || scenes.ValueKind != JsonValueKind.Object)
                return null;

            JsonElement dScene = default;
            if (!string.IsNullOrEmpty(drawId) && !drawId.Equals("AUTO", StringComparison.OrdinalIgnoreCase) &&
                scenes.TryGetProperty(drawId, out var dsExact))
                dScene = dsExact;
            else
            {
                foreach (var p in scenes.EnumerateObject()) { dScene = p.Value; break; }
            }
            if (dScene.ValueKind != JsonValueKind.Object) return null;

            JsonElement shScene = default;
            if (!string.IsNullOrWhiteSpace(sheetId))
            {
                if (!dScene.TryGetProperty(sheetId, out shScene))
                    return null; // Strict sheet match — NEVER steal SHT_01 dims for another sheet!
            }
            else
            {
                foreach (var p in dScene.EnumerateObject()) { shScene = p.Value; break; }
            }
            if (shScene.ValueKind != JsonValueKind.Object ||
                !shScene.TryGetProperty("groups", out var groups) ||
                groups.ValueKind != JsonValueKind.Array)
                return null;

            // Collect ALL view bounding boxes on this sheet for exact center + Voronoi ownership
            var viewBoxes = new List<(string obj, double minX, double minY, double maxX, double maxY, double cx, double cy)>();
            foreach (var g in groups.EnumerateArray())
            {
                if (GetStr(g, "kind") == "view" &&
                    g.TryGetProperty("bbox", out var bb) && bb.ValueKind == JsonValueKind.Object &&
                    bb.TryGetProperty("min", out var bmin) && bmin.GetArrayLength() >= 2 &&
                    bb.TryGetProperty("max", out var bmax) && bmax.GetArrayLength() >= 2)
                {
                    double x0 = ReadDoubleSafe(bmin[0], 0), y0 = ReadDoubleSafe(bmin[1], 0);
                    double x1 = ReadDoubleSafe(bmax[0], 0), y1 = ReadDoubleSafe(bmax[1], 0);
                    viewBoxes.Add((GetStr(g, "object"), x0, y0, x1, y1, 0.5 * (x0 + x1), 0.5 * (y0 + y1)));
                }
            }

            // Pick target view group: exact object ID match -> nearest view center to (placeX, placeY) -> single view on sheet
            int targetIdx = -1;
            if (!string.IsNullOrEmpty(viewScId))
            {
                for (int i = 0; i < viewBoxes.Count; i++)
                {
                    if (viewBoxes[i].obj.Equals(viewScId, StringComparison.OrdinalIgnoreCase))
                    {
                        targetIdx = i;
                        break;
                    }
                }
            }
            if (targetIdx < 0 && viewBoxes.Count == 1)
            {
                targetIdx = 0;
            }
            else if (targetIdx < 0 && viewBoxes.Count > 1 && (Math.Abs(placeX) > 1e-6 || Math.Abs(placeY) > 1e-6))
            {
                double bestD2 = double.PositiveInfinity;
                for (int i = 0; i < viewBoxes.Count; i++)
                {
                    double dx = viewBoxes[i].cx - placeX;
                    double dy = viewBoxes[i].cy - placeY;
                    double d2 = dx * dx + dy * dy;
                    if (d2 < bestD2) { bestD2 = d2; targetIdx = i; }
                }
            }

            double vcx = placeX, vcy = placeY;
            bool swapRot90 = false;
            if (targetIdx >= 0)
            {
                var tv = viewBoxes[targetIdx];
                vcx = tv.cx;
                vcy = tv.cy;
                double scW = Math.Max(1e-3, tv.maxX - tv.minX);
                double scH = Math.Max(1e-3, tv.maxY - tv.minY);
                if (msViewW > 1e-3 && msViewH > 1e-3)
                {
                    // SolidCraft vertical section (scH > 2*scW) vs AutoCAD horizontal section (msViewW > 2*msViewH)
                    if (scH > 2.2 * scW && msViewW > 2.2 * msViewH)
                        swapRot90 = true;
                }
            }

            static double DistToBoxSq(double px, double py, double x0, double y0, double x1, double y1)
            {
                double dx = px < x0 ? (x0 - px) : (px > x1 ? (px - x1) : 0.0);
                double dy = py < y0 ? (y0 - py) : (py > y1 ? (py - y1) : 0.0);
                return dx * dx + dy * dy;
            }

            double inv = 1.0 / scale;
            Point3d ToMs(double sx, double sy)
            {
                double dx = (sx - vcx) * inv;
                double dy = (sy - vcy) * inv;
                if (swapRot90) return new Point3d(mcx + dy, mcy - dx, 0.0);
                return new Point3d(mcx + dx, mcy + dy, 0.0);
            }

            var items = new List<(string kind, string obj, List<Point3d> tips, Point3d txtPt, string txt)>();

            foreach (var g in groups.EnumerateArray())
            {
                string kind = GetStr(g, "kind");
                if (kind != "dimension" && kind != "note") continue;

                // Collect raw sheet-space tips & strokes count to distinguish pointed callouts vs sheet-level notes
                var rawTips = new List<(double x, double y)>();
                if (g.TryGetProperty("arrowTips", out var tipsEl) && tipsEl.ValueKind == JsonValueKind.Array)
                {
                    foreach (var pt in tipsEl.EnumerateArray())
                    {
                        if (pt.ValueKind == JsonValueKind.Array && pt.GetArrayLength() >= 2)
                            rawTips.Add((ReadDoubleSafe(pt[0], 0), ReadDoubleSafe(pt[1], 0)));
                    }
                }
                int strokeCnt = CountPropArray(g, "strokes");

                var sbTxt = new StringBuilder();
                double rawTxtX = vcx, rawTxtY = vcy;
                bool gotTxtPt = false;
                if (g.TryGetProperty("texts", out var txts) && txts.ValueKind == JsonValueKind.Array)
                {
                    foreach (var t in txts.EnumerateArray())
                    {
                        if (!gotTxtPt && t.TryGetProperty("origin", out var o) && o.ValueKind == JsonValueKind.Array && o.GetArrayLength() >= 2)
                        {
                            rawTxtX = ReadDoubleSafe(o[0], 0);
                            rawTxtY = ReadDoubleSafe(o[1], 0);
                            gotTxtPt = true;
                        }
                        string ts = GetStr(t, "text");
                        if (!string.IsNullOrWhiteSpace(ts))
                        {
                            if (sbTxt.Length > 0) sbTxt.Append('\n');
                            sbTxt.Append(ts);
                        }
                    }
                }
                string fullTxt = sbTxt.ToString().Trim();

                // Skip sheet-level notes (no leader strokes & no arrow tips) — General Notes go to Right-Hand Dock via ScA2dReadSheetNotes,
                // and single-line "SCALE 1:XX" view title notes are superseded by AutoCAD's crisp architectural view title!
                if (kind == "note")
                {
                    if (rawTips.Count == 0 && strokeCnt == 0) continue;
                    if (IsViewTitleNoteText(fullTxt)) continue;
                }

                // Voronoi nearest-view ownership on multi-view sheets
                if (targetIdx >= 0 && viewBoxes.Count > 1)
                {
                    double refX = rawTips.Count > 0 ? rawTips[0].x : rawTxtX;
                    double refY = rawTips.Count > 0 ? rawTips[0].y : rawTxtY;
                    if (rawTips.Count == 0 && g.TryGetProperty("bbox", out var gbb) && gbb.ValueKind == JsonValueKind.Object &&
                        gbb.TryGetProperty("center", out var gctr) && gctr.GetArrayLength() >= 2)
                    {
                        refX = ReadDoubleSafe(gctr[0], refX);
                        refY = ReadDoubleSafe(gctr[1], refY);
                    }
                    int nearestIdx = -1;
                    double bestDist2 = double.PositiveInfinity;
                    for (int i = 0; i < viewBoxes.Count; i++)
                    {
                        var vb = viewBoxes[i];
                        double d2 = DistToBoxSq(refX, refY, vb.minX, vb.minY, vb.maxX, vb.maxY);
                        if (d2 < bestDist2) { bestDist2 = d2; nearestIdx = i; }
                    }
                    if (nearestIdx != targetIdx) continue;
                }

                var tipPts = new List<Point3d>();
                foreach (var rt in rawTips) tipPts.Add(ToMs(rt.x, rt.y));
                Point3d txtPt = ToMs(rawTxtX, rawTxtY);
                items.Add((kind, GetStr(g, "object"), tipPts, txtPt, fullTxt));
            }

            if (items.Count == 0) return null;

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var it in items)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, it.kind));
                rb.Add(new TypedValue((int)LispDataType.Text, it.obj));
                if (it.tips.Count == 0)
                {
                    rb.Add(new TypedValue((int)LispDataType.Nil));
                }
                else
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    foreach (var p in it.tips) rb.Add(new TypedValue((int)LispDataType.Point3d, p));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.Point3d, it.txtPt));
                rb.Add(new TypedValue((int)LispDataType.Text, it.txt));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadSceneAnchors", ex);
            return null;
        }
    }

    private static bool IsViewTitleNoteText(string txt)
    {
        if (string.IsNullOrWhiteSpace(txt)) return true;
        string t = txt.Trim();
        // Single-line SolidCraft sheet title labels like "REFLECTED CEILING PLAN (CF04)   SCALE 1:50"
        if (!t.Contains('\n') && t.IndexOf("SCALE 1:", StringComparison.OrdinalIgnoreCase) >= 0 && t.Length < 110)
            return true;
        return false;
    }

    // ----------------------------------------------------------------------
    // LISP API 7b: Read Sheet-Level General Notes & Spec Blocks (for Right-Hand Dock)
    // (CadSetup:ScA2dReadSheetNotes scPath [drawingIdOrEmpty])
    //   -> ("OK" ((sheetId noteText) ...)) | ("ERR" msg)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadSheetNotes")]
    public ResultBuffer ScA2dReadSheetNotes(ResultBuffer? args)
    {
        string scPath = GetArgString(args, 0);
        string wantId = GetArgString(args, 1);
        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft archive not found: {scPath}");

        try
        {
            using var zip = ZipFile.OpenRead(scPath);
            JsonDocument? matchedDoc = null;
            ZipArchiveEntry? firstEntry = null;
            bool wantFirst = string.IsNullOrWhiteSpace(wantId) ||
                             wantId.Equals("AUTO", StringComparison.OrdinalIgnoreCase) ||
                             wantId.Equals("ALL", StringComparison.OrdinalIgnoreCase);

            foreach (var entry in zip.Entries.OrderBy(e => e.FullName, StringComparer.OrdinalIgnoreCase))
            {
                if (!entry.FullName.StartsWith("drawings/", StringComparison.OrdinalIgnoreCase) ||
                    !entry.FullName.EndsWith(".json", StringComparison.OrdinalIgnoreCase))
                    continue;
                firstEntry ??= entry;
                using var st = entry.Open();
                var candidate = JsonDocument.Parse(st);
                string eid = GetStr(candidate.RootElement, "id");
                if (wantFirst || string.Equals(eid, wantId, StringComparison.OrdinalIgnoreCase))
                {
                    matchedDoc = candidate;
                    break;
                }
                candidate.Dispose();
            }
            if (matchedDoc is null && firstEntry is not null)
            {
                using var st = firstEntry.Open();
                matchedDoc = JsonDocument.Parse(st);
            }
            if (matchedDoc is null)
                return MakeErr("No drawing JSON found inside .sc archive.");

            var notes = new List<(string sheetId, string text)>();
            var seenTxt = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
            using (matchedDoc)
            {
                var r = matchedDoc.RootElement;
                if (r.TryGetProperty("notes", out var nArr) && nArr.ValueKind == JsonValueKind.Array)
                {
                    foreach (var n in nArr.EnumerateArray())
                    {
                        // Only collect sheet-anchored notes (General Notes / Specifications), skipping view callouts & view titles
                        if (!n.TryGetProperty("anchor", out var anc) || anc.ValueKind != JsonValueKind.Object)
                            continue;
                        string shId = GetStr(anc, "sheet");
                        if (string.IsNullOrWhiteSpace(shId)) continue;

                        var sb = new StringBuilder();
                        if (n.TryGetProperty("content", out var cont) && cont.ValueKind == JsonValueKind.Array)
                        {
                            foreach (var seg in cont.EnumerateArray())
                            {
                                string s = GetStr(seg, "text");
                                if (!string.IsNullOrEmpty(s)) sb.Append(s);
                            }
                        }
                        string txt = sb.ToString().Trim();
                        if (IsViewTitleNoteText(txt)) continue;
                        if (seenTxt.Add(txt)) notes.Add((shId, txt));
                    }
                }
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            if (notes.Count == 0)
            {
                rb.Add(new TypedValue((int)LispDataType.Nil));
            }
            else
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                foreach (var it in notes)
                {
                    rb.Add(new TypedValue((int)LispDataType.ListBegin));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.sheetId));
                    rb.Add(new TypedValue((int)LispDataType.Text, it.text));
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadSheetNotes", ex);
            return MakeErr($"Failed reading sheet notes: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 8: Self-Contained STEP Import / In-Place Replace (AcTranslators)
    // (CadSetup:ScA2dImportOrReplaceStep stepPath targetHandleOrNil insPtOrNil)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dImportOrReplaceStep")]
    public ResultBuffer ScA2dImportOrReplaceStep(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return MakeErr("No active AutoCAD document.");
        string stepPath = GetArgString(args, 0);
        if (string.IsNullOrWhiteSpace(stepPath) || !File.Exists(stepPath))
            return MakeErr($"STEP file not found: {stepPath}");

        string targetHandle = GetArgString(args, 1);
        Point3d insPt = GetArgPoint3d(args, 2, Point3d.Origin);
        string fullPath = Path.GetFullPath(stepPath);
        string stem = SanitizeBlockName(Path.GetFileNameWithoutExtension(fullPath));
        string syncedStr = DateTime.Now.ToString("yyyy-MM-dd HH:mm", CultureInfo.InvariantCulture);
        var fi = new FileInfo(fullPath);
        string revStamp = $"{fi.LastWriteTimeUtc:yyyyMMddHHmmssfff}-{fi.Length}-{++_stepSeq}";

        string tempDir = Path.Combine(Path.GetTempPath(), "CadSetup_ScA2dStep", Guid.NewGuid().ToString("N"));
        try
        {
            Directory.CreateDirectory(tempDir);
            string tempDwg = Path.Combine(tempDir, stem + ".dwg");
            doc.Editor?.WriteMessage($"\n[SCA2D] Translating \"{Path.GetFileName(fullPath)}\" via AcTranslators...");
            if (!RunAcTranslator(fullPath, tempDwg, out string err)) return MakeErr(err);
            if (!File.Exists(tempDwg) || new FileInfo(tempDwg).Length == 0)
                return MakeErr("AcTranslators.exe produced no DWG output.");

            using var srcDb = new Database(false, true);
            srcDb.ReadDwgFile(tempDwg, FileOpenMode.OpenForReadAndAllShare, true, string.Empty);
            srcDb.CloseInput(true);

            var destDb = doc.Database;
            string resultHandle = ImportDatabaseClean(
                destDb, srcDb, stem, targetHandle, insPt,
                fullPath, syncedStr, revStamp);

            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, resultHandle),
                new TypedValue((int)LispDataType.Text, stem),
                new TypedValue((int)LispDataType.Text, Path.GetFileName(fullPath)),
                new TypedValue((int)LispDataType.Text, syncedStr),
                new TypedValue((int)LispDataType.Text, revStamp));
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dImportOrReplaceStep", ex);
            return MakeErr($"STEP import failed: {ex.Message}");
        }
        finally
        {
            try { if (Directory.Exists(tempDir)) Directory.Delete(tempDir, true); } catch { }
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 9: Non-Destructive Live 3D Component Tree Preview (Card 5)
    // Accepts BOTH:
    //   - Nested list: (CadSetup:ScA2dApplyTreePreview blkHandle ((comp vis opac) ...))
    //   - Legacy flat: (CadSetup:ScA2dApplyTreePreview blkHandle comp1 vis1 opac1 ...)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dApplyTreePreview")]
    public object ScA2dApplyTreePreview(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);

        var top = SplitTopLevelArgs(args);
        if (top.Count < 2) return new TypedValue((int)LispDataType.Int32, 0);

        string handle = ExtractString(top[0], "");
        if (!TryResolveHandle(doc.Database, handle, out ObjectId blkObjId))
            return new TypedValue((int)LispDataType.Int32, 0);

        var rules = new Dictionary<string, (bool vis, int opac)>(StringComparer.OrdinalIgnoreCase);

        // Mode A: nested list in arg[1] -> ((compName visStr opacInt) ...)
        if (top.Count == 2 && top[1].Count > 0 && top[1][0].TypeCode == (short)LispDataType.ListBegin)
        {
            var tuples = ParseRuleTuples(top[1]);
            foreach (var (nm, vis, opac) in tuples)
                if (!string.IsNullOrEmpty(nm)) rules[nm] = (vis, opac);
        }
        else
        {
            // Mode B: flat triplets (legacy fallback)
            var vals = args.AsArray();
            for (int i = 1; i + 2 < vals.Length; i++)
            {
                if (vals[i].TypeCode == (short)LispDataType.Text &&
                    vals[i + 1].TypeCode == (short)LispDataType.Text &&
                    IsNumericCode(vals[i + 2].TypeCode))
                {
                    string nm = (vals[i].Value as string ?? "").Trim();
                    bool vis = !string.Equals((vals[i + 1].Value as string ?? "ON").Trim(), "OFF", StringComparison.OrdinalIgnoreCase);
                    int opac = Math.Clamp(Convert.ToInt32(vals[i + 2].Value), 0, 100);
                    if (!string.IsNullOrEmpty(nm)) rules[nm] = (vis, opac);
                    i += 2;
                }
            }
        }

        if (rules.Count == 0) return new TypedValue((int)LispDataType.Int32, 0);

        int updated = 0;
        var visiting = new HashSet<ObjectId>();
        var unlockedLayers = new List<ObjectId>();
        var db = doc.Database;

        using var tr = db.TransactionManager.StartTransaction();
        var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);

        try
        {
            if (tr.GetObject(blkObjId, OpenMode.ForRead, false) is BlockReference rootBr)
            {
                void ApplyBtr(ObjectId btrId, int depth)
                {
                    if (depth > MaxTreeDepth || !visiting.Add(btrId)) return;
                    try
                    {
                        if (tr.GetObject(btrId, OpenMode.ForRead, false) is not BlockTableRecord btr) return;
                        foreach (ObjectId entId in btr)
                        {
                            if (entId.IsErased) continue;
                            if (tr.GetObject(entId, OpenMode.ForRead, false) is not BlockReference childBr) continue;
                            if (tr.GetObject(childBr.BlockTableRecord, OpenMode.ForRead, false) is not BlockTableRecord childBtr) continue;

                            if (rules.TryGetValue(childBtr.Name, out var rule))
                            {
                                // Temporarily unlock layer if locked so OpenMode.ForWrite never throws eOnLockedLayer
                                if (lt.Has(childBr.Layer))
                                {
                                    ObjectId layId = lt[childBr.Layer];
                                    var ltr = (LayerTableRecord)tr.GetObject(layId, OpenMode.ForRead);
                                    if (ltr.IsLocked)
                                    {
                                        ltr.UpgradeOpen();
                                        ltr.IsLocked = false;
                                        unlockedLayers.Add(layId);
                                    }
                                }
                                childBr.UpgradeOpen();
                                childBr.Visible = rule.vis;
                                byte alpha = (byte)Math.Clamp((int)Math.Round(rule.opac * 2.55), 0, 255);
                                childBr.Transparency = new Transparency(alpha);
                                childBr.RecordGraphicsModified(true);
                                updated++;
                            }
                            ApplyBtr(childBr.BlockTableRecord, depth + 1);
                        }
                    }
                    finally
                    {
                        visiting.Remove(btrId);
                    }
                }

                ApplyBtr(rootBr.BlockTableRecord, 0);

                if (updated > 0)
                {
                    if (lt.Has(rootBr.Layer))
                    {
                        ObjectId layId = lt[rootBr.Layer];
                        var ltr = (LayerTableRecord)tr.GetObject(layId, OpenMode.ForRead);
                        if (ltr.IsLocked)
                        {
                            ltr.UpgradeOpen();
                            ltr.IsLocked = false;
                            unlockedLayers.Add(layId);
                        }
                    }
                    rootBr.UpgradeOpen();
                    rootBr.RecordGraphicsModified(true);
                }
            }

            foreach (ObjectId layId in unlockedLayers)
            {
                if (!layId.IsErased && tr.GetObject(layId, OpenMode.ForWrite, false) is LayerTableRecord ltr)
                    ltr.IsLocked = true;
            }
            tr.Commit();
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dApplyTreePreview", ex);
        }

        return new TypedValue((int)LispDataType.Int32, updated);
    }

    // ----------------------------------------------------------------------
    // LISP API 10: Native AcDbTable Builder (BOM & Revision Schedules)
    // (CadSetup:ScA2dBuildTable title insPt textHeight layerName headersList rowsList) -> handle or nil
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dBuildTable")]
    public object? ScA2dBuildTable(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        try
        {
            var top = SplitTopLevelArgs(args);
            if (top.Count < 6) return null;

            string title   = ExtractString(top[0], "SCHEDULE");
            Point3d insPt  = ExtractPoint3d(top[1], Point3d.Origin);
            double txtH    = Math.Max(1.0, ExtractDouble(top[2], 3.5));
            string layName = ExtractString(top[3], "SCA2D-ANNO");
            var headers    = ExtractStringList(top[4]);
            var rows       = ExtractNestedStringLists(top[5]);
            if (headers.Count == 0) return null;

            var db = doc.Database;
            using var tr = db.TransactionManager.StartTransaction();
            EnsureLayerExists(db, tr, layName);

            var bt = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForRead);
            var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            var tbl = new Table();
            tbl.SetDatabaseDefaults(db);
            tbl.TableStyle = db.Tablestyle;
            tbl.SetSize(rows.Count + 2, headers.Count);
            tbl.Position = insPt;
            tbl.Layer = layName;

            tbl.Cells[0, 0].TextString = title;
            tbl.Cells[0, 0].TextHeight = txtH * 1.25;
            tbl.Cells[0, 0].Alignment = CellAlignment.MiddleCenter;
            tbl.Rows[0].Height = txtH * 2.5;

            var colMaxChars = new int[headers.Count];
            for (int c = 0; c < headers.Count; c++)
            {
                colMaxChars[c] = Math.Max(6, headers[c].Length);
                tbl.Cells[1, c].TextString = headers[c];
                tbl.Cells[1, c].TextHeight = txtH;
                tbl.Cells[1, c].Alignment = CellAlignment.MiddleCenter;
            }
            tbl.Rows[1].Height = txtH * 2.1;

            for (int r = 0; r < rows.Count; r++)
            {
                tbl.Rows[r + 2].Height = txtH * 1.9;
                for (int c = 0; c < headers.Count && c < rows[r].Count; c++)
                {
                    string cellTxt = rows[r][c] ?? string.Empty;
                    if (cellTxt.Length > colMaxChars[c]) colMaxChars[c] = Math.Min(48, cellTxt.Length);
                    tbl.Cells[r + 2, c].TextString = cellTxt;
                    tbl.Cells[r + 2, c].TextHeight = txtH * 0.9;
                    tbl.Cells[r + 2, c].Alignment = c == 0 ? CellAlignment.MiddleCenter : CellAlignment.MiddleLeft;
                }
            }

            for (int c = 0; c < headers.Count; c++)
            {
                tbl.Columns[c].Width = Math.Max(txtH * 10.0, (colMaxChars[c] + 3) * txtH * 0.85);
            }

            tbl.GenerateLayout();
            ms.AppendEntity(tbl);
            tr.AddNewlyCreatedDBObject(tbl, true);
            string handle = tbl.Handle.ToString();
            tr.Commit();

            return new TypedValue((int)LispDataType.Text, handle);
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dBuildTable", ex);
            return null;
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 11: Safe Chunked Typed XRecord Read / Write (SCA2D_*)
    // - Writes safe DXF group code 300 (start) + 301 (200-char continuation)
    //   NEVER writes arbitrary text to code 5 (Handle) or 6/7/8!
    // - Reads both new 300/301 chunked AND legacy 1..9 XRecords seamlessly.
    // - ALWAYS wraps return in ListBegin..ListEnd so 1-element XRecords return
    //   a LISP list ("val") instead of a scalar string!
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadXrec")]
    public ResultBuffer? ScA2dReadXrec(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;
        string handle = GetArgString(args, 0);
        string xrecName = GetArgString(args, 1);
        if (!TryResolveHandle(doc.Database, handle, out ObjectId objId) || string.IsNullOrWhiteSpace(xrecName))
            return null;

        try
        {
            var items = new List<string>();
            using var tr = doc.Database.TransactionManager.StartTransaction();
            if (tr.GetObject(objId, OpenMode.ForRead, false) is not Entity ent || ent.ExtensionDictionary.IsNull) return null;
            var ext = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead);
            if (!ext.Contains(xrecName)) return null;
            if (tr.GetObject(ext.GetAt(xrecName), OpenMode.ForRead) is not Xrecord xrec || xrec.Data is null) return null;

            foreach (TypedValue tv in xrec.Data)
            {
                string s = tv.Value?.ToString() ?? string.Empty;
                if (tv.TypeCode == 301 && items.Count > 0)
                    items[items.Count - 1] += s;
                else
                    items.Add(s);
            }
            tr.Commit();

            if (items.Count == 0) return null;

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (string s in items)
                rb.Add(new TypedValue((int)LispDataType.Text, s));
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadXrec", ex);
            return null;
        }
    }

    [LispFunction("CadSetup:ScA2dWriteXrec")]
    public object? ScA2dWriteXrec(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;
        var top = SplitTopLevelArgs(args);
        if (top.Count < 3) return null;
        string handle = ExtractString(top[0], "");
        string xrecName = ExtractString(top[1], "");
        var strs = ExtractStringList(top[2]);
        if (!TryResolveHandle(doc.Database, handle, out ObjectId objId) || string.IsNullOrWhiteSpace(xrecName))
            return null;

        try
        {
            using var tr = doc.Database.TransactionManager.StartTransaction();
            if (tr.GetObject(objId, OpenMode.ForRead, false) is not Entity ent) return null;
            bool relock = false;
            ObjectId layId = ObjectId.Null;
            var lt = (LayerTable)tr.GetObject(doc.Database.LayerTableId, OpenMode.ForRead);
            if (lt.Has(ent.Layer))
            {
                layId = lt[ent.Layer];
                var ltr = (LayerTableRecord)tr.GetObject(layId, OpenMode.ForRead);
                if (ltr.IsLocked)
                {
                    ltr.UpgradeOpen();
                    ltr.IsLocked = false;
                    relock = true;
                }
            }
            ent.UpgradeOpen();
            WriteXrecInternal(tr, ent, xrecName, strs);
            if (relock && !layId.IsNull && tr.GetObject(layId, OpenMode.ForWrite, false) is LayerTableRecord ltr2)
                ltr2.IsLocked = true;
            tr.Commit();
            return new TypedValue((int)LispDataType.T_atom);
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dWriteXrec", ex);
            return null;
        }
    }

    // ----------------------------------------------------------------------
    // Internal Helpers: STEP Import, AcTranslators, Colors, XRecords & Args
    // ----------------------------------------------------------------------
    private static string ImportDatabaseClean(
        Database destDb, Database srcDb, string topBlockName, string targetHandle,
        Point3d insPt, string fullPath, string syncedStr, string revStamp)
    {
        var entityIdsToClone = new ObjectIdCollection();
        var incomingNested   = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        UnitsValue srcUnits  = srcDb.Insunits;

        using (var srcTr = srcDb.TransactionManager.StartTransaction())
        {
            var srcBt = (BlockTable)srcTr.GetObject(srcDb.BlockTableId, OpenMode.ForRead);
            var srcMs = (BlockTableRecord)srcTr.GetObject(srcBt[BlockTableRecord.ModelSpace], OpenMode.ForRead);
            var msIds = new List<ObjectId>();
            foreach (ObjectId id in srcMs)
                if (!id.IsErased) msIds.Add(id);

            bool unwrapped = false;
            ObjectId unwrappedBtrId = ObjectId.Null;

            if (msIds.Count == 1 && srcTr.GetObject(msIds[0], OpenMode.ForRead) is BlockReference singleRef)
            {
                var refBtr = (BlockTableRecord)srcTr.GetObject(singleRef.BlockTableRecord, OpenMode.ForRead);
                bool isIdent = singleRef.Position.IsEqualTo(Point3d.Origin, new Tolerance(1e-6, 1e-6)) &&
                               Math.Abs(singleRef.Rotation) < 1e-6 &&
                               Math.Abs(singleRef.ScaleFactors.X - 1.0) < 1e-6 &&
                               Math.Abs(singleRef.ScaleFactors.Y - 1.0) < 1e-6 &&
                               Math.Abs(singleRef.ScaleFactors.Z - 1.0) < 1e-6;
                if (string.Equals(refBtr.Name, topBlockName, StringComparison.OrdinalIgnoreCase) && isIdent)
                {
                    unwrapped = true;
                    unwrappedBtrId = refBtr.ObjectId;
                }
            }

            if (unwrapped)
            {
                var rootBtr = (BlockTableRecord)srcTr.GetObject(unwrappedBtrId, OpenMode.ForRead);
                foreach (ObjectId id in rootBtr)
                    if (!id.IsErased) entityIdsToClone.Add(id);

                foreach (ObjectId btrId in srcBt)
                {
                    if (btrId == unwrappedBtrId) continue;
                    var btr = (BlockTableRecord)srcTr.GetObject(btrId, OpenMode.ForRead);
                    if (btr.IsLayout || btr.IsAnonymous || btr.IsFromExternalReference) continue;
                    incomingNested.Add(btr.Name);
                }
            }
            else
            {
                if (srcBt.Has(topBlockName))
                {
                    var collide = (BlockTableRecord)srcTr.GetObject(srcBt[topBlockName], OpenMode.ForWrite);
                    if (!collide.IsLayout)
                    {
                        string safeName = topBlockName + "_Part";
                        int n = 2;
                        while (srcBt.Has(safeName)) safeName = $"{topBlockName}_Part{n++}";
                        collide.Name = safeName;
                    }
                }
                foreach (ObjectId id in msIds) entityIdsToClone.Add(id);
                foreach (ObjectId btrId in srcBt)
                {
                    var btr = (BlockTableRecord)srcTr.GetObject(btrId, OpenMode.ForRead);
                    if (btr.IsLayout || btr.IsAnonymous || btr.IsFromExternalReference) continue;
                    incomingNested.Add(btr.Name);
                }
            }
            srcTr.Commit();
        }

        if (entityIdsToClone.Count == 0)
            throw new InvalidOperationException("Translated STEP DWG contains no geometry.");

        ObjectId topBtrId;
        var clearedNested = new HashSet<ObjectId>();
        using (var tr = destDb.TransactionManager.StartTransaction())
        {
            var destBt = (BlockTable)tr.GetObject(destDb.BlockTableId, OpenMode.ForWrite);
            if (destBt.Has(topBlockName))
            {
                topBtrId = destBt[topBlockName];
                var topBtr = (BlockTableRecord)tr.GetObject(topBtrId, OpenMode.ForWrite);
                EraseBlockEntities(tr, topBtr);
                topBtr.Units = srcUnits;
            }
            else
            {
                var newTop = new BlockTableRecord { Name = topBlockName, Origin = Point3d.Origin, Units = srcUnits };
                topBtrId = destBt.Add(newTop);
                tr.AddNewlyCreatedDBObject(newTop, true);
            }

            foreach (string nestedName in incomingNested)
            {
                if (destBt.Has(nestedName))
                {
                    ObjectId nbId = destBt[nestedName];
                    if (nbId != topBtrId)
                    {
                        var nbtr = (BlockTableRecord)tr.GetObject(nbId, OpenMode.ForWrite);
                        if (!nbtr.IsLayout && !nbtr.IsFromExternalReference)
                        {
                            EraseBlockEntities(tr, nbtr);
                            clearedNested.Add(nbId);
                        }
                    }
                }
            }
            tr.Commit();
        }

        var idMap = new IdMapping();
        srcDb.WblockCloneObjects(entityIdsToClone, topBtrId, idMap, DuplicateRecordCloning.Replace, false);

        string handle;
        using (var tr = destDb.TransactionManager.StartTransaction())
        {
            var destBt = (BlockTable)tr.GetObject(destDb.BlockTableId, OpenMode.ForRead);
            var destMs = (BlockTableRecord)tr.GetObject(destBt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            BlockReference bref;
            if (!string.IsNullOrWhiteSpace(targetHandle) &&
                TryResolveHandle(destDb, targetHandle, out ObjectId existId) &&
                tr.GetObject(existId, OpenMode.ForWrite, false) is BlockReference existingBr)
            {
                if (existingBr.BlockTableRecord != topBtrId) existingBr.BlockTableRecord = topBtrId;
                existingBr.RecordGraphicsModified(true);
                bref = existingBr;
            }
            else
            {
                bref = new BlockReference(insPt, topBtrId);
                if (srcUnits != UnitsValue.Undefined && destDb.Insunits != UnitsValue.Undefined && srcUnits != destDb.Insunits)
                {
                    double unitScale = UnitsConverter.GetConversionFactor(srcUnits, destDb.Insunits);
                    if (unitScale > 1e-9 && Math.Abs(unitScale - 1.0) > 1e-9)
                        bref.ScaleFactors = new Scale3d(unitScale, unitScale, unitScale);
                }
                destMs.AppendEntity(bref);
                tr.AddNewlyCreatedDBObject(bref, true);
            }

            WriteXrecInternal(tr, bref, ScA2dLinkXrec, new[] { fullPath, topBlockName, syncedStr, revStamp });
            handle = bref.Handle.ToString();

            var touched = new HashSet<ObjectId>(clearedNested) { topBtrId };
            foreach (ObjectId btrId in touched)
            {
                if (btrId.IsNull || btrId.IsErased) continue;
                var btr = (BlockTableRecord)tr.GetObject(btrId, OpenMode.ForRead);
                foreach (ObjectId refId in btr.GetBlockReferenceIds(true, false))
                {
                    if (!refId.IsErased && tr.GetObject(refId, OpenMode.ForWrite, false) is BlockReference r)
                        r.RecordGraphicsModified(true);
                }
            }
            tr.Commit();
        }
        return handle;
    }

    private static void EraseBlockEntities(Transaction tr, BlockTableRecord btr)
    {
        var ids = new List<ObjectId>();
        foreach (ObjectId eid in btr)
            if (!eid.IsErased) ids.Add(eid);
        foreach (ObjectId eid in ids)
            tr.GetObject(eid, OpenMode.ForWrite).Erase(true);
    }

    private static void WriteXrecInternal(Transaction tr, Entity ent, string name, IReadOnlyList<string> values)
    {
        if (ent.ExtensionDictionary.IsNull) ent.CreateExtensionDictionary();
        var ext = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
        if (ext.Contains(name))
        {
            ObjectId oldId = ext.GetAt(name);
            ext.Remove(name);
            if (!oldId.IsNull && !oldId.IsErased) tr.GetObject(oldId, OpenMode.ForWrite).Erase(true);
        }

        // Write safe DXF group code 300 (start) + 301 (200-char continuations) — zero DWG handle/table corruption!
        var data = new ResultBuffer();
        for (int i = 0; i < values.Count; i++)
        {
            string val = values[i] ?? string.Empty;
            if (val.Length <= XrecChunkLen)
            {
                data.Add(new TypedValue(300, val));
            }
            else
            {
                for (int off = 0; off < val.Length; off += XrecChunkLen)
                {
                    int len = Math.Min(XrecChunkLen, val.Length - off);
                    data.Add(new TypedValue(off == 0 ? 300 : 301, val.Substring(off, len)));
                }
            }
        }
        var xrec = new Xrecord { Data = data };
        ext.SetAt(name, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
    }

    private static bool RunAcTranslator(string inputFile, string outputDwg, out string error)
    {
        error = string.Empty;
        string? translator = ResolveTranslatorExePath();
        if (string.IsNullOrWhiteSpace(translator))
        {
            error = "Could not locate AutoCAD AcTranslators.exe (checked acad dir, CADSETUP_ACAD_DIR, and Program Files\\Autodesk).";
            return false;
        }
        var psi = new ProcessStartInfo
        {
            FileName = translator,
            WorkingDirectory = Path.GetDirectoryName(translator) ?? string.Empty,
            UseShellExecute = false,
            CreateNoWindow = true,
            RedirectStandardError = true,
            RedirectStandardOutput = true
        };
        psi.ArgumentList.Add("-i"); psi.ArgumentList.Add(inputFile);
        psi.ArgumentList.Add("-o"); psi.ArgumentList.Add(outputDwg);

        using var p = Process.Start(psi);
        if (p is null) { error = "Failed launching AcTranslators.exe."; return false; }

        // Async drain BOTH stdout and stderr to eliminate pipe-buffer deadlock!
        var outTask = p.StandardOutput.ReadToEndAsync();
        var errTask = p.StandardError.ReadToEndAsync();
        if (!p.WaitForExit(600_000))
        {
            try { p.Kill(entireProcessTree: true); } catch { }
            error = "AcTranslators.exe timed out after 10 minutes.";
            return false;
        }

        string stdOut = outTask.GetAwaiter().GetResult();
        string stdErr = errTask.GetAwaiter().GetResult();
        if (p.ExitCode != 0)
        {
            string detail = !string.IsNullOrWhiteSpace(stdErr) ? stdErr.Trim() : stdOut.Trim();
            error = string.IsNullOrWhiteSpace(detail)
                ? $"AcTranslators.exe failed with exit code {p.ExitCode}."
                : $"AcTranslators.exe failed (code {p.ExitCode}): {detail}";
            return false;
        }
        return true;
    }

    private static string? ResolveTranslatorExePath()
    {
        try
        {
            string? procPath = Process.GetCurrentProcess().MainModule?.FileName;
            if (!string.IsNullOrWhiteSpace(procPath))
            {
                string cand = Path.Combine(Path.GetDirectoryName(procPath)!, "AcTranslators.exe");
                if (File.Exists(cand)) return cand;
            }
        }
        catch (System.Exception ex) { LogDebug("ResolveTranslatorExePath.MainModule", ex); }

        string? envDir = Environment.GetEnvironmentVariable("CADSETUP_ACAD_DIR");
        if (!string.IsNullOrWhiteSpace(envDir))
        {
            string cand = Path.Combine(envDir, "AcTranslators.exe");
            if (File.Exists(cand)) return cand;
        }

        try
        {
            string autodeskRoot = Path.Combine(Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles), "Autodesk");
            if (Directory.Exists(autodeskRoot))
            {
                foreach (string dir in Directory.GetDirectories(autodeskRoot, "AutoCAD 20*").OrderByDescending(d => d, StringComparer.OrdinalIgnoreCase))
                {
                    string cand = Path.Combine(dir, "AcTranslators.exe");
                    if (File.Exists(cand)) return cand;
                }
            }
        }
        catch (System.Exception ex) { LogDebug("ResolveTranslatorExePath.ProgramFiles", ex); }

        return null;
    }

    private static void AtomicReplaceFile(string tempPath, string destPath)
    {
        if (File.Exists(destPath))
        {
            string bak = destPath + ".__sca2d_bak";
            try
            {
                File.Replace(tempPath, destPath, bak, true);
                if (File.Exists(bak)) File.Delete(bak);
            }
            catch
            {
                File.Copy(tempPath, destPath, true);
                File.Delete(tempPath);
            }
        }
        else
        {
            File.Move(tempPath, destPath);
        }
    }

    private static void EnsureLayerExists(Database db, Transaction tr, string layerName)
    {
        if (string.IsNullOrWhiteSpace(layerName)) return;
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
            Color = Color.FromColorIndex(ColorMethod.ByAci, 7)
        };
        lt.Add(newLay);
        tr.AddNewlyCreatedDBObject(newLay, true);
    }

    private static Color ResolveEntityColor(LayerTable lt, Transaction tr, Entity ent, Color inherited)
    {
        try
        {
            var c = ent.Color;
            if (c.IsByBlock) return inherited;
            if (c.IsByLayer)
            {
                if (!string.IsNullOrEmpty(ent.Layer) && lt.Has(ent.Layer))
                {
                    var ltr = (LayerTableRecord)tr.GetObject(lt[ent.Layer], OpenMode.ForRead);
                    return ltr.Color;
                }
                return inherited;
            }
            return c;
        }
        catch
        {
            return inherited;
        }
    }

    private static string ColorToRgbString(Color col)
    {
        try
        {
            var cv = col.ColorValue;
            return $"{cv.R},{cv.G},{cv.B}";
        }
        catch
        {
            return "180,180,180";
        }
    }

    private static string? ResolveExportScriptPath(string explicitScript)
    {
        if (!string.IsNullOrWhiteSpace(explicitScript) && File.Exists(explicitScript)) return Path.GetFullPath(explicitScript);
        string? envScript = Environment.GetEnvironmentVariable("CADSETUP_SCA2D_EXPORT_SCRIPT");
        if (!string.IsNullOrWhiteSpace(envScript) && File.Exists(envScript)) return Path.GetFullPath(envScript);
        string? envRoot = Environment.GetEnvironmentVariable("CADSETUP_ROOT");
        if (!string.IsNullOrWhiteSpace(envRoot))
        {
            string c = Path.Combine(envRoot, "Commands", "14_SolidCraftA2DProjectorLink", "Scripts", "Export-ScA2dBundle.ps1");
            if (File.Exists(c)) return c;
        }
        try
        {
            string? dir = Path.GetDirectoryName(Assembly.GetExecutingAssembly().Location);
            for (int i = 0; i < 8 && !string.IsNullOrWhiteSpace(dir); i++)
            {
                string c = Path.Combine(dir, "Commands", "14_SolidCraftA2DProjectorLink", "Scripts", "Export-ScA2dBundle.ps1");
                if (File.Exists(c)) return c;
                dir = Directory.GetParent(dir)?.FullName;
            }
        }
        catch { }
        return null;
    }

    private static string? ExtractManifestLine(string stdOut)
    {
        if (string.IsNullOrWhiteSpace(stdOut)) return null;
        using var r = new StringReader(stdOut);
        string? line, found = null;
        while ((line = r.ReadLine()) is not null)
            if (line.StartsWith(ManifestPrefix, StringComparison.Ordinal))
                found = line.Substring(ManifestPrefix.Length).Trim();
        return found;
    }

    private static string SanitizeBlockName(string raw)
    {
        var sb = new StringBuilder();
        foreach (char ch in raw)
            sb.Append(char.IsLetterOrDigit(ch) || ch == '_' || ch == '-' ? ch : '_');
        return sb.Length > 0 ? sb.ToString() : "SCA2D_STEP_MODEL";
    }

    private static string HexToRgbString(string hex, string fallback)
    {
        if (string.IsNullOrWhiteSpace(hex)) return fallback;
        string s = hex.Trim().TrimStart('#');
        if (s.Length == 6 &&
            int.TryParse(s.Substring(0, 2), NumberStyles.HexNumber, CultureInfo.InvariantCulture, out int r) &&
            int.TryParse(s.Substring(2, 2), NumberStyles.HexNumber, CultureInfo.InvariantCulture, out int g) &&
            int.TryParse(s.Substring(4, 2), NumberStyles.HexNumber, CultureInfo.InvariantCulture, out int b))
        {
            return $"{r},{g},{b}";
        }
        return fallback;
    }

    private static string FirstArrayString(JsonElement el, string prop)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var arr) && arr.ValueKind == JsonValueKind.Array)
        {
            foreach (var v in arr.EnumerateArray())
            {
                if (v.ValueKind == JsonValueKind.String)
                {
                    string s = v.GetString() ?? string.Empty;
                    if (!string.IsNullOrWhiteSpace(s)) return s;
                }
            }
        }
        return string.Empty;
    }

    private static string FirstNonEmpty(params string[] candidates)
    {
        foreach (string s in candidates)
            if (!string.IsNullOrWhiteSpace(s)) return s.Trim();
        return string.Empty;
    }

    private static ResultBuffer MakeErr(string msg) => new ResultBuffer(
        new TypedValue((int)LispDataType.Text, "ERR"),
        new TypedValue((int)LispDataType.Text, msg ?? "Unknown error."));

    private static bool IsNumericCode(short tc) =>
        tc == (short)LispDataType.Double || tc == (short)LispDataType.Int32 || tc == (short)LispDataType.Int16;

    private static string GetArgString(ResultBuffer? args, int idx)
    {
        if (args is null) return string.Empty;
        var arr = args.AsArray();
        return idx < arr.Length && arr[idx].TypeCode == (short)LispDataType.Text
            ? (arr[idx].Value as string ?? string.Empty).Trim()
            : string.Empty;
    }

    private static int GetArgInt(ResultBuffer? args, int idx, int def)
    {
        if (args is null) return def;
        var arr = args.AsArray();
        if (idx >= arr.Length) return def;
        if (IsNumericCode(arr[idx].TypeCode)) return Convert.ToInt32(arr[idx].Value, CultureInfo.InvariantCulture);
        return def;
    }

    private static double GetArgDouble(ResultBuffer? args, int idx, double def)
    {
        if (args is null) return def;
        var arr = args.AsArray();
        if (idx >= arr.Length) return def;
        if (IsNumericCode(arr[idx].TypeCode)) return Convert.ToDouble(arr[idx].Value, CultureInfo.InvariantCulture);
        return def;
    }

    private static Point3d GetArgPoint3d(ResultBuffer? args, int idx, Point3d def)
    {
        if (args is null) return def;
        var arr = args.AsArray();
        if (idx >= arr.Length) return def;
        if (arr[idx].TypeCode == (short)LispDataType.Point3d && arr[idx].Value is Point3d p3) return p3;
        if (arr[idx].TypeCode == (short)LispDataType.Point2d && arr[idx].Value is Point2d p2) return new Point3d(p2.X, p2.Y, 0.0);
        return def;
    }

    private static string GetStr(JsonElement el, string prop)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v))
        {
            if (v.ValueKind == JsonValueKind.String) return v.GetString() ?? string.Empty;
            if (v.ValueKind == JsonValueKind.Number) return v.ToString();
            if (v.ValueKind == JsonValueKind.True) return "true";
            if (v.ValueKind == JsonValueKind.False) return "false";
        }
        return string.Empty;
    }

    private static int GetInt(JsonElement el, string prop)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v) && v.ValueKind == JsonValueKind.Number && v.TryGetInt32(out int n))
            return n;
        return 0;
    }

    private static double GetDouble(JsonElement el, string prop, double def)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v))
            return ReadDoubleSafe(v, def);
        return def;
    }

    private static double ReadDoubleSafe(JsonElement v, double def)
    {
        if (v.ValueKind == JsonValueKind.Number && v.TryGetDouble(out double d)) return d;
        if (v.ValueKind == JsonValueKind.String && double.TryParse(v.GetString(), NumberStyles.Float, CultureInfo.InvariantCulture, out double ds)) return ds;
        return def;
    }

    private static int CountPropArray(JsonElement el, string prop) =>
        el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v) && v.ValueKind == JsonValueKind.Array ? v.GetArrayLength() : 0;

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

    private static List<(string name, bool vis, int opac)> ParseRuleTuples(List<TypedValue> nestedList)
    {
        var outList = new List<(string, bool, int)>();
        List<TypedValue>? cur = null;
        int depth = 0;
        foreach (var tv in nestedList)
        {
            if (tv.TypeCode == (short)LispDataType.ListBegin)
            {
                depth++;
                if (depth == 2) cur = new List<TypedValue>();
            }
            else if (tv.TypeCode == (short)LispDataType.ListEnd)
            {
                if (depth == 2 && cur is not null && cur.Count >= 3)
                {
                    string nm = (cur[0].Value as string ?? "").Trim();
                    bool vis = !string.Equals((cur[1].Value as string ?? "ON").Trim(), "OFF", StringComparison.OrdinalIgnoreCase);
                    int opac = IsNumericCode(cur[2].TypeCode) ? Math.Clamp(Convert.ToInt32(cur[2].Value), 0, 100) : 100;
                    outList.Add((nm, vis, opac));
                }
                if (depth == 2) cur = null;
                depth--;
            }
            else if (depth == 2 && cur is not null)
            {
                cur.Add(tv);
            }
        }
        return outList;
    }

    private static string ExtractString(List<TypedValue> arg, string def) =>
        arg.Count > 0 && arg[0].TypeCode == (short)LispDataType.Text ? (arg[0].Value as string ?? def) : def;

    private static double ExtractDouble(List<TypedValue> arg, double def)
    {
        if (arg.Count == 0) return def;
        if (IsNumericCode(arg[0].TypeCode)) return Convert.ToDouble(arg[0].Value, CultureInfo.InvariantCulture);
        return def;
    }

    private static Point3d ExtractPoint3d(List<TypedValue> arg, Point3d def)
    {
        if (arg.Count == 1 && arg[0].TypeCode == (short)LispDataType.Point3d && arg[0].Value is Point3d p3) return p3;
        if (arg.Count == 1 && arg[0].TypeCode == (short)LispDataType.Point2d && arg[0].Value is Point2d p2) return new Point3d(p2.X, p2.Y, 0.0);
        return def;
    }

    private static List<string> ExtractStringList(List<TypedValue> arg)
    {
        var list = new List<string>();
        foreach (var tv in arg)
            if (tv.TypeCode == (short)LispDataType.Text) list.Add(tv.Value as string ?? string.Empty);
        return list;
    }

    private static List<List<string>> ExtractNestedStringLists(List<TypedValue> arg)
    {
        var rows = new List<List<string>>();
        List<string>? cur = null;
        int depth = 0;
        foreach (var tv in arg)
        {
            if (tv.TypeCode == (short)LispDataType.ListBegin)
            {
                depth++;
                if (depth == 2) cur = new List<string>();
            }
            else if (tv.TypeCode == (short)LispDataType.ListEnd)
            {
                if (depth == 2 && cur is not null) { rows.Add(cur); cur = null; }
                depth--;
            }
            else if (depth == 2 && cur is not null && tv.TypeCode == (short)LispDataType.Text)
            {
                cur.Add(tv.Value as string ?? string.Empty);
            }
        }
        return rows;
    }
}
