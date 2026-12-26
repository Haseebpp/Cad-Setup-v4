#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_ScA2dBridge.cs - Self-Contained SolidCraft Archive, CLI Bundle,
//                         STEP Import, Component Tree & Table Bridge
// Layer   : DotNet (Level 5) for Commands\14_SolidCraftA2DProjectorLink
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_ScA2dBridge.cs"
// LISP API:
//   CadSetup:ScA2dSetCliPath       (cliPathOrEmpty) -> T
//   CadSetup:ScA2dSetScriptPath    (scriptPathOrEmpty) -> T
//   CadSetup:ScA2dPickFile         (title initialPathOrDir) -> path or nil
//   CadSetup:ScA2dInspectArchive   (scPath) -> ("OK" drawCnt drawList matCnt compCnt occCnt) | ("ERR" msg)
//   CadSetup:ScA2dReadDrawing      (scPath [drawingId]) -> ("OK" meta sheets views dims notes tables) | ("ERR" msg)
//   CadSetup:ScA2dReadComponentTree(scPath) -> ("OK" groupedTreeRows) | ("ERR" msg)
//   CadSetup:ScA2dReadMaterials    (scPath [bundleJsonPath]) -> ("OK" ((matName rgbStr count) ...)) | ("ERR" msg)
//   CadSetup:ScA2dExportBundle     (scPath [drawingId] [scriptPath]) -> ("OK" stepPath jsonPath hash ver ...) | ("ERR" msg)
//   CadSetup:ScA2dReadSceneAnchors (bundleJsonPath drawingId sheetId viewScale viewCx viewCy msCx msCy) -> anchorsList
//   CadSetup:ScA2dImportOrReplaceStep (stepPath targetHandleOrNil insPtOrNil) -> ("OK" handle blkName fileName synced rev nested) | ("ERR" msg)
//   CadSetup:ScA2dApplyTreePreview (blkHandle treeRulesList) -> updatedCount
//   CadSetup:ScA2dBuildTable       (title insPt colHeaders rows textHeight layerName) -> handle or nil
//   CadSetup:ScA2dReadXrec         (handle xrecName) -> list or nil
//   CadSetup:ScA2dWriteXrec        (handle xrecName strList) -> T or nil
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
    private static int _stepSeq;

    private const string FileFilter =
        "SolidCraft & STEP (*.sc;*.solidcraft;*.stp;*.step)|*.sc;*.solidcraft;*.stp;*.step|" +
        "SolidCraft Files (*.sc;*.solidcraft)|*.sc;*.solidcraft|" +
        "STEP Files (*.stp;*.step)|*.stp;*.step|" +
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
                using var docJson = JsonDocument.Parse(docEntry.Open());
                var root = docJson.RootElement;
                compCnt = CountPropArray(root, "components");
                occCnt  = CountPropArray(root, "occurrences");
                if (root.TryGetProperty("materials", out var mEl) && mEl.ValueKind == JsonValueKind.Object)
                {
                    foreach (var _ in mEl.EnumerateObject()) matCnt++;
                }
            }

            foreach (var entry in zip.Entries.OrderBy(e => e.FullName, StringComparer.OrdinalIgnoreCase))
            {
                if (!entry.FullName.StartsWith("drawings/", StringComparison.OrdinalIgnoreCase) ||
                    !entry.FullName.EndsWith(".json", StringComparison.OrdinalIgnoreCase))
                    continue;

                using var jdoc = JsonDocument.Parse(entry.Open());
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
    //   -> ("OK" metaList sheetsList viewsList dimsCount notesCount tablesList)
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
            ZipArchiveEntry? target = null;
            foreach (var entry in zip.Entries.OrderBy(e => e.FullName, StringComparer.OrdinalIgnoreCase))
            {
                if (!entry.FullName.StartsWith("drawings/", StringComparison.OrdinalIgnoreCase) ||
                    !entry.FullName.EndsWith(".json", StringComparison.OrdinalIgnoreCase))
                    continue;
                if (string.IsNullOrWhiteSpace(wantId) || wantId.Equals("AUTO", StringComparison.OrdinalIgnoreCase))
                {
                    target = entry;
                    break;
                }
                if (entry.FullName.Contains(wantId, StringComparison.OrdinalIgnoreCase))
                {
                    target = entry;
                    break;
                }
            }
            if (target is null)
                return MakeErr("No drawing JSON found inside .sc archive.");

            using var jdoc = JsonDocument.Parse(target.Open());
            var r = jdoc.RootElement;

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
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            if (r.TryGetProperty("sheets", out var shArr) && shArr.ValueKind == JsonValueKind.Array)
            {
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
                }
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));

            // 3. Views: ((scId sheetId kind parentScId scale style placeX placeY label) ...)
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            if (r.TryGetProperty("views", out var vArr) && vArr.ValueKind == JsonValueKind.Array)
            {
                foreach (var vw in vArr.EnumerateArray())
                {
                    string vKind = "base", parentId = "-";
                    if (vw.TryGetProperty("kind", out var kEl) && kEl.ValueKind == JsonValueKind.Object)
                    {
                        foreach (var p in kEl.EnumerateObject())
                        {
                            vKind = p.Name;
                            if (p.Value.ValueKind == JsonValueKind.Object)
                            {
                                string pid = GetStr(p.Value, "parent");
                                if (!string.IsNullOrWhiteSpace(pid)) parentId = pid;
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
                        px = at[0].GetDouble();
                        py = at[1].GetDouble();
                    }
                    string vLabel = GetStr(vw, "name");
                    if (string.IsNullOrWhiteSpace(vLabel) && vw.TryGetProperty("label", out var lb) && lb.ValueKind == JsonValueKind.Object)
                        vLabel = GetStr(lb, "name");
                    if (string.IsNullOrWhiteSpace(vLabel)) vLabel = vKind.ToUpperInvariant();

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
                    rb.Add(new TypedValue((int)LispDataType.ListEnd));
                }
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));

            rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "dimensions")));
            rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "notes")));
            rb.Add(new TypedValue((int)LispDataType.Int32, CountPropArray(r, "tables")));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadDrawing", ex);
            return MakeErr($"Failed reading drawing JSON: {ex.Message}");
        }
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

            using var jdoc = JsonDocument.Parse(docEntry.Open());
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
                    if (cid > 0) compNames[cid] = string.IsNullOrWhiteSpace(nm) ? $"Component_{cid}" : nm;
                }
            }

            // Group occurrences by (parentCompId, childCompId) preserving insertion order
            var childrenByParent = new Dictionary<int, List<(int compId, int count)>>();
            if (root.TryGetProperty("occurrences", out var occs) && occs.ValueKind == JsonValueKind.Array)
            {
                var counts = new Dictionary<(int parent, int comp), int>();
                var order  = new Dictionary<int, List<int>>();
                foreach (var o in occs.EnumerateArray())
                {
                    int parentId = GetInt(o, "parent");
                    int compId   = GetInt(o, "component");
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

            var rows = new List<(string path, int depth, string treeLabel, int count, string compName)>();
            rows.Add(("0", 0, rootName, 1, rootName));

            void Walk(int parentCompId, string parentPath, int depth, string indentPrefix)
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

            Walk(0, "0", 1, "");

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

        var items = new List<(string name, string rgb, int count)>();
        var seen  = new HashSet<string>(StringComparer.OrdinalIgnoreCase);

        try
        {
            // Prefer exported .sca2d.json appearances.in_design (has exact resolved hex colors & body counts)
            if (!string.IsNullOrWhiteSpace(bundlePath) && File.Exists(bundlePath))
            {
                using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
                if (jdoc.RootElement.TryGetProperty("data", out var data) &&
                    data.TryGetProperty("appearances", out var appObj) &&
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

                        // Give "Custom" appearances a clean unique name using first body/component or hex tag
                        string label = rawName;
                        if (string.IsNullOrWhiteSpace(label) || label.Equals("Custom", StringComparison.OrdinalIgnoreCase))
                        {
                            string firstRef = FirstArrayString(a, "components");
                            if (string.IsNullOrWhiteSpace(firstRef)) firstRef = FirstArrayString(a, "bodies");
                            if (string.IsNullOrWhiteSpace(firstRef)) firstRef = FirstArrayString(a, "imported_bodies");
                            string hexTag = string.IsNullOrWhiteSpace(hex) ? $"#{idx}" : hex.TrimStart('#').ToUpperInvariant();
                            label = !string.IsNullOrWhiteSpace(firstRef) ? $"{firstRef}_{hexTag}" : $"SC_Color_{hexTag}";
                        }
                        string uniq = label;
                        int suffix = 2;
                        while (!seen.Add(uniq)) uniq = $"{label}_{suffix++}";
                        items.Add((uniq, rgb, cnt));
                    }
                }
            }

            // Fallback: read directly from .sc ZIP document.json appearances/materials
            if (items.Count == 0 && !string.IsNullOrWhiteSpace(scPath) && File.Exists(scPath))
            {
                using var zip = ZipFile.OpenRead(scPath);
                var docEntry = zip.GetEntry("document.json");
                if (docEntry is not null)
                {
                    using var jdoc = JsonDocument.Parse(docEntry.Open());
                    if (jdoc.RootElement.TryGetProperty("appearances", out var apps) && apps.ValueKind == JsonValueKind.Object)
                    {
                        foreach (var prop in apps.EnumerateObject())
                        {
                            string nm = GetStr(prop.Value, "name");
                            if (string.IsNullOrWhiteSpace(nm)) nm = prop.Name;
                            string hex = GetStr(prop.Value, "color");
                            string rgb = HexToRgbString(hex, "190,190,190");
                            if (seen.Add(nm)) items.Add((nm, rgb, 1));
                        }
                    }
                }
            }

            var rb = new ResultBuffer();
            rb.Add(new TypedValue((int)LispDataType.Text, "OK"));
            rb.Add(new TypedValue((int)LispDataType.ListBegin));
            foreach (var it in items)
            {
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, it.name));
                rb.Add(new TypedValue((int)LispDataType.Text, it.rgb));
                rb.Add(new TypedValue((int)LispDataType.Int32, it.count));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            rb.Add(new TypedValue((int)LispDataType.ListEnd));
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadMaterials", ex);
            return MakeErr($"Failed reading materials: {ex.Message}");
        }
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

    // ----------------------------------------------------------------------
    // LISP API 6: Run Export-ScA2dBundle.ps1 Headless & Parse Manifest
    // (CadSetup:ScA2dExportBundle scPath [drawingIdOrNil] [scriptPathOrNil])
    //   -> ("OK" stepPath bundleJsonPath designHash scVersion drawCnt sheetCnt viewCnt dimCnt noteCnt bomCnt warnCnt)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dExportBundle")]
    public ResultBuffer ScA2dExportBundle(ResultBuffer? args)
    {
        string scPath = GetArgString(args, 0);
        string drawId = GetArgString(args, 1);
        string explicitScript = GetArgString(args, 2);

        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft file not found: {scPath}");

        string ext = Path.GetExtension(scPath).ToLowerInvariant();
        if (ext != ".sc" && ext != ".solidcraft")
            return MakeErr($"ScA2dExportBundle requires a SolidCraft (.sc / .solidcraft) file, got '{ext}'. Direct STEP files should use ScA2dImportOrReplaceStep.");

        string? scriptPath = ResolveExportScriptPath(explicitScript);
        if (scriptPath is null)
            return MakeErr("Could not locate Commands\\14_SolidCraftA2DProjectorLink\\Scripts\\Export-ScA2dBundle.ps1.");

        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        doc?.Editor?.WriteMessage($"\n[SCA2D] Exporting \"{Path.GetFileName(scPath)}\" bundle via headless SolidCraft CLI...");

        var psi = new ProcessStartInfo
        {
            FileName = "powershell.exe",
            WorkingDirectory = Path.GetDirectoryName(scPath) ?? string.Empty,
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
        psi.ArgumentList.Add(Path.GetFullPath(scPath));
        if (!string.IsNullOrWhiteSpace(drawId) && !drawId.Equals("AUTO", StringComparison.OrdinalIgnoreCase))
        {
            psi.ArgumentList.Add("-DrawingId");
            psi.ArgumentList.Add(drawId);
        }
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

        try
        {
            using var jdoc = JsonDocument.Parse(manifestJson);
            var root = jdoc.RootElement;
            bool ok = root.TryGetProperty("ok", out var okP) && okP.ValueKind == JsonValueKind.True;
            if (!ok) return MakeErr(GetStr(root, "error"));

            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, GetStr(root, "stepPath")),
                new TypedValue((int)LispDataType.Text, GetStr(root, "bundleJsonPath")),
                new TypedValue((int)LispDataType.Text, GetStr(root, "designHash")),
                new TypedValue((int)LispDataType.Text, GetStr(root, "solidCraftVersion")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "drawingCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "sheetCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "viewCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "dimCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "noteCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "bomRowCount")),
                new TypedValue((int)LispDataType.Int32, GetInt(root, "warningCount")));
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dExportBundle", ex);
            return MakeErr($"Failed parsing bundle manifest: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 7: Exact Inverse-Scaled drawing.scene Anchor Reader (Q15)
    // (CadSetup:ScA2dReadSceneAnchors bundleJsonPath drawingId sheetId viewScale viewCx viewCy msCx msCy)
    //   -> ((kind object arrowTipsPts textOriginPt textStr) ...)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dReadSceneAnchors")]
    public ResultBuffer? ScA2dReadSceneAnchors(ResultBuffer? args)
    {
        if (args is null) return null;
        string bundlePath = GetArgString(args, 0);
        string drawId     = GetArgString(args, 1);
        string sheetId    = GetArgString(args, 2);
        double scale      = GetArgDouble(args, 3, 1.0);
        double vcx        = GetArgDouble(args, 4, 0.0);
        double vcy        = GetArgDouble(args, 5, 0.0);
        double mcx        = GetArgDouble(args, 6, 0.0);
        double mcy        = GetArgDouble(args, 7, 0.0);

        if (string.IsNullOrWhiteSpace(bundlePath) || !File.Exists(bundlePath) || scale <= 1e-9)
            return null;

        try
        {
            using var jdoc = JsonDocument.Parse(File.ReadAllText(bundlePath, Encoding.UTF8));
            if (!jdoc.RootElement.TryGetProperty("drawingScenes", out var scenes) ||
                !scenes.TryGetProperty(drawId, out var dScene) ||
                !dScene.TryGetProperty(sheetId, out var shScene) ||
                !shScene.TryGetProperty("groups", out var groups) ||
                groups.ValueKind != JsonValueKind.Array)
                return null;

            double inv = 1.0 / scale;
            Point3d ToMs(double sx, double sy) => new Point3d(mcx + (sx - vcx) * inv, mcy + (sy - vcy) * inv, 0.0);

            var rb = new ResultBuffer();
            foreach (var g in groups.EnumerateArray())
            {
                string kind = GetStr(g, "kind");
                if (kind != "dimension" && kind != "note") continue;

                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                rb.Add(new TypedValue((int)LispDataType.Text, kind));
                rb.Add(new TypedValue((int)LispDataType.Text, GetStr(g, "object")));

                // Arrow tips in 1:1 Model Space
                rb.Add(new TypedValue((int)LispDataType.ListBegin));
                if (g.TryGetProperty("arrowTips", out var tips) && tips.ValueKind == JsonValueKind.Array)
                {
                    foreach (var pt in tips.EnumerateArray())
                    {
                        if (pt.ValueKind == JsonValueKind.Array && pt.GetArrayLength() >= 2)
                            rb.Add(new TypedValue((int)LispDataType.Point3d, ToMs(pt[0].GetDouble(), pt[1].GetDouble())));
                    }
                }
                rb.Add(new TypedValue((int)LispDataType.ListEnd));

                // First text anchor + combined text
                Point3d txtPt = new Point3d(mcx, mcy, 0.0);
                var sbTxt = new StringBuilder();
                if (g.TryGetProperty("texts", out var txts) && txts.ValueKind == JsonValueKind.Array)
                {
                    bool gotPt = false;
                    foreach (var t in txts.EnumerateArray())
                    {
                        if (!gotPt && t.TryGetProperty("origin", out var o) && o.ValueKind == JsonValueKind.Array && o.GetArrayLength() >= 2)
                        {
                            txtPt = ToMs(o[0].GetDouble(), o[1].GetDouble());
                            gotPt = true;
                        }
                        string ts = GetStr(t, "text");
                        if (!string.IsNullOrWhiteSpace(ts))
                        {
                            if (sbTxt.Length > 0) sbTxt.Append('\n');
                            sbTxt.Append(ts);
                        }
                    }
                }
                rb.Add(new TypedValue((int)LispDataType.Point3d, txtPt));
                rb.Add(new TypedValue((int)LispDataType.Text, sbTxt.ToString()));
                rb.Add(new TypedValue((int)LispDataType.ListEnd));
            }
            return rb;
        }
        catch (System.Exception ex)
        {
            LogDebug("ScA2dReadSceneAnchors", ex);
            return null;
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
        string revStamp = $"{DateTime.UtcNow:yyyyMMddHHmmss}-{++_stepSeq}";

        string tempDir = Path.Combine(Path.GetTempPath(), "CadSetup_ScA2dStep", Guid.NewGuid().ToString("N"));
        try
        {
            Directory.CreateDirectory(tempDir);
            string tempDwg = Path.Combine(tempDir, stem + ".dwg");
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
    // (CadSetup:ScA2dApplyTreePreview blkHandle ((compName visStr opacInt) ...)) -> updatedCount
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScA2dApplyTreePreview")]
    public object ScA2dApplyTreePreview(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return new TypedValue((int)LispDataType.Int32, 0);
        string handle = GetArgString(args, 0);
        if (!TryResolveHandle(doc.Database, handle, out ObjectId blkObjId))
            return new TypedValue((int)LispDataType.Int32, 0);

        // Parse simple rule tuples from remaining args
        var rules = new Dictionary<string, (bool vis, int opac)>(StringComparer.OrdinalIgnoreCase);
        var vals = args.AsArray();
        for (int i = 1; i + 2 < vals.Length; i++)
        {
            if (vals[i].TypeCode == (short)LispDataType.Text &&
                vals[i + 1].TypeCode == (short)LispDataType.Text &&
                (vals[i + 2].TypeCode == (short)LispDataType.Int32 || vals[i + 2].TypeCode == (short)LispDataType.Int16))
            {
                string nm = (vals[i].Value as string ?? "").Trim();
                bool vis = !string.Equals((vals[i + 1].Value as string ?? "ON").Trim(), "OFF", StringComparison.OrdinalIgnoreCase);
                int opac = Math.Clamp(Convert.ToInt32(vals[i + 2].Value), 0, 100);
                if (!string.IsNullOrEmpty(nm)) rules[nm] = (vis, opac);
                i += 2;
            }
        }

        int updated = 0;
        using var tr = doc.Database.TransactionManager.StartTransaction();
        if (tr.GetObject(blkObjId, OpenMode.ForRead, false) is BlockReference rootBr)
        {
            void ApplyBtr(ObjectId btrId)
            {
                if (tr.GetObject(btrId, OpenMode.ForRead, false) is not BlockTableRecord btr) return;
                foreach (ObjectId entId in btr)
                {
                    if (tr.GetObject(entId, OpenMode.ForWrite, false) is BlockReference childBr)
                    {
                        var childBtr = (BlockTableRecord)tr.GetObject(childBr.BlockTableRecord, OpenMode.ForRead);
                        if (rules.TryGetValue(childBtr.Name, out var rule))
                        {
                            childBr.Visible = rule.vis;
                            byte alpha = (byte)Math.Clamp((int)Math.Round(rule.opac * 2.55), 0, 255);
                            childBr.Transparency = new Transparency(alpha);
                            updated++;
                        }
                        ApplyBtr(childBr.BlockTableRecord);
                    }
                }
            }
            ApplyBtr(rootBr.BlockTableRecord);
        }
        tr.Commit();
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

        var top = SplitTopLevelArgs(args);
        if (top.Count < 6) return null;

        string title   = ExtractString(top[0], "SCHEDULE");
        Point3d insPt  = ExtractPoint3d(top[1], Point3d.Origin);
        double txtH    = Math.Max(1.0, ExtractDouble(top[2], 3.5));
        string layName = ExtractString(top[3], "SCA2D-ANNO");
        var headers    = ExtractStringList(top[4]);
        var rows       = ExtractNestedStringLists(top[5]);
        if (headers.Count == 0) return null;

        using var tr = doc.Database.TransactionManager.StartTransaction();
        var bt = (BlockTable)tr.GetObject(doc.Database.BlockTableId, OpenMode.ForRead);
        var ms = (BlockTableRecord)tr.GetObject(bt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

        var tbl = new Table();
        tbl.SetSize(rows.Count + 2, headers.Count);
        tbl.Position = insPt;
        tbl.Layer = layName;
        tbl.Cells[0, 0].TextString = title;
        tbl.Cells[0, 0].TextHeight = txtH * 1.3;
        tbl.Rows[0].Height = txtH * 2.4;

        for (int c = 0; c < headers.Count; c++)
        {
            tbl.Cells[1, c].TextString = headers[c];
            tbl.Cells[1, c].TextHeight = txtH;
            tbl.Columns[c].Width = Math.Max(txtH * 12.0, headers[c].Length * txtH * 1.1);
        }
        tbl.Rows[1].Height = txtH * 2.0;

        for (int r = 0; r < rows.Count; r++)
        {
            tbl.Rows[r + 2].Height = txtH * 1.85;
            for (int c = 0; c < headers.Count && c < rows[r].Count; c++)
            {
                tbl.Cells[r + 2, c].TextString = rows[r][c];
                tbl.Cells[r + 2, c].TextHeight = txtH * 0.9;
            }
        }
        tbl.GenerateLayout();
        ms.AppendEntity(tbl);
        tr.AddNewlyCreatedDBObject(tbl, true);
        string handle = tbl.Handle.ToString();
        tr.Commit();

        return new TypedValue((int)LispDataType.Text, handle);
    }

    // ----------------------------------------------------------------------
    // LISP API 11: Generic Typed XRecord Read / Write (SCA2D_*)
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

        using var tr = doc.Database.TransactionManager.StartTransaction();
        if (tr.GetObject(objId, OpenMode.ForRead, false) is not Entity ent || ent.ExtensionDictionary.IsNull) return null;
        var ext = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead);
        if (!ext.Contains(xrecName)) return null;
        if (tr.GetObject(ext.GetAt(xrecName), OpenMode.ForRead) is not Xrecord xrec || xrec.Data is null) return null;

        var rb = new ResultBuffer();
        foreach (TypedValue tv in xrec.Data)
            rb.Add(new TypedValue((int)LispDataType.Text, tv.Value?.ToString() ?? string.Empty));
        tr.Commit();
        return rb;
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

        using var tr = doc.Database.TransactionManager.StartTransaction();
        if (tr.GetObject(objId, OpenMode.ForWrite, false) is not Entity ent) return null;
        WriteXrecInternal(tr, ent, xrecName, strs);
        tr.Commit();
        return new TypedValue((int)LispDataType.T_atom);
    }

    // ----------------------------------------------------------------------
    // Internal Helpers
    // ----------------------------------------------------------------------
    private static string ImportDatabaseClean(
        Database destDb, Database srcDb, string topBlockName, string targetHandle,
        Point3d insPt, string fullPath, string syncedStr, string revStamp)
    {
        var entityIdsToClone = new ObjectIdCollection();
        var incomingNested   = new HashSet<string>(StringComparer.OrdinalIgnoreCase);
        UnitsValue srcUnits  = srcDb.Insunits;

        // 1. Inspect srcDb ModelSpace: unwrap single matching root BTR or rename colliding inner BTR
        //    to prevent AutoCAD eSelfReference ("Block X references itself").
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

        // 2. Prepare destination top & nested BTRs cleanly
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

        // 3. Deep-clone incoming entities into topBtrId
        var idMap = new IdMapping();
        srcDb.WblockCloneObjects(entityIdsToClone, topBtrId, idMap, DuplicateRecordCloning.Replace, false);

        // 4. Create or update BlockReference and refresh graphics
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
        foreach (ObjectId eid in btr)
        {
            if (!eid.IsErased)
                tr.GetObject(eid, OpenMode.ForWrite).Erase(true);
        }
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
        var data = new ResultBuffer();
        for (int i = 0; i < values.Count; i++)
            data.Add(new TypedValue(1 + (i % 9), values[i] ?? string.Empty));
        var xrec = new Xrecord { Data = data };
        ext.SetAt(name, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
    }

    private static bool RunAcTranslator(string inputFile, string outputDwg, out string error)
    {
        error = string.Empty;
        string? acadExe = Process.GetCurrentProcess().MainModule?.FileName;
        string? acadDir = string.IsNullOrWhiteSpace(acadExe) ? null : Path.GetDirectoryName(acadExe);
        string? translator = string.IsNullOrWhiteSpace(acadDir) ? null : Path.Combine(acadDir, "AcTranslators.exe");
        if (string.IsNullOrWhiteSpace(translator) || !File.Exists(translator))
        {
            error = "Could not locate AcTranslators.exe next to acad.exe.";
            return false;
        }
        var psi = new ProcessStartInfo
        {
            FileName = translator,
            UseShellExecute = false,
            CreateNoWindow = true,
            RedirectStandardError = true,
            RedirectStandardOutput = true
        };
        psi.ArgumentList.Add("-i"); psi.ArgumentList.Add(inputFile);
        psi.ArgumentList.Add("-o"); psi.ArgumentList.Add(outputDwg);
        psi.ArgumentList.Add("-f"); psi.ArgumentList.Add("dwg");
        using var p = Process.Start(psi);
        if (p is null) { error = "Failed launching AcTranslators.exe."; return false; }
        if (!p.WaitForExit(300_000)) { try { p.Kill(); } catch { } error = "AcTranslators.exe timed out."; return false; }
        if (p.ExitCode != 0) { error = $"AcTranslators.exe exited with code {p.ExitCode}."; return false; }
        return true;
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

    private static ResultBuffer MakeErr(string msg) => new ResultBuffer(
        new TypedValue((int)LispDataType.Text, "ERR"),
        new TypedValue((int)LispDataType.Text, msg ?? "Unknown error."));

    private static string GetArgString(ResultBuffer? args, int idx)
    {
        if (args is null) return string.Empty;
        var arr = args.AsArray();
        return idx < arr.Length && arr[idx].TypeCode == (short)LispDataType.Text
            ? (arr[idx].Value as string ?? string.Empty).Trim()
            : string.Empty;
    }

    private static double GetArgDouble(ResultBuffer? args, int idx, double def)
    {
        if (args is null) return def;
        var arr = args.AsArray();
        if (idx >= arr.Length) return def;
        if (arr[idx].TypeCode == (short)LispDataType.Double || arr[idx].TypeCode == (short)LispDataType.Int32 || arr[idx].TypeCode == (short)LispDataType.Int16)
            return Convert.ToDouble(arr[idx].Value, CultureInfo.InvariantCulture);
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
        {
            if (v.ValueKind == JsonValueKind.Number && v.TryGetDouble(out double d)) return d;
            if (v.ValueKind == JsonValueKind.String && double.TryParse(v.GetString(), NumberStyles.Float, CultureInfo.InvariantCulture, out double ds)) return ds;
        }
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
            else
            {
                result.Add(new List<TypedValue> { vals[i] });
                i++;
            }
        }
        return result;
    }

    private static string ExtractString(List<TypedValue> arg, string def) =>
        arg.Count > 0 && arg[0].TypeCode == (short)LispDataType.Text ? (arg[0].Value as string ?? def) : def;

    private static double ExtractDouble(List<TypedValue> arg, double def)
    {
        if (arg.Count == 0) return def;
        short tc = arg[0].TypeCode;
        if (tc == (short)LispDataType.Double || tc == (short)LispDataType.Int32 || tc == (short)LispDataType.Int16)
            return Convert.ToDouble(arg[0].Value, CultureInfo.InvariantCulture);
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
