#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_SolidCraftLink.cs - SolidCraft (.sc / .solidcraft) Live-Link Bridge
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_SolidCraftLink.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API:
//           CadSetup:ScSetCliPath    (cliPathOrEmpty) -> T
//           CadSetup:ScSetScriptPath (scriptPathOrEmpty) -> T
//           CadSetup:ScPickFile      (title initialPathOrDir) -> path or nil
//           CadSetup:ScExport        (scFilePath [scriptPathOrNil])
//             -> ("OK" stepPath jsonPath designHash scVersion matCnt appCnt bomCnt warnCnt)
//             or ("ERR" message)
//           CadSetup:ScReadLink      (blkHandle)
//             -> (sourcePath stepPath jsonPath designHash scVersion syncedStr) or nil
//           CadSetup:ScWriteLink     (blkHandle sourcePath stepPath jsonPath designHash scVersion syncedStr)
//             -> T or nil
//           CadSetup:ScFormatInfo    (jsonPath) -> formatted summary string or nil
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Reflection;
using System.Text;
using System.Text.Json;
using System.Windows.Forms;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(CadSetup.DotNet.SolidCraftLinkCommands))]

namespace CadSetup.DotNet;

internal sealed class ScAcadWindowOwner : IWin32Window
{
    public IntPtr Handle { get; }
    public ScAcadWindowOwner(IntPtr handle) => Handle = handle;
}

public class SolidCraftLinkCommands
{
    private const string ScLinkXrecName = "A2D_SC_LINK";
    private const string ManifestPrefix = "SC_MANIFEST_JSON:";

    private const string SolidCraftFilter =
        "SolidCraft Files (*.sc;*.solidcraft)|*.sc;*.solidcraft|" +
        "All Files (*.*)|*.*";

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[SolidCraftLink DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { /* Intentional: avoid recursive failure if editor is unavailable. */ }
    }

    // ----------------------------------------------------------------------
    // LISP API 1: Configure optional SolidCraft CLI path & Export Script path
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScSetCliPath")]
    public object ScSetCliPath(ResultBuffer? args)
    {
        string val = string.Empty;
        if (args is not null)
        {
            var vals = args.AsArray();
            if (vals.Length >= 1 && vals[0].TypeCode == (short)LispDataType.Text)
                val = (vals[0].Value as string ?? string.Empty).Trim();
        }
        Environment.SetEnvironmentVariable("CADSETUP_SOLIDCRAFT_CLI", string.IsNullOrEmpty(val) ? null : val);
        return new TypedValue((int)LispDataType.T_atom);
    }

    [LispFunction("CadSetup:ScSetScriptPath")]
    public object ScSetScriptPath(ResultBuffer? args)
    {
        string val = string.Empty;
        if (args is not null)
        {
            var vals = args.AsArray();
            if (vals.Length >= 1 && vals[0].TypeCode == (short)LispDataType.Text)
                val = (vals[0].Value as string ?? string.Empty).Trim();
        }
        Environment.SetEnvironmentVariable("CADSETUP_SC_EXPORT_SCRIPT", string.IsNullOrEmpty(val) ? null : val);
        return new TypedValue((int)LispDataType.T_atom);
    }

    // ----------------------------------------------------------------------
    // LISP API 2: Native SolidCraft (.sc / .solidcraft) File Picker
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScPickFile")]
    public object? ScPickFile(ResultBuffer? args)
    {
        string title = "Select SolidCraft File (.sc / .solidcraft)";
        string? initialPathOrDir = null;

        if (args is not null)
        {
            var vals = args.AsArray();
            if (vals.Length >= 1 && vals[0].TypeCode == (short)LispDataType.Text)
            {
                string? t = vals[0].Value as string;
                if (!string.IsNullOrWhiteSpace(t)) title = t;
            }
            if (vals.Length >= 2 && vals[1].TypeCode == (short)LispDataType.Text)
            {
                string? p = vals[1].Value as string;
                if (!string.IsNullOrWhiteSpace(p)) initialPathOrDir = p;
            }
        }

        using var dlg = new OpenFileDialog
        {
            Title = title,
            Filter = SolidCraftFilter,
            FilterIndex = 1,
            CheckFileExists = true,
            CheckPathExists = true,
            Multiselect = false,
            RestoreDirectory = true,
            AutoUpgradeEnabled = true
        };

        ApplyInitialPath(dlg, initialPathOrDir);

        IntPtr hwnd = IntPtr.Zero;
        try { hwnd = CoreApp.MainWindow?.Handle ?? IntPtr.Zero; }
        catch { hwnd = IntPtr.Zero; }

        DialogResult res = hwnd != IntPtr.Zero
            ? dlg.ShowDialog(new ScAcadWindowOwner(hwnd))
            : dlg.ShowDialog();

        if (res != DialogResult.OK || string.IsNullOrWhiteSpace(dlg.FileName))
            return null;

        return new TypedValue((int)LispDataType.Text, dlg.FileName);
    }

    // ----------------------------------------------------------------------
    // LISP API 3: Run Export-SolidCraft.ps1 Headless & Parse Manifest
    // (CadSetup:ScExport scFilePath [scriptPathOrNil])
    //   -> ("OK" stepPath jsonPath designHash scVersion matCnt appCnt bomCnt warnCnt)
    //   or ("ERR" message)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScExport")]
    public ResultBuffer ScExport(ResultBuffer? args)
    {
        if (args is null) return MakeErr("Missing SolidCraft file path.");
        var vals = args.AsArray();
        if (vals.Length < 1 || vals[0].TypeCode != (short)LispDataType.Text)
            return MakeErr("Invalid SolidCraft file path argument.");

        string scPath = (vals[0].Value as string ?? string.Empty).Trim();
        if (string.IsNullOrWhiteSpace(scPath) || !File.Exists(scPath))
            return MakeErr($"SolidCraft file not found: {scPath}");

        string? explicitScript = null;
        if (vals.Length >= 2 && vals[1].TypeCode == (short)LispDataType.Text)
        {
            string? s = vals[1].Value as string;
            if (!string.IsNullOrWhiteSpace(s)) explicitScript = s.Trim();
        }

        string? scriptPath = ResolveExportScriptPath(explicitScript);
        if (scriptPath is null)
            return MakeErr("Could not locate Commands\\13_SolidCraftLink\\Scripts\\Export-SolidCraft.ps1.");

        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        doc?.Editor?.WriteMessage($"\n[SC-LINK] Exporting \"{Path.GetFileName(scPath)}\" via SolidCraft CLI...");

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

        string? cliOverride = Environment.GetEnvironmentVariable("CADSETUP_SOLIDCRAFT_CLI");
        if (!string.IsNullOrWhiteSpace(cliOverride))
        {
            psi.ArgumentList.Add("-SolidCraftCli");
            psi.ArgumentList.Add(cliOverride);
        }

        using var proc = Process.Start(psi);
        if (proc is null)
            return MakeErr("Failed to launch powershell.exe for Export-SolidCraft.ps1.");

        var outTask = proc.StandardOutput.ReadToEndAsync();
        var errTask = proc.StandardError.ReadToEndAsync();

        if (!proc.WaitForExit(610_000))
        {
            try { proc.Kill(entireProcessTree: true); } catch { }
            return MakeErr("Export-SolidCraft.ps1 timed out after 10 minutes.");
        }

        string stdOut = outTask.GetAwaiter().GetResult();
        string stdErr = errTask.GetAwaiter().GetResult();

        string? manifestJson = ExtractManifestLine(stdOut);
        if (string.IsNullOrWhiteSpace(manifestJson))
        {
            string detail = !string.IsNullOrWhiteSpace(stdErr) ? stdErr.Trim() : stdOut.Trim();
            return MakeErr(string.IsNullOrWhiteSpace(detail)
                ? $"Export-SolidCraft.ps1 failed with exit code {proc.ExitCode}."
                : $"Export-SolidCraft.ps1 failed (code {proc.ExitCode}): {detail}");
        }

        try
        {
            using var jdoc = JsonDocument.Parse(manifestJson);
            var root = jdoc.RootElement;
            bool ok = root.TryGetProperty("ok", out var okProp) && okProp.ValueKind == JsonValueKind.True;

            if (!ok)
            {
                string errMsg = GetStr(root, "error");
                if (string.IsNullOrWhiteSpace(errMsg))
                    errMsg = $"SolidCraft export failed (exit code {proc.ExitCode}).";
                return MakeErr(errMsg);
            }

            string stepPath = GetStr(root, "stepPath");
            string jsonPath = GetStr(root, "jsonPath");
            string designHash = GetStr(root, "designHash");
            string scVersion = GetStr(root, "solidCraftVersion");
            int matCnt = GetInt(root, "materialCount");
            int appCnt = GetInt(root, "appearanceCount");
            int bomCnt = GetInt(root, "bomRowCount");
            int warnCnt = GetInt(root, "warningCount");

            if (root.TryGetProperty("warnings", out var warnsEl) && warnsEl.ValueKind == JsonValueKind.Array)
            {
                foreach (var w in warnsEl.EnumerateArray())
                {
                    string wt = w.GetString() ?? string.Empty;
                    if (!string.IsNullOrWhiteSpace(wt))
                        doc?.Editor?.WriteMessage($"\n[SC-LINK WARN] {wt}");
                }
            }

            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, stepPath),
                new TypedValue((int)LispDataType.Text, jsonPath),
                new TypedValue((int)LispDataType.Text, designHash),
                new TypedValue((int)LispDataType.Text, scVersion),
                new TypedValue((int)LispDataType.Int32, matCnt),
                new TypedValue((int)LispDataType.Int32, appCnt),
                new TypedValue((int)LispDataType.Int32, bomCnt),
                new TypedValue((int)LispDataType.Int32, warnCnt));
        }
        catch (System.Exception ex)
        {
            LogDebug("ScExport.ParseManifest", ex);
            return MakeErr($"Failed parsing SolidCraft export manifest: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // LISP API 4: Read / Write A2D_SC_LINK XRecord
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScReadLink")]
    public ResultBuffer? ScReadLink(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var vals = args.AsArray();
        if (vals.Length < 1 || vals[0].TypeCode != (short)LispDataType.Text) return null;
        string? handleStr = vals[0].Value as string;
        if (string.IsNullOrWhiteSpace(handleStr)) return null;

        var db = doc.Database;
        if (!TryResolveHandle(db, handleStr, out ObjectId objId)) return null;

        using var tr = db.TransactionManager.StartTransaction();
        if (tr.GetObject(objId, OpenMode.ForRead, false) is not Entity ent || ent.ExtensionDictionary.IsNull)
            return null;
        if (tr.GetObject(ent.ExtensionDictionary, OpenMode.ForRead) is not DBDictionary extDict)
            return null;
        if (!extDict.Contains(ScLinkXrecName))
            return null;

        var xrecId = extDict.GetAt(ScLinkXrecName);
        if (tr.GetObject(xrecId, OpenMode.ForRead) is not Xrecord xrec || xrec.Data is null)
            return null;

        string source = "", step = "", json = "", hash = "", version = "", synced = "";
        foreach (TypedValue tv in xrec.Data)
        {
            string s = tv.Value as string ?? string.Empty;
            switch (tv.TypeCode)
            {
                case 1: source = s; break;
                case 2: step = s; break;
                case 3: json = s; break;
                case 4: hash = s; break;
                case 5: version = s; break;
                case 6: synced = s; break;
            }
        }
        tr.Commit();

        if (string.IsNullOrWhiteSpace(source)) return null;
        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, source),
            new TypedValue((int)LispDataType.Text, step),
            new TypedValue((int)LispDataType.Text, json),
            new TypedValue((int)LispDataType.Text, hash),
            new TypedValue((int)LispDataType.Text, version),
            new TypedValue((int)LispDataType.Text, synced));
    }

    [LispFunction("CadSetup:ScWriteLink")]
    public object? ScWriteLink(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null || args is null) return null;

        var vals = args.AsArray();
        if (vals.Length < 7) return null;

        string handleStr = vals[0].Value as string ?? string.Empty;
        if (!TryResolveHandle(doc.Database, handleStr, out ObjectId objId)) return null;

        string source = vals[1].Value as string ?? string.Empty;
        string step = vals[2].Value as string ?? string.Empty;
        string json = vals[3].Value as string ?? string.Empty;
        string hash = vals[4].Value as string ?? string.Empty;
        string version = vals[5].Value as string ?? string.Empty;
        string synced = vals[6].Value as string ?? string.Empty;

        using var tr = doc.Database.TransactionManager.StartTransaction();
        if (tr.GetObject(objId, OpenMode.ForWrite, false) is not Entity ent) return null;

        if (ent.ExtensionDictionary.IsNull) ent.CreateExtensionDictionary();
        var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
        if (extDict.Contains(ScLinkXrecName))
        {
            ObjectId oldId = extDict.GetAt(ScLinkXrecName);
            extDict.Remove(ScLinkXrecName);
            if (!oldId.IsNull && !oldId.IsErased)
                tr.GetObject(oldId, OpenMode.ForWrite).Erase(true);
        }

        var xrec = new Xrecord
        {
            Data = new ResultBuffer(
                new TypedValue(1, source),
                new TypedValue(2, step),
                new TypedValue(3, json),
                new TypedValue(4, hash),
                new TypedValue(5, version),
                new TypedValue(6, synced))
        };
        extDict.SetAt(ScLinkXrecName, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
        tr.Commit();

        return new TypedValue((int)LispDataType.T_atom);
    }

    // ----------------------------------------------------------------------
    // LISP API 5: Format Rich SC-INFO Report from <model>.sc.json
    // (CadSetup:ScFormatInfo jsonPath) -> string or nil
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:ScFormatInfo")]
    public object? ScFormatInfo(ResultBuffer? args)
    {
        if (args is null) return null;
        var vals = args.AsArray();
        if (vals.Length < 1 || vals[0].TypeCode != (short)LispDataType.Text) return null;

        string jsonPath = (vals[0].Value as string ?? string.Empty).Trim();
        if (string.IsNullOrWhiteSpace(jsonPath) || !File.Exists(jsonPath)) return null;

        try
        {
            string raw = File.ReadAllText(jsonPath, Encoding.UTF8);
            using var jdoc = JsonDocument.Parse(raw);
            var root = jdoc.RootElement;

            var sb = new StringBuilder();
            sb.AppendLine("============================================================================");
            sb.AppendLine(" SOLIDCRAFT LIVE-LINK METADATA REPORT (SC-INFO)");
            sb.AppendLine("============================================================================");

            if (root.TryGetProperty("source", out var src))
            {
                sb.AppendLine($" Source   : {GetStr(src, "path")}");
                long sz = GetLong(src, "sizeBytes");
                sb.AppendLine($" Modified : {GetStr(src, "mtimeUtc")}  ({sz:N0} bytes)");
            }
            if (root.TryGetProperty("solidCraftCli", out var cli))
            {
                string ver = GetStr(cli, "version");
                if (!string.IsNullOrWhiteSpace(ver))
                    sb.AppendLine($" SolidCraft: v{ver}");
            }
            if (root.TryGetProperty("stepExport", out var stp))
            {
                sb.AppendLine($" STEP     : {GetStr(stp, "path")}  ({GetLong(stp, "bytes"):N0} bytes)");
                string hash = GetStr(stp, "designHash");
                if (!string.IsNullOrWhiteSpace(hash))
                    sb.AppendLine($" Hash     : {(hash.Length > 16 ? hash.Substring(0, 16) : hash)}");
            }
            sb.AppendLine($" JSON     : {jsonPath}");
            sb.AppendLine($" Exported : {GetStr(root, "exportedAt")}");

            if (root.TryGetProperty("warnings", out var warns) && warns.ValueKind == JsonValueKind.Array && warns.GetArrayLength() > 0)
            {
                sb.AppendLine($"\n--- WARNINGS ({warns.GetArrayLength()}) ---");
                foreach (var w in warns.EnumerateArray())
                    sb.AppendLine($"  ! {w.GetString()}");
            }

            if (root.TryGetProperty("data", out var data) && data.ValueKind == JsonValueKind.Object)
            {
                FormatDocumentMetadata(sb, data);
                FormatAppearances(sb, data);
                FormatMaterials(sb, data);
                FormatBom(sb, data);
                FormatParameters(sb, data);
                FormatSavedItems(sb, data);
            }

            sb.AppendLine("============================================================================");
            return new TypedValue((int)LispDataType.Text, sb.ToString());
        }
        catch (System.Exception ex)
        {
            LogDebug("ScFormatInfo", ex);
            return new TypedValue((int)LispDataType.Text, $"[SC-INFO ERR] Could not read JSON: {ex.Message}");
        }
    }

    // ----------------------------------------------------------------------
    // Report Section Formatters
    // ----------------------------------------------------------------------
    private static void FormatDocumentMetadata(StringBuilder sb, JsonElement data)
    {
        if (!data.TryGetProperty("document_metadata", out var dm) || dm.ValueKind != JsonValueKind.Object)
            return;

        var lines = new List<string>();
        if (dm.TryGetProperty("properties", out var props) && props.ValueKind == JsonValueKind.Object)
        {
            foreach (var p in props.EnumerateObject())
            {
                if (p.Value.ValueKind == JsonValueKind.String)
                {
                    string v = p.Value.GetString() ?? string.Empty;
                    if (!string.IsNullOrWhiteSpace(v))
                        lines.Add($"  {p.Name,-18}: {v}");
                }
            }
        }
        if (lines.Count > 0)
        {
            sb.AppendLine("\n--- DOCUMENT PROPERTIES ---");
            foreach (var ln in lines) sb.AppendLine(ln);
        }
    }

    private static void FormatAppearances(StringBuilder sb, JsonElement data)
    {
        if (!data.TryGetProperty("appearances", out var app) || app.ValueKind != JsonValueKind.Object)
            return;
        if (!app.TryGetProperty("in_design", out var inDes) || inDes.ValueKind != JsonValueKind.Array)
            return;

        sb.AppendLine($"\n--- ACTIVE APPEARANCES / COLORS ({inDes.GetArrayLength()}) ---");
        int idx = 0;
        foreach (var item in inDes.EnumerateArray())
        {
            idx++;
            string name = GetStr(item, "name");
            if (string.IsNullOrWhiteSpace(name)) name = GetStr(item, "id");
            string colorStr = FormatAppearanceColor(item);
            string sources = JoinStringArray(item, "sources");
            int bCnt = CountArrayProp(item, "bodies") + CountArrayProp(item, "material_bodies") + CountArrayProp(item, "imported_bodies");
            int cCnt = CountArrayProp(item, "components");
            sb.AppendLine($"  {idx,2}. {name,-26} {colorStr,-22} [bodies:{bCnt}, comps:{cCnt}]" +
                          (string.IsNullOrWhiteSpace(sources) ? "" : $" ({sources})"));
        }
    }

    private static void FormatMaterials(StringBuilder sb, JsonElement data)
    {
        if (!data.TryGetProperty("materials", out var mat) || mat.ValueKind != JsonValueKind.Object)
            return;
        if (!mat.TryGetProperty("materials", out var list) || list.ValueKind != JsonValueKind.Array)
            return;

        var custom = new List<string>();
        int total = list.GetArrayLength();
        foreach (var item in list.EnumerateArray())
        {
            bool isUser = item.TryGetProperty("user", out var u) && u.ValueKind == JsonValueKind.True;
            if (isUser)
            {
                string nm = GetStr(item, "name");
                string dens = item.TryGetProperty("density_g_cm3", out var d) && d.ValueKind == JsonValueKind.Number
                    ? $" ({d.GetDouble().ToString("0.###", CultureInfo.InvariantCulture)} g/cm3)"
                    : "";
                custom.Add($"  * {nm}{dens}");
            }
        }
        sb.AppendLine($"\n--- MATERIALS CATALOG ({total} available, {custom.Count} custom/design-owned) ---");
        foreach (var ln in custom) sb.AppendLine(ln);
    }

    private static void FormatBom(StringBuilder sb, JsonElement data)
    {
        if (!data.TryGetProperty("bom", out var bom) || bom.ValueKind != JsonValueKind.Object)
            return;
        if (!bom.TryGetProperty("rows", out var rows) || rows.ValueKind != JsonValueKind.Array)
            return;

        sb.AppendLine($"\n--- ASSEMBLY BOM ({rows.GetArrayLength()} row(s)) ---");
        foreach (var r in rows.EnumerateArray())
        {
            string itemNo = GetStr(r, "item");
            string defName = GetStr(r, "definition");
            string pn = GetStr(r, "part_number");
            string desc = GetStr(r, "description");
            string mat = GetStr(r, "material");
            string fin = GetStr(r, "finish");
            int cnt = GetInt(r, "count");

            string label = !string.IsNullOrWhiteSpace(pn) ? $"{pn} ({defName})" : defName;
            sb.Append($"  [{itemNo}] x{cnt}  {label}");
            if (!string.IsNullOrWhiteSpace(mat)) sb.Append($"  | Mat: {mat}");
            if (!string.IsNullOrWhiteSpace(fin)) sb.Append($"  | Finish: {fin}");
            if (!string.IsNullOrWhiteSpace(desc)) sb.Append($"  | {desc}");
            sb.AppendLine();
        }
    }

    private static void FormatParameters(StringBuilder sb, JsonElement data)
    {
        if (!data.TryGetProperty("parameters", out var prm) || prm.ValueKind != JsonValueKind.Object)
            return;
        if (!prm.TryGetProperty("parameters", out var list) || list.ValueKind != JsonValueKind.Array)
            return;

        var userParams = new List<string>();
        int total = list.GetArrayLength();
        foreach (var p in list.EnumerateArray())
        {
            string src = GetStr(p, "source");
            if (string.Equals(src, "user", StringComparison.OrdinalIgnoreCase) || total <= 25)
            {
                string nm = GetStr(p, "name");
                string expr = GetStr(p, "expression");
                string unit = GetStr(p, "unit");
                string disp = p.TryGetProperty("display_value", out var dv) ? dv.ToString() : "";
                userParams.Add($"  {nm,-20} = {expr,-18} -> {disp} {unit}".TrimEnd());
            }
        }
        sb.AppendLine($"\n--- PARAMETERS ({total} total, showing {userParams.Count}) ---");
        foreach (var ln in userParams) sb.AppendLine(ln);
    }

    private static void FormatSavedItems(StringBuilder sb, JsonElement data)
    {
        int secCnt = GetNestedArrayLen(data, "sections", "sections");
        int viewCnt = GetNestedArrayLen(data, "views", "views");
        int noteCnt = GetNestedArrayLen(data, "notes", "notes");
        int compCnt = GetNestedArrayLen(data, "components", "components");

        sb.AppendLine($"\n--- STRUCTURE & SAVED ITEMS ---");
        sb.AppendLine($"  Components: {compCnt}  |  Saved Sections: {secCnt}  |  Saved Views: {viewCnt}  |  3D Notes: {noteCnt}");
    }

    private static string FormatAppearanceColor(JsonElement item)
    {
        JsonElement look = item;
        if (item.TryGetProperty("look", out var lk) && lk.ValueKind == JsonValueKind.Object)
            look = lk;
        else if (item.TryGetProperty("appearance", out var ap) && ap.ValueKind == JsonValueKind.Object)
            look = ap;

        string hex = GetStr(look, "color");
        if (string.IsNullOrWhiteSpace(hex)) hex = GetStr(look, "hex");
        if (string.IsNullOrWhiteSpace(hex) && look.TryGetProperty("rgb", out var rgbEl) && rgbEl.ValueKind == JsonValueKind.Array && rgbEl.GetArrayLength() >= 3)
        {
            var arr = new List<double>();
            foreach (var v in rgbEl.EnumerateArray())
                if (v.ValueKind == JsonValueKind.Number) arr.Add(v.GetDouble());
            if (arr.Count >= 3)
            {
                bool unitRange = arr[0] <= 1.0 && arr[1] <= 1.0 && arr[2] <= 1.0;
                int r = (int)Math.Round(unitRange ? arr[0] * 255.0 : arr[0]);
                int g = (int)Math.Round(unitRange ? arr[1] * 255.0 : arr[1]);
                int b = (int)Math.Round(unitRange ? arr[2] * 255.0 : arr[2]);
                hex = $"RGB({r},{g},{b})";
            }
        }
        if (look.TryGetProperty("opacity", out var op) && op.ValueKind == JsonValueKind.Number)
        {
            double ov = op.GetDouble();
            if (ov < 0.999)
                hex = $"{hex} op:{ov.ToString("0.##", CultureInfo.InvariantCulture)}".Trim();
        }
        return hex;
    }

    // ----------------------------------------------------------------------
    // Helpers
    // ----------------------------------------------------------------------
    private static string? ResolveExportScriptPath(string? explicitScript)
    {
        if (!string.IsNullOrWhiteSpace(explicitScript) && File.Exists(explicitScript))
            return Path.GetFullPath(explicitScript);

        string? envScript = Environment.GetEnvironmentVariable("CADSETUP_SC_EXPORT_SCRIPT");
        if (!string.IsNullOrWhiteSpace(envScript) && File.Exists(envScript))
            return Path.GetFullPath(envScript);

        string? envRoot = Environment.GetEnvironmentVariable("CADSETUP_ROOT");
        if (!string.IsNullOrWhiteSpace(envRoot))
        {
            string cand = Path.Combine(envRoot, "Commands", "13_SolidCraftLink", "Scripts", "Export-SolidCraft.ps1");
            if (File.Exists(cand)) return cand;
        }

        try
        {
            string? asmPath = Assembly.GetExecutingAssembly().Location;
            string? dir = string.IsNullOrWhiteSpace(asmPath) ? null : Path.GetDirectoryName(asmPath);
            for (int depth = 0; depth < 8 && !string.IsNullOrWhiteSpace(dir); depth++)
            {
                string cand = Path.Combine(dir, "Commands", "13_SolidCraftLink", "Scripts", "Export-SolidCraft.ps1");
                if (File.Exists(cand)) return cand;
                dir = Directory.GetParent(dir)?.FullName;
            }
        }
        catch (System.Exception ex) { LogDebug("ResolveExportScriptPath", ex); }

        return null;
    }

    private static string? ExtractManifestLine(string stdOut)
    {
        if (string.IsNullOrWhiteSpace(stdOut)) return null;
        using var reader = new StringReader(stdOut);
        string? line;
        string? found = null;
        while ((line = reader.ReadLine()) is not null)
        {
            if (line.StartsWith(ManifestPrefix, StringComparison.Ordinal))
                found = line.Substring(ManifestPrefix.Length).Trim();
        }
        return found;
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
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v) && v.ValueKind == JsonValueKind.Number)
        {
            if (v.TryGetInt32(out int n)) return n;
        }
        return 0;
    }

    private static long GetLong(JsonElement el, string prop)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v) && v.ValueKind == JsonValueKind.Number)
        {
            if (v.TryGetInt64(out long n)) return n;
        }
        return 0;
    }

    private static int CountArrayProp(JsonElement el, string prop)
    {
        if (el.ValueKind == JsonValueKind.Object && el.TryGetProperty(prop, out var v) && v.ValueKind == JsonValueKind.Array)
            return v.GetArrayLength();
        return 0;
    }

    private static int GetNestedArrayLen(JsonElement data, string outerProp, string innerProp)
    {
        if (data.TryGetProperty(outerProp, out var outer) && outer.ValueKind == JsonValueKind.Object &&
            outer.TryGetProperty(innerProp, out var inner) && inner.ValueKind == JsonValueKind.Array)
            return inner.GetArrayLength();
        return 0;
    }

    private static string JoinStringArray(JsonElement el, string prop)
    {
        if (el.ValueKind != JsonValueKind.Object || !el.TryGetProperty(prop, out var arr) || arr.ValueKind != JsonValueKind.Array)
            return string.Empty;
        var list = new List<string>();
        foreach (var v in arr.EnumerateArray())
        {
            string? s = v.GetString();
            if (!string.IsNullOrWhiteSpace(s)) list.Add(s);
        }
        return string.Join(", ", list);
    }

    private static void ApplyInitialPath(OpenFileDialog dlg, string? initialPathOrDir)
    {
        if (!string.IsNullOrWhiteSpace(initialPathOrDir))
        {
            try
            {
                if (File.Exists(initialPathOrDir))
                {
                    string? dir = Path.GetDirectoryName(initialPathOrDir);
                    if (!string.IsNullOrWhiteSpace(dir) && Directory.Exists(dir))
                        dlg.InitialDirectory = dir;
                    dlg.FileName = Path.GetFileName(initialPathOrDir);
                    return;
                }
                if (Directory.Exists(initialPathOrDir))
                {
                    dlg.InitialDirectory = initialPathOrDir;
                    return;
                }
            }
            catch (System.Exception ex) { LogDebug("ApplyInitialPath", ex); }
        }

        try
        {
            var doc = CoreApp.DocumentManager.MdiActiveDocument;
            bool isTitled = Convert.ToInt32(CoreApp.GetSystemVariable("DWGTITLED")) != 0;
            if (doc is not null && isTitled && !string.IsNullOrWhiteSpace(doc.Name))
            {
                string? dwgDir = Path.GetDirectoryName(doc.Name);
                if (!string.IsNullOrWhiteSpace(dwgDir) && Directory.Exists(dwgDir))
                {
                    dlg.InitialDirectory = dwgDir;
                    return;
                }
            }
        }
        catch (System.Exception ex) { LogDebug("ApplyInitialPath.FromDwg", ex); }

        string docs = Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments);
        if (Directory.Exists(docs)) dlg.InitialDirectory = docs;
    }

    private static bool TryResolveHandle(Database db, string handleStr, out ObjectId objId)
    {
        objId = ObjectId.Null;
        try
        {
            long val = Convert.ToInt64(handleStr.Trim(), 16);
            var h = new Handle(val);
            return db.TryGetObjectId(h, out objId) && !objId.IsNull && !objId.IsErased;
        }
        catch (System.Exception ex)
        {
            LogDebug("TryResolveHandle", ex);
            return false;
        }
    }

    private static ResultBuffer MakeErr(string message) =>
        new(
            new TypedValue((int)LispDataType.Text, "ERR"),
            new TypedValue((int)LispDataType.Text, message));
}
