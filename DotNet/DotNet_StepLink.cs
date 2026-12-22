#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
#:property UseWindowsForms=true
// ==========================================================================
// DotNet_StepLink.cs - Synchronous Live-Linked STEP / 3D CAD Import Engine
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_StepLink.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API:
//           CadSetup:StepPickFile        (title initialPathOrDir) -> path or nil
//           CadSetup:StepImportOrReplace (filePath targetHandleOrNil insPtOrNil)
//             -> ("OK" handle topBlkName fileName syncedStr revStamp nestedCount)
//             or ("ERR" message)
//           CadSetup:StepReadLink        (blkHandle)
//             -> (filePath fileName topBlkName syncedStr revStamp mtimeIso) or nil
//           CadSetup:StepFileExists      (filePath) -> T or nil
// ==========================================================================

using System;
using System.Collections.Generic;
using System.Diagnostics;
using System.Globalization;
using System.IO;
using System.Linq;
using System.Reflection;
using System.Text;
using System.Text.Json;
using System.Windows.Forms;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(CadSetup.DotNet.StepLinkCommands))]

namespace CadSetup.DotNet;

internal sealed class AcadWindowOwner : IWin32Window
{
    public IntPtr Handle { get; }
    public AcadWindowOwner(IntPtr handle) => Handle = handle;
}

public class StepLinkCommands
{
    private const string StepLinkXrecName = "A2D_STEP_LINK";
    private const string ScLinkXrecName = "A2D_SC_LINK";
    private const string ScManifestPrefix = "SC_MANIFEST_JSON:";
    private static int _importSequence;

    private static void LogDebug(string context, System.Exception ex)
    {
        if (!string.Equals(Environment.GetEnvironmentVariable("CADSETUP_DEBUG"), "1", StringComparison.Ordinal))
            return;
        try
        {
            CoreApp.DocumentManager.MdiActiveDocument?.Editor?.WriteMessage(
                $"\n[StepLink DEBUG] {context}: {ex.GetType().Name}: {ex.Message}");
        }
        catch { /* Intentional: avoid recursive failure if editor is unavailable. */ }
    }

    private const string DefaultCadFilter =
        "SolidCraft & STEP (*.sc;*.solidcraft;*.stp;*.step)|*.sc;*.solidcraft;*.stp;*.step|" +
        "SolidCraft Files (*.sc;*.solidcraft)|*.sc;*.solidcraft|" +
        "STEP Files (*.stp;*.step)|*.stp;*.step|" +
        "All Supported 3D CAD (*.sc;*.solidcraft;*.stp;*.step;*.iges;*.igs;*.sat;*.sldprt;*.sldasm;*.ipt;*.iam)|" +
        "*.sc;*.solidcraft;*.stp;*.step;*.iges;*.igs;*.sat;*.sldprt;*.sldasm;*.ipt;*.iam|" +
        "IGES Files (*.igs;*.iges)|*.igs;*.iges|" +
        "ACIS SAT Files (*.sat)|*.sat|" +
        "SolidWorks Files (*.sldprt;*.sldasm)|*.sldprt;*.sldasm|" +
        "Inventor Files (*.ipt;*.iam)|*.ipt;*.iam|" +
        "All Files (*.*)|*.*";

    // ----------------------------------------------------------------------
    // LISP API 1: Native Windows / AutoCAD File Picker with Format Dropdown
    // (CadSetup:StepPickFile title initialPathOrDir) -> bare string path or nil
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:StepPickFile")]
    public object? StepPickFile(ResultBuffer? args)
    {
        string title = "Select STEP / 3D CAD File";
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
            Filter = DefaultCadFilter,
            FilterIndex = 1,
            CheckFileExists = true,
            CheckPathExists = true,
            Multiselect = false,
            RestoreDirectory = true,
            AutoUpgradeEnabled = true
        };

        ApplyInitialPath(dlg, initialPathOrDir);

        DialogResult res;
        IntPtr hwnd = IntPtr.Zero;
        try
        {
            hwnd = CoreApp.MainWindow?.Handle ?? IntPtr.Zero;
        }
        catch
        {
            hwnd = IntPtr.Zero;
        }

        res = hwnd != IntPtr.Zero
            ? dlg.ShowDialog(new AcadWindowOwner(hwnd))
            : dlg.ShowDialog();

        if (res != DialogResult.OK || string.IsNullOrWhiteSpace(dlg.FileName))
            return null;

        return new TypedValue((int)LispDataType.Text, dlg.FileName);
    }

    // ----------------------------------------------------------------------
    // LISP API 2: Check file existence safely across UNC / long paths
    // (CadSetup:StepFileExists filePath) -> T or nil
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:StepFileExists")]
    public object? StepFileExists(ResultBuffer? args)
    {
        if (args is null) return null;
        var vals = args.AsArray();
        if (vals.Length < 1 || vals[0].TypeCode != (short)LispDataType.Text) return null;
        string? path = vals[0].Value as string;
        if (string.IsNullOrWhiteSpace(path) || !File.Exists(path)) return null;
        return new TypedValue((int)LispDataType.T_atom);
    }

    // ----------------------------------------------------------------------
    // LISP API 3: Read A2D_STEP_LINK XRecord from a BlockReference handle
    // (CadSetup:StepReadLink blkHandle)
    //   -> (filePath fileName topBlkName syncedStr revStamp mtimeIso) or nil
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:StepReadLink")]
    public ResultBuffer? StepReadLink(ResultBuffer? args)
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

        if (!extDict.Contains(StepLinkXrecName))
            return null;

        var xrecId = extDict.GetAt(StepLinkXrecName);
        if (tr.GetObject(xrecId, OpenMode.ForRead) is not Xrecord xrec || xrec.Data is null)
            return null;

        string path = "", fileName = "", topBlk = "", synced = "", revStamp = "", mtimeIso = "";
        foreach (TypedValue tv in xrec.Data)
        {
            string s = tv.Value as string ?? string.Empty;
            switch (tv.TypeCode)
            {
                case 1: path = s; break;
                case 2: fileName = s; break;
                case 3: topBlk = s; break;
                case 4: synced = s; break;
                case 5: revStamp = s; break;
                case 6: mtimeIso = s; break;
            }
        }

        tr.Commit();
        if (string.IsNullOrWhiteSpace(path)) return null;

        return new ResultBuffer(
            new TypedValue((int)LispDataType.Text, path),
            new TypedValue((int)LispDataType.Text, fileName),
            new TypedValue((int)LispDataType.Text, topBlk),
            new TypedValue((int)LispDataType.Text, synced),
            new TypedValue((int)LispDataType.Text, revStamp),
            new TypedValue((int)LispDataType.Text, mtimeIso));
    }

    // ----------------------------------------------------------------------
    // LISP API 4: Synchronous STEP/3D Translate + Drawing-Wide Block Replace
    // (CadSetup:StepImportOrReplace filePath targetHandleOrNil insPtOrNil)
    //   -> ("OK" blkHandle topBlkName fileName syncedStr revStamp nestedCount)
    //   or ("ERR" message)
    // ----------------------------------------------------------------------
    [LispFunction("CadSetup:StepImportOrReplace")]
    public ResultBuffer StepImportOrReplace(ResultBuffer? args)
    {
        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return MakeErr("No active AutoCAD document.");

        if (args is null) return MakeErr("Missing arguments.");
        var vals = args.AsArray();
        if (vals.Length < 1 || vals[0].TypeCode != (short)LispDataType.Text)
            return MakeErr("Invalid STEP file path argument.");

        string filePath = vals[0].Value as string ?? string.Empty;
        if (string.IsNullOrWhiteSpace(filePath) || !File.Exists(filePath))
            return MakeErr($"File not found: {filePath}");

        string? targetHandle = null;
        if (vals.Length >= 2 && vals[1].TypeCode == (short)LispDataType.Text)
        {
            string? h = vals[1].Value as string;
            if (!string.IsNullOrWhiteSpace(h)) targetHandle = h.Trim();
        }

        Point3d insPt = Point3d.Origin;
        if (vals.Length >= 3)
        {
            if (vals[2].TypeCode == (short)LispDataType.Point3d && vals[2].Value is Point3d p3)
                insPt = p3;
            else if (vals[2].TypeCode == (short)LispDataType.Point2d && vals[2].Value is Point2d p2)
                insPt = new Point3d(p2.X, p2.Y, 0.0);
        }

        string fullPath = Path.GetFullPath(filePath);
        string fileName = Path.GetFileName(fullPath);
        string fileStem = Path.GetFileNameWithoutExtension(fullPath);
        string topBlockName = SanitizeBlockName(fileStem);

        var fi = new FileInfo(fullPath);
        string mtimeIso = fi.LastWriteTimeUtc.ToString("yyyyMMddHHmmssfff", CultureInfo.InvariantCulture);
        string syncedStr = DateTime.Now.ToString("yyyy-MM-dd HH:mm", CultureInfo.InvariantCulture);
        int seq = ++_importSequence;
        string revStamp = $"{mtimeIso}-{fi.Length}-{seq}";

        string tempDir = Path.Combine(
            Path.GetTempPath(),
            "CadSetup_StepLink",
            Guid.NewGuid().ToString("N"));

        bool isSolidCraft = IsSolidCraftFile(fullPath);
        string translateInputPath = fullPath;
        ScExportMeta? scMeta = null;

        try
        {
            if (isSolidCraft)
            {
                doc.Editor.WriteMessage($"\n[A2S-SC] Exporting \"{fileName}\" via headless SolidCraft CLI...");
                if (!RunSolidCraftExport(fullPath, doc, out scMeta, out string scErr) || scMeta is null)
                    return MakeErr(scErr);

                translateInputPath = scMeta.StepPath;
                doc.Editor.WriteMessage(
                    $"\n[A2S-SC] Sidecars ready: \"{Path.GetFileName(scMeta.StepPath)}\" & \"{Path.GetFileName(scMeta.JsonPath)}\" " +
                    $"({scMeta.MaterialCount} mat, {scMeta.AppearanceCount} app, {scMeta.BomRowCount} BOM)" +
                    (scMeta.WarningCount > 0 ? $" [{scMeta.WarningCount} warning(s)]" : string.Empty));
            }

            Directory.CreateDirectory(tempDir);
            string tempDwg = Path.Combine(tempDir, topBlockName + ".dwg");

            doc.Editor.WriteMessage($"\n[A2S-STEP] Translating \"{Path.GetFileName(translateInputPath)}\"...");

            if (!TranslateCadToDwg(translateInputPath, tempDwg, out string translateErr))
                return MakeErr(translateErr);

            if (!File.Exists(tempDwg) || new FileInfo(tempDwg).Length == 0)
                return MakeErr("Translator finished without producing a DWG file.");

            var destDb = doc.Database;
            string resultHandle;
            int nestedReplaced;

            using (var sourceDb = new Database(false, true))
            {
                sourceDb.ReadDwgFile(tempDwg, FileOpenMode.OpenForReadAndAllShare, true, string.Empty);
                sourceDb.CloseInput(true);

                (resultHandle, nestedReplaced) = ImportDatabaseIntoActive(
                    destDb,
                    sourceDb,
                    topBlockName,
                    targetHandle,
                    insPt,
                    fullPath,
                    fileName,
                    syncedStr,
                    revStamp,
                    mtimeIso,
                    scMeta);
            }

            return new ResultBuffer(
                new TypedValue((int)LispDataType.Text, "OK"),
                new TypedValue((int)LispDataType.Text, resultHandle),
                new TypedValue((int)LispDataType.Text, topBlockName),
                new TypedValue((int)LispDataType.Text, fileName),
                new TypedValue((int)LispDataType.Text, syncedStr),
                new TypedValue((int)LispDataType.Text, revStamp),
                new TypedValue((int)LispDataType.Int32, nestedReplaced));
        }
        catch (System.Exception ex)
        {
            return MakeErr(ex.Message);
        }
        finally
        {
            TryDeleteDirectory(tempDir);
        }
    }

    // ----------------------------------------------------------------------
    // Core Import & Drawing-Wide Top + Nested Block Redefinition Engine
    // ----------------------------------------------------------------------
    private static (string blkHandle, int nestedReplaced) ImportDatabaseIntoActive(
        Database destDb,
        Database sourceDb,
        string topBlockName,
        string? targetHandle,
        Point3d insPt,
        string fullPath,
        string fileName,
        string syncedStr,
        string revStamp,
        string mtimeIso,
        ScExportMeta? scMeta)
    {
        // 1. Inspect sourceDb: decide direct-unpack vs wrapper, prevent self-reference,
        //    and collect every non-layout nested BlockTableRecord name in sourceDb.
        ObjectIdCollection entityIdsToClone = new();
        HashSet<string> incomingBlockNames = new(StringComparer.OrdinalIgnoreCase);
        UnitsValue sourceUnits = sourceDb.Insunits;

        using (var srcTr = sourceDb.TransactionManager.StartTransaction())
        {
            var srcBt = (BlockTable)srcTr.GetObject(sourceDb.BlockTableId, OpenMode.ForRead);
            var srcMs = (BlockTableRecord)srcTr.GetObject(srcBt[BlockTableRecord.ModelSpace], OpenMode.ForRead);

            var msIds = new List<ObjectId>();
            foreach (ObjectId id in srcMs)
            {
                if (!id.IsErased) msIds.Add(id);
            }

            if (msIds.Count == 0)
                throw new InvalidOperationException("Translated STEP file contains no Model Space geometry.");

            bool directSingleMatch = false;
            ObjectId directSingleBtrId = ObjectId.Null;

            if (msIds.Count == 1 &&
                srcTr.GetObject(msIds[0], OpenMode.ForRead) is BlockReference singleRef)
            {
                var refBtr = (BlockTableRecord)srcTr.GetObject(singleRef.BlockTableRecord, OpenMode.ForRead);
                if (string.Equals(refBtr.Name, topBlockName, StringComparison.OrdinalIgnoreCase) &&
                    IsIdentityTransform(singleRef))
                {
                    directSingleMatch = true;
                    directSingleBtrId = refBtr.ObjectId;
                }
            }

            if (directSingleMatch)
            {
                // Unpack the single matching root BTR directly into destDb's topBlockName
                var rootBtr = (BlockTableRecord)srcTr.GetObject(directSingleBtrId, OpenMode.ForRead);
                foreach (ObjectId id in rootBtr)
                {
                    if (!id.IsErased) entityIdsToClone.Add(id);
                }

                // Collect every OTHER non-layout BTR in sourceDb as nested blocks
                foreach (ObjectId btrId in srcBt)
                {
                    if (btrId == directSingleBtrId) continue;
                    var btr = (BlockTableRecord)srcTr.GetObject(btrId, OpenMode.ForRead);
                    if (btr.IsLayout || btr.IsAnonymous || btr.IsFromExternalReference) continue;
                    incomingBlockNames.Add(btr.Name);
                }
            }
            else
            {
                // Wrapper mode: ensure no inner BTR in sourceDb collides with topBlockName
                // (prevents circular block reference when topBlockName wraps ModelSpace)
                if (srcBt.Has(topBlockName))
                {
                    ObjectId collideId = srcBt[topBlockName];
                    var collideBtr = (BlockTableRecord)srcTr.GetObject(collideId, OpenMode.ForWrite);
                    if (!collideBtr.IsLayout)
                    {
                        string safeInnerName = MakeUniqueNameInBlockTable(srcBt, topBlockName + "_Part");
                        collideBtr.Name = safeInnerName;
                    }
                }

                foreach (ObjectId id in msIds)
                    entityIdsToClone.Add(id);

                foreach (ObjectId btrId in srcBt)
                {
                    var btr = (BlockTableRecord)srcTr.GetObject(btrId, OpenMode.ForRead);
                    if (btr.IsLayout || btr.IsAnonymous || btr.IsFromExternalReference) continue;
                    incomingBlockNames.Add(btr.Name);
                }
            }

            srcTr.Commit();
        }

        if (entityIdsToClone.Count == 0)
            throw new InvalidOperationException("Translated STEP root block contains no geometry.");

        // 2. Prepare destination BlockTableRecords:
        //    - Clear existing topBlockName BTR (or create it).
        //    - Clear any existing nested BTRs in destDb whose name matches an incoming
        //      nested BTR so drawing-wide replacement is guaranteed 100% clean with zero
        //      leftover entities from old revisions!
        ObjectId topBtrId;
        var clearedNestedIds = new HashSet<ObjectId>();

        using (var tr = destDb.TransactionManager.StartTransaction())
        {
            var destBt = (BlockTable)tr.GetObject(destDb.BlockTableId, OpenMode.ForWrite);

            if (destBt.Has(topBlockName))
            {
                topBtrId = destBt[topBlockName];
                var topBtr = (BlockTableRecord)tr.GetObject(topBtrId, OpenMode.ForWrite);
                EraseAllBlockEntities(tr, topBtr);
                topBtr.Units = sourceUnits;
            }
            else
            {
                var newTopBtr = new BlockTableRecord
                {
                    Name = topBlockName,
                    Origin = Point3d.Origin,
                    Units = sourceUnits
                };
                topBtrId = destBt.Add(newTopBtr);
                tr.AddNewlyCreatedDBObject(newTopBtr, true);
            }

            foreach (string nestedName in incomingBlockNames)
            {
                if (destBt.Has(nestedName))
                {
                    ObjectId nbId = destBt[nestedName];
                    if (nbId != topBtrId)
                    {
                        var nbtr = (BlockTableRecord)tr.GetObject(nbId, OpenMode.ForWrite);
                        if (!nbtr.IsLayout && !nbtr.IsFromExternalReference)
                        {
                            EraseAllBlockEntities(tr, nbtr);
                            clearedNestedIds.Add(nbId);
                        }
                    }
                }
            }

            tr.Commit();
        }

        // 3. Deep-clone incoming entities into topBtrId with DuplicateRecordCloning.Replace.
        //    AutoCAD clones all referenced nested BlockTableRecords recursively using Replace,
        //    repopulating existing nested BTR ObjectIds in-place across the entire drawing!
        var idMap = new IdMapping();
        sourceDb.WblockCloneObjects(
            entityIdsToClone,
            topBtrId,
            idMap,
            DuplicateRecordCloning.Replace,
            false);

        // 4. Create or update the target BlockReference, write A2D_STEP_LINK XRecord,
        //    and force graphics refresh on all affected BlockReferences drawing-wide.
        string blkHandle;
        using (var tr = destDb.TransactionManager.StartTransaction())
        {
            var destBt = (BlockTable)tr.GetObject(destDb.BlockTableId, OpenMode.ForRead);
            var destMs = (BlockTableRecord)tr.GetObject(destBt[BlockTableRecord.ModelSpace], OpenMode.ForWrite);

            BlockReference targetRef;
            if (!string.IsNullOrWhiteSpace(targetHandle) &&
                TryResolveHandle(destDb, targetHandle, out ObjectId existingId) &&
                tr.GetObject(existingId, OpenMode.ForWrite, false) is BlockReference existingRef)
            {
                // Preserve exact Handle, Position, Rotation, ScaleFactors, Normal, Layer!
                if (existingRef.BlockTableRecord != topBtrId)
                {
                    existingRef.BlockTableRecord = topBtrId;
                }
                existingRef.RecordGraphicsModified(true);
                targetRef = existingRef;
            }
            else
            {
                targetRef = new BlockReference(insPt, topBtrId);
                if (sourceUnits != UnitsValue.Undefined &&
                    destDb.Insunits != UnitsValue.Undefined &&
                    sourceUnits != destDb.Insunits)
                {
                    double unitScale = UnitsConverter.GetConversionFactor(sourceUnits, destDb.Insunits);
                    if (unitScale > 1e-9 && Math.Abs(unitScale - 1.0) > 1e-9)
                    {
                        targetRef.ScaleFactors = new Scale3d(unitScale, unitScale, unitScale);
                    }
                }
                destMs.AppendEntity(targetRef);
                tr.AddNewlyCreatedDBObject(targetRef, true);
            }

            WriteStepLinkXrecord(tr, targetRef, fullPath, fileName, topBlockName, syncedStr, revStamp, mtimeIso);
            if (scMeta is not null)
                WriteScLinkXrecord(tr, targetRef, fullPath, scMeta.StepPath, scMeta.JsonPath, scMeta.DesignHash, scMeta.SolidCraftVersion, syncedStr);
            else
                RemoveXrecordIfPresent(tr, targetRef, ScLinkXrecName);
            blkHandle = targetRef.Handle.ToString();

            // Force graphics refresh on every reference to topBtrId or any replaced nested BTR
            var touchedBtrs = new HashSet<ObjectId>(clearedNestedIds) { topBtrId };
            foreach (ObjectId btrId in touchedBtrs)
            {
                if (btrId.IsNull || btrId.IsErased) continue;
                var btr = (BlockTableRecord)tr.GetObject(btrId, OpenMode.ForRead);
                var refIds = btr.GetBlockReferenceIds(true, false);
                foreach (ObjectId refId in refIds)
                {
                    if (refId.IsErased) continue;
                    if (tr.GetObject(refId, OpenMode.ForWrite, false) is BlockReference br)
                    {
                        br.RecordGraphicsModified(true);
                    }
                }
            }

            tr.Commit();
        }

        return (blkHandle, clearedNestedIds.Count);
    }

    // ----------------------------------------------------------------------
    // Synchronous Translation via AutoCAD's AcTranslators.exe
    // ----------------------------------------------------------------------
    private static bool TranslateCadToDwg(string inputPath, string outputDwgPath, out string errorMsg)
    {
        errorMsg = string.Empty;
        string? translatorExe = ResolveTranslatorExePath();
        if (translatorExe is null)
        {
            errorMsg = "Could not locate AutoCAD AcTranslators.exe.";
            return false;
        }

        var psi = new ProcessStartInfo
        {
            FileName = translatorExe,
            WorkingDirectory = Path.GetDirectoryName(translatorExe) ?? string.Empty,
            UseShellExecute = false,
            CreateNoWindow = true,
            RedirectStandardOutput = true,
            RedirectStandardError = true
        };
        psi.ArgumentList.Add("-i");
        psi.ArgumentList.Add(inputPath);
        psi.ArgumentList.Add("-o");
        psi.ArgumentList.Add(outputDwgPath);

        using var proc = Process.Start(psi);
        if (proc is null)
        {
            errorMsg = "Failed to start AcTranslators.exe.";
            return false;
        }

        string stdOut = proc.StandardOutput.ReadToEnd();
        string stdErr = proc.StandardError.ReadToEnd();

        // Allow up to 10 minutes for very large STEP assemblies
        if (!proc.WaitForExit(600_000))
        {
            try { proc.Kill(entireProcessTree: true); }
            catch { /* Intentional: process may have exited right before Kill. */ }
            errorMsg = "STEP translation timed out after 10 minutes.";
            return false;
        }

        if (proc.ExitCode != 0)
        {
            string detail = !string.IsNullOrWhiteSpace(stdErr) ? stdErr.Trim() : stdOut.Trim();
            errorMsg = string.IsNullOrWhiteSpace(detail)
                ? $"AcTranslators.exe failed with exit code {proc.ExitCode}."
                : $"AcTranslators.exe failed (code {proc.ExitCode}): {detail}";
            return false;
        }

        return true;
    }

    private static string? ResolveTranslatorExePath()
    {
        // 1. Right next to the running acad.exe / accoreconsole.exe
        try
        {
            string? procPath = Process.GetCurrentProcess().MainModule?.FileName;
            if (!string.IsNullOrWhiteSpace(procPath))
            {
                string candidate = Path.Combine(Path.GetDirectoryName(procPath)!, "AcTranslators.exe");
                if (File.Exists(candidate)) return candidate;
            }
        }
        catch (System.Exception ex) { LogDebug("ResolveTranslatorExePath.MainModule", ex); }

        // 2. Environment variable override
        string? envDir = Environment.GetEnvironmentVariable("CADSETUP_ACAD_DIR");
        if (!string.IsNullOrWhiteSpace(envDir))
        {
            string candidate = Path.Combine(envDir, "AcTranslators.exe");
            if (File.Exists(candidate)) return candidate;
        }

        // 3. Scan installed Autodesk AutoCAD 20* folders (newest first)
        try
        {
            string autodeskRoot = Path.Combine(
                Environment.GetFolderPath(Environment.SpecialFolder.ProgramFiles), "Autodesk");
            if (Directory.Exists(autodeskRoot))
            {
                foreach (string dir in Directory.GetDirectories(autodeskRoot, "AutoCAD 20*")
                             .OrderByDescending(d => d, StringComparer.OrdinalIgnoreCase))
                {
                    string candidate = Path.Combine(dir, "AcTranslators.exe");
                    if (File.Exists(candidate)) return candidate;
                }
            }
        }
        catch (System.Exception ex) { LogDebug("ResolveTranslatorExePath.ProgramFilesScan", ex); }

        return null;
    }

    // ----------------------------------------------------------------------
    // SolidCraft (.sc / .solidcraft) Headless Export via Export-SolidCraft.ps1
    // ----------------------------------------------------------------------
    private sealed class ScExportMeta
    {
        public string StepPath { get; init; } = string.Empty;
        public string JsonPath { get; init; } = string.Empty;
        public string DesignHash { get; init; } = string.Empty;
        public string SolidCraftVersion { get; init; } = string.Empty;
        public int MaterialCount { get; init; }
        public int AppearanceCount { get; init; }
        public int BomRowCount { get; init; }
        public int WarningCount { get; init; }
    }

    private static bool IsSolidCraftFile(string path)
    {
        string ext = Path.GetExtension(path);
        return string.Equals(ext, ".sc", StringComparison.OrdinalIgnoreCase)
            || string.Equals(ext, ".solidcraft", StringComparison.OrdinalIgnoreCase);
    }

    private static string? ResolveSolidCraftExportScript()
    {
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
        catch (System.Exception ex) { LogDebug("ResolveSolidCraftExportScript", ex); }

        return null;
    }

    private static bool RunSolidCraftExport(
        string scFullPath,
        Document doc,
        out ScExportMeta? meta,
        out string errorMsg)
    {
        meta = null;
        errorMsg = string.Empty;

        string? scriptPath = ResolveSolidCraftExportScript();
        if (scriptPath is null)
        {
            errorMsg = "Could not locate Commands\\13_SolidCraftLink\\Scripts\\Export-SolidCraft.ps1.";
            return false;
        }

        var psi = new ProcessStartInfo
        {
            FileName = "powershell.exe",
            WorkingDirectory = Path.GetDirectoryName(scFullPath) ?? string.Empty,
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
        psi.ArgumentList.Add(scFullPath);

        string? cliOverride = Environment.GetEnvironmentVariable("CADSETUP_SOLIDCRAFT_CLI");
        if (!string.IsNullOrWhiteSpace(cliOverride))
        {
            psi.ArgumentList.Add("-SolidCraftCli");
            psi.ArgumentList.Add(cliOverride);
        }

        using var proc = Process.Start(psi);
        if (proc is null)
        {
            errorMsg = "Failed to launch powershell.exe for Export-SolidCraft.ps1.";
            return false;
        }

        var outTask = proc.StandardOutput.ReadToEndAsync();
        var errTask = proc.StandardError.ReadToEndAsync();

        if (!proc.WaitForExit(610_000))
        {
            try { proc.Kill(entireProcessTree: true); } catch { }
            errorMsg = "SolidCraft headless export timed out after 10 minutes.";
            return false;
        }

        string stdOut = outTask.GetAwaiter().GetResult();
        string stdErr = errTask.GetAwaiter().GetResult();

        string? manifestJson = null;
        using (var reader = new StringReader(stdOut))
        {
            string? line;
            while ((line = reader.ReadLine()) is not null)
            {
                if (line.StartsWith(ScManifestPrefix, StringComparison.Ordinal))
                    manifestJson = line.Substring(ScManifestPrefix.Length).Trim();
            }
        }

        if (string.IsNullOrWhiteSpace(manifestJson))
        {
            string detail = !string.IsNullOrWhiteSpace(stdErr) ? stdErr.Trim() : stdOut.Trim();
            errorMsg = string.IsNullOrWhiteSpace(detail)
                ? $"Export-SolidCraft.ps1 failed with exit code {proc.ExitCode}."
                : $"Export-SolidCraft.ps1 failed (code {proc.ExitCode}): {detail}";
            return false;
        }

        try
        {
            using var jdoc = JsonDocument.Parse(manifestJson);
            var root = jdoc.RootElement;
            bool ok = root.TryGetProperty("ok", out var okProp) && okProp.ValueKind == JsonValueKind.True;
            if (!ok)
            {
                string err = root.TryGetProperty("error", out var eProp) ? (eProp.GetString() ?? string.Empty) : string.Empty;
                errorMsg = string.IsNullOrWhiteSpace(err) ? $"SolidCraft export failed (exit code {proc.ExitCode})." : err;
                return false;
            }

            if (root.TryGetProperty("warnings", out var warnsEl) && warnsEl.ValueKind == JsonValueKind.Array)
            {
                foreach (var w in warnsEl.EnumerateArray())
                {
                    string wt = w.GetString() ?? string.Empty;
                    if (!string.IsNullOrWhiteSpace(wt))
                        doc.Editor.WriteMessage($"\n[A2S-SC WARN] {wt}");
                }
            }

            string stepPath = root.TryGetProperty("stepPath", out var sp) ? (sp.GetString() ?? string.Empty) : string.Empty;
            if (string.IsNullOrWhiteSpace(stepPath) || !File.Exists(stepPath))
            {
                errorMsg = "SolidCraft export reported OK but did not produce a STEP file.";
                return false;
            }

            meta = new ScExportMeta
            {
                StepPath = stepPath,
                JsonPath = root.TryGetProperty("jsonPath", out var jp) ? (jp.GetString() ?? string.Empty) : string.Empty,
                DesignHash = root.TryGetProperty("designHash", out var dh) ? (dh.GetString() ?? string.Empty) : string.Empty,
                SolidCraftVersion = root.TryGetProperty("solidCraftVersion", out var sv) ? (sv.GetString() ?? string.Empty) : string.Empty,
                MaterialCount = root.TryGetProperty("materialCount", out var mc) && mc.TryGetInt32(out int mci) ? mci : 0,
                AppearanceCount = root.TryGetProperty("appearanceCount", out var ac) && ac.TryGetInt32(out int aci) ? aci : 0,
                BomRowCount = root.TryGetProperty("bomRowCount", out var bc) && bc.TryGetInt32(out int bci) ? bci : 0,
                WarningCount = root.TryGetProperty("warningCount", out var wc) && wc.TryGetInt32(out int wci) ? wci : 0
            };
            return true;
        }
        catch (System.Exception ex)
        {
            LogDebug("RunSolidCraftExport.ParseManifest", ex);
            errorMsg = $"Failed parsing SolidCraft export manifest: {ex.Message}";
            return false;
        }
    }

    private static void WriteScLinkXrecord(
        Transaction tr,
        Entity ent,
        string sourcePath,
        string stepPath,
        string jsonPath,
        string designHash,
        string scVersion,
        string syncedStr)
    {
        if (ent.ExtensionDictionary.IsNull)
            ent.CreateExtensionDictionary();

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
                new TypedValue(1, sourcePath),
                new TypedValue(2, stepPath),
                new TypedValue(3, jsonPath),
                new TypedValue(4, designHash),
                new TypedValue(5, scVersion),
                new TypedValue(6, syncedStr))
        };
        extDict.SetAt(ScLinkXrecName, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
    }

    private static void RemoveXrecordIfPresent(Transaction tr, Entity ent, string xrecName)
    {
        if (ent.ExtensionDictionary.IsNull) return;
        var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
        if (!extDict.Contains(xrecName)) return;
        ObjectId oldId = extDict.GetAt(xrecName);
        extDict.Remove(xrecName);
        if (!oldId.IsNull && !oldId.IsErased)
            tr.GetObject(oldId, OpenMode.ForWrite).Erase(true);
    }

    // ----------------------------------------------------------------------
    // Helpers
    // ----------------------------------------------------------------------
    private static void WriteStepLinkXrecord(
        Transaction tr,
        Entity ent,
        string fullPath,
        string fileName,
        string topBlockName,
        string syncedStr,
        string revStamp,
        string mtimeIso)
    {
        if (ent.ExtensionDictionary.IsNull)
            ent.CreateExtensionDictionary();

        var extDict = (DBDictionary)tr.GetObject(ent.ExtensionDictionary, OpenMode.ForWrite);
        if (extDict.Contains(StepLinkXrecName))
        {
            ObjectId oldId = extDict.GetAt(StepLinkXrecName);
            extDict.Remove(StepLinkXrecName);
            if (!oldId.IsNull && !oldId.IsErased)
            {
                var oldObj = tr.GetObject(oldId, OpenMode.ForWrite);
                oldObj.Erase(true);
            }
        }

        var xrec = new Xrecord
        {
            Data = new ResultBuffer(
                new TypedValue(1, fullPath),
                new TypedValue(2, fileName),
                new TypedValue(3, topBlockName),
                new TypedValue(4, syncedStr),
                new TypedValue(5, revStamp),
                new TypedValue(6, mtimeIso))
        };
        extDict.SetAt(StepLinkXrecName, xrec);
        tr.AddNewlyCreatedDBObject(xrec, true);
    }

    private static void EraseAllBlockEntities(Transaction tr, BlockTableRecord btr)
    {
        var ids = new List<ObjectId>();
        foreach (ObjectId id in btr)
        {
            if (!id.IsErased) ids.Add(id);
        }
        foreach (ObjectId id in ids)
        {
            var obj = tr.GetObject(id, OpenMode.ForWrite, false);
            if (obj is not null && !obj.IsErased)
                obj.Erase(true);
        }
    }

    private static bool IsIdentityTransform(BlockReference br)
    {
        const double tol = 1e-6;
        return br.Position.DistanceTo(Point3d.Origin) <= tol
            && Math.Abs(br.Rotation) <= tol
            && Math.Abs(br.ScaleFactors.X - 1.0) <= tol
            && Math.Abs(br.ScaleFactors.Y - 1.0) <= tol
            && Math.Abs(br.ScaleFactors.Z - 1.0) <= tol
            && br.Normal.IsEqualTo(Vector3d.ZAxis, new Tolerance(tol, tol));
    }

    private static string MakeUniqueNameInBlockTable(BlockTable bt, string baseName)
    {
        string candidate = SanitizeBlockName(baseName);
        int idx = 1;
        while (bt.Has(candidate))
        {
            candidate = SanitizeBlockName($"{baseName}_{idx}");
            idx++;
        }
        return candidate;
    }

    private static string SanitizeBlockName(string raw)
    {
        if (string.IsNullOrWhiteSpace(raw)) return "STEP_MODEL";
        var sb = new StringBuilder(raw.Length);
        foreach (char c in raw.Trim())
        {
            // Disallow AutoCAD symbol-table forbidden characters: < > / \ " : ; ? * | , = `
            if (c < 32 || "<>/\\\":;?*|,=`".IndexOf(c) >= 0)
                sb.Append('_');
            else
                sb.Append(c);
        }
        string cleaned = sb.ToString().Trim();
        if (string.IsNullOrEmpty(cleaned)) cleaned = "STEP_MODEL";
        if (cleaned.Length > 200) cleaned = cleaned.Substring(0, 200);
        return cleaned;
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

                string? parent = Path.GetDirectoryName(initialPathOrDir);
                if (!string.IsNullOrWhiteSpace(parent) && Directory.Exists(parent))
                {
                    dlg.InitialDirectory = parent;
                    return;
                }
            }
            catch (System.Exception ex) { LogDebug("SetInitialDir.FromHint", ex); }
        }

        // Fall back to active DWG's folder if saved, else My Documents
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
        catch (System.Exception ex) { LogDebug("SetInitialDir.FromDwg", ex); }

        string docs = Environment.GetFolderPath(Environment.SpecialFolder.MyDocuments);
        if (Directory.Exists(docs))
            dlg.InitialDirectory = docs;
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
        catch
        {
            return false;
        }
    }

    private static ResultBuffer MakeErr(string message) =>
        new(
            new TypedValue((int)LispDataType.Text, "ERR"),
            new TypedValue((int)LispDataType.Text, message));

    private static void TryDeleteDirectory(string path)
    {
        try
        {
            if (Directory.Exists(path))
                Directory.Delete(path, recursive: true);
        }
        catch { /* Intentional: best-effort temp directory cleanup. */ }
    }
}
