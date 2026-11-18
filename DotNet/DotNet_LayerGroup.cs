#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_LayerGroup.cs - Layer Properties Manager Group Filter Engine
// Layer   : DotNet (Level 5)
// Build   : Automatic via Autorun.lsp -> "dotnet build DotNet_LayerGroup.cs"
//           (.NET 10 single-file build, no .csproj. AutoCAD references come
//            from Directory.Build.props; the #:property lines above must stay
//            at the very top of every DotNet_*.cs file)
// LISP API: (CadSetup:NetAddLayersToGroup groupName layerNamesList)
// ==========================================================================

using System;
using System.Collections.Generic;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.LayerManager;
using Autodesk.AutoCAD.Runtime;
using CoreApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: CommandClass(typeof(CadSetup.DotNet.LayerGroupTools))]

namespace CadSetup.DotNet;

/// <summary>
/// Manages Layer Properties Manager group filters (AcLyLayerGroup) for
/// database-loaded CadSetup layers.
/// </summary>
public class LayerGroupTools
{
    /// <summary>
    /// Ensures a LayerGroup named <c>groupName</c> exists in the active drawing's
    /// Layer Properties Manager and contains all specified existing layers.
    /// Called from AutoLISP as <c>(CadSetup:NetAddLayersToGroup groupName layerNames)</c>.
    /// Returns the count of layers newly added to the group, or nil on invalid input.
    /// </summary>
    [LispFunction("CadSetup:NetAddLayersToGroup")]
    public ResultBuffer? NetAddLayersToGroup(ResultBuffer? args)
    {
        if (args is null) return null;

        string? groupName = null;
        var layerNames = new List<string>();

        foreach (TypedValue tv in args)
        {
            if (tv.TypeCode == (short)LispDataType.Text && tv.Value is string s)
            {
                string trimmed = s.Trim();
                if (string.IsNullOrEmpty(trimmed)) continue;

                if (groupName is null)
                    groupName = trimmed;
                else
                    layerNames.Add(trimmed);
            }
        }

        if (string.IsNullOrEmpty(groupName) || layerNames.Count == 0)
            return null;

        var doc = CoreApp.DocumentManager.MdiActiveDocument;
        if (doc is null) return null;

        int added = EnsureLayersInGroup(doc.Database, groupName, layerNames);

        return added < 0
            ? null
            : new ResultBuffer(new TypedValue((int)LispDataType.Int32, added));
    }

    internal static int EnsureLayersInGroup(Database db, string groupName, IEnumerable<string> layerNames)
    {
        var layerIds = new List<ObjectId>();
        var seenIds = new HashSet<ObjectId>();

        using (var tr = db.TransactionManager.StartTransaction())
        {
            var lt = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
            foreach (string rawName in layerNames)
            {
                if (string.IsNullOrWhiteSpace(rawName) || !lt.Has(rawName))
                    continue;

                ObjectId id = lt[rawName];
                if (id.IsNull || id.IsErased || !seenIds.Add(id))
                    continue;

                layerIds.Add(id);
            }
            tr.Commit();
        }

        if (layerIds.Count == 0)
            return 0;

        var lft = db.LayerFilters;
        var root = lft.Root;
        if (root is null)
            return -1;

        LayerGroup? targetGroup = null;
        foreach (LayerFilter filter in root.NestedFilters)
        {
            if (filter is LayerGroup existing &&
                string.Equals(existing.Name, groupName, StringComparison.OrdinalIgnoreCase))
            {
                targetGroup = existing;
                break;
            }
        }

        bool created = false;
        if (targetGroup is null)
        {
            string uniqueName = GetUniqueGroupName(root.NestedFilters, groupName);
            targetGroup = new LayerGroup { Name = uniqueName };
            root.NestedFilters.Add(targetGroup);
            created = true;
        }

        int added = 0;
        foreach (ObjectId id in layerIds)
        {
            if (!targetGroup.LayerIds.Contains(id))
            {
                targetGroup.LayerIds.Add(id);
                added++;
            }
        }

        if (created || added > 0)
        {
            db.LayerFilters = new LayerFilterTree(root, lft.Current ?? root);
        }

        return added;
    }

    private static string GetUniqueGroupName(LayerFilterCollection filters, string baseName)
    {
        bool HasName(string candidate)
        {
            foreach (LayerFilter filter in filters)
            {
                if (string.Equals(filter.Name, candidate, StringComparison.OrdinalIgnoreCase))
                    return true;
            }
            return false;
        }

        if (!HasName(baseName))
            return baseName;

        int suffix = 2;
        while (HasName($"{baseName} ({suffix})"))
            suffix++;

        return $"{baseName} ({suffix})";
    }
}
