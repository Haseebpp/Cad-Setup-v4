#:property TargetFramework=net10.0-windows
#:property OutputType=Library
#:property PublishAot=false
// ==========================================================================
// DotNet_Template.cs - Template for CadSetup .NET 10 single-file modules
// Layer   : DotNet (Level 5)
// Usage   : Copy to DotNet\DotNet_<ModuleName>.cs, rename class/commands,
//           and run DNB (DOTNET-BUILD) in AutoCAD (or RCS to reload).
//           Keep the #:property directives at the very top of the file;
//           AutoCAD managed references come from DotNet\Directory.Build.props.
// ==========================================================================

using Autodesk.AutoCAD.ApplicationServices.Core;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Runtime;

[assembly: CommandClass(typeof(CadSetup.DotNet.TemplateCommandModule))]

namespace CadSetup.DotNet;

public class TemplateCommandModule
{
    [CommandMethod("CADSETUP", "MY-NET-CMD", CommandFlags.Modal)]
    public void MyNetCommand()
    {
        var doc = Application.DocumentManager.MdiActiveDocument;
        if (doc is null) return;

        var db = doc.Database;
        int count = 0;

        using (var tr = db.TransactionManager.StartOpenCloseTransaction())
        {
            var ms = (BlockTableRecord)tr.GetObject(
                SymbolUtilityServices.GetBlockModelSpaceId(db), OpenMode.ForRead);
            foreach (ObjectId _ in ms) count++;
            tr.Commit();
        }

        var asm = typeof(TemplateCommandModule).Assembly.GetName().Name;
        doc.Editor.WriteMessage(
            $"\n[CadSetup .NET] {asm}: Model space contains {count} object(s).");
    }

    // Optional AutoLISP-callable bridge:
    // [LispFunction("CadSetup:MyLispBridge")]
    // public ResultBuffer MyLispBridge(ResultBuffer args) { ... }
}
