using System.Globalization;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

[assembly: CommandClass(typeof(Jhr.Tool2D.TitleBlockScales))]

namespace Jhr.Tool2D;

public static class TitleBlockScales
{
    internal const string CommandName = "JHR_ECHELLES_CARTOUCHE";

    [CommandMethod(CommandName, CommandFlags.Modal)]
    public static void Update()
    {
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc is null) return;
        var db = doc.Database;
        var editor = doc.Editor;

        if (db.TileMode)
        {
            editor.WriteMessage("\nÉchelles du cartouche est disponible uniquement dans une présentation.");
            return;
        }
        if (Convert.ToInt32(App.GetSystemVariable("CVPORT")) != 1)
            editor.SwitchToPaperSpace();

        var spaceId = db.CurrentSpaceId;
        var cartouches = new Dictionary<ObjectId, ObjectId>();
        var windowScales = new List<double>();
        using (var read = db.TransactionManager.StartOpenCloseTransaction())
        {
            var space = (BlockTableRecord)read.GetObject(spaceId, OpenMode.ForRead);
            foreach (ObjectId id in space)
            {
                switch (read.GetObject(id, OpenMode.ForRead))
                {
                    case Viewport viewport when viewport.Number != 1:
                        if (double.IsFinite(viewport.CustomScale) && viewport.CustomScale > 0)
                            windowScales.Add(viewport.CustomScale);
                        break;
                    case BlockReference block:
                        foreach (ObjectId attributeId in block.AttributeCollection)
                        {
                            var attribute = (AttributeReference)read.GetObject(attributeId, OpenMode.ForRead);
                            if (attribute.Tag.Equals("ECHELLE", StringComparison.OrdinalIgnoreCase) ||
                                attribute.Tag.Equals("ÉCHELLE", StringComparison.OrdinalIgnoreCase))
                            {
                                cartouches[block.ObjectId] = attributeId;
                                break;
                            }
                        }
                        break;
                }
            }
        }

        if (cartouches.Count == 0)
        {
            editor.WriteMessage("\nAucun cartouche avec l’attribut ÉCHELLE dans cette présentation.");
            return;
        }
        if (windowScales.Count == 0)
        {
            editor.WriteMessage("\nAucune fenêtre dans cette présentation.");
            return;
        }

        ObjectId target;
        if (cartouches.Count == 1)
        {
            target = cartouches.Values.Single();
        }
        else
        {
            var options = new PromptEntityOptions("\nSélectionne le cartouche à mettre à jour : ");
            options.SetRejectMessage("\nSélectionne un bloc de cartouche.");
            options.AddAllowedClass(typeof(BlockReference), false);
            var result = editor.GetEntity(options);
            if (result.Status != PromptStatus.OK) return;
            if (!cartouches.TryGetValue(result.ObjectId, out target))
            {
                editor.WriteMessage("\nCe bloc n’a pas d’attribut ÉCHELLE.");
                return;
            }
        }

        var scales = windowScales
            .OrderByDescending(scale => scale)
            .Select(FormatScale).Distinct(StringComparer.Ordinal);
        var value = string.Join(" - ", scales);
        if (value.Length == 0) return;

        using var write = db.TransactionManager.StartTransaction();
        var destination = (AttributeReference)write.GetObject(target, OpenMode.ForRead);
        if (!destination.HasFields && destination.TextString == value)
        {
            editor.WriteMessage($"\nÉchelles du cartouche déjà à jour : {value}.");
            return;
        }

        destination.UpgradeOpen();
        if (destination.HasFields)
            destination.RemoveField();
        destination.TextString = value;
        if (destination.IsMTextAttribute)
            destination.UpdateMTextAttribute();
        destination.AdjustAlignment(db);
        write.Commit();
        editor.WriteMessage($"\nÉchelles du cartouche : {value}.");
    }

    private static string FormatScale(double scale)
    {
        var reduced = scale <= 1 ? 1 / scale : scale;
        var integer = Math.Round(reduced);
        if (Math.Abs(reduced - integer) <= reduced * 1e-7)
            reduced = integer;
        var number = reduced.ToString("0.####", CultureInfo.InvariantCulture);
        return scale <= 1 ? $"1:{number}" : $"{number}:1";
    }
}
