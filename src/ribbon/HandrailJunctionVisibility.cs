using System.IO;
using Autodesk.AutoCAD.DatabaseServices;

namespace Jhr.Tool2D;

internal static class HandrailJunctionVisibility
{
    private const string TemplateName = "JHR_JONCTION_GABARIT";
    private const string VariantPrefix = "JHR_JONCTION_ETAT_";

    internal static string EdgesStateName(bool hidden) =>
        hidden ? "Avec arêtes cachées" : "Sans arêtes cachées";

    internal static string StateName(bool hidden, bool halfLap, int screwCount, bool headsBelow)
    {
        var prefix = !halfLap ? "Soudé" : screwCount == 0 ? "Mi-fer sans vis" :
            $"Mi-fer {screwCount} TFHC {(headsBelow ? "dessous" : "dessus")}";
        return $"{prefix} - {EdgesStateName(hidden).ToLowerInvariant()}";
    }

    internal static ObjectId Create(Database destination, string name, bool targetHasCacheLayer,
        IReadOnlyDictionary<string, Action<Database, Transaction, BlockTableRecord>> states)
    {
        var order = StateOrder(states.Count);
        if (order.Any(state => !states.ContainsKey(state)))
            throw new ArgumentException("La liste des visibilités de Jonction MC est incomplète.", nameof(states));

        var path = Path.Combine(Path.GetTempPath(), $"JHR-Jonction-{Guid.NewGuid():N}.dwg");
        try
        {
            var resourceName = $"Jhr.Tool2D.JonctionVisibilites{states.Count}.dwg";
            using (var resource = typeof(HandrailJunctionVisibility).Assembly.GetManifestResourceStream(resourceName)
                ?? throw new InvalidOperationException("Le modèle des visibilités de Jonction MC est absent du paquet."))
            using (var file = new FileStream(path, FileMode.CreateNew))
                resource.CopyTo(file);

            using var template = new Database(false, true);
            template.ReadDwgFile(path, FileOpenMode.OpenForReadAndAllShare, false, "");
            template.CloseInput(true);
            template.Measurement = destination.Measurement;
            ObjectId templateId;
            using (var tr = template.TransactionManager.StartTransaction())
            {
                var blocks = (BlockTable)tr.GetObject(template.BlockTableId, OpenMode.ForRead);
                templateId = blocks[TemplateName];
                var parent = (BlockTableRecord)tr.GetObject(templateId, OpenMode.ForWrite);
                if (!parent.IsDynamicBlock)
                    throw new InvalidOperationException("Le modèle de Jonction MC doit être un bloc dynamique natif.");
                parent.Name = name;
                if (targetHasCacheLayer)
                    EnsureCacheLayer(template, tr);

                for (var i = 0; i < order.Length; i++)
                {
                    var child = (BlockTableRecord)tr.GetObject(blocks[$"{VariantPrefix}{i + 1:00}"], OpenMode.ForWrite);
                    foreach (ObjectId markerId in child.Cast<ObjectId>().ToArray())
                        tr.GetObject(markerId, OpenMode.ForWrite).Erase();
                    child.Name = $"{name}_V{i + 1:00}";
                    states[order[i]](template, tr, child);
                }
                tr.Commit();
            }

            var mapping = new IdMapping();
            template.WblockCloneObjects(new ObjectIdCollection([templateId]), destination.BlockTableId,
                mapping, DuplicateRecordCloning.Ignore, false);
            return mapping[templateId].Value;
        }
        finally
        {
            if (File.Exists(path)) File.Delete(path);
        }
    }

    private static string[] StateOrder(int count)
    {
        if (count == 2) return [EdgesStateName(false), EdgesStateName(true)];
        if (count != 12)
            throw new ArgumentException("Deux ou douze visibilités sont nécessaires.", nameof(count));
        var variants = new[]
        {
            (Lap: false, Count: 0, Below: true), (Lap: true, Count: 0, Below: true),
            (Lap: true, Count: 1, Below: true), (Lap: true, Count: 1, Below: false),
            (Lap: true, Count: 2, Below: true), (Lap: true, Count: 2, Below: false)
        };
        return variants.SelectMany(variant => new[]
        {
            StateName(false, variant.Lap, variant.Count, variant.Below),
            StateName(true, variant.Lap, variant.Count, variant.Below)
        }).ToArray();
    }

    private static void EnsureCacheLayer(Database template, Transaction tr)
    {
        var layers = (LayerTable)tr.GetObject(template.LayerTableId, OpenMode.ForRead);
        if (layers.Has("CACHE")) return;
        layers.UpgradeOpen();
        using var layer = new LayerTableRecord { Name = "CACHE" };
        layers.Add(layer);
        tr.AddNewlyCreatedDBObject(layer, true);
    }
}
