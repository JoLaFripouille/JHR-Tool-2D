using System;
using System.Collections.Generic;
using System.Linq;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using CadException = Autodesk.AutoCAD.Runtime.Exception;

[assembly: CommandClass(typeof(JhrMasqueTraitsCaches.MasqueTraitsCaches))]
[assembly: ExtensionApplication(typeof(JhrMasqueTraitsCaches.MasqueExtension))]

namespace JhrMasqueTraitsCaches;

public sealed partial class MasqueTraitsCaches
{
    internal const string CommandName = "JHR_MASQUE_TRAITS_CACHES";
    private const string RegistryName = "JHR_MASQUES_TRAITS_CACHES";
    private const string PrototypeKey = "JHR_MASQUE_TRAITS_CACHES_V1";
    private const string RetainedBoundaryKey = "ContourConserve";

    internal sealed record Mask(ObjectId Contour, bool CreatedContour, ObjectId[] Sources, ObjectId[] Output,
        bool Automatic = true, ObjectId HiddenLayer = default, ObjectId RetainedBoundary = default);
    internal static bool Usable(ObjectId id) => !id.IsNull && id.IsValid && !id.IsErased && !id.IsEffectivelyErased;

    [CommandMethod(CommandName, CommandFlags.Modal)]
    public void Run()
    {
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc == null) return;
        var editor = doc.Editor;
        var options = new PromptPointOptions("\nPremier point du masque : ");
        foreach (var name in new[] { "Polyligne", "Actualiser", "Deplacer", "Redimensionner", "Supprimer", "Calque" })
            options.Keywords.Add(name);
        var mode = editor.GetPoint(options);
        if (mode.Status is not (PromptStatus.OK or PromptStatus.Keyword)) return;

        try
        {
            if (mode.StringResult is "Actualiser" or "Deplacer" or "Redimensionner" or "Supprimer" or "Calque")
                EditMask(doc, mode.StringResult);
            else
                CreateMask(doc, mode.Status == PromptStatus.OK ? mode.Value : null);
        }
        catch (System.Exception ex) when (ex is CadException or InvalidOperationException)
        {
            editor.WriteMessage("\nMasque en traits cachés : " + ex.Message);
        }
    }

    private static void CreateMask(Document doc, Point3d? first)
    {
        var db = doc.Database;
        var editor = doc.Editor;
        ObjectId contourId = ObjectId.Null;
        using var pointsContour = first.HasValue ? PickContourPoints(editor, first) : null;
        if (first.HasValue)
        {
            if (pointsContour == null) return;
            ReadContour(pointsContour);
        }
        else
        {
            var options = new PromptEntityOptions("\nSélectionner la polyligne fermée du masque : ");
            options.SetRejectMessage("\nChoisir une polyligne 2D fermée.");
            options.AddAllowedClass(typeof(Polyline), true);
            var pick = editor.GetEntity(options);
            if (pick.Status != PromptStatus.OK) return;
            contourId = pick.ObjectId;
        }

        Mask? previous = null;
        if (!contourId.IsNull)
        {
            using var read = db.TransactionManager.StartOpenCloseTransaction();
            var contour = (Polyline)read.GetObject(contourId, OpenMode.ForRead);
            ReadContour(contour);
            if (contour.OwnerId != db.CurrentSpaceId)
                throw new InvalidOperationException("Choisir un contour de l’espace courant.");
            previous = ReadMasks(db, read).FirstOrDefault(mask => mask.Contour == contourId || mask.RetainedBoundary == contourId)
                ?? ReadPrototype(contour, read);
        }

        ObjectId retainedBoundary = ObjectId.Null;
        if (previous == null && !contourId.IsNull)
        {
            var options = new PromptKeywordOptions("\nPolyligne d’origine : ") { AllowNone = true };
            options.Keywords.Add("Garder");
            options.Keywords.Add("Masquer");
            options.Keywords.Default = "Garder";
            var choice = editor.GetKeywords(options);
            if (choice.Status is not (PromptStatus.OK or PromptStatus.None)) return;
            if (choice.StringResult != "Masquer") retainedBoundary = contourId;
        }

        var hiddenLayer = previous != null && Usable(previous.HiddenLayer) ? previous.HiddenLayer : DefaultLayer(db);
        if (hiddenLayer.IsNull) hiddenLayer = PickLayer(doc);
        if (hiddenLayer.IsNull) return;

        using var transaction = db.TransactionManager.StartTransaction();
        if (pointsContour != null || !retainedBoundary.IsNull)
        {
            using var retainedCopy = retainedBoundary.IsNull ? null : new Polyline { Closed = true };
            if (retainedCopy != null)
                SetContour(retainedCopy, ReadContour((Polyline)transaction.GetObject(retainedBoundary, OpenMode.ForRead)));
            var guide = pointsContour ?? retainedCopy!;
            var space = (BlockTableRecord)transaction.GetObject(db.CurrentSpaceId, OpenMode.ForWrite);
            guide.SetDatabaseDefaults(db);
            guide.Layer = "0";
            contourId = space.AppendEntity(guide);
            transaction.AddNewlyCreatedDBObject(guide, true);
        }
        var mask = previous == null
            ? new Mask(contourId, first.HasValue || !retainedBoundary.IsNull, [], [], RetainedBoundary: retainedBoundary)
            : previous with { Automatic = true };
        var result = Apply(db, transaction, mask with { HiddenLayer = hiddenLayer });
        transaction.Commit();
        MasqueExtension.Reload(doc);
        App.SetSystemVariable("WIPEOUTFRAME", 0);
        editor.WriteMessage($"\nMasque créé : {result} tronçon(s) en traits cachés. Options : Actualiser, Deplacer, Redimensionner, Supprimer, Calque.");
    }

    private static Polyline? PickContourPoints(Editor editor, Point3d? first = null)
    {
        using var contour = new Polyline();
        Point3d? last = first;
        if (first.HasValue) AddPoint(first.Value);

        while (true)
        {
            var options = new PromptPointOptions(last == null ? "\nPremier point du masque : " : "\nPoint suivant ou Entrée pour fermer : ")
            {
                AllowNone = contour.NumberOfVertices >= 3
            };
            if (last.HasValue) { options.UseBasePoint = true; options.BasePoint = last.Value; }
            var pick = editor.GetPoint(options);
            if (pick.Status == PromptStatus.None && contour.NumberOfVertices >= 3) break;
            if (pick.Status != PromptStatus.OK) return null;
            if (last.HasValue && pick.Value.DistanceTo(last.Value) < 1e-8) continue;
            AddPoint(pick.Value);
            last = pick.Value;
        }
        contour.Closed = true;
        return (Polyline)contour.Clone();

        void AddPoint(Point3d point)
        {
            var world = point.TransformBy(editor.CurrentUserCoordinateSystem);
            if (Math.Abs(world.Z) > 1e-8) throw new InvalidOperationException("Les points doivent être dans le plan XY à Z = 0.");
            contour.AddVertexAt(contour.NumberOfVertices, new Point2d(world.X, world.Y), 0, 0, 0);
        }
    }

    private static void EditMask(Document doc, string action)
    {
        var editor = doc.Editor;
        var db = doc.Database;
        var pick = editor.GetPoint("\nCliquer dans la zone du masque : ");
        if (pick.Status != PromptStatus.OK) return;
        Point3d point = pick.Value.TransformBy(editor.CurrentUserCoordinateSystem);
        Mask? mask;
        using (var read = db.TransactionManager.StartOpenCloseTransaction())
            mask = ReadMasks(db, read).Reverse().FirstOrDefault(candidate =>
            {
                if (!Usable(candidate.Contour) ||
                    read.GetObject(candidate.Contour, OpenMode.ForRead) is not Polyline contour ||
                    contour.OwnerId != db.CurrentSpaceId) return false;
                using var boundary = new CropBoundary(contour);
                return boundary.Locate(point.TransformBy(boundary.ToPlane)) >= 0;
            });
        if (mask == null)
        {
            editor.WriteMessage("\nAucun masque JHR à cet endroit.");
            return;
        }
        if (action == "Calque")
        {
            var layer = PickLayer(doc);
            if (layer.IsNull || layer == mask.HiddenLayer) return;
            mask = mask with { HiddenLayer = layer };
        }
        var movement = new Vector3d(0, 0, 0);
        if (action == "Deplacer")
        {
            var destination = editor.GetPoint(new PromptPointOptions("\nNouvelle position du point choisi : ")
            { UseBasePoint = true, BasePoint = pick.Value });
            if (destination.Status != PromptStatus.OK) return;
            movement = destination.Value.TransformBy(editor.CurrentUserCoordinateSystem) - point;
            if (movement.Length < 1e-8) return;
        }

        using var replacement = action == "Redimensionner" ? PickReplacement(editor) : null;
        if (action == "Redimensionner" && replacement == null) return;

        using var transaction = db.TransactionManager.StartTransaction();
        if (action == "Supprimer")
            Remove(db, transaction, mask);
        else
        {
            if (action == "Deplacer")
                ((Polyline)transaction.GetObject(mask.Contour, OpenMode.ForWrite)).TransformBy(Matrix3d.Displacement(movement));
            else if (replacement != null)
            {
                var contour = (Polyline)transaction.GetObject(mask.Contour, OpenMode.ForWrite);
                SetContour(contour, ReadContour(replacement));
            }
            Apply(db, transaction, mask with { Automatic = true });
        }
        transaction.Commit();
        MasqueExtension.Reload(doc);
        editor.WriteMessage(action == "Supprimer" ? "\nMasque supprimé." : "\nMasque actualisé.");
    }

    private static ObjectId DefaultLayer(Database db)
    {
        using var read = db.TransactionManager.StartOpenCloseTransaction();
        return DefaultLayer(db, read);
    }

    private static ObjectId DefaultLayer(Database db, Transaction read)
    {
        var layers = (LayerTable)read.GetObject(db.LayerTableId, OpenMode.ForRead);
        return layers.Has(DefaultHiddenLayer) ? layers[DefaultHiddenLayer] : ObjectId.Null;
    }

    private static ObjectId PickLayer(Document doc)
    {
        var options = new PromptKeywordOptions("\nCalque pour les traits cachés : ") { AllowNone = true };
        options.Keywords.Add("Objet");
        options.Keywords.Add("Nom");
        options.Keywords.Add("Courant");
        options.Keywords.Default = "Objet";
        var choice = doc.Editor.GetKeywords(options);
        if (choice.Status is not (PromptStatus.OK or PromptStatus.None)) return ObjectId.Null;
        if (choice.StringResult == "Courant") return doc.Database.Clayer;
        if (choice.StringResult == "Nom")
        {
            var name = doc.Editor.GetString(new PromptStringOptions("\nNom du calque existant : ") { AllowSpaces = true });
            if (name.Status != PromptStatus.OK) return ObjectId.Null;
            using var read = doc.Database.TransactionManager.StartOpenCloseTransaction();
            var layers = (LayerTable)read.GetObject(doc.Database.LayerTableId, OpenMode.ForRead);
            var layer = name.StringResult.Trim();
            if (layer.Length != 0 && layers.Has(layer)) return layers[layer];
            doc.Editor.WriteMessage("\nCe calque est absent du dessin.");
            return ObjectId.Null;
        }
        var pick = doc.Editor.GetEntity("\nSélectionner un objet sur le calque voulu : ");
        if (pick.Status != PromptStatus.OK) return ObjectId.Null;
        using var transaction = doc.Database.TransactionManager.StartOpenCloseTransaction();
        return ((Entity)transaction.GetObject(pick.ObjectId, OpenMode.ForRead)).LayerId;
    }

    private static Polyline? PickReplacement(Editor editor)
    {
        var mode = new PromptKeywordOptions("\nNouvelles limites : ") { AllowNone = true };
        mode.Keywords.Add("Rectangle");
        mode.Keywords.Add("Points");
        mode.Keywords.Default = "Rectangle";
        var choice = editor.GetKeywords(mode);
        if (choice.Status is not (PromptStatus.OK or PromptStatus.None)) return null;
        if (choice.StringResult == "Points") return PickContourPoints(editor);
        var first = editor.GetPoint("\nPremier coin du nouveau masque : ");
        if (first.Status != PromptStatus.OK) return null;
        var second = editor.GetCorner("\nCoin opposé du nouveau masque : ", first.Value);
        if (second.Status != PromptStatus.OK) return null;

        var ucs = editor.CurrentUserCoordinateSystem;
        Point3d[] corners =
        [
            first.Value, new Point3d(second.Value.X, first.Value.Y, first.Value.Z),
            second.Value, new Point3d(first.Value.X, second.Value.Y, first.Value.Z)
        ];
        using var contour = new Polyline();
        foreach (var corner in corners)
        {
            var point = corner.TransformBy(ucs);
            if (Math.Abs(point.Z) > 1e-8)
                throw new InvalidOperationException("Les points doivent être dans le plan XY à Z = 0.");
            contour.AddVertexAt(contour.NumberOfVertices, new Point2d(point.X, point.Y), 0, 0, 0);
        }
        contour.Closed = true;
        ReadContour(contour);
        return (Polyline)contour.Clone();
    }

    private static void SetContour(Polyline contour, Point2d[] closedVertices)
    {
        if (closedVertices.Length < 4)
            throw new InvalidOperationException("Le masque doit conserver trois sommets au minimum.");
        var oldCount = contour.NumberOfVertices;
        for (int i = 0; i < closedVertices.Length - 1; i++)
            contour.AddVertexAt(oldCount + i, closedVertices[i], 0, 0, 0);
        for (int i = 0; i < oldCount; i++) contour.RemoveVertexAt(0);
    }

    private static Point2d[] MaskVertices(Wipeout wipeout)
    {
        var points = wipeout.GetVertices().Cast<Point3d>().ToArray();
        if (points.Length < 3 || points.Any(point => Math.Abs(point.Z) > 1e-8))
            throw new InvalidOperationException("Le masque doit rester dans le plan XY à Z = 0.");
        var vertices = points.Select(point => new Point2d(point.X, point.Y)).ToList();
        if (!vertices[0].IsEqualTo(vertices[^1], new Tolerance(1e-8, 1e-8))) vertices.Add(vertices[0]);
        return vertices.ToArray();
    }

    internal static void FollowNativeMask(Transaction transaction, Mask mask)
    {
        var wipeout = (Wipeout)transaction.GetObject(mask.Output[0], OpenMode.ForRead);
        var contour = (Polyline)transaction.GetObject(mask.Contour, OpenMode.ForWrite);
        SetContour(contour, MaskVertices(wipeout));
    }

    internal static bool OrderNeedsRefresh(Transaction read, Mask mask, ObjectId tableId)
    {
        if (mask.Output.Length == 0 || !Usable(mask.Output[0]) || !Usable(mask.Contour)) return false;
        var table = (DrawOrderTable)read.GetObject(tableId, OpenMode.ForRead);
        var ordered = table.GetFullDrawOrder(0).Cast<ObjectId>().ToArray();
        int wipeoutPosition = Array.IndexOf(ordered, mask.Output[0]);
        if (wipeoutPosition < 0) return false;
        var fragments = mask.Output.Skip(1).ToHashSet();
        if (!fragments.SetEquals(ordered.Skip(wipeoutPosition + 1).Take(fragments.Count))) return true;
        var contour = (Polyline)read.GetObject(mask.Contour, OpenMode.ForRead);
        using var region = new CropBoundary(contour);
        return !FindBackground(read, ordered, mask.Output[0], region, mask.Contour, mask.RetainedBoundary,
            mask.Automatic ? null : mask.Sources.ToHashSet()).SequenceEqual(mask.Sources);
    }

    internal static int Apply(Database db, Transaction transaction, Mask mask)
    {
        var contour = (Polyline)transaction.GetObject(mask.Contour, OpenMode.ForWrite);
        var vertices = ReadContour(contour);
        var space = (BlockTableRecord)transaction.GetObject(contour.OwnerId, OpenMode.ForWrite);
        var order = (DrawOrderTable)transaction.GetObject(space.DrawOrderTableId, OpenMode.ForWrite);

        using var region = new CropBoundary(contour);
        var copies = new List<Entity>();
        var output = new List<ObjectId>();
        try
        {
            ObjectId nativeMask = mask.Output.FirstOrDefault();
            ObjectId layer = Usable(mask.HiddenLayer) ? mask.HiddenLayer : DefaultLayer(db, transaction);
            if (Usable(nativeMask) && transaction.GetObject(nativeMask, OpenMode.ForWrite) is Wipeout existing)
            {
                var oldVertices = MaskVertices(existing);
                if (oldVertices.Length != vertices.Length ||
                    oldVertices.Where((point, index) => !point.IsEqualTo(vertices[index], new Tolerance(1e-8, 1e-8))).Any())
                    existing.SetFrom(new Point2dCollection(vertices), Vector3d.ZAxis);
                output.Add(nativeMask);
            }
            else
            {
                using var wipeout = new Wipeout();
                wipeout.SetDatabaseDefaults(db);
                wipeout.SetFrom(new Point2dCollection(vertices), Vector3d.ZAxis);
                wipeout.Layer = "0";
                output.Add(space.AppendEntity(wipeout));
                transaction.AddNewlyCreatedDBObject(wipeout, true);
                order.MoveToTop(new ObjectIdCollection([output[0]]));
                if (Usable(mask.RetainedBoundary))
                    order.MoveAbove(new ObjectIdCollection([mask.RetainedBoundary]), output[0]);
            }
            var ordered = order.GetFullDrawOrder(0).Cast<ObjectId>().ToArray();
            var sources = FindBackground(transaction, ordered, output[0], region, mask.Contour, mask.RetainedBoundary,
                mask.Automatic ? null : mask.Sources.ToHashSet());
            CollectBackground(transaction, contour.OwnerId, sources, region, copies);
            EraseOutput(transaction, mask, output[0]);

            foreach (var copy in copies)
                if (!layer.IsNull) copy.LayerId = layer;
            output.AddRange(AppendFragments(db, transaction, space, order, output[0], copies));
            var native = (Wipeout)transaction.GetObject(output[0], OpenMode.ForWrite);
            WriteBlockMask(transaction, native, layer, mask.RetainedBoundary, output.Skip(1));
            contour.Visible = false;
            SaveMask(db, transaction, mask with { Sources = sources, Output = output.ToArray() });
            return copies.Count;
        }
        finally
        {
            foreach (var copy in copies) copy.Dispose();
        }
    }

    internal static void Remove(Database db, Transaction transaction, Mask mask)
    {
        EraseOutput(transaction, mask);
        if (Usable(mask.Contour) && transaction.GetObject(mask.Contour, OpenMode.ForWrite) is Polyline contour)
        {
            if (mask.CreatedContour) contour.Erase();
            else contour.Visible = true;
        }
        var registry = GetRegistry(db, transaction, false);
        var key = mask.Contour.Handle.ToString();
        if (registry?.Contains(key) != true) return;
        registry.UpgradeOpen();
        transaction.GetObject(registry.Remove(key), OpenMode.ForWrite).Erase();
    }

    private static void EraseOutput(Transaction transaction, Mask mask, ObjectId keep = default)
    {
        foreach (var id in mask.Output)
            if (id != keep && Usable(id)) transaction.GetObject(id, OpenMode.ForWrite, false, true).Erase();
    }

    private static DBDictionary? GetRegistry(Database db, Transaction transaction, bool create)
    {
        var named = (DBDictionary)transaction.GetObject(db.NamedObjectsDictionaryId, OpenMode.ForRead);
        if (named.Contains(RegistryName))
            return (DBDictionary)transaction.GetObject(named.GetAt(RegistryName), OpenMode.ForRead);
        if (!create) return null;
        named.UpgradeOpen();
        var result = new DBDictionary();
        named.SetAt(RegistryName, result);
        transaction.AddNewlyCreatedDBObject(result, true);
        return result;
    }

    internal static IEnumerable<Mask> ReadMasks(Database db, Transaction transaction)
    {
        var registry = GetRegistry(db, transaction, false);
        if (registry == null) yield break;
        foreach (DBDictionaryEntry entry in registry)
        {
            var record = (Xrecord)transaction.GetObject(entry.Value, OpenMode.ForRead);
            using var data = record.Data;
            var values = data?.AsArray();
            if (values is not { Length: >= 4 } || values[0].Value is not ObjectId contour ||
                values[1].Value is not int newContour || values[2].Value is not int count ||
                count < 0 || count > values.Length - 3) continue;
            bool automatic = values[3].Value is int mode && mode != 0;
            int first = values[3].Value is int ? 4 : 3;
            var layer = ObjectId.Null;
            if (values.Length > first && values[first].TypeCode == (int)DxfCode.HardPointerId &&
                values[first++].Value is ObjectId storedLayer)
                layer = storedLayer;
            var retainedBoundary = ObjectId.Null;
            if (values.Length > first + 1 && Equals(values[first].Value, RetainedBoundaryKey))
            {
                if (values[first + 1].Value is ObjectId boundaryId) retainedBoundary = boundaryId;
                first += 2;
            }
            var ids = values.Skip(first).Select(value => value.Value is ObjectId id ? id : ObjectId.Null).ToArray();
            if (count > ids.Length) continue;
            yield return new Mask(contour, newContour != 0, ids.Take(count).ToArray(), ids.Skip(count).ToArray(),
                automatic, layer, retainedBoundary);
        }
    }

    private static void SaveMask(Database db, Transaction transaction, Mask mask)
    {
        var registry = GetRegistry(db, transaction, true)!;
        var key = mask.Contour.Handle.ToString();
        Xrecord record;
        if (registry.Contains(key))
            record = (Xrecord)transaction.GetObject(registry.GetAt(key), OpenMode.ForWrite);
        else
        {
            if (!registry.IsWriteEnabled) registry.UpgradeOpen();
            record = new Xrecord { XlateReferences = true };
            registry.SetAt(key, record);
            transaction.AddNewlyCreatedDBObject(record, true);
        }
        var values = new List<TypedValue>
        {
            new((int)DxfCode.SoftPointerId, mask.Contour),
            new((int)DxfCode.Int32, mask.CreatedContour ? 1 : 0),
            new((int)DxfCode.Int32, mask.Sources.Length),
            new((int)DxfCode.Int32, mask.Automatic ? 1 : 0)
        };
        if (Usable(mask.HiddenLayer))
            values.Add(new TypedValue((int)DxfCode.HardPointerId, mask.HiddenLayer));
        if (Usable(mask.RetainedBoundary))
        {
            values.Add(new TypedValue((int)DxfCode.Text, RetainedBoundaryKey));
            values.Add(new TypedValue((int)DxfCode.SoftPointerId, mask.RetainedBoundary));
        }
        values.AddRange(mask.Sources.Concat(mask.Output).Select(id => new TypedValue((int)DxfCode.SoftPointerId, id)));
        using var data = new ResultBuffer(values.ToArray());
        record.Data = data;
    }

    private static Mask? ReadPrototype(Polyline contour, Transaction transaction)
    {
        if (contour.ExtensionDictionary.IsNull) return null;
        var dictionary = (DBDictionary)transaction.GetObject(contour.ExtensionDictionary, OpenMode.ForRead);
        if (!dictionary.Contains(PrototypeKey)) return null;
        var record = (Xrecord)transaction.GetObject(dictionary.GetAt(PrototypeKey), OpenMode.ForRead);
        using var data = record.Data;
        var values = data?.AsArray();
        if (values is not { Length: >= 2 } || values[0].Value is not int count || count < 0 ||
            count >= values.Length || values.Skip(1).Any(value => value.Value is not ObjectId))
            throw new InvalidOperationException("Association du prototype illisible.");
        var ids = values.Skip(1).Select(value => (ObjectId)value.Value).ToArray();
        return new Mask(contour.ObjectId, false, ids.Take(count).ToArray(), ids.Skip(count).ToArray(), Automatic: false);
    }
}
