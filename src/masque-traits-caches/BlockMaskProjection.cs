using System;
using System.Collections.Generic;
using System.Linq;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;

namespace JhrMasqueTraitsCaches;

public sealed partial class MasqueTraitsCaches
{
    private const string BlockMaskKey = "JHR_MASQUE_TRAITS_CACHES_BLOC";
    private const string ProjectedOutputKey = "JHR_MASQUE_TRAITS_CACHES_PROJECTION";
    private static readonly RXClass BlockReferenceClass = RXObject.GetClass(typeof(BlockReference));
    private static readonly RXClass WipeoutClass = RXObject.GetClass(typeof(Wipeout));

    private static Xrecord? ReadRecord(Transaction read, DBObject owner, string key)
    {
        if (owner.ExtensionDictionary.IsNull) return null;
        var dictionary = (DBDictionary)read.GetObject(owner.ExtensionDictionary, OpenMode.ForRead);
        return dictionary.Contains(key) ? (Xrecord)read.GetObject(dictionary.GetAt(key), OpenMode.ForRead) : null;
    }

    private static void WriteRecord(Transaction transaction, DBObject owner, string key, TypedValue[] values)
    {
        if (owner.ExtensionDictionary.IsNull) owner.CreateExtensionDictionary();
        var dictionary = (DBDictionary)transaction.GetObject(owner.ExtensionDictionary, OpenMode.ForRead);
        Xrecord record;
        if (dictionary.Contains(key))
            record = (Xrecord)transaction.GetObject(dictionary.GetAt(key), OpenMode.ForWrite);
        else
        {
            dictionary.UpgradeOpen();
            record = new Xrecord { XlateReferences = true };
            dictionary.SetAt(key, record);
            transaction.AddNewlyCreatedDBObject(record, true);
        }
        using var buffer = new ResultBuffer(values);
        record.Data = buffer;
    }

    private sealed record BlockMask(ObjectId Layer, ObjectId RetainedBoundary, ObjectId[] Fragments);

    private static BlockMask? ReadBlockMask(Transaction transaction, Wipeout wipeout)
    {
        using var data = ReadRecord(transaction, wipeout, BlockMaskKey)?.Data;
        var values = data?.AsArray();
        if (values is not { Length: > 0 } || values[0].Value is not int flags) return null;
        int next = 1;
        var layer = ReadId(1);
        var retained = ReadId(2);
        return new BlockMask(layer, retained, values.Skip(next).Select(value =>
            value.Value is ObjectId id ? id : ObjectId.Null).ToArray());

        ObjectId ReadId(int flag) => (flags & flag) != 0 && next < values.Length &&
            values[next++].Value is ObjectId id ? id : ObjectId.Null;
    }

    private static void WriteBlockMask(Transaction transaction, Wipeout wipeout, ObjectId layer,
        ObjectId retainedBoundary, IEnumerable<ObjectId> fragments)
    {
        int flags = (Usable(layer) ? 1 : 0) | (Usable(retainedBoundary) ? 2 : 0);
        var values = new List<TypedValue> { new((int)DxfCode.Int32, flags) };
        if ((flags & 1) != 0) values.Add(new TypedValue((int)DxfCode.HardPointerId, layer));
        if ((flags & 2) != 0) values.Add(new TypedValue((int)DxfCode.SoftPointerId, retainedBoundary));
        values.AddRange(fragments.Select(id => new TypedValue((int)DxfCode.SoftPointerId, id)));
        WriteRecord(transaction, wipeout, BlockMaskKey, values.ToArray());
    }

    private sealed record ProjectedBoundary(Point3d[] Vertices, BlockMask? Mask);

    private static bool ReadBlockBoundaries(Transaction read, BlockReference block, Matrix3d parent,
        LayerTableRecord? parentLayer, List<ProjectedBoundary> result, HashSet<ObjectId> definitions)
    {
        if (!block.Visible || !Usable(block.BlockTableRecord)) return false;
        var layer = SourceLayer(read, block, parentLayer);
        if (layer is { IsOff: true } or { IsFrozen: true }) return false;
        var definition = (BlockTableRecord)read.GetObject(block.BlockTableRecord, OpenMode.ForRead);
        if (definition.IsFromExternalReference) return false;
        definitions.Add(definition.ObjectId);
        definitions.Add(definition.DrawOrderTableId);
        if (block.IsDynamicBlock) definitions.Add(block.DynamicBlockTableRecord);
        var transform = parent * block.BlockTransform;
        var sorted = (DrawOrderTable)read.GetObject(definition.DrawOrderTableId, OpenMode.ForRead);
        bool previousOutput = ReadRecord(read, definition, ProjectedOutputKey) != null;
        foreach (ObjectId id in sorted.GetFullDrawOrder(0))
        {
            if (!Usable(id) || !(id.ObjectClass.IsDerivedFrom(BlockReferenceClass) ||
                id.ObjectClass.IsDerivedFrom(WipeoutClass))) continue;
            var entity = read.GetObject(id, OpenMode.ForRead);
            if (entity is BlockReference child)
                previousOutput |= ReadBlockBoundaries(read, child, transform, layer, result, definitions);
            else if (entity is Wipeout { Visible: true } wipeout &&
                     SourceLayer(read, wipeout, layer) is not ({ IsOff: true } or { IsFrozen: true }))
            {
                var points = wipeout.GetVertices().Cast<Point3d>().Select(point => point.TransformBy(transform)).ToArray();
                if (points.Length < 3 || points.Any(point => Math.Abs(point.Z) > 1e-8)) continue;
                result.Add(new ProjectedBoundary(points, ReadBlockMask(read, wipeout)));
            }
        }
        return previousOutput;
    }

    internal static bool ProjectBlockMasks(Database db, Transaction transaction, ObjectId owner,
        HashSet<ObjectId> definitions) => ProjectInSpace(db, transaction, owner, definitions, []);

    private static bool ProjectInSpace(Database db, Transaction transaction, ObjectId owner,
        HashSet<ObjectId> definitions, HashSet<ObjectId> visited)
    {
        var space = (BlockTableRecord)transaction.GetObject(owner, OpenMode.ForRead);
        var order = (DrawOrderTable)transaction.GetObject(space.DrawOrderTableId, OpenMode.ForRead);
        var ordered = order.GetFullDrawOrder(0).Cast<ObjectId>().ToArray();
        var oldRecord = ReadRecord(transaction, space, ProjectedOutputKey);
        using var oldData = oldRecord?.Data;
        var old = oldData?.AsArray().Where(value => value.Value is ObjectId)
            .Select(value => (ObjectId)value.Value).Where(Usable)
            .Where(id => transaction.GetObject(id, OpenMode.ForRead).OwnerId == owner).ToHashSet() ?? [];
        bool hasMasks = false;
        var changes = new Dictionary<ObjectId, List<Entity>>();
        var localMasks = new Dictionary<ObjectId, BlockMask>();
        try
        {
            foreach (var id in ordered)
            {
                if (!Usable(id) || !(id.ObjectClass.IsDerivedFrom(BlockReferenceClass) ||
                    (!space.IsLayout && id.ObjectClass.IsDerivedFrom(WipeoutClass)))) continue;
                var boundaries = new List<ProjectedBoundary>();
                var entity = transaction.GetObject(id, OpenMode.ForRead);
                if (entity is BlockReference block)
                {
                    bool previousOutput = ReadBlockBoundaries(transaction, block, Matrix3d.Identity, null, boundaries, definitions);
                    if ((previousOutput || boundaries.Any(boundary => boundary.Mask != null)) &&
                        visited.Add(block.BlockTableRecord))
                        ProjectInSpace(db, transaction, block.BlockTableRecord, definitions, visited);
                }
                else if (!space.IsLayout && entity is Wipeout { Visible: true } wipeout &&
                    !SourceIsHidden(transaction, wipeout) && ReadBlockMask(transaction, wipeout) is { } local)
                {
                    var vertices = wipeout.GetVertices().Cast<Point3d>().ToArray();
                    if (vertices.Length < 3 || vertices.Any(point => Math.Abs(point.Z) > 1e-8)) continue;
                    boundaries.Add(new ProjectedBoundary(vertices, local));
                    localMasks.Add(id, local);
                    old.UnionWith(local.Fragments.Where(Usable)
                        .Where(fragment => transaction.GetObject(fragment, OpenMode.ForRead).OwnerId == owner));
                }
                if (!boundaries.Any(boundary => boundary.Mask != null)) continue;
                hasMasks = true;
                var copies = new List<Entity>();
                changes.Add(id, copies);
                foreach (var boundary in boundaries)
                {
                    using var contour = BoundaryPolyline(boundary.Vertices);
                    if (contour == null) continue;
                    using var region = new CropBoundary(contour);
                    RemoveCoveredPieces(region, copies);
                    if (boundary.Mask is not { } mask) continue;
                    var sources = FindBackground(transaction, ordered, id, region, retainedBoundary: mask.RetainedBoundary);
                    var layer = Usable(mask.Layer) ? mask.Layer : DefaultLayer(db, transaction);
                    int first = copies.Count;
                    CollectBackground(transaction, owner, sources, region, copies);
                    for (int i = first; i < copies.Count; i++)
                        if (!layer.IsNull) copies[i].LayerId = layer;
                }
            }
            if (ProjectionMatches(transaction, order, old, changes)) return hasMasks;
            space.UpgradeOpen();
            order.UpgradeOpen();
            foreach (var id in old.Where(Usable))
                transaction.GetObject(id, OpenMode.ForWrite, false, true).Erase();
            var output = new List<ObjectId>();
            foreach (var (anchor, copies) in changes)
            {
                var added = AppendFragments(db, transaction, space, order, anchor, copies);
                output.AddRange(added);
                if (localMasks.TryGetValue(anchor, out var local))
                    WriteBlockMask(transaction, (Wipeout)transaction.GetObject(anchor, OpenMode.ForWrite, false, true),
                        local.Layer, local.RetainedBoundary, added);
            }
            WriteRecord(transaction, space, ProjectedOutputKey, output.Count == 0
                ? [new TypedValue((int)DxfCode.Int32, 0)]
                : output.Select(id => new TypedValue((int)DxfCode.SoftPointerId, id)).ToArray());
            return hasMasks;
        }
        finally
        {
            foreach (var copies in changes.Values)
                foreach (var copy in copies) copy.Dispose();
        }
    }

    private static bool ProjectionMatches(Transaction read, DrawOrderTable order, HashSet<ObjectId> old,
        Dictionary<ObjectId, List<Entity>> changes)
    {
        if (changes.Values.Sum(copies => copies.Count) != old.Count) return false;
        if (old.Count == 0) return true;
        var sorted = order.GetFullDrawOrder(0).Cast<ObjectId>().ToArray();
        foreach (var (anchor, copies) in changes)
        {
            if (copies.Count == 0) continue;
            int position = Array.IndexOf(sorted, anchor);
            if (position < 0 || sorted.Length - position <= copies.Count) return false;
            for (int i = 0; i < copies.Count; i++)
            {
                var id = sorted[position + i + 1];
                if (!old.Contains(id) || read.GetObject(id, OpenMode.ForRead) is not Entity existing ||
                    !SameFragment(existing, copies[i])) return false;
            }
        }
        return true;
    }

    private static bool SameFragment(Entity existing, Entity expected)
    {
        if (existing.GetType() != expected.GetType() || existing.LayerId != expected.LayerId ||
            existing.Linetype != HiddenLinetype || existing.LineWeight != expected.LineWeight ||
            existing.LinetypeScale != expected.LinetypeScale || !existing.Color.Equals(expected.Color) ||
            !existing.Transparency.Equals(expected.Transparency)) return false;
        var tolerance = new Tolerance(1e-8, 1e-8);
        if (existing is Line line && expected is Line otherLine)
            return line.StartPoint.IsEqualTo(otherLine.StartPoint, tolerance) &&
                line.EndPoint.IsEqualTo(otherLine.EndPoint, tolerance) && line.Thickness == otherLine.Thickness;
        if (existing is Arc arc && expected is Arc otherArc)
            return arc.Center.IsEqualTo(otherArc.Center, tolerance) && arc.Normal.IsEqualTo(otherArc.Normal, tolerance) &&
                arc.StartPoint.IsEqualTo(otherArc.StartPoint, tolerance) && arc.EndPoint.IsEqualTo(otherArc.EndPoint, tolerance) &&
                arc.Thickness == otherArc.Thickness;
        if (existing is Circle circle && expected is Circle otherCircle)
            return circle.Center.IsEqualTo(otherCircle.Center, tolerance) && circle.Normal.IsEqualTo(otherCircle.Normal, tolerance) &&
                circle.Radius == otherCircle.Radius && circle.Thickness == otherCircle.Thickness;
        if (existing is Polyline polyline && expected is Polyline otherPolyline)
            return polyline.NumberOfVertices == otherPolyline.NumberOfVertices && polyline.Closed == otherPolyline.Closed &&
                polyline.Normal.IsEqualTo(otherPolyline.Normal, tolerance) && polyline.Elevation == otherPolyline.Elevation &&
                polyline.Thickness == otherPolyline.Thickness &&
                Enumerable.Range(0, polyline.NumberOfVertices).All(i =>
                    polyline.GetPoint2dAt(i).IsEqualTo(otherPolyline.GetPoint2dAt(i), tolerance) &&
                    polyline.GetBulgeAt(i) == otherPolyline.GetBulgeAt(i) &&
                    polyline.GetStartWidthAt(i) == otherPolyline.GetStartWidthAt(i) &&
                    polyline.GetEndWidthAt(i) == otherPolyline.GetEndWidthAt(i));
        return false;
    }

    private static Polyline? BoundaryPolyline(IEnumerable<Point3d> points)
    {
        var contour = new Polyline { Closed = true };
        foreach (var point in points)
        {
            var vertex = new Point2d(point.X, point.Y);
            if (contour.NumberOfVertices > 0 && vertex.IsEqualTo(contour.GetPoint2dAt(0))) break;
            contour.AddVertexAt(contour.NumberOfVertices, vertex, 0, 0, 0);
        }
        if (contour.NumberOfVertices >= 3 && Math.Abs(contour.Area) > 1e-8) return contour;
        contour.Dispose();
        return null;
    }

    private static ObjectId[] AppendFragments(Database db, Transaction transaction, BlockTableRecord owner,
        DrawOrderTable order, ObjectId anchor, List<Entity> copies)
    {
        if (copies.Count == 0) return [];
        var linetype = GetHiddenLinetype(db, transaction);
        var ids = new ObjectIdCollection();
        foreach (var copy in copies)
        {
            copy.LinetypeId = linetype;
            var id = owner.AppendEntity(copy);
            transaction.AddNewlyCreatedDBObject(copy, true);
            ids.Add(id);
        }
        order.MoveAbove(ids, anchor);
        return ids.Cast<ObjectId>().ToArray();
    }

    private static void RemoveCoveredPieces(CropBoundary region, List<Entity> copies)
    {
        for (int i = copies.Count - 1; i >= 0; i--)
        {
            if (copies[i] is not Curve curve) continue;
            using var local = (Curve)curve.Clone();
            local.TransformBy(region.ToPlane);
            if (!region.Overlaps(local.GeometricExtents)) continue;
            var visible = new List<Entity>();
            try
            {
                ClipCurve(curve, local, region, visible, keepInside: false);
            }
            catch
            {
                foreach (var piece in visible) piece.Dispose();
                throw;
            }
            copies.RemoveAt(i);
            curve.Dispose();
            copies.InsertRange(i, visible);
        }
    }
}
