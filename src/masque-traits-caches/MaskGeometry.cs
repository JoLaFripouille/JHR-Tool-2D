using System;
using System.Collections.Generic;
using System.Linq;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using CadException = Autodesk.AutoCAD.Runtime.Exception;

namespace JhrMasqueTraitsCaches;

public sealed partial class MasqueTraitsCaches
{
    private const string HiddenLinetype = "JHR_MASQUE_CACHE";
    private const string DefaultHiddenLayer = "CACHE";

    private static Point2d[] ReadContour(Polyline contour)
    {
        const double tolerance = 1e-8;
        if (!contour.Closed || contour.NumberOfVertices < 3 || Math.Abs(contour.Elevation) > tolerance ||
            !contour.Normal.IsEqualTo(Vector3d.ZAxis, new Tolerance(tolerance, tolerance)))
            throw new InvalidOperationException("Utiliser un contour fermé dans le plan XY à Z = 0.");

        int count = contour.NumberOfVertices;
        var vertices = new Point2d[count + 1];
        for (int i = 0; i < count; i++)
        {
            if (contour.GetSegmentType(i) != SegmentType.Line)
                throw new InvalidOperationException("Le contour du prototype accepte uniquement des segments droits.");
            vertices[i] = contour.GetPoint2dAt(i);
        }
        vertices[count] = vertices[0];
        if (Math.Abs(contour.Area) <= tolerance)
            throw new InvalidOperationException("Le contour doit délimiter une surface.");
        return vertices;
    }

    internal static bool Eligible(DBObject entity) =>
        entity is BlockReference or Line or Polyline or Polyline2d or Arc or Circle or Ellipse or Spline or Xline or Ray;

    internal static bool NeedsUnboundedCheck(Entity entity) => entity is Xline or Ray;

    private static ObjectId[] FindBackground(Transaction transaction, ObjectId[] ordered, ObjectId cutoff,
        CropBoundary region, ObjectId guide = default, ObjectId retainedBoundary = default,
        HashSet<ObjectId>? selected = null)
    {
        var result = new List<ObjectId>();
        foreach (var id in ordered)
        {
            if (id == cutoff) break;
            if (id == guide || id == retainedBoundary || (selected != null && !selected.Contains(id))) continue;
            if (!Usable(id)) continue;
            if (transaction.GetObject(id, OpenMode.ForRead) is not Entity source ||
                !Eligible(source) || !source.Visible || SourceIsHidden(transaction, source) ||
                source.Linetype == HiddenLinetype) continue;
            if (NeedsUnboundedCheck(source) || CanOverlap(source, region))
                result.Add(id);
        }
        return result.ToArray();
    }

    private static bool CanOverlap(Entity source, CropBoundary region)
    {
        try
        {
            var bounds = source.GeometricExtents;
            bounds.TransformBy(region.ToPlane);
            return region.Overlaps(bounds) && (source is BlockReference || IsPlanar(bounds, region));
        }
        catch (CadException)
        {
            return source is BlockReference;
        }
    }

    private static bool IsPlanar(Extents3d bounds, CropBoundary region) =>
        Math.Abs(bounds.MinPoint.Z) <= region.Tolerance && Math.Abs(bounds.MaxPoint.Z) <= region.Tolerance;

    private static bool SourceIsHidden(Transaction transaction, Entity source) =>
        SourceLayer(transaction, source, null) is { } layer && (layer.IsOff || layer.IsFrozen);

    private static LayerTableRecord? SourceLayer(Transaction transaction, Entity source, LayerTableRecord? parentLayer) =>
        parentLayer != null && source.Layer == "0" ? parentLayer :
        Usable(source.LayerId) ? transaction.GetObject(source.LayerId, OpenMode.ForRead) as LayerTableRecord : null;

    private static void CollectBackground(Transaction transaction, ObjectId owner,
        ObjectId[] sources, CropBoundary region, List<Entity> copies)
    {
        foreach (ObjectId id in sources)
        {
            var source = (Entity)transaction.GetObject(id, OpenMode.ForRead);
            if (source.OwnerId != owner) continue;
            CollectEntity(transaction, source, region, copies, null, LineWeight.ByLayer);
        }
    }

    private static void CollectEntity(Transaction transaction, Entity source, CropBoundary region,
        List<Entity> copies, LayerTableRecord? parentLayer, LineWeight parentWeight)
    {
        if (!Eligible(source) || !source.Visible) return;
        var layer = SourceLayer(transaction, source, parentLayer);
        if (layer is { IsOff: true } or { IsFrozen: true }) return;
        LineWeight weight = source.LineWeight switch
        {
            LineWeight.ByBlock => parentWeight,
            LineWeight.ByLayer => layer?.LineWeight ?? LineWeight.ByLayer,
            _ => source.LineWeight
        };
        if (source is BlockReference block)
        {
            if (!CanOverlap(block, region)) return;
            // Only temporary pieces are read. The original insert and definition stay in the drawing.
            var members = new DBObjectCollection();
            try
            {
                block.Explode(members);
                foreach (DBObject member in members)
                    if (member is Entity entity)
                        CollectEntity(transaction, entity, region, copies, layer, weight);
            }
            catch (CadException) when (members.Count == 0)
            {
                // Some proxies and unloaded references cannot provide geometry.
            }
            finally
            {
                foreach (DBObject member in members) member.Dispose();
            }
            return;
        }

        using var finite = source switch
        {
            Xline xline => FiniteLine(xline, xline.BasePoint, xline.UnitDir, false, region),
            Ray ray => FiniteLine(ray, ray.BasePoint, ray.UnitDir, true, region),
            _ => null
        };
        if (source is not Curve original || (NeedsUnboundedCheck(source) && finite == null)) return;
        Curve curve = finite ?? original;
        if (!CanOverlap(curve, region)) return;
        using var local = (Curve)curve.Clone();
        local.TransformBy(region.ToPlane);
        int first = copies.Count;
        ClipCurve(curve, local, region, copies);
        for (int i = first; i < copies.Count; i++)
        {
            if (layer != null) copies[i].LayerId = layer.ObjectId;
            copies[i].LineWeight = weight;
        }
    }

    private static Line? FiniteLine(Entity source, Point3d origin, Vector3d direction, bool ray, CropBoundary region)
    {
        var start = origin.TransformBy(region.ToPlane);
        var axis = direction.TransformBy(region.ToPlane);
        if (Math.Abs(start.Z) > region.Tolerance || Math.Abs(axis.Z) > 1e-10) return null;
        var bounds = region.Bounds;
        var low = bounds.MinPoint;
        var high = bounds.MaxPoint;
        double[] projections =
        [
            (low - start).DotProduct(axis), (high - start).DotProduct(axis),
            (new Point3d(low.X, high.Y, 0) - start).DotProduct(axis),
            (new Point3d(high.X, low.Y, 0) - start).DotProduct(axis)
        ];
        // The probe must extend far enough that a split outside the contour
        // cannot be mistaken for a coincident boundary segment.
        var margin = low.DistanceTo(high) * .125;
        var first = projections.Min() - margin;
        var last = projections.Max() + margin;
        if (ray) first = Math.Max(0, first);
        if (last - first <= region.Tolerance) return null;
        var line = new Line(origin + direction * first, origin + direction * last);
        line.SetPropertiesFrom(source);
        return line;
    }

    private static ObjectId GetHiddenLinetype(Database database, Transaction transaction)
    {
        var table = (LinetypeTable)transaction.GetObject(database.LinetypeTableId, OpenMode.ForRead);
        if (table.Has(HiddenLinetype)) return table[HiddenLinetype];

        table.UpgradeOpen();
        using var record = new LinetypeTableRecord
        {
            Name = HiddenLinetype,
            AsciiDescription = "JHR - Traits cachés du masque",
            NumDashes = 2,
            PatternLength = 4.5
        };
        record.SetDashLengthAt(0, 3.0);
        record.SetDashLengthAt(1, -1.5);
        ObjectId id = table.Add(record);
        transaction.AddNewlyCreatedDBObject(record, true);
        return id;
    }

}
