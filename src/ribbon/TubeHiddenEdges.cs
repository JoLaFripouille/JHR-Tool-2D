using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

[assembly: CommandClass(typeof(Jhr.Tool2D.TubeHiddenEdges))]

namespace Jhr.Tool2D;

public sealed class TubeHiddenEdges
{
    private const double PointTolerance = 1e-6;
    private const double ParallelTolerance = 1e-9;

    private readonly record struct Flank(Point3d Start, Point3d End)
    {
        public double Length => Start.DistanceTo(End);
        public Vector3d Direction => (End - Start).GetNormal();
    }

    [CommandMethod("JHR_ARETES_CACHEES_TUBE", CommandFlags.Modal)]
    [CommandMethod("JHR_ARETES_CACHEES_TUBE_CALQUE", CommandFlags.Modal)]
    public static void Draw()
    {
        var document = App.DocumentManager.MdiActiveDocument;
        if (document == null) return;
        var editor = document.Editor;
        var database = document.Database;

        try
        {
            var point = editor.GetPoint("\nCliquer à l’intérieur du tube : ");
            if (point.Status != PromptStatus.OK) return;

            using var traced = editor.TraceBoundary(point.Value, false);
            try
            {
                if (traced.Count != 1 || traced[0] is not Polyline { Closed: true } contour)
                    throw new ArgumentException("Contour fermé introuvable. Afficher le tube en entier et cliquer dans sa vue.");

                var thickness = editor.GetDistance(new PromptDistanceOptions("\nÉpaisseur de paroi du tube : ")
                {
                    AllowNegative = false,
                    AllowZero = false,
                    Only2d = true
                });
                if (thickness.Status != PromptStatus.OK) return;

                var edges = Plan(contour, thickness.Value);
                using var transaction = database.TransactionManager.StartTransaction();
                AppendEdges(database, transaction, edges);
                transaction.Commit();
                editor.WriteMessage("\nDeux arêtes cachées créées sur le calque CACHE.");
            }
            finally
            {
                foreach (DBObject item in traced) item.Dispose();
            }
        }
        catch (System.Exception error)
        {
            editor.WriteMessage("\nArêtes cachées du tube : " + error.Message);
        }
    }

    internal static void AppendEdges(Database database, Transaction transaction,
        (Point3d Start, Point3d End)[] edges)
    {
        const string layerName = "CACHE";
        var linetype = GetOrCreateCacheLinetype(database, transaction);
        var layers = (LayerTable)transaction.GetObject(database.LayerTableId, OpenMode.ForRead);
        ObjectId layerId;
        if (layers.Has(layerName))
        {
            layerId = layers[layerName];
            var layer = (LayerTableRecord)transaction.GetObject(layerId, OpenMode.ForRead);
            if (layer.IsLocked) throw new ArgumentException("Le calque CACHE est verrouillé.");
        }
        else
        {
            layers.UpgradeOpen();
            using var layer = new LayerTableRecord { Name = layerName, LinetypeObjectId = linetype };
            layerId = layers.Add(layer);
            transaction.AddNewlyCreatedDBObject(layer, true);
        }

        var space = (BlockTableRecord)transaction.GetObject(database.CurrentSpaceId, OpenMode.ForWrite);
        foreach (var (start, end) in edges)
        {
            using var line = new Line(start, end);
            line.SetDatabaseDefaults(database);
            line.LayerId = layerId;
            line.LinetypeId = linetype;
            space.AppendEntity(line);
            transaction.AddNewlyCreatedDBObject(line, true);
        }
    }

    private static ObjectId GetOrCreateCacheLinetype(Database database, Transaction transaction)
    {
        var table = (LinetypeTable)transaction.GetObject(database.LinetypeTableId, OpenMode.ForRead);
        const string name = "CACHE";
        if (table.Has(name)) return table[name];

        // Match the simple CACHE pattern in acad.lin and acadiso.lin.
        var dash = database.Measurement == MeasurementValue.English ? 0.25 : 6.35;
        table.UpgradeOpen();
        using var linetype = new LinetypeTableRecord
        {
            Name = name, AsciiDescription = "Caché", NumDashes = 2, PatternLength = dash * 1.5
        };
        linetype.SetDashLengthAt(0, dash);
        linetype.SetDashLengthAt(1, -dash / 2);
        var id = table.Add(linetype);
        transaction.AddNewlyCreatedDBObject(linetype, true);
        return id;
    }

    internal static (Point3d Start, Point3d End)[] Plan(Polyline contour, double thickness)
    {
        if (!contour.Closed || !double.IsFinite(thickness) || thickness <= 0)
            throw new ArgumentException("Utiliser un contour fermé et une épaisseur positive.");

        var segments = new List<Flank>();
        for (var i = 0; i < contour.NumberOfVertices; i++)
        {
            if (Math.Abs(contour.GetBulgeAt(i)) > ParallelTolerance) continue;
            var flank = new Flank(contour.GetPoint3dAt(i), contour.GetPoint3dAt((i + 1) % contour.NumberOfVertices));
            if (flank.Length > PointTolerance) segments.Add(flank);
        }

        Flank first = default, second = default;
        var score = 0.0;
        var ambiguous = false;
        for (var i = 0; i < segments.Count; i++)
        {
            var a = segments[i];
            var direction = a.Direction;
            for (var j = i + 1; j < segments.Count; j++)
            {
                var b = segments[j];
                if (direction.DotProduct(b.Direction) > -1 + ParallelTolerance) continue;
                var begin = (b.End - a.Start).DotProduct(direction);
                var finish = (b.Start - a.Start).DotProduct(direction);
                var overlap = Math.Min(a.Length, finish) - Math.Max(0, begin);
                if (overlap <= PointTolerance) continue;
                var candidate = Math.Min(a.Length, b.Length);
                if (candidate > score + PointTolerance)
                {
                    (first, second, score, ambiguous) = (a, b, candidate, false);
                }
                else if (Math.Abs(candidate - score) <= PointTolerance &&
                         Math.Abs(direction.DotProduct(first.Direction)) < 1 - ParallelTolerance)
                {
                    ambiguous = true;
                }
            }
        }
        if (score == 0 || ambiguous)
            throw new ArgumentException("Deux longs côtés droits et parallèles sont nécessaires pour déterminer l’axe du tube.");

        var axis = first.Direction;
        var normal = contour.Normal.CrossProduct(axis).GetNormal();
        var separation = (second.Start - first.Start).DotProduct(normal);
        if (Math.Abs(separation) <= 2 * thickness + PointTolerance)
            throw new ArgumentException("L’épaisseur doit rester inférieure à la moitié de la largeur du tube.");

        var offset = normal * (separation < 0 ? -thickness : thickness);
        var bounds = contour.GeometricExtents;
        var reach = 2 * bounds.MinPoint.DistanceTo(bounds.MaxPoint) + 1;
        return [
            Clip(contour, first.Start + offset, axis, reach),
            Clip(contour, second.Start - offset, axis, reach)
        ];
    }

    private static (Point3d Start, Point3d End) Clip(Polyline contour, Point3d origin, Vector3d axis, double reach)
    {
        using var probe = new Line(origin - axis * reach, origin + axis * reach);
        var hits = new Point3dCollection();
        contour.IntersectWith(probe, Intersect.OnBothOperands, hits, IntPtr.Zero, IntPtr.Zero);

        var limits = new List<double>();
        foreach (Point3d point in hits)
        {
            var position = (point - origin).DotProduct(axis);
            if (!limits.Any(value => Math.Abs(value - position) <= PointTolerance))
                limits.Add(position);
        }
        if (limits.Count != 2)
            throw new ArgumentException("Impossible de limiter le trait caché à deux extrémités sur ce contour.");
        limits.Sort();
        return (origin + axis * limits[0], origin + axis * limits[1]);
    }
}
