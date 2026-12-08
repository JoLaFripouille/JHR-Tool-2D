using System.Globalization;
using System.Text.RegularExpressions;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using WorldDraw = Autodesk.AutoCAD.GraphicsInterface.WorldDraw;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

[assembly: CommandClass(typeof(Jhr.Tool2D.SectionMarker))]

namespace Jhr.Tool2D;

public static class SectionMarker
{
    private const string Prefix = "JHR_REPERE_COUPE_";
    private const double Tolerance = 1e-8;
    private const string SettingsKey = @"HKEY_CURRENT_USER\Software\JHR\JHR Tool 2D";
    private const string LastScaleName = "SectionMarkerScale";
    private static double? lastScale;


    [CommandMethod("JHR_REPERE_COUPE")]
    public static void Place()
    {
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc is null)
            return;
        if (AskScale(doc) is double scale)
            Trace(doc, scale);
    }

    private static void Trace(Document doc, double scale)
    {
        var editor = doc.Editor;
        var ucs = editor.CurrentUserCoordinateSystem;
        var start = editor.GetPoint("\nDépart du trait de coupe : ");
        if (start.Status != PromptStatus.OK)
            return;

        var origin = start.Value.TransformBy(ucs);
        var frame = ucs.CoordinateSystem3d;
        var placement = Matrix3d.AlignCoordinateSystem(
            Point3d.Origin, Vector3d.XAxis, Vector3d.YAxis, Vector3d.ZAxis,
            origin, frame.Xaxis, frame.Yaxis, frame.Zaxis);
        var height = TextHeight(doc.Database, scale);
        var points = new List<Point2d> { Point2d.Origin };
        while (true)
        {
            var jig = new SectionJig(points, placement, height, choosingSide: false);
            var picked = editor.Drag(jig);
            if (picked.Status == PromptStatus.None && points.Count > 1)
                break;
            if (picked.Status != PromptStatus.OK)
                return;
            if (jig.Point.GetDistanceTo(points[^1]) <= Tolerance)
            {
                editor.WriteMessage("\nChoisis un point distinct du précédent.");
                continue;
            }
            points.Add(jig.Point);
        }

        while (true)
        {
            var jig = new SectionJig(points, placement, height, choosingSide: true);
            if (editor.Drag(jig).Status != PromptStatus.OK)
                return;
            var direction = ArrowDirection(points, jig.Point);
            if (direction.Length <= Tolerance)
            {
                editor.WriteMessage("\nClique à côté du trait pour choisir un sens.");
                continue;
            }

            var label = AddMarker(doc.Database, points, direction, placement, scale);
            editor.WriteMessage($"\nRepère de coupe {label}–{label}.");
            return;
        }
    }

    private static double TextHeight(Database db, double scale) =>
        2.5 * (db.CurrentSpaceId == SymbolUtilityServices.GetBlockModelSpaceId(db) ? scale : 1.0);

    private static double? AskScale(Document doc)
    {
        var style = (string)App.GetSystemVariable("DIMSTYLE");
        var defaultScale = RememberedScale() ?? Math.Round(ScaleFromName(style, DimensionScalePattern) ?? 1.0, 8);
        var prompt = new PromptStringOptions($"\nÉchelle de la vue (30 pour 1:30) <1:{ScaleText(defaultScale)}>: ")
        {
            AllowSpaces = false
        };
        while (true)
        {
            var value = doc.Editor.GetString(prompt);
            if (value.Status == PromptStatus.None) return defaultScale;
            if (value.Status != PromptStatus.OK) return null;
            var input = value.StringResult.Trim().Replace(',', '.').Replace('/', ':');
            if (input.Length == 0) return defaultScale;
            var parts = input.Split(':');
            double? scale = parts.Length switch
            {
                1 => ParsePositive(parts[0]),
                2 when ParsePositive(parts[0]) is double numerator &&
                    ParsePositive(parts[1]) is double denominator => denominator / numerator,
                _ => null
            };
            if (scale is double factor && double.IsFinite(factor) && Math.Round(factor, 8) > 0)
            {
                var accepted = Math.Round(factor, 8);
                lastScale = accepted;
                try { Microsoft.Win32.Registry.SetValue(SettingsKey, LastScaleName, ScaleText(accepted)); }
                catch (System.Exception error) when (error is UnauthorizedAccessException or System.Security.SecurityException or System.IO.IOException)
                {
                    // Keep the current-session value if user preferences are unavailable.
                }
                return accepted;
            }
            doc.Editor.WriteMessage("\nSaisis par exemple 30 ou 1:30, ou Entrée pour garder l’échelle affichée.");
        }

        static double? ParsePositive(string value) =>
            double.TryParse(value, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture, out var parsed) &&
            double.IsFinite(parsed) && parsed > 0 ? parsed : null;
    }

    private static double? RememberedScale()
    {
        if (lastScale.HasValue) return lastScale;
        try
        {
            var value = Microsoft.Win32.Registry.GetValue(SettingsKey, LastScaleName, null) as string;
            if (double.TryParse(value, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture, out var scale) &&
                double.IsFinite(scale) && scale > 0)
                lastScale = scale;
        }
        catch (System.Exception error) when (error is UnauthorizedAccessException or System.Security.SecurityException or System.IO.IOException)
        {
            // Fall back to the drawing's active dimension style.
        }
        return lastScale;
    }

    private const string DimensionScalePattern = @"^ech\s+1\s*[-:]\s*([0-9]+(?:[.,][0-9]+)?)$";
    private const string LayerScalePattern = @"^cote\s+ech\s+1\s*[-:]\s*([0-9]+(?:[.,][0-9]+)?)$";

    private static string ScaleText(double scale) => scale.ToString("0.########", CultureInfo.InvariantCulture);

    private static double? ScaleFromName(string name, string pattern)
    {
        var match = Regex.Match(name, pattern, RegexOptions.IgnoreCase | RegexOptions.CultureInvariant);
        if (!match.Success)
            return null;
        var input = match.Groups[1].Value.Replace(',', '.');
        return double.TryParse(input, NumberStyles.AllowDecimalPoint, CultureInfo.InvariantCulture, out var scale)
            && double.IsFinite(scale) && scale > 0 ? scale : null;
    }

    private static ObjectId ScaleLayer(Database db, Transaction tr, double scale)
    {
        var layers = (LayerTable)tr.GetObject(db.LayerTableId, OpenMode.ForRead);
        LayerTableRecord? sample = null;
        var bestDistance = double.PositiveInfinity;
        foreach (ObjectId id in layers)
        {
            var layer = (LayerTableRecord)tr.GetObject(id, OpenMode.ForRead);
            var layerScale = ScaleFromName(layer.Name, LayerScalePattern);
            if (!layerScale.HasValue)
                continue;
            if (Math.Round(layerScale.Value, 8) == scale)
                return id;
            var distance = Math.Abs(layerScale.Value - scale);
            if (distance < bestDistance)
            {
                sample = layer;
                bestDistance = distance;
            }
        }

        var result = new LayerTableRecord { Name = "COTE ECH 1-" + ScaleText(scale) };
        if (sample is not null)
        {
            result.Color = sample.Color;
            result.LinetypeObjectId = sample.LinetypeObjectId;
            result.LineWeight = sample.LineWeight;
            result.IsPlottable = sample.IsPlottable;
        }
        layers.UpgradeOpen();
        var resultId = layers.Add(result);
        tr.AddNewlyCreatedDBObject(result, true);
        return resultId;
    }

    private static Vector2d ArrowDirection(IReadOnlyList<Point2d> path, Point2d side)
    {
        var direction = new Vector2d();
        var nearest = double.PositiveInfinity;
        for (var index = 1; index < path.Count; index++)
        {
            var start = path[index - 1];
            var delta = path[index] - start;
            var fraction = Math.Clamp((side - start).DotProduct(delta) / delta.DotProduct(delta), 0.0, 1.0);
            var distance = side.GetDistanceTo(start + delta * fraction);
            if (distance >= nearest)
                continue;
            nearest = distance;
            var normal = new Vector2d(-delta.Y, delta.X).GetNormal();
            var signed = (side - start).DotProduct(normal);
            direction = Math.Abs(signed) <= Tolerance ? new Vector2d() : normal * Math.Sign(signed);
        }
        return direction;
    }

    private static string AddMarker(Database db, IReadOnlyList<Point2d> path, Vector2d direction, Matrix3d placement, double scale)
    {
        using var tr = db.TransactionManager.StartTransaction();
        var blocks = (BlockTable)tr.GetObject(db.BlockTableId, OpenMode.ForWrite);
        var space = (BlockTableRecord)tr.GetObject(db.CurrentSpaceId, OpenMode.ForWrite);
        var label = NextLabel(tr, blocks);
        var name = Prefix + label;
        if (blocks.Has(name)) name += "_" + Guid.NewGuid().ToString("N");
        var definition = new BlockTableRecord { Name = name };
        var id = blocks.Add(definition);
        tr.AddNewlyCreatedDBObject(definition, true);

        void Append(Entity entity)
        {
            entity.LayerId = db.LayerZero;
            entity.ColorIndex = 7;
            definition.AppendEntity(entity);
            tr.AddNewlyCreatedDBObject(entity, true);
        }

        var height = TextHeight(db, scale);
        Append(TracePolyline(path, SymbolRadius(height)));
        foreach (var endpoint in new[] { path[0], path[^1] })
        {
            var (circle, arrow) = EndpointGeometry(endpoint, direction, height);
            Append(arrow);
            var fill = new Hatch();
            fill.SetDatabaseDefaults(db);
            fill.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");
            Append(fill);
            fill.AppendLoop(HatchLoopTypes.External, new ObjectIdCollection([arrow.ObjectId]));
            fill.EvaluateHatch(true);
            Append(circle);

            var text = new DBText();
            text.SetDatabaseDefaults(db);
            text.TextStyleId = db.Dimtxsty;
            text.Height = height * Math.Min(1.0, 2.0 / label.Length);
            text.TextString = label;
            text.HorizontalMode = TextHorizontalMode.TextCenter;
            text.VerticalMode = TextVerticalMode.TextVerticalMid;
            text.AlignmentPoint = To3D(endpoint);
            Append(text);
            text.AdjustAlignment(db);
        }

        var reference = new BlockReference(Point3d.Origin, id);
        reference.SetDatabaseDefaults(db);
        reference.LayerId = ScaleLayer(db, tr, scale);
        reference.ColorIndex = 7;
        reference.TransformBy(placement);
        space.AppendEntity(reference);
        tr.AddNewlyCreatedDBObject(reference, true);
        tr.Commit();
        return label;
    }

    private sealed class SectionJig(
        IReadOnlyList<Point2d> points, Matrix3d placement, double height, bool choosingSide) : DrawJig
    {
        private readonly Matrix3d inverse = placement.Inverse();
        private Point2d? cursor;

        public Point2d Point => cursor ?? points[^1];

        protected override SamplerStatus Sampler(JigPrompts prompts)
        {
            var options = new JigPromptPointOptions(choosingSide
                ? "\nClique du côté vers lequel doivent pointer les flèches : "
                : points.Count == 1 ? "\nPoint suivant : " : "\nPoint suivant ou Entrée pour terminer le tracé : ")
            {
                UserInputControls = UserInputControls.Accept3dCoordinates
            };
            if (!choosingSide)
            {
                options.UseBasePoint = true;
                options.BasePoint = To3D(points[^1]).TransformBy(placement);
                options.UserInputControls |= UserInputControls.GovernedByOrthoMode;
                if (points.Count > 1)
                    options.UserInputControls |= UserInputControls.NullResponseAccepted;
            }

            var pick = prompts.AcquirePoint(options);
            if (pick.Status == PromptStatus.None)
                return SamplerStatus.NoChange;
            if (pick.Status != PromptStatus.OK)
                return SamplerStatus.Cancel;
            var local = pick.Value.TransformBy(inverse);
            var point = new Point2d(local.X, local.Y);
            if (cursor.HasValue && point.GetDistanceTo(cursor.Value) <= Tolerance)
                return SamplerStatus.NoChange;
            cursor = point;
            return SamplerStatus.OK;
        }

        protected override bool WorldDraw(WorldDraw draw)
        {
            if (draw.Geometry is not { } geometry)
                return true;

            var path = points.ToList();
            if (!choosingSide && Point.GetDistanceTo(path[^1]) > Tolerance)
                path.Add(Point);
            var tangent = path.Count > 1 ? (path[1] - path[0]).GetNormal() : new Vector2d(1, 0);
            var direction = choosingSide && cursor.HasValue ? ArrowDirection(path, Point) : new Vector2d();
            if (direction.Length <= Tolerance)
                direction = new Vector2d(-tangent.Y, tangent.X);

            geometry.PushModelTransform(placement);
            try
            {
                if (path.Count > 1)
                {
                    using var trace = TracePolyline(path, SymbolRadius(height));
                    geometry.Draw(trace);
                }

                DrawArrow(path[0]);
                if (path.Count > 1)
                    DrawArrow(path[^1]);
            }
            finally
            {
                geometry.PopModelTransform();
            }
            return true;

            void DrawArrow(Point2d point)
            {
                var (circle, arrow) = EndpointGeometry(point, direction, height);
                using (circle)
                using (arrow)
                {
                    geometry.Draw(circle);
                    geometry.Draw(arrow);
                }
            }
        }
    }

    private static Polyline TracePolyline(IReadOnlyList<Point2d> path, double radius)
    {
        var trace = new Polyline(path.Count);
        for (var index = 0; index < path.Count; index++)
        {
            var point = path[index];
            if (index == 0 || index == path.Count - 1)
            {
                var inward = path[index == 0 ? 1 : path.Count - 2] - point;
                point += inward.GetNormal() * Math.Min(radius, inward.Length / 3);
            }
            trace.AddVertexAt(index, point, 0, 0, 0);
        }
        return trace;
    }

    private static double SymbolRadius(double letterHeight) => 5.5 * letterHeight / 7;

    private static (Circle Circle, Polyline Arrow) EndpointGeometry(Point2d origin, Vector2d direction, double height)
    {
        var cross = new Vector2d(-direction.Y, direction.X);
        var scale = height / 7;
        var radius = SymbolRadius(height);
        var halfBase = 10.4410872 * scale;
        var circle = new Circle(To3D(origin), Vector3d.ZAxis, radius);
        var arrow = new Polyline(5) { Closed = true };
        arrow.AddVertexAt(0, origin + cross * radius, 0, 0, 0);
        arrow.AddVertexAt(1, origin + cross * halfBase, 0, 0, 0);
        arrow.AddVertexAt(2, origin + direction * (8.4410872 * scale), 0, 0, 0);
        arrow.AddVertexAt(3, origin - cross * halfBase, 0, 0, 0);
        arrow.AddVertexAt(4, origin - cross * radius, 1, 0, 0);
        return (circle, arrow);
    }

    private static Point3d To3D(Point2d p) => new(p.X, p.Y, 0);

    private static string NextLabel(Transaction tr, BlockTable blocks)
    {
        var highest = 0;
        var referenceClass = RXObject.GetClass(typeof(BlockReference));
        foreach (ObjectId spaceId in blocks)
        {
            var space = (BlockTableRecord)tr.GetObject(spaceId, OpenMode.ForRead);
            if (!space.IsLayout) continue;
            foreach (ObjectId id in space)
            {
                if (!id.ObjectClass.IsDerivedFrom(referenceClass)) continue;
                var reference = (BlockReference)tr.GetObject(id, OpenMode.ForRead);
                var definitionId = reference.IsDynamicBlock ? reference.DynamicBlockTableRecord : reference.BlockTableRecord;
                var definition = (BlockTableRecord)tr.GetObject(definitionId, OpenMode.ForRead);
                if (!definition.Name.StartsWith(Prefix, StringComparison.OrdinalIgnoreCase))
                    continue;
                var markerLabel = definition.Name[Prefix.Length..].Split('_', 2)[0];
                highest = Math.Max(highest, LabelNumber(markerLabel));
            }
        }

        var label = "";
        for (var index = highest + 1; index > 0; index /= 26)
        {
            index--;
            label = (char)('A' + index % 26) + label;
        }
        return label;
    }

    private static int LabelNumber(string label)
    {
        if (label.Length is 0 or > 5)
            return 0;
        var number = 0;
        foreach (var c in label.ToUpperInvariant())
        {
            if (c is < 'A' or > 'Z')
                return 0;
            number = number * 26 + c - 'A' + 1;
        }
        return number;
    }
}
