using System.Globalization;
using System.IO;
using System.Security;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using Microsoft.Win32;
using CadColor = Autodesk.AutoCAD.Colors.Color;
using App = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using Registry = Microsoft.Win32.Registry;

[assembly: CommandClass(typeof(Jhr.Tool2D.InsulationFill))]

namespace Jhr.Tool2D;

public static class InsulationFill
{
    private const string Registration = "JHR_ISOLANT";
    private const string SettingsKey = @"HKEY_CURRENT_USER\Software\JHR\JHR Tool 2D";
    private const string BackgroundPreference = "InsulationBackground";
    private const double Tolerance = 1e-7;
    private const double PitchRatio = 0.4;
    private const int MaxRepeats = 512;
    private static bool? lastBackground;

    private readonly record struct Vertex(Point2d Point, double Bulge);
    private readonly record struct Fold(Point2d Center, double Radius, int Turn);
    private readonly record struct Fill(Vertex[] Vertices, int Repeats, double Width);

    [CommandMethod("JHR_ISOLANT")]
    public static void Place()
    {
        var document = App.DocumentManager.MdiActiveDocument;
        if (document == null) return;

        var editor = document.Editor;
        var paleYellow = ReadBackgroundPreference();
        var placed = new HashSet<string>(StringComparer.Ordinal);
        while (true)
        {
            var prompt = new PromptPointOptions(
                $"\nCliquer dans une bande à isoler, Entrée pour terminer (fond {(paleYellow ? "oui" : "non")}) : ")
            {
                AllowNone = true
            };
            prompt.Keywords.Add("Fond");
            prompt.Keywords.Add("Actualiser");

            var point = PickInside(editor, prompt);
            if (point.Status == PromptStatus.Keyword && point.StringResult == "Fond")
            {
                paleYellow = !paleYellow;
                continue;
            }

            var target = ObjectId.Null;
            if (point.Status == PromptStatus.Keyword)
            {
                var select = new PromptEntityOptions("\nSélectionner l’isolant à actualiser : ");
                select.SetRejectMessage("\nSélectionner un objet créé par Isolant.");
                select.AddAllowedClass(typeof(Polyline), exactMatch: true);
                select.AddAllowedClass(typeof(BlockReference), exactMatch: true);
                var selected = editor.GetEntity(select);
                if (selected.Status != PromptStatus.OK) return;
                target = selected.ObjectId;
                point = PickInside(editor, new PromptPointOptions("\nCliquer dans la nouvelle bande : "));
            }

            if (point.Status != PromptStatus.OK) return;
            if (PlaceOne(editor, document.Database, point.Value, target, paleYellow, placed))
                RememberBackground(paleYellow);
        }
    }

    private static bool ReadBackgroundPreference()
    {
        if (lastBackground.HasValue) return lastBackground.Value;
        try
        {
            lastBackground = Registry.GetValue(SettingsKey, BackgroundPreference, 0) is int value && value == 1;
        }
        catch (System.Exception error) when (error is UnauthorizedAccessException or SecurityException or IOException)
        {
            lastBackground = false;
        }
        return lastBackground.Value;
    }

    private static void RememberBackground(bool value)
    {
        if (lastBackground == value) return;
        lastBackground = value;
        try
        {
            Registry.SetValue(SettingsKey, BackgroundPreference, value ? 1 : 0, RegistryValueKind.DWord);
        }
        catch (System.Exception error) when (error is UnauthorizedAccessException or SecurityException or IOException)
        {
            // The preference remains available until the end of this session.
        }
    }

    private static bool PlaceOne(Editor editor, Database database, Point3d point, ObjectId target,
        bool paleYellow, HashSet<string> placed)
    {
        try
        {
            using var transaction = database.TransactionManager.StartTransaction();
            var previous = target.IsNull ? null : (Entity)transaction.GetObject(target, OpenMode.ForRead);
            using var marker = previous?.GetXDataForApplication(Registration);
            if (previous != null && (marker == null || previous.OwnerId != database.CurrentSpaceId))
                throw new ArgumentException("Sélectionner un isolant créé par cette commande, dans l’espace courant.");

            var legacyHatch = previous is Polyline legacy
                ? ReadLegacyBackground(database, transaction, legacy, marker!)
                : null;
            using var boundaries = TraceBand(editor, database, point, previous, legacyHatch);
            try
            {
                var traced = boundaries.OfType<Polyline>().Where(boundary => boundary.Closed)
                    .MaxBy(boundary => boundary.Area);
                if (traced == null)
                    throw new ArgumentException("La bande doit être fermée et entièrement visible.");

                using var cutOutline = BrokenEndOutline(traced, out var axis, out var layout);
                using var envelope = layout;
                using var rectangle = cutOutline == null ? RectangularOutline(traced) : null;
                var contour = cutOutline ?? rectangle ?? traced;
                var fill = Plan(envelope ?? contour, envelope == null ? null : axis);
                var key = string.Join("|", Enumerable.Range(0, contour.NumberOfVertices)
                    .Select(contour.GetPoint3dAt)
                    .Select(p => FormattableString.Invariant($"{p.X:F6},{p.Y:F6},{p.Z:F6}"))
                    .Order(StringComparer.Ordinal));
                if (previous == null && placed.Contains(key))
                {
                    editor.WriteMessage("\nCette bande a déjà été isolée dans cette série.");
                    return false;
                }

                var pieces = cutOutline == null ? new[] { fill.Vertices } : TrimMotif(fill.Vertices, contour);
                Write(database, transaction, previous, legacyHatch, contour, pieces, paleYellow);
                transaction.Commit();
                placed.Add(key);
                editor.WriteMessage($"\nIsolant centré. Épaisseur moyenne {fill.Width:0.##}, {fill.Repeats} motifs.");
                return true;
            }
            finally
            {
                foreach (DBObject boundary in boundaries) boundary.Dispose();
            }
        }
        catch (System.Exception error)
        {
            editor.WriteMessage("\nIsolant : " + error.Message);
            return false;
        }
    }

    private static Polyline? BrokenEndOutline(Polyline traced, out Vector2d axis, out Polyline? layout)
    {
        axis = default;
        layout = null;
        if (traced.NumberOfVertices < 5) return null;

        var points = new Point2d[traced.NumberOfVertices];
        for (var i = 0; i < points.Length; i++)
        {
            if (Math.Abs(traced.GetBulgeAt(i)) > Tolerance) return null;
            points[i] = traced.GetPoint2dAt(i);
        }

        var longest = LongestEdge(points);
        if (longest.Length <= Tolerance) return null;

        var along = longest.GetNormal();
        var across = new Vector2d(-along.Y, along.X);
        var origin = points[0];
        var local = points.Select(point =>
        {
            var offset = point - origin;
            return new Point2d(offset.DotProduct(along), offset.DotProduct(across));
        }).ToArray();
        var lower = local.Min(point => point.Y);
        var upper = local.Max(point => point.Y);
        var width = upper - lower;
        if (width <= Tolerance) return null;

        var railCorners = Enumerable.Range(0, local.Length)
            .Where(i => Math.Min(local[i].Y - lower, upper - local[i].Y) <= Tolerance)
            .ToArray();
        var ends = new List<Point2d[]>();
        for (var i = 0; i < railCorners.Length; i++)
        {
            var start = railCorners[i];
            var end = railCorners[(i + 1) % railCorners.Length];
            if (Math.Abs(local[start].Y - local[end].Y) <= Tolerance) continue;

            var chain = new List<Point2d> { local[start] };
            for (var j = (start + 1) % local.Length; j != end; j = (j + 1) % local.Length)
                chain.Add(local[j]);
            chain.Add(local[end]);
            if (chain[0].Y > chain[^1].Y) chain.Reverse();

            // A break crosses the whole band without doubling back. A fitting that bites
            // into a long side starts and ends on the same rail, so it is ignored above.
            for (var j = 1; j < chain.Count; j++)
                if (chain[j].Y - chain[j - 1].Y <= Tolerance) return null;
            if (chain.Max(point => point.X) - chain.Min(point => point.X) > width + Tolerance)
                return null;

            ends.Add(chain.ToArray());
        }

        if (ends.Count != 2 || !ends.Any(end => end.Length > 2 && !IsStraight(end))) return null;
        var left = ends.MinBy(end => end[0].X)!;
        var right = ends.MaxBy(end => end[0].X)!;
        if (left.Max(point => point.X) + Tolerance >= right.Min(point => point.X)) return null;

        Polyline MakeOutline(IEnumerable<Point2d> vertices)
        {
            var result = new Polyline { Closed = true, Normal = traced.Normal, Elevation = traced.Elevation };
            var i = 0;
            foreach (var vertex in vertices)
                result.AddVertexAt(i++, origin + along * vertex.X + across * vertex.Y, 0, 0, 0);
            return result;
        }

        var outline = MakeOutline(left.Concat(right.Reverse()));
        var first = left.Min(point => point.X) - width * 0.05;
        var last = right.Max(point => point.X) + width * 0.05;
        layout = MakeOutline([new(first, lower), new(last, lower), new(last, upper), new(first, upper)]);
        axis = along;
        return outline;
    }

    private static bool IsStraight(Point2d[] chain)
    {
        var chord = chain[^1] - chain[0];
        return chain.Skip(1).SkipLast(1).All(point =>
            Math.Abs(Cross(chord, point - chain[0])) <= Tolerance * chord.Length);
    }

    private static Vertex[][] TrimMotif(Vertex[] vertices, Polyline contour)
    {
        using var motif = new Polyline(vertices.Length);
        using var boundary = new Polyline(contour.NumberOfVertices) { Closed = true };
        var polygon = new Point2d[contour.NumberOfVertices];
        for (var i = 0; i < vertices.Length; i++)
            motif.AddVertexAt(i, vertices[i].Point, vertices[i].Bulge, 0, 0);
        for (var i = 0; i < polygon.Length; i++)
        {
            polygon[i] = contour.GetPoint2dAt(i);
            boundary.AddVertexAt(i, polygon[i], 0, 0, 0);
        }

        Point2d PointAt(double parameter)
        {
            var point = motif.GetPointAtParameter(parameter);
            return new Point2d(point.X, point.Y);
        }

        var hits = new Point3dCollection();
        motif.IntersectWith(boundary, Intersect.OnBothOperands, hits, IntPtr.Zero, IntPtr.Zero);
        var cuts = new List<double> { 0, motif.EndParam };
        foreach (Point3d hit in hits)
            cuts.Add(motif.GetParameterAtPoint(motif.GetClosestPointTo(hit, extend: false)));
        cuts.Sort();

        var pieces = new List<Vertex[]>();
        var start = cuts[0];
        foreach (var end in cuts.Skip(1))
        {
            if (end - start <= Tolerance) continue;
            if (Inside(polygon, PointAt((start + end) / 2)))
            {
                var piece = new List<Vertex>();
                for (var parameter = start; parameter < end - Tolerance;)
                {
                    var segment = (int)Math.Floor(parameter);
                    var next = Math.Min(end, segment + 1);
                    var bulge = Math.Tan(Math.Atan(vertices[segment].Bulge) * (next - parameter));
                    piece.Add(new Vertex(PointAt(parameter), bulge));
                    parameter = next;
                }
                piece.Add(new Vertex(PointAt(end), 0));
                pieces.Add(piece.ToArray());
            }
            start = end;
        }

        if (pieces.Count == 0)
            throw new ArgumentException("Le contour ne laisse pas assez de place pour les replis.");
        return pieces.ToArray();
    }

    private static bool Inside(Point2d[] polygon, Point2d point)
    {
        var inside = false;
        for (var i = 0; i < polygon.Length; i++)
        {
            var a = polygon[i];
            var b = polygon[(i + 1) % polygon.Length];
            if ((a.Y > point.Y) != (b.Y > point.Y) &&
                point.X < a.X + (b.X - a.X) * (point.Y - a.Y) / (b.Y - a.Y))
                inside = !inside;
        }
        return inside;
    }

    private static Polyline? RectangularOutline(Polyline traced)
    {
        if (traced.NumberOfVertices <= 4) return null;
        var points = Enumerable.Range(0, traced.NumberOfVertices).Select(traced.GetPoint2dAt)
            .Distinct().OrderBy(point => point.X).ThenBy(point => point.Y).ToArray();
        var hull = HullHalf(points).SkipLast(1).Concat(HullHalf(points.Reverse()).SkipLast(1)).ToArray();
        if (hull.Length != 4) return null;

        for (var index = 0; index < 4; index++)
        {
            var first = hull[(index + 1) % 4] - hull[index];
            var second = hull[(index + 2) % 4] - hull[(index + 1) % 4];
            if (Math.Abs(first.DotProduct(second)) > Tolerance * first.Length * second.Length) return null;
        }

        var rectangle = new Polyline(4) { Normal = traced.Normal, Elevation = traced.Elevation, Closed = true };
        for (var index = 0; index < 4; index++)
            rectangle.AddVertexAt(index, hull[index], 0, 0, 0);

        // Restore a rectangular envelope only when the original corners are still on the contour.
        if (rectangle.Area > traced.Area + Tolerance) return rectangle;
        rectangle.Dispose();
        return null;
    }

    private static List<Point2d> HullHalf(IEnumerable<Point2d> points)
    {
        var result = new List<Point2d>();
        foreach (var point in points)
        {
            while (result.Count >= 2)
            {
                var edge = result[^1] - result[^2];
                var next = point - result[^1];
                if (Cross(edge, next) > Tolerance * edge.Length * next.Length) break;
                result.RemoveAt(result.Count - 1);
            }
            result.Add(point);
        }
        return result;
    }

    private static double Cross(Vector2d a, Vector2d b) => a.X * b.Y - a.Y * b.X;

    private static DBObjectCollection TraceBand(Editor editor, Database database, Point3d point, Entity? previous, Hatch? legacyHatch)
    {
        if (previous == null) return editor.TraceBoundary(point, detectIslands: true);

        var wasVisible = previous.Visible;
        var hatchWasVisible = legacyHatch?.Visible ?? false;
        previous.UpgradeOpen();
        legacyHatch?.UpgradeOpen();
        try
        {
            previous.Visible = false;
            if (legacyHatch != null) legacyHatch.Visible = false;
            database.TransactionManager.QueueForGraphicsFlush();
            editor.Regen();
            return editor.TraceBoundary(point, detectIslands: true);
        }
        finally
        {
            previous.Visible = wasVisible;
            if (legacyHatch != null) legacyHatch.Visible = hatchWasVisible;
            database.TransactionManager.QueueForGraphicsFlush();
        }
    }

    private static PromptPointResult PickInside(Editor editor, PromptPointOptions prompt)
    {
        var osmode = Convert.ToInt16(App.GetSystemVariable("OSMODE"));
        App.SetSystemVariable("OSMODE", (short)(osmode | 16384));
        try
        {
            return editor.GetPoint(prompt);
        }
        finally
        {
            App.SetSystemVariable("OSMODE", osmode);
        }
    }

    private static Vector2d LongestEdge(IReadOnlyList<Point2d> points)
    {
        var longest = new Vector2d(0, 0);
        for (var i = 0; i < points.Count; i++)
        {
            var edge = points[(i + 1) % points.Count] - points[i];
            if (edge.Length > longest.Length) longest = edge;
        }
        return longest;
    }

    private static Fill Plan(Polyline contour, Vector2d? direction)
    {
        var vertices = new List<Point2d>();
        for (var index = 0; index < contour.NumberOfVertices; index++)
        {
            if (Math.Abs(contour.GetBulgeAt(index)) > Tolerance)
                throw new ArgumentException("Cliquer dans une bande délimitée par des segments droits.");
            vertices.Add(contour.GetPoint2dAt(index));
        }

        if (vertices.Count < 3 || !IsConvex(vertices))
            throw new ArgumentException("Isoler séparément les bandes de part et d’autre d’un coude.");

        var origin = vertices[0];
        var longest = direction ?? LongestEdge(vertices);

        if (longest.Length <= Tolerance)
            throw new ArgumentException("Le contour est trop petit.");

        var axis = longest.GetNormal();
        var cross = new Vector2d(-axis.Y, axis.X);
        var local = vertices.Select(vertex =>
        {
            var offset = vertex - origin;
            return new Point2d(offset.DotProduct(axis), offset.DotProduct(cross));
        }).ToArray();

        var start = local.Min(vertex => vertex.X);
        var end = local.Max(vertex => vertex.X);
        var length = end - start;
        var width = contour.Area / length;
        if (!double.IsFinite(width) || width <= Tolerance)
            throw new ArgumentException("Impossible de mesurer l’épaisseur de la bande.");

        // Leave a small clearance at the ends so the motif cannot split the traced contour.
        var margin = Math.Min(width * 0.04, length * 0.05);
        var run = length - 2 * margin;
        start += margin;
        end -= margin;
        var repeats = (int)Math.Clamp(Math.Round(run / (PitchRatio * width)), 1, MaxRepeats);
        var halfPitch = run / (2 * repeats);
        var folds = new Fold[2 * repeats + 1];
        for (var index = 0; index < folds.Length; index++)
        {
            var x = start + index * halfPitch;
            var (a, b) = Across(local, x);
            var radius = Math.Min(halfPitch, 0.22 * (b - a));
            var (loLeft, hiLeft) = Across(local, Math.Max(start, x - radius));
            var (loRight, hiRight) = Across(local, Math.Min(end, x + radius));
            var lower = Math.Max(a, Math.Max(loLeft, loRight));
            var upper = Math.Min(b, Math.Min(hiLeft, hiRight));
            radius = Math.Min(radius, 0.22 * (upper - lower));
            if (radius <= Tolerance)
                throw new ArgumentException("L’extrémité de la bande est trop étroite pour un repli.");
            var gap = 0.02 * (upper - lower);
            var isUpper = index % 2 == 1;
            var y = isUpper ? upper - radius - gap : lower + radius + gap;
            folds[index] = new Fold(new Point2d(x, y), radius, isUpper ? -1 : 1);
        }

        var tangencies = new Vector2d[folds.Length - 1];
        for (var index = 0; index < tangencies.Length; index++)
            tangencies[index] = TangentNormal(folds[index], folds[index + 1]);

        var result = new Vertex[2 * folds.Length];
        var endNormal = new Vector2d(0, -1);
        for (var index = 0; index < folds.Length; index++)
        {
            var fold = folds[index];
            var entering = index == 0 ? endNormal : -tangencies[index - 1];
            var leaving = index == folds.Length - 1 ? endNormal : tangencies[index];
            var startPoint = fold.Center + entering * fold.Radius;
            var endPoint = fold.Center + leaving * fold.Radius;
            var turn = fold.Turn * (Math.Atan2(leaving.Y, leaving.X) - Math.Atan2(entering.Y, entering.X));
            if (turn < 0) turn += 2 * Math.PI;
            result[2 * index] = new Vertex(origin + axis * startPoint.X + cross * startPoint.Y, fold.Turn * Math.Tan(turn / 4));
            result[2 * index + 1] = new Vertex(origin + axis * endPoint.X + cross * endPoint.Y, 0);
        }

        return new Fill(result, repeats, width);
    }

    private static Vector2d TangentNormal(Fold from, Fold to)
    {
        var difference = to.Center - from.Center;
        var ratio = (from.Radius + to.Radius) / difference.Length;
        if (ratio >= 1)
            throw new ArgumentException("L’épaisseur varie trop vite pour raccorder les replis.");
        var angle = Math.Atan2(difference.Y, difference.X) - from.Turn * Math.Acos(ratio);
        return new Vector2d(Math.Cos(angle), Math.Sin(angle));
    }

    private static bool IsConvex(IReadOnlyList<Point2d> vertices)
    {
        var orientation = 0;
        for (var index = 0; index < vertices.Count; index++)
        {
            var leading = vertices[(index + 1) % vertices.Count] - vertices[index];
            var following = vertices[(index + 2) % vertices.Count] - vertices[(index + 1) % vertices.Count];
            var cross = Cross(leading, following);
            if (Math.Abs(cross) <= Tolerance * leading.Length * following.Length) continue;
            if (orientation != 0 && Math.Sign(cross) != orientation) return false;
            orientation = Math.Sign(cross);
        }

        return orientation != 0;
    }

    private static (double Lower, double Upper) Across(Point2d[] vertices, double x)
    {
        var lower = double.PositiveInfinity;
        var upper = double.NegativeInfinity;
        for (var index = 0; index < vertices.Length; index++)
        {
            var a = vertices[index];
            var b = vertices[(index + 1) % vertices.Length];
            if (x < Math.Min(a.X, b.X) || x > Math.Max(a.X, b.X)) continue;
            if (Math.Abs(b.X - a.X) <= Tolerance)
            {
                lower = Math.Min(lower, Math.Min(a.Y, b.Y));
                upper = Math.Max(upper, Math.Max(a.Y, b.Y));
                continue;
            }

            var y = a.Y + (b.Y - a.Y) * (x - a.X) / (b.X - a.X);
            lower = Math.Min(lower, y);
            upper = Math.Max(upper, y);
        }

        return (lower, upper);
    }

    private static void Write(Database database, Transaction transaction, Entity? previous, Hatch? legacyHatch,
        Polyline contour, Vertex[][] pieces, bool paleYellow)
    {
        var previousBlock = previous as BlockReference;
        if (previousBlock != null)
        {
            var previousDefinition = (BlockTableRecord)transaction.GetObject(previousBlock.BlockTableRecord, OpenMode.ForRead);
            paleYellow |= previousDefinition.Cast<ObjectId>().Any(id => id.ObjectClass == RXObject.GetClass(typeof(Hatch)));
        }

        var origin = contour.GetPoint2dAt(0);
        var offset = origin - Point2d.Origin;
        var position = new Point3d(origin.X, origin.Y, contour.Elevation)
            .TransformBy(Matrix3d.PlaneToWorld(contour.Normal));
        var table = (BlockTable)transaction.GetObject(database.BlockTableId, OpenMode.ForWrite);
        using var definition = new BlockTableRecord { Name = "JHR_ISOLANT_" + Guid.NewGuid().ToString("N")[..12] };
        var definitionId = table.Add(definition);
        transaction.AddNewlyCreatedDBObject(definition, true);
        if (paleYellow || legacyHatch != null)
            AddBackground(database, transaction, definition, contour, offset);

        foreach (var vertices in pieces)
        {
            using var motif = new Polyline(vertices.Length);
            motif.SetDatabaseDefaults(database);
            motif.LayerId = database.LayerZero;
            motif.LinetypeId = database.ContinuousLinetype;
            for (var index = 0; index < vertices.Length; index++)
                motif.AddVertexAt(index, vertices[index].Point - offset, vertices[index].Bulge, 0, 0);
            definition.AppendEntity(motif);
            transaction.AddNewlyCreatedDBObject(motif, true);
        }

        if (previousBlock != null)
        {
            var oldDefinition = previousBlock.BlockTableRecord;
            previousBlock.BlockTableRecord = definitionId;
            previousBlock.Normal = contour.Normal;
            previousBlock.Position = position;
            previousBlock.Rotation = 0;
            previousBlock.ScaleFactors = new Scale3d(1);
            SendToBack(transaction, previousBlock);
            var unused = new ObjectIdCollection([oldDefinition]);
            database.Purge(unused);
            if (unused.Count == 1) transaction.GetObject(oldDefinition, OpenMode.ForWrite).Erase();
            return;
        }

        var space = (BlockTableRecord)transaction.GetObject(database.CurrentSpaceId, OpenMode.ForWrite);
        using var reference = new BlockReference(position, definitionId);
        reference.SetDatabaseDefaults(database);
        reference.Normal = contour.Normal;
        if (previous != null) reference.LayerId = previous.LayerId;
        space.AppendEntity(reference);
        transaction.AddNewlyCreatedDBObject(reference, true);
        SendToBack(transaction, reference);

        var applications = (RegAppTable)transaction.GetObject(database.RegAppTableId, OpenMode.ForRead);
        if (!applications.Has(Registration))
        {
            applications.UpgradeOpen();
            using var application = new RegAppTableRecord { Name = Registration };
            applications.Add(application);
            transaction.AddNewlyCreatedDBObject(application, true);
        }

        using var data = new ResultBuffer(
            new TypedValue((int)DxfCode.ExtendedDataRegAppName, Registration),
            new TypedValue((int)DxfCode.ExtendedDataInteger16, (short)1));
        reference.XData = data;
        previous?.Erase();
        legacyHatch?.Erase();
    }

    private static void SendToBack(Transaction transaction, BlockReference reference)
    {
        var space = (BlockTableRecord)transaction.GetObject(reference.OwnerId, OpenMode.ForRead);
        var order = (DrawOrderTable)transaction.GetObject(space.DrawOrderTableId, OpenMode.ForWrite);
        order.MoveToBottom(new ObjectIdCollection([reference.ObjectId]));
    }

    private static Hatch? ReadLegacyBackground(Database database, Transaction transaction, Polyline existing, ResultBuffer marker)
    {
        var link = marker.AsArray().FirstOrDefault(value => value.TypeCode == (int)DxfCode.ExtendedDataHandle);
        var handle = ParseHandle(link.Value);
        if (handle == null) return null;
        ObjectId id;
        try
        {
            id = database.GetObjectId(false, handle.Value, 0);
        }
        catch (Autodesk.AutoCAD.Runtime.Exception error) when (error.ErrorStatus == ErrorStatus.KeyNotFound)
        {
            return null;
        }

        if (id.IsNull || id.IsErased || transaction.GetObject(id, OpenMode.ForRead) is not Hatch hatch)
            return null;
        using var owner = hatch.GetXDataForApplication(Registration);
        return hatch.OwnerId == existing.OwnerId && owner?.AsArray().Any(value =>
            value.TypeCode == (int)DxfCode.ExtendedDataHandle && ParseHandle(value.Value)?.Equals(existing.Handle) == true) == true
            ? hatch : null;
    }

    private static Handle? ParseHandle(object? value) => value switch
    {
        Handle handle => handle,
        string hex when long.TryParse(hex, NumberStyles.HexNumber, CultureInfo.InvariantCulture, out var number)
            => new Handle(number),
        _ => null
    };

    private static void AddBackground(Database database, Transaction transaction, BlockTableRecord definition,
        Polyline contour, Vector2d offset)
    {
        using var hatch = new Hatch();
        hatch.SetDatabaseDefaults(database);
        hatch.LayerId = database.LayerZero;
        hatch.Color = CadColor.FromRgb(250, 255, 208);
        definition.AppendEntity(hatch);
        transaction.AddNewlyCreatedDBObject(hatch, true);
        hatch.SetHatchPattern(HatchPatternType.PreDefined, "SOLID");

        var points = new Point2dCollection();
        var bulges = new DoubleCollection();
        for (var index = 0; index < contour.NumberOfVertices; index++)
        {
            points.Add(contour.GetPoint2dAt(index) - offset);
            bulges.Add(contour.GetBulgeAt(index));
        }
        if (points[points.Count - 1].GetDistanceTo(points[0]) > Tolerance)
        {
            points.Add(points[0]);
            bulges.Add(0);
        }
        hatch.AppendLoop(HatchLoopTypes.External, points, bulges);
        hatch.EvaluateHatch(true);
        if (Math.Abs(hatch.Area - contour.Area) > Math.Max(Tolerance, contour.Area * 1e-8))
            throw new ArgumentException("Le fond ne couvre pas toute la bande.");
    }
}
