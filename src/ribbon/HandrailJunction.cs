using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Application;
using Geometry = Jhr.Tool2D.HandrailJunctionGeometry;

[assembly: CommandClass(typeof(Jhr.Tool2D.HandrailJunction))]

namespace Jhr.Tool2D;

public static class HandrailJunction
{
    private const double Tolerance = 1e-5;
    private sealed record PickedProfile(ObjectId Id, ObjectId[] Containers, Point3d[] Points, double[] Corners);
    private sealed record AlignedProfiles(Geometry.Profile Front, Geometry.Profile Rear, double Cut, double Height);
    private sealed record JunctionOptions(Geometry.Section Section, string View, double ScrewDiameter, double ScrewLength,
        double? ElbowRadius = null, bool Dimensions = true);

    [CommandMethod("JHR_JONCTION_MC", CommandFlags.Modal)]
    public static void Draw()
    {
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc is null) return;
        var editor = doc.Editor;
        try
        {
            var database = doc.Database;
            var frame = editor.CurrentUserCoordinateSystem;
            if (ReadProfiles(database, editor, frame.Inverse()) is not { } profiles ||
                ReadSpacing(editor, profiles.Height) is not { } selection)
                return;

            var (gap, settings) = selection;
            var view = settings.View switch
            {
                "Dessus" => Geometry.View.Top,
                "Dessous" => Geometry.View.Bottom,
                "Droite" => Geometry.View.Right,
                "Gauche" => Geometry.View.Left,
                "Face" => Geometry.View.Front,
                _ => Geometry.View.Isometric
            };
            var insertion = editor.GetPoint("\nPoint d’insertion du détail : ");
            if (insertion.Status != PromptStatus.OK) return;
            Insert(database, frame, insertion.Value.TransformBy(frame), profiles, gap, settings, view);
            editor.WriteMessage($"\nVue {settings.View} de la jonction insérée.");
        }
        catch (System.Exception error)
        {
            editor.WriteMessage("\nJonction MC : " + error.Message);
        }
    }

    private static AlignedProfiles? ReadProfiles(Database db, Editor editor, Matrix3d toLocal)
    {
        var circleOptions = new PromptEntityOptions("\nSélectionne le cercle de cadrage : ");
        circleOptions.SetRejectMessage("\nSélectionne un cercle.");
        circleOptions.AddAllowedClass(typeof(Circle), true);
        var circlePick = editor.GetEntity(circleOptions);
        if (circlePick.Status != PromptStatus.OK) return null;
        var front = ReadProfile("\nSélectionne le contour de la main courante avant : ");
        if (front is null) return null;
        var rear = ReadProfile("\nSélectionne le contour de la main courante arrière : ");
        if (rear is null) return null;
        if (front.Id == rear.Id && front.Containers.SequenceEqual(rear.Containers))
            throw new ArgumentException("Sélectionne deux contours distincts.");
        using var transaction = db.TransactionManager.StartOpenCloseTransaction();
        var circle = (Circle)transaction.GetObject(circlePick.ObjectId, OpenMode.ForRead);
        if (!circle.Normal.TransformBy(toLocal).IsParallelTo(Vector3d.ZAxis))
            throw new ArgumentException("Le cercle doit être dans le plan XY du SCU courant.");
        return Align(front, rear, circle.Center.TransformBy(toLocal), circle.Radius);

        PickedProfile? ReadProfile(string message)
        {
            var pick = editor.GetNestedEntity(new PromptNestedEntityOptions(message));
            if (pick.Status != PromptStatus.OK) return null;
            using var read = db.TransactionManager.StartOpenCloseTransaction();
            if (read.GetObject(pick.ObjectId, OpenMode.ForRead) is not Polyline { Closed: true } polyline)
                throw new ArgumentException("Choisis une polyligne fermée ou le contour fermé d’un bloc.");
            var containers = pick.GetContainers();
            var transform = containers.Length == 0 ? toLocal : toLocal * pick.Transform;
            var points = new List<Point3d>();
            var corners = new List<double>();
            var count = polyline.NumberOfVertices;
            for (var i = 0; i < count; i++)
            {
                var point = polyline.GetPoint3dAt(i).TransformBy(transform);
                points.Add(point);
                var before = polyline.GetPointAtParameter((i - 0.0001 + count) % count).TransformBy(transform);
                var after = polyline.GetPointAtParameter(i + 0.0001).TransformBy(transform);
                var incoming = point - before;
                var outgoing = after - point;
                if (incoming.Length > 1e-9 && outgoing.Length > 1e-9 && incoming.GetAngleTo(outgoing) > 0.001)
                    corners.Add(point.X);
                var angle = Math.Abs(4 * Math.Atan(polyline.GetBulgeAt(i)));
                if (angle <= Tolerance) continue;

                var next = polyline.GetPoint3dAt((i + 1) % count).TransformBy(transform);
                var radius = point.DistanceTo(next) / (2 * Math.Sin(angle / 2));
                var maxStep = Math.Min(Math.PI / 18, 2 * Math.Acos(Math.Clamp(1 - 0.02 / radius, -1, 1)));
                var pieces = (int)Math.Clamp(Math.Ceiling(angle / maxStep), 2, 128);
                for (var piece = 1; piece < pieces; piece++)
                    points.Add(polyline.GetPointAtParameter(i + (double)piece / pieces).TransformBy(transform));
            }
            return new(pick.ObjectId, containers, points.ToArray(), corners.ToArray());
        }
    }

    private static AlignedProfiles Align(PickedProfile front, PickedProfile rear, Point3d center, double radius)
    {
        if (front.Points.Concat(rear.Points).Any(p => Math.Abs(p.Z - center.Z) > Tolerance))
            throw new ArgumentException("Les contours et le cercle doivent être dans le même plan.");
        var candidates = new List<(double Distance, AlignedProfiles Value)>();
        foreach (var direction in new[] { 1.0, -1.0 })
        {
            var end = front.Points.Max(p => p.X * direction);
            if (Math.Abs(rear.Points.Max(p => p.X * direction) - end) > Tolerance) continue;
            var a = EndLevels(front.Points);
            var b = EndLevels(rear.Points);
            if (a.Length < 2 || b.Length < 2 || Math.Abs(a.Max() - b.Max()) > Tolerance ||
                Math.Abs(a.Min() - b.Min()) > Tolerance) continue;
            var top = a.Max();
            var height = top - a.Min();
            var offset = center.X * direction - end;
            var distance = Math.Sqrt(offset * offset + Math.Pow(center.Y - top, 2));
            if (height <= Tolerance || distance > radius + Tolerance) continue;
            var cut = Math.Max(offset - radius, Math.Max(
                front.Points.Min(p => p.X * direction - end), rear.Points.Min(p => p.X * direction - end)));
            var frontLocal = Profile(front);
            var rearLocal = Profile(rear);
            if (Geometry.StraightLength(frontLocal.Outline) > Tolerance &&
                Geometry.StraightLength(rearLocal.Outline) > Tolerance)
                candidates.Add((distance, new(frontLocal, rearLocal, cut, height)));

            double[] EndLevels(Point3d[] points) => points.Where(p => Math.Abs(p.X * direction - end) < Tolerance)
                .Select(p => p.Y).ToArray();
            Geometry.Profile Profile(PickedProfile source) => new(
                source.Points.Select(p => new Geometry.Point(p.X * direction - end, p.Y - top)).ToArray(),
                source.Corners.Select(x => x * direction - end).ToArray(), height);
        }
        if (candidates.Count == 0)
            throw new ArgumentException("Le cercle doit repérer une extrémité droite commune aux deux contours.");
        return candidates.MinBy(candidate => candidate.Distance).Value;
    }

    private static Geometry.Section? ReadSection(Editor editor, double measuredHeight, Geometry.Section? current = null)
    {
        var option = Keyword(editor, "Section des mains courantes",
            current is { } previous ? SectionKeyword(previous.Kind) : null, ["Plat", "Carre", "Rectangulaire", "Rond"]);
        if (option is null) return null;
        var kind = option switch
        {
            "Carre" => Geometry.SectionKind.Square,
            "Rectangulaire" => Geometry.SectionKind.Rectangular,
            "Rond" => Geometry.SectionKind.Round,
            _ => Geometry.SectionKind.Flat
        };
        var symmetrical = kind is Geometry.SectionKind.Square or Geometry.SectionKind.Round;
        var previousSection = current is { } candidate && candidate.Kind == kind ? candidate : (Geometry.Section?)null;
        var widthPrompt = kind switch
        {
            Geometry.SectionKind.Round => "Diamètre extérieur",
            Geometry.SectionKind.Square => "Côté extérieur",
            Geometry.SectionKind.Flat => "Largeur du plat",
            _ => "Largeur extérieure du tube"
        };
        if (Dimension(editor, widthPrompt, previousSection?.Width ?? (symmetrical ? measuredHeight : null)) is not double width)
            return null;
        var height = symmetrical ? width : Dimension(editor,
            kind == Geometry.SectionKind.Flat ? "Épaisseur du plat" : "Hauteur extérieure du tube",
            previousSection?.Height ?? measuredHeight);
        if (height is not double depth) return null;
        if (kind == Geometry.SectionKind.Flat) return new(kind, width, depth, 0);
        var wall = Dimension(editor, "Épaisseur de paroi",
            previousSection?.Wall ?? Math.Min(2, Math.Min(width, depth) / 4));
        if (wall is null) return null;
        if (wall.Value * 2 >= Math.Min(width, depth))
            throw new ArgumentException("L’épaisseur de paroi est trop grande pour cette section.");
        return new(kind, width, depth, wall.Value);
    }

    private static string SectionKeyword(Geometry.SectionKind kind) => kind switch
    {
        Geometry.SectionKind.Square => "Carre",
        Geometry.SectionKind.Rectangular => "Rectangulaire",
        Geometry.SectionKind.Round => "Rond",
        _ => "Plat"
    };

    private static (double Gap, JunctionOptions Settings)? ReadSpacing(Editor editor, double measuredHeight)
    {
        if (ReadSection(editor, measuredHeight) is not { } initial) return null;
        var settings = new JunctionOptions(initial, "ISO", 5, Math.Min(8, initial.Height));
        if (initial.Kind == Geometry.SectionKind.Round)
            settings = EditTubeReturn(editor, settings);
        while (true)
        {
            var section = settings.Section;
            var flats = section.Kind == Geometry.SectionKind.Flat;
            var label = flats ? "Écart libre entre les deux plats" : "Écart libre entre les deux tubes";
            var description = section.Kind == Geometry.SectionKind.Round
                ? $"tube Ø{section.Width:0.##}{(settings.ElbowRadius is double radius ? $", R {radius:0.##} à l’axe" : "")}"
                : $"{(flats ? "plat" : "tube")} {section.Width:0.##} × {section.Height:0.##}";
            var input = new PromptDistanceOptions($"\n{label} ({description})")
            {
                AllowNegative = false, AllowZero = false, Only2d = true
            };
            input.Keywords.Add("Entraxe");
            input.Keywords.Add("Vue");
            input.Keywords.Add("Options");
            var result = editor.GetDistance(input);
            if (result.Status == PromptStatus.OK) return (result.Value, settings);
            if (result.Status != PromptStatus.Keyword) return null;
            if (result.StringResult == "Vue")
            {
                var view = Keyword(editor, "Vue à créer", settings.View, ["ISO", "Dessus", "Dessous", "Droite", "Gauche", "Face"]);
                if (view is null) return null;
                settings = settings with { View = view };
                continue;
            }
            if (result.StringResult == "Options")
            {
                settings = EditOptions(editor, settings, measuredHeight);
                continue;
            }
            if (Dimension(editor, "Entraxe des deux profils") is not double distance) return null;
            var gap = distance - section.Width;
            if (gap > Tolerance) return (gap, settings);
            editor.WriteMessage("\nL’entraxe doit dépasser la largeur de la section.");
        }
    }

    private static JunctionOptions EditOptions(Editor editor, JunctionOptions settings, double measuredHeight)
    {
        while (true)
        {
            string[] choices = settings.Section.Kind switch
            {
                Geometry.SectionKind.Flat => ["Section", "Vis", "Cotes", "Retour"],
                Geometry.SectionKind.Round => ["Section", "Coude", "Cotes", "Retour"],
                _ => ["Section", "Cotes", "Retour"]
            };
            switch (Keyword(editor, "Options de la jonction", "Retour", choices))
            {
                case "Section":
                    if (ReadSection(editor, measuredHeight, settings.Section) is { } section)
                    {
                        settings = settings with { Section = section, ElbowRadius = null,
                            ScrewLength = Math.Min(settings.ScrewLength, section.Height) };
                        if (section.Kind == Geometry.SectionKind.Round)
                            settings = EditTubeReturn(editor, settings);
                    }
                    break;
                case "Coude":
                    settings = EditTubeReturn(editor, settings);
                    break;
                case "Cotes":
                    if (Keyword(editor, "Cotes de la vue", settings.Dimensions ? "Oui" : "Non", ["Oui", "Non"]) is { } dimensions)
                        settings = settings with { Dimensions = dimensions == "Oui" };
                    break;
                case "Vis":
                    if (Dimension(editor, "Diamètre nominal des vis TFHC", settings.ScrewDiameter) is not double diameter ||
                        Dimension(editor, "Longueur des vis TFHC", settings.ScrewLength) is not double length)
                        break;
                    if (ScrewFits(settings.Section, diameter, length, 2))
                        settings = settings with { ScrewDiameter = diameter, ScrewLength = length };
                    else
                        editor.WriteMessage("\nCes dimensions ne rentrent pas dans le mi-fer.");
                    break;
                default:
                    return settings;
            }
        }
    }

    private static JunctionOptions EditTubeReturn(Editor editor, JunctionOptions settings)
    {
        var method = Keyword(editor, "Jonction du tube rond", "Onglet", ["Onglet", "Coude2D", "Coude3D", "Rayon"]);
        if (method is null) return settings;
        if (method == "Onglet") return settings with { ElbowRadius = null };
        var diameter = settings.Section.Width;
        var radius = method == "Rayon" ? null : Geometry.RoundElbowModelRadius(diameter, method == "Coude3D");
        if (radius is null)
        {
            if (method != "Rayon")
                editor.WriteMessage("\nCe diamètre ne figure pas dans la table des coudes. Indique le rayon du coude à l’axe.");
            radius = Dimension(editor, "Rayon du coude à l’axe", settings.ElbowRadius);
        }
        if (radius is null) return settings;
        if (radius <= diameter / 2)
            throw new ArgumentException("Le rayon à l’axe doit dépasser le demi-diamètre du tube.");
        return settings with { ElbowRadius = radius };
    }

    private static bool ScrewFits(Geometry.Section section, double diameter, double length, int count) =>
        length > Math.Max(diameter * 0.66, section.Height / 2) && length <= section.Height &&
        diameter <= section.Width * (count == 1 ? 0.5 : 0.3);

    private static string? Keyword(Editor editor, string label, string? defaultValue, string[] values)
    {
        var options = new PromptKeywordOptions("\n" + label) { AllowNone = defaultValue is not null };
        foreach (var value in values) options.Keywords.Add(value);
        if (defaultValue is not null) options.Keywords.Default = defaultValue;
        var result = editor.GetKeywords(options);
        return result.Status == PromptStatus.OK ? result.StringResult
            : result.Status == PromptStatus.None ? defaultValue : null;
    }

    private static double? Dimension(Editor editor, string label, double? defaultValue = null)
    {
        var options = new PromptDistanceOptions("\n" + label + " : ")
        {
            AllowNegative = false, AllowZero = false, Only2d = true
        };
        if (defaultValue is double initial)
        {
            options.DefaultValue = initial;
            options.UseDefaultValue = true;
        }
        var result = editor.GetDistance(options);
        return result.Status == PromptStatus.OK ? result.Value : null;
    }

    private static void Insert(Database db, Matrix3d frame, Point3d insertion, AlignedProfiles profiles, double gap,
        JunctionOptions settings, Geometry.View view)
    {
        var section = settings.Section;
        var basis = Geometry.Build(profiles.Front, profiles.Rear, profiles.Cut, gap,
            section, view, true, false, default, settings.ElbowRadius);
        var hasLap = section.Kind == Geometry.SectionKind.Flat && gap >= section.Width - Tolerance &&
            Math.Min(Geometry.StraightLength(profiles.Front.Outline), Geometry.StraightLength(profiles.Rear.Outline)) >=
            section.Width - Tolerance && ScrewFits(section, settings.ScrewDiameter, settings.ScrewLength, 2);
        var states = new Dictionary<string, Action<Database, Transaction, BlockTableRecord>>();
        var annotations = new Dictionary<string, Geometry.Point?>();
        AddStates(false, 0, true, basis);
        if (hasLap)
        {
            foreach (var (count, below) in new[] { (0, true), (1, true), (1, false), (2, true), (2, false) })
            {
                var screws = new Geometry.Screws(count, settings.ScrewDiameter, settings.ScrewLength, below);
                AddStates(true, count, below, Geometry.WithHalfLap(basis, section, view, screws));
            }
        }

        bool hasCache;
        using (var read = db.TransactionManager.StartOpenCloseTransaction())
            hasCache = ((LayerTable)read.GetObject(db.LayerTableId, OpenMode.ForRead)).Has("CACHE");
        var name = $"JHR_JONCTION_MC_{Guid.NewGuid():N}";
        var blockId = HandrailJunctionVisibility.Create(db, name, hasCache, states);
        using var transaction = db.TransactionManager.StartTransaction();
        if (annotations.Count != 0)
            WriteAnnotations(db, transaction, basis, settings, annotations);
        var space = (BlockTableRecord)transaction.GetObject(db.CurrentSpaceId, OpenMode.ForWrite);
        using var reference = new BlockReference(Point3d.Origin, blockId);
        reference.SetDatabaseDefaults(db);
        reference.LayerId = ((LayerTable)transaction.GetObject(db.LayerTableId, OpenMode.ForRead))["0"];
        var axes = frame.CoordinateSystem3d;
        var placement = Matrix3d.AlignCoordinateSystem(Point3d.Origin, Vector3d.XAxis, Vector3d.YAxis,
            Vector3d.ZAxis, insertion, axes.Xaxis, axes.Yaxis, axes.Zaxis);
        reference.TransformBy(placement);
        space.AppendEntity(reference);
        transaction.AddNewlyCreatedDBObject(reference, true);
        if (!reference.IsDynamicBlock)
            throw new InvalidOperationException("Le bloc de jonction ne contient pas de visibilités.");
        if (settings.Dimensions)
        {
            if (view == Geometry.View.Isometric)
                WriteIsoDimensions(db, transaction, space, placement, profiles, gap, settings);
            else
                WriteOrthogonalDimensions(db, transaction, space, placement, profiles, gap, settings.Section, view, basis);
        }
        transaction.Commit();

        void AddStates(bool lap, int count, bool below, Geometry.Detail detail)
        {
            foreach (var hidden in new[] { false, true })
            {
                var label = hasLap
                    ? HandrailJunctionVisibility.StateName(hidden, lap, count, below)
                    : HandrailJunctionVisibility.EdgesStateName(hidden);
                states.Add(label, (target, write, block) =>
                {
                    WriteView(target, write, block, detail, hidden);
                    if (!lap) return;
                    var heads = view switch
                    {
                        Geometry.View.Isometric when !below => detail.VisibleOvals,
                        Geometry.View.Isometric when hidden => detail.HiddenOvals,
                        Geometry.View.Top when !below => detail.VisibleOvals,
                        Geometry.View.Bottom when below => detail.VisibleOvals,
                        Geometry.View.Top or Geometry.View.Bottom when hidden => detail.HiddenOvals,
                        _ => null
                    };
                    Geometry.Point? anchor = null;
                    if (count > 0 && heads is { Count: > 0 })
                        anchor = heads[0].Center + new Geometry.Point(heads[0].MajorRadius, 0);
                    else if (count > 0 && hidden && view is (Geometry.View.Front or Geometry.View.Right or Geometry.View.Left))
                        anchor = Geometry.ScrewHeadAnchor(section, view,
                            new Geometry.Screws(count, settings.ScrewDiameter, settings.ScrewLength, below));
                    annotations.Add(block.Name, anchor);
                });
            }
        }
    }

    private static void WriteAnnotations(Database db, Transaction transaction, Geometry.Detail detail,
        JunctionOptions settings, IReadOnlyDictionary<string, Geometry.Point?> annotations)
    {
        var points = detail.Visible.SelectMany(line => new[] { line.Start, line.End }).ToArray();
        if (points.Length == 0) return;
        var left = points.Min(point => point.X);
        var right = points.Max(point => point.X);
        var top = points.Max(point => point.Y);
        var (dimStyle, layer, offset) = DimensionSettings(db, transaction);
        var dimension = (DimStyleTableRecord)transaction.GetObject(dimStyle, OpenMode.ForRead);
        var leaderStyles = (DBDictionary)transaction.GetObject(db.MLeaderStyleDictionaryId, OpenMode.ForRead);
        var leaderStyleId = leaderStyles.Contains("ech 1-2") ? leaderStyles.GetAt("ech 1-2") : db.MLeaderstyle;
        var leaderStyle = (MLeaderStyle)transaction.GetObject(leaderStyleId, OpenMode.ForRead);
        var blocks = (BlockTable)transaction.GetObject(db.BlockTableId, OpenMode.ForRead);
        foreach (var (name, head) in annotations)
        {
            var block = (BlockTableRecord)transaction.GetObject(blocks[name], OpenMode.ForWrite);
            using var title = new MText();
            title.SetDatabaseDefaults(db);
            title.LayerId = layer;
            title.TextStyleId = dimension.Dimtxsty;
            title.TextHeight = Math.Max(1, dimension.Dimtxt * Math.Max(1, dimension.Dimscale));
            title.Attachment = AttachmentPoint.TopLeft;
            title.Location = new(left, top + 2 * offset, 0);
            title.Contents = "Détail jonction par entaille mi-fer";
            Append(block, title);

            if (head is not { } screw) continue;
            using var leader = new MLeader();
            leader.SetDatabaseDefaults(db);
            leader.LayerId = layer;
            leader.MLeaderStyle = leaderStyleId;
            leader.ContentType = ContentType.MTextContent;
            using var text = new MText();
            text.SetDatabaseDefaults(db);
            text.TextStyleId = leaderStyle.TextStyleId;
            text.TextHeight = Math.Max(1, leaderStyle.TextHeight);
            text.Contents = $"TFHC M{settings.ScrewDiameter:0.##} × {settings.ScrewLength:0.##}";
            leader.MText = text;
            var index = leader.AddLeader();
            var line = leader.AddLeaderLine(index);
            var anchor = new Point3d(screw.X, screw.Y, 0);
            var elbow = new Point3d(right + 2 * offset, top + offset, 0);
            leader.AddFirstVertex(line, anchor);
            leader.AddLastVertex(line, elbow);
            leader.SetDogleg(index, Vector3d.XAxis);
            leader.TextLocation = elbow + Vector3d.XAxis * Math.Max(0, leaderStyle.DoglegLength);
            Append(block, leader);
        }

        void Append(BlockTableRecord block, Entity entity)
        {
            block.AppendEntity(entity);
            transaction.AddNewlyCreatedDBObject(entity, true);
        }
    }

    private static (ObjectId Style, ObjectId Layer, double Offset) DimensionSettings(Database db, Transaction transaction)
    {
        var styles = (DimStyleTable)transaction.GetObject(db.DimStyleTableId, OpenMode.ForRead);
        var styleId = styles.Has("ech 1-2") ? styles["ech 1-2"] : db.Dimstyle;
        var layers = (LayerTable)transaction.GetObject(db.LayerTableId, OpenMode.ForRead);
        var layer = layers.Cast<ObjectId>().FirstOrDefault(id =>
            ((LayerTableRecord)transaction.GetObject(id, OpenMode.ForRead)).Name
                .Split(' ', StringSplitOptions.RemoveEmptyEntries)
                .SequenceEqual(["COTE", "ECH", "1-2"], StringComparer.OrdinalIgnoreCase));
        if (layer.IsNull) layer = db.Clayer;
        var style = (DimStyleTableRecord)transaction.GetObject(styleId, OpenMode.ForRead);
        return (styleId, layer, Math.Max(14, 4 * style.Dimtxt * Math.Max(1, style.Dimscale)));
    }

    private static void WriteIsoDimensions(Database db, Transaction transaction, BlockTableRecord space,
        Matrix3d placement, AlignedProfiles profiles, double gap, JunctionOptions settings)
    {
        var (styleId, layer, offset) = DimensionSettings(db, transaction);
        var section = settings.Section;
        var innerEdge = gap / 2;
        var outerEdge = innerEdge + section.Width;
        var rearStraight = Geometry.StraightLength(profiles.Rear.Outline);

        AddDimension(Point(profiles.Cut, -outerEdge), Point(0, -outerEdge),
            Point(0, -outerEdge - offset), Math.PI / 3);
        AddDimension(Point(0, -outerEdge, -section.Height), Point(0, outerEdge, -section.Height),
            Point(0, -outerEdge, -section.Height - offset), Math.PI / 3);
        if (rearStraight > Tolerance)
        {
            AddDimension(Point(-rearStraight, outerEdge), Point(0, outerEdge),
                Point(0, outerEdge + offset), Math.PI / 3);
        }
        AddDimension(Point(0, innerEdge, -section.Height), Point(0, outerEdge, -section.Height),
            Point(0, innerEdge, -section.Height - offset / 2), Math.PI / 3);

        void AddDimension(Point3d first, Point3d second, Point3d dimLinePoint, double oblique)
        {
            using var dimension = new AlignedDimension(first, second, dimLinePoint, "", styleId);
            dimension.SetDatabaseDefaults(db);
            dimension.DimensionStyle = styleId;
            dimension.LayerId = layer;
            dimension.Oblique = oblique;
            dimension.Dimlfac = 1;
            dimension.Dimtih = false;
            dimension.Dimtoh = false;
            dimension.TransformBy(placement);
            space.AppendEntity(dimension);
            transaction.AddNewlyCreatedDBObject(dimension, true);
        }

        static Point3d Point(double x, double y, double height = 0)
        {
            var point = Geometry.IsometricPoint(x, y);
            return new(point.X, point.Y + height, 0);
        }
    }

    private static void WriteOrthogonalDimensions(Database db, Transaction transaction, BlockTableRecord space,
        Matrix3d placement, AlignedProfiles profiles, double gap, Geometry.Section section, Geometry.View view,
        Geometry.Detail detail)
    {
        var (styleId, layer, offset) = DimensionSettings(db, transaction);
        var points = detail.Visible.SelectMany(line => new[] { line.Start, line.End }).ToArray();
        if (points.Length == 0) return;

        if (view is Geometry.View.Top or Geometry.View.Bottom)
        {
            var cut = profiles.Cut;
            var inner = gap / 2;
            var outer = inner + section.Width;
            AddLinear(Math.PI / 2, new(cut, -inner), new(cut, inner), new(cut - offset, 0));
            AddLinear(Math.PI / 2, new(cut, inner), new(cut, outer), new(cut - offset, inner));
            var first = points.MinBy(point => point.X);
            var last = points.MaxBy(point => point.X);
            AddLinear(0, first, last, new(last.X, points.Min(point => point.Y) - offset));
            return;
        }

        var right = points.Max(point => point.X);
        if (view is Geometry.View.Right or Geometry.View.Left)
        {
            var left = points.Min(point => point.X);
            AddLinear(0, AtX(left), AtX(right), new(0, points.Min(point => point.Y) - offset));
        }

        var upper = RightmostAtHeight(0);
        var lower = RightmostAtHeight(-section.Height);
        if (upper is { } top && lower is { } bottom)
            AddLinear(Math.PI / 2, bottom, top, new(right + offset, 0));

        if (section.Kind == Geometry.SectionKind.Flat)
        {
            var dimStyle = (DimStyleTableRecord)transaction.GetObject(styleId, OpenMode.ForRead);
            using var sectionNote = new MText();
            sectionNote.SetDatabaseDefaults(db);
            sectionNote.LayerId = layer;
            sectionNote.TextStyleId = dimStyle.Dimtxsty;
            sectionNote.TextHeight = Math.Max(1, dimStyle.Dimtxt * Math.Max(1, dimStyle.Dimscale));
            sectionNote.Attachment = AttachmentPoint.TopLeft;
            sectionNote.Location = new Point3d(right + offset, -section.Height - offset, 0);
            sectionNote.Contents = $"Plat {section.Width:0.##} × {section.Height:0.##}";
            sectionNote.TransformBy(placement);
            space.AppendEntity(sectionNote);
            transaction.AddNewlyCreatedDBObject(sectionNote, true);
        }

        if (view == Geometry.View.Front)
        {
            var cut = points.Min(point => point.X);
            var cutRamps = detail.Visible
                .Select(line => line.Start.X <= line.End.X ? line : new Geometry.Segment(line.End, line.Start))
                .Where(line => Math.Abs(line.Start.X - cut) < Tolerance &&
                    line.End.X - line.Start.X > Tolerance && Math.Abs(line.End.Y - line.Start.Y) > Tolerance)
                .GroupBy(line => Math.Sign(line.End.Y - line.Start.Y));
            foreach (var run in cutRamps)
            {
                var ramp = run.Key > 0 ? run.MinBy(line => line.Start.Y) : run.MaxBy(line => line.Start.Y);
                var delta = ramp.End - ramp.Start;
                var outside = new Geometry.Point(-delta.Y, delta.X) * (-run.Key * offset / delta.Length);
                using var dimension = new AlignedDimension(Position(ramp.Start), Position(ramp.End),
                    Position(ramp.End + outside), "", styleId);
                dimension.Dimlfac = 1;
                dimension.Dimtih = false;
                dimension.Dimtoh = false;
                Add(dimension);
            }

            foreach (var profile in new[] { profiles.Front, profiles.Rear }.DistinctBy(profile => Geometry.StraightLength(profile.Outline)))
            {
                var corner = new Geometry.Point(-Geometry.StraightLength(profile.Outline), 0);
                var touching = detail.Visible.Where(line => (line.Start - corner).Length < Tolerance ||
                    (line.End - corner).Length < Tolerance)
                    .Select(line => (line.Start - corner).Length < Tolerance ? line.End : line.Start).ToArray();
                var ramp = touching.Where(point => point.X < corner.X - Tolerance && Math.Abs(point.Y) > Tolerance)
                    .OrderByDescending(point => (point - corner).Length).FirstOrDefault(corner);
                if ((ramp - corner).Length < Tolerance || !touching.Any(point => point.X > corner.X + Tolerance &&
                    Math.Abs(point.Y) < Tolerance)) continue;

                var along = (ramp - corner) * (1 / (ramp - corner).Length);
                var bisector = along + new Geometry.Point(-1, 0);
                var arc = corner + bisector * (offset / bisector.Length);
                using var angle = new Point3AngularDimension(Position(corner), Position(ramp),
                    Position(corner + new Geometry.Point(-offset, 0)), Position(arc), "", styleId);
                Add(angle);
            }
        }

        Geometry.Point AtX(double x) => points.Where(point => Math.Abs(point.X - x) < Tolerance).MinBy(point => point.Y);

        Geometry.Point? RightmostAtHeight(double y) => points.Where(point => Math.Abs(point.Y - y) < Tolerance)
            .OrderByDescending(point => point.X).Select(point => (Geometry.Point?)point).FirstOrDefault();

        static Point3d Position(Geometry.Point point) => new(point.X, point.Y, 0);

        void AddLinear(double rotation, Geometry.Point first, Geometry.Point second, Geometry.Point line)
        {
            using var dimension = new RotatedDimension(rotation, Position(first), Position(second), Position(line), "", styleId);
            dimension.Dimlfac = 1;
            Add(dimension);
        }

        void Add(Dimension dimension)
        {
            dimension.SetDatabaseDefaults(db);
            dimension.DimensionStyle = styleId;
            dimension.LayerId = layer;
            dimension.TransformBy(placement);
            space.AppendEntity(dimension);
            transaction.AddNewlyCreatedDBObject(dimension, true);
        }
    }

    private static void WriteView(Database db, Transaction transaction, BlockTableRecord block,
        Geometry.Detail detail, bool hidden)
    {
        var layers = (LayerTable)transaction.GetObject(db.LayerTableId, OpenMode.ForRead);
        var zero = layers["0"];
        var hasCache = layers.Has("CACHE");
        var hiddenLayer = hasCache ? layers["CACHE"] : zero;
        var hiddenType = hidden && !hasCache ? HiddenLinetype(db, transaction) : db.ByLayerLinetype;
        foreach (var edge in detail.Visible) Add(new Line(Position(edge.Start), Position(edge.End)), zero);
        foreach (var oval in detail.VisibleOvals) Add(Oval(oval), zero);
        if (hidden)
        {
            foreach (var edge in detail.Hidden)
                Add(new Line(Position(edge.Start), Position(edge.End)), hiddenLayer, hiddenType);
            foreach (var oval in detail.HiddenOvals) Add(Oval(oval), hiddenLayer, hiddenType);
        }

        static Point3d Position(Geometry.Point point) => new(point.X, point.Y, 0);

        Entity Oval(Geometry.Oval oval) => Math.Abs(oval.Ratio - 1) < Tolerance &&
                oval.EndParameter - oval.StartParameter >= Math.Tau - Tolerance
            ? new Circle(Position(oval.Center), Vector3d.ZAxis, oval.MajorRadius)
            : new Ellipse(Position(oval.Center), Vector3d.ZAxis, Vector3d.XAxis * oval.MajorRadius,
                oval.Ratio, oval.StartParameter, oval.EndParameter);

        void Add(Entity entity, ObjectId layer, ObjectId? type = null)
        {
            using (entity)
            {
                entity.SetDatabaseDefaults(db);
                entity.LayerId = layer;
                entity.LinetypeId = type ?? db.ByLayerLinetype;
                entity.LinetypeScale = 1;
                block.AppendEntity(entity);
                transaction.AddNewlyCreatedDBObject(entity, true);
            }
        }
    }

    private static ObjectId HiddenLinetype(Database database, Transaction transaction)
    {
        var table = (LinetypeTable)transaction.GetObject(database.LinetypeTableId, OpenMode.ForRead);
        if (table.Has("HIDDEN")) return table["HIDDEN"];
        var dash = database.Measurement == MeasurementValue.English ? 0.25 : 6.35;
        table.UpgradeOpen();
        using var type = new LinetypeTableRecord
        {
            Name = "HIDDEN", AsciiDescription = "Caché", NumDashes = 2, PatternLength = dash * 1.5
        };
        type.SetDashLengthAt(0, dash);
        type.SetDashLengthAt(1, -dash / 2);
        var id = table.Add(type);
        transaction.AddNewlyCreatedDBObject(type, true);
        return id;
    }
}
