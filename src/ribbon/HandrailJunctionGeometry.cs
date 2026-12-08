namespace Jhr.Tool2D;

internal static partial class HandrailJunctionGeometry
{
    private const double Tolerance = 1e-7;
    private static readonly double Cos30 = Math.Sqrt(3) / 2;

    internal enum View { Isometric, Top, Bottom, Right, Left, Front }
    internal enum SectionKind { Flat, Square, Rectangular, Round }

    internal readonly record struct Point(double X, double Y)
    {
        public static Point operator +(Point a, Point b) => new(a.X + b.X, a.Y + b.Y);
        public static Point operator -(Point a, Point b) => new(a.X - b.X, a.Y - b.Y);
        public static Point operator *(Point point, double scale) => new(point.X * scale, point.Y * scale);
        public double Dot(Point other) => X * other.X + Y * other.Y;
        public double Cross(Point other) => X * other.Y - Y * other.X;
        public double Length => Math.Sqrt(Dot(this));
    }

    private readonly record struct Vertex(double X, double Y, double Z)
    {
        public Point Plane => new(X, Y);
        public static Vertex operator -(Vertex a, Vertex b) => new(a.X - b.X, a.Y - b.Y, a.Z - b.Z);
        public Vertex Cross(Vertex b) => new(Y * b.Z - Z * b.Y, Z * b.X - X * b.Z, X * b.Y - Y * b.X);
        public double Dot(Vertex b) => X * b.X + Y * b.Y + Z * b.Z;
        public double Length => Math.Sqrt(Dot(this));
    }

    internal readonly record struct Segment(Point Start, Point End)
    {
        public Point At(double t) => Start + (End - Start) * t;
        public double Length => (End - Start).Length;
    }

    internal readonly record struct Oval(Point Center, double MajorRadius, double Ratio,
        double StartParameter = 0, double EndParameter = Math.Tau);
    internal readonly record struct Section(SectionKind Kind, double Width, double Height, double Wall);
    internal readonly record struct Screws(int Count, double Diameter, double Length, bool HeadsBelow);
    internal sealed record Profile(IReadOnlyList<Point> Outline, IReadOnlyList<double>? Corners = null, double? MeasuredHeight = null);
    internal sealed record Detail(
        List<Segment> Visible, List<Segment> Hidden, List<Oval> VisibleOvals, List<Oval> HiddenOvals);

    private readonly record struct Edge(Vertex Start, Vertex End);
    private readonly record struct Face(Vertex A, Vertex B, Vertex C);
    private readonly record struct Span(double Start, double End);

    private static Vertex Project(Vertex p, View view) => view switch
    {
        View.Top => p,
        View.Bottom => new(p.X, -p.Y, -p.Z),
        View.Right => new(p.Y, p.Z, p.X),
        View.Left => new(-p.Y, p.Z, -p.X),
        View.Front => new(p.X, p.Z, -p.Y),
        _ => new(Cos30 * (p.X + p.Y), (p.Y - p.X) / 2 + p.Z, p.X - p.Y + p.Z)
    };

    internal static Point IsometricPoint(double x, double y) => Project(new Vertex(x, y, 0), View.Isometric).Plane;

    internal static double StraightLength(IReadOnlyList<Point> profile)
    {
        var segments = Enumerable.Range(0, profile.Count)
            .Select(i => new Segment(profile[i], profile[(i + 1) % profile.Count]))
            .Where(e => Math.Abs(e.Start.Y) < Tolerance && Math.Abs(e.End.Y) < Tolerance)
            .Select(e => new Span(Math.Min(e.Start.X, e.End.X), Math.Max(e.Start.X, e.End.X)))
            .OrderByDescending(e => e.End);
        var left = 0.0;
        foreach (var segment in segments)
            if (segment.Start < left && segment.End >= left - Tolerance)
                left = segment.Start;
        return -left;
    }

    internal static Detail Build(Profile front, Profile rear,
        double cut, double gap, Section section, View view, bool hidden, bool halfLap, Screws screws,
        double? elbowRadius = null)
    {
        var joinLength = Math.Min(section.Width, Math.Min(StraightLength(front.Outline), StraightLength(rear.Outline)));
        if (elbowRadius is null)
        {
            if (joinLength <= Tolerance || cut >= -joinLength - Tolerance)
                throw new ArgumentException("Le cercle doit englober le raccord et une partie des rampants.");
            if (joinLength <= 2 * section.Wall + Tolerance)
                throw new ArgumentException("La partie droite est trop courte pour l’épaisseur de paroi.");
        }
        if (halfLap && (gap < section.Width - Tolerance || joinLength < section.Width - Tolerance))
            throw new ArgumentException("La partie droite et le jeu entre les mains courantes doivent contenir le mi-fer.");

        var edges = new List<Edge>();
        var faces = new List<Face>();
        if (elbowRadius is double radius)
        {
            AddRoundElbowReturn(front, rear, cut, gap, section, view, edges, faces, radius);
        }
        else
        {
            var halfGap = gap / 2;
            AddSweep(front, cut, 0, -halfGap - section.Width / 2, section, view, edges, faces);
            AddSweep(rear, cut, 0, halfGap + section.Width / 2, section, view, edges, faces);
            Point[] jointProfile = [new(-halfGap, 0), new(halfGap, 0),
                new(halfGap, -section.Height), new(-halfGap, -section.Height)];
            AddSweep(new Profile(jointProfile), -halfGap, halfGap, -joinLength / 2,
                section with { Width = joinLength }, view, edges, faces, transverse: true);
        }

        var visible = new List<Segment>();
        var masked = new List<Segment>();
        foreach (var edge in edges.Distinct())
            AddProjection(edge, faces, visible, masked, hidden);

        if (elbowRadius is null && view is View.Top or View.Bottom)
        {
            // The coplanar rails and bridge share these edges over the length of the bridge.
            var halfGap = gap / 2;
            List<Segment> seams =
            [
                new(new(-joinLength, -halfGap), new(0, -halfGap)),
                new(new(-joinLength, halfGap), new(0, halfGap))
            ];
            visible = RemoveOverlaps(seams, visible);
            masked = RemoveOverlaps(seams, masked);
        }

        return Finish(new Detail(visible, masked, [], []), section, view, hidden, halfLap, screws);
    }

    internal static Detail WithHalfLap(Detail basis, Section section, View view, Screws screws) =>
        Finish(new Detail([.. basis.Visible], [.. basis.Hidden], [.. basis.VisibleOvals], [.. basis.HiddenOvals]),
            section, view, true, true, screws);

    private static Detail Finish(Detail detail, Section section, View view, bool hidden, bool halfLap, Screws screws)
    {
        if (halfLap)
            AddHalfLap(section, view, hidden, detail);
        if (screws.Count > 0)
            AddScrews(section, view, hidden, screws, detail);

        var distinctVisible = RemoveOverlaps([], detail.Visible);
        return detail with
        {
            Visible = distinctVisible,
            Hidden = RemoveOverlaps(distinctVisible, detail.Hidden)
        };
    }

    private static void AddSweep(Profile profile, double start, double end, double center,
        Section section, View view, List<Edge> edges, List<Face> faces, bool transverse = false)
    {
        var stations = profile.Outline.Select(p => p.X).Where(x => x > start + Tolerance && x < end - Tolerance)
            .Append(start).Append(end).Order().Aggregate(new List<double>(), (xs, x) =>
            {
                if (xs.Count == 0 || x - xs[^1] > Tolerance) xs.Add(x);
                return xs;
            });

        var round = section.Kind == SectionKind.Round;
        var shape = round
            ? Enumerable.Range(0, 32).Select(i => new Point(Math.Cos(i * Math.Tau / 32) / 2,
                Math.Sin(i * Math.Tau / 32) / 2)).ToArray()
            : [new(-0.5, 0.5), new(0.5, 0.5), new(0.5, -0.5), new(-0.5, -0.5)];
        var tube = section.Kind != SectionKind.Flat;
        var heightScale = section.Height / (profile.MeasuredHeight ?? section.Height);

        Vertex[] Ring(double position, double height, double middle, bool inner)
        {
            var width = section.Width - (inner ? 2 * section.Wall : 0);
            var depth = height * (inner ? 1 - 2 * section.Wall / section.Height : 1);
            return shape.Select(p =>
            {
                var y = center + p.X * width;
                return transverse ? new Vertex(y, position, middle + p.Y * depth)
                    : new Vertex(position, y, middle + p.Y * depth);
            }).ToArray();
        }

        // A framing cut is only outlined when viewed along the ramp, where it supplies the silhouette.
        var showStartRim = transverse || view is View.Right or View.Left;
        var previous = new Dictionary<bool, (Vertex[] Start, Vertex[] End)>();
        for (var i = 0; i + 1 < stations.Count; i++)
        {
            var left = stations[i];
            var right = stations[i + 1];
            var levels = GetLevels(profile.Outline, left, right);
            var corner = profile.Corners is null || profile.Corners.Any(x => Math.Abs(x - left) < Tolerance);
            var outer = AddSpan(false);
            if (tube)
            {
                var inner = AddSpan(true);
                if (i == 0) AddRim(outer.Start, inner.Start, showStartRim);
                if (i == stations.Count - 2) AddRim(outer.End, inner.End);
            }
            else
            {
                if (i == 0) AddRim(outer.Start, null, showStartRim);
                if (i == stations.Count - 2) AddRim(outer.End, null);
            }

            (Vertex[] Start, Vertex[] End) AddSpan(bool inner)
            {
                var leftHeight = (levels.Top.Start - levels.Bottom.Start) * heightScale;
                var rightHeight = (levels.Top.End - levels.Bottom.End) * heightScale;
                var a = Ring(left, leftHeight, levels.Top.Start - leftHeight / 2, inner);
                var b = Ring(right, rightHeight, levels.Top.End - rightHeight / 2, inner);
                for (var j = 0; j < shape.Length; j++)
                {
                    var next = (j + 1) % shape.Length;
                    var prior = (j + shape.Length - 1) % shape.Length;
                    AddQuad(a[j], a[next], b[next], b[j]);
                    if (!round || Side(a[j], a[next], b[j]) * Side(a[prior], a[j], b[j]) <= 0)
                        AddEdge(a[j], b[j]);
                    if (corner && previous.TryGetValue(inner, out var old))
                    {
                        var before = (old.Start[next] - old.Start[j]).Cross(old.End[j] - old.Start[j]);
                        var after = (a[next] - a[j]).Cross(b[j] - a[j]);
                        if (before.Dot(after) < (1 - Tolerance) * before.Length * after.Length)
                            AddEdge(a[j], a[next]);
                    }
                }
                previous[inner] = (a, b);
                return (a, b);
            }
        }

        double Side(Vertex a, Vertex b, Vertex c)
        {
            var first = Project(a, view).Plane;
            return (Project(b, view).Plane - first).Cross(Project(c, view).Plane - first);
        }

        void AddEdge(Vertex a, Vertex b) => edges.Add(new(Project(a, view), Project(b, view)));

        void AddQuad(Vertex a, Vertex b, Vertex c, Vertex d)
        {
            faces.Add(new(Project(a, view), Project(b, view), Project(c, view)));
            faces.Add(new(Project(a, view), Project(c, view), Project(d, view)));
        }

        void AddRim(Vertex[] exterior, Vertex[]? interior, bool showOutline = true)
        {
            if (interior is null)
                AddQuad(exterior[0], exterior[1], exterior[2], exterior[3]);
            for (var j = 0; j < exterior.Length; j++)
            {
                var next = (j + 1) % exterior.Length;
                if (showOutline) AddEdge(exterior[j], exterior[next]);
                if (interior is null) continue;
                if (showOutline) AddEdge(interior[j], interior[next]);
                AddQuad(exterior[j], exterior[next], interior[next], interior[j]);
            }
        }
    }

    private static (Span Bottom, Span Top) GetLevels(IReadOnlyList<Point> profile, double left, double right)
    {
        var middle = (left + right) / 2;
        var levels = new List<Span>(2);
        for (var i = 0; i < profile.Count; i++)
        {
            var a = profile[i];
            var b = profile[(i + 1) % profile.Count];
            if (middle <= Math.Min(a.X, b.X) || middle >= Math.Max(a.X, b.X)) continue;
            var slope = (b.Y - a.Y) / (b.X - a.X);
            levels.Add(new(a.Y + (left - a.X) * slope, a.Y + (right - a.X) * slope));
        }
        if (levels.Count != 2)
            throw new ArgumentException("Chaque profil doit présenter un seul dessus et un seul dessous dans le cercle.");
        return levels[0].Start + levels[0].End < levels[1].Start + levels[1].End
            ? (levels[0], levels[1]) : (levels[1], levels[0]);
    }

    private static void AddProjection(Edge edge, List<Face> faces, List<Segment> visible,
        List<Segment> hidden, bool showHidden)
    {
        var segment = new Segment(edge.Start.Plane, edge.End.Plane);
        if (segment.Length <= Tolerance) return;
        var spans = new List<Span>();
        foreach (var face in faces)
            if (Occlusion(edge, face) is Span span)
                spans.Add(span);

        var merged = new List<Span>();
        foreach (var span in spans.OrderBy(span => span.Start))
        {
            if (merged.Count > 0 && span.Start <= merged[^1].End + Tolerance)
                merged[^1] = new(merged[^1].Start, Math.Max(merged[^1].End, span.End));
            else
                merged.Add(span);
        }

        var position = 0.0;
        foreach (var span in merged.Append(new Span(1, 1)))
        {
            if (span.Start - position > Tolerance)
                visible.Add(new(segment.At(position), segment.At(span.Start)));
            if (showHidden && span.End - span.Start > Tolerance)
                hidden.Add(new(segment.At(span.Start), segment.At(span.End)));
            position = span.End;
        }
    }

    private static Span? Occlusion(Edge segment, Face face)
    {
        var u = face.B - face.A;
        var v = face.C - face.A;
        var n = u.Cross(v);
        if (Math.Abs(n.Z) < Tolerance) return null;

        var start = 0.0;
        var end = 1.0;
        var orientation = Math.Sign(n.Z);
        if (!Clip(-n.Dot(segment.Start - face.A) / n.Z - Tolerance,
                -n.Dot(segment.End - face.A) / n.Z - Tolerance))
            return null;
        if (!Inside(face.A, face.B) || !Inside(face.B, face.C) || !Inside(face.C, face.A))
            return null;
        return new(start, end);

        bool Inside(Vertex a, Vertex b)
        {
            var direction = b.Plane - a.Plane;
            return Clip(orientation * direction.Cross(segment.Start.Plane - a.Plane),
                orientation * direction.Cross(segment.End.Plane - a.Plane));
        }

        bool Clip(double a, double b)
        {
            if (a < 0 && b < 0) return false;
            if (a < 0) start = Math.Max(start, a / (a - b));
            if (b < 0) end = Math.Min(end, a / (a - b));
            return end - start > Tolerance;
        }
    }

    private static List<Segment> RemoveOverlaps(List<Segment> front, List<Segment> segments)
    {
        var result = new List<Segment>();
        foreach (var segment in segments.OrderByDescending(e => e.Length))
        {
            if (segment.Length <= Tolerance) continue;
            var direction = (segment.End - segment.Start) * (1 / segment.Length);
            var remaining = new List<Span> { new(0, segment.Length) };
            foreach (var other in front.Concat(result))
            {
                var a = other.Start - segment.Start;
                var b = other.End - segment.Start;
                if (Math.Max(Math.Abs(direction.Cross(a)), Math.Abs(direction.Cross(b))) > Tolerance)
                    continue;
                var low = Math.Min(direction.Dot(a), direction.Dot(b));
                var high = Math.Max(direction.Dot(a), direction.Dot(b));
                remaining = remaining.SelectMany(span => new[]
                    { new Span(span.Start, Math.Min(span.End, low)), new Span(Math.Max(span.Start, high), span.End) })
                    .Where(span => span.End - span.Start > Tolerance).ToList();
                if (remaining.Count == 0) break;
            }
            foreach (var span in remaining)
                AddContinuous(result, new(segment.Start + direction * span.Start, segment.Start + direction * span.End));
        }
        return result;
    }

    private static void AddContinuous(List<Segment> segments, Segment added)
    {
        var line = (added.End - added.Start) * (1 / added.Length);
        for (var i = segments.Count - 1; i >= 0; i--)
        {
            var other = segments[i];
            if (Math.Abs(line.Cross(other.End - other.Start)) > Tolerance) continue;
            if ((added.Start - other.End).Length < Tolerance)
                added = new(other.Start, added.End);
            else if ((added.Start - other.Start).Length < Tolerance)
                added = new(other.End, added.End);
            else if ((added.End - other.Start).Length < Tolerance)
                added = new(added.Start, other.End);
            else if ((added.End - other.End).Length < Tolerance)
                added = new(added.Start, other.Start);
            else
                continue;
            segments.RemoveAt(i);
        }
        segments.Add(added);
    }

    private static void AddHalfLap(Section section, View view, bool hidden, Detail detail)
    {
        var half = section.Width / 2;
        var depth = section.Height;
        var middle = -depth / 2;
        Vertex a = new(0, -half, middle), b = new(0, half, middle);
        Vertex c = new(0, half, 0), d = new(-section.Width, half, 0);
        Vertex e = new(0, -half, -depth), f = new(-section.Width, -half, -depth);
        Vertex g = new(-section.Width, -half, middle), h = new(-section.Width, half, middle);
        if (view == View.Bottom)
        {
            Add(detail.Visible, (f, e), (a, b));
            if (hidden) Add(detail.Hidden, (d, c), (g, h));
        }
        else if (view == View.Right)
        {
            Add(detail.Visible, (a, b), (c, b), (a, e));
        }
        else if (view == View.Left)
        {
            Add(detail.Visible, (g, h), (g, f), (d, h));
        }
        else
        {
            Add(detail.Visible, (a, b), (d, c), (c, b), (a, e));
            if (hidden) Add(detail.Hidden, (f, e), (g, a), (g, h), (g, f), (b, h), (d, h));
        }

        void Add(List<Segment> lines, params (Vertex Start, Vertex End)[] pairs) =>
            lines.AddRange(pairs.Select(p => new Segment(Project(p.Start, view).Plane, Project(p.End, view).Plane)));
    }

    private static Vertex ScrewHeadCenter(Section section, Screws screws, int side)
    {
        var offset = screws.Count == 1 ? 0 : side * 0.2;
        return new(section.Width * (offset - 0.5), section.Width * offset,
            screws.HeadsBelow ? -section.Height : 0);
    }

    private static double ScrewHeadScale(View view) => view == View.Isometric ? Math.Sqrt(1.5) : 1;

    internal static Point ScrewHeadAnchor(Section section, View view, Screws screws) =>
        Project(ScrewHeadCenter(section, screws, -1), view).Plane +
        new Point(screws.Diameter * ScrewHeadScale(view), 0);

    private static void AddScrews(Section section, View view, bool hidden, Screws screws, Detail detail)
    {
        var side = view is View.Right or View.Left or View.Front;
        var headVisible = !side && (view == View.Bottom ? screws.HeadsBelow : !screws.HeadsBelow);
        if (!headVisible && !hidden) return;
        var diameter = screws.Diameter;
        var length = screws.Length;
        var shaft = diameter / 2;
        var headHeight = diameter * 0.56;
        var taper = diameter * 0.0981;
        var inward = screws.HeadsBelow ? 1 : -1;
        (double Radius, double Height)[] outline =
            [(diameter, 0), (diameter, diameter * 0.056), (shaft, headHeight),
             (shaft, length - taper), (shaft - taper, length)];
        var sides = screws.Count == 1 ? [-1] : new[] { -1, 1 };
        foreach (var sideIndex in sides)
        {
            var head = ScrewHeadCenter(section, screws, sideIndex);
            Point At(double height) => Project(head with { Z = head.Z + height * inward }, view).Plane;
            if (side)
            {
                // From the side, the head and shank rings project to segments inside the joint.
                Segment? previous = null;
                foreach (var (radius, height) in outline)
                {
                    var center = At(height);
                    var span = new Segment(center - new Point(radius, 0), center + new Point(radius, 0));
                    detail.Hidden.Add(span);
                    if (previous is Segment prior)
                    {
                        detail.Hidden.Add(new(prior.Start, span.Start));
                        detail.Hidden.Add(new(prior.End, span.End));
                    }
                    previous = span;
                }
                continue;
            }

            var ratio = view == View.Isometric ? 1 / Math.Sqrt(3) : 1;
            var horizontalScale = ScrewHeadScale(view);
            var headOvals = headVisible ? detail.VisibleOvals : detail.HiddenOvals;
            var headLines = headVisible ? detail.Visible : detail.Hidden;
            headOvals.Add(new(At(0), diameter * horizontalScale, ratio));
            var socket = Enumerable.Range(0, 6).Select(i =>
            {
                var angle = i * Math.Tau / 6 + Math.PI / 6;
                var radius = diameter * 0.6 / Math.Sqrt(3);
                return Project(new Vertex(head.X + radius * Math.Cos(angle), head.Y + radius * Math.Sin(angle), head.Z), view).Plane;
            }).ToArray();
            for (var i = 0; i < socket.Length; i++)
                headLines.Add(new(socket[i], socket[(i + 1) % socket.Length]));
            if (!hidden || view != View.Isometric) continue;
            if (screws.HeadsBelow)
            {
                detail.HiddenOvals.Add(new(At(length - taper), shaft * horizontalScale, ratio));
                detail.HiddenOvals.Add(new(At(length), (shaft - taper) * horizontalScale, ratio));
            }
            detail.HiddenOvals.Add(new(At(headHeight), shaft * horizontalScale, ratio));
            AddScrewSilhouette(detail, At(0), inward, outline);
        }
    }

    private readonly record struct ScrewSide(Span Range, double A, double B, double C,
        double RingRadius = 0, double RingCenter = 0)
    {
        public double SquaredWidth(double y) => (A * y + B) * y + C;
    }

    private static void AddScrewSilhouette(Detail detail, Point head, int inward,
        (double Radius, double Height)[] outline)
    {
        var scaleX = Math.Sqrt(1.5);
        var scaleY = Math.Sqrt(0.5);
        // Normalize the projected ellipses to circles. The image of each frustum is
        // the convex hull of its end discs, bounded by disc arcs and common tangents.
        var rings = outline.Select(p => (p.Radius, Center: inward * p.Height / scaleY)).ToArray();
        var sides = new List<ScrewSide>();
        foreach (var (radius, center) in rings)
            sides.Add(new(new(center - radius, center + radius),
                -1, 2 * center, radius * radius - center * center, radius, center));
        for (var i = 1; i < rings.Length; i++)
        {
            var (r0, y0) = rings[i - 1];
            var (r1, y1) = rings[i];
            var normalY = (r0 - r1) / (y1 - y0);
            if (Math.Abs(normalY) >= 1)
                continue; // One projected disc contains the other.
            var normalX = Math.Sqrt(1 - normalY * normalY);
            var start = y0 + r0 * normalY;
            var end = y1 + r1 * normalY;
            var slope = -normalY / normalX;
            var offset = (r0 + y0 * normalY) / normalX;
            sides.Add(new(new(Math.Min(start, end), Math.Max(start, end)),
                slope * slope, 2 * slope * offset, offset * offset));
        }

        var levels = sides.SelectMany(side => new[] { side.Range.Start, side.Range.End }).ToList();
        for (var i = 1; i < sides.Count; i++)
        {
            var first = sides[i];
            foreach (var second in sides.Take(i))
            {
                var min = Math.Max(first.Range.Start, second.Range.Start);
                var max = Math.Min(first.Range.End, second.Range.End);
                if (max - min <= Tolerance) continue;
                foreach (var root in Roots(first.A - second.A, first.B - second.B, first.C - second.C))
                    if (root > min && root < max)
                        levels.Add(root);
            }
        }
        levels.Sort();

        // The outermost curve on each interval gives the outline of the union.
        // In particular, an adjacent disc can conceal part of a generator.
        var pieces = new List<(int Side, Span Range)>();
        for (var i = 1; i < levels.Count; i++)
        {
            var min = levels[i - 1];
            var max = levels[i];
            if (max - min <= Tolerance) continue;
            var mid = (min + max) / 2;
            var outer = -1;
            var width = -1.0;
            for (var j = 0; j < sides.Count; j++)
            {
                var side = sides[j];
                if (mid <= side.Range.Start || mid >= side.Range.End) continue;
                var candidate = side.SquaredWidth(mid);
                if (candidate <= width) continue;
                (outer, width) = (j, candidate);
            }
            if (outer < 0) continue;
            if (pieces.Count > 0 && pieces[^1].Side == outer && min - pieces[^1].Range.End <= Tolerance)
                pieces[^1] = (outer, new(pieces[^1].Range.Start, max));
            else
                pieces.Add((outer, new(min, max)));
        }

        foreach (var (index, range) in pieces)
        {
            // The head rim and the two edges of the chamfer facing the viewer use complete ellipses.
            if (index == 0 || (inward > 0 && index >= rings.Length - 2 && index < rings.Length)) continue;
            var side = sides[index];
            if (side.RingRadius == 0)
            {
                var startX = scaleX * Math.Sqrt(Math.Max(0, side.SquaredWidth(range.Start)));
                var endX = scaleX * Math.Sqrt(Math.Max(0, side.SquaredWidth(range.End)));
                foreach (var sign in new[] { -1, 1 })
                    detail.Hidden.Add(new(head + new Point(startX * sign, range.Start * scaleY),
                        head + new Point(endX * sign, range.End * scaleY)));
                continue;
            }
            var start = Math.Asin(Math.Clamp((range.Start - side.RingCenter) / side.RingRadius, -1, 1));
            var end = Math.Asin(Math.Clamp((range.End - side.RingCenter) / side.RingRadius, -1, 1));
            var center = head + new Point(0, side.RingCenter * scaleY);
            var radius = side.RingRadius * scaleX;
            var ratio = scaleY / scaleX;
            // Use angles in [0, 2π], splitting a right-hand arc at parameter zero.
            if (start < -Tolerance)
                AddArc(start + Math.Tau, Math.Min(0, end) + Math.Tau);
            if (end > Tolerance)
                AddArc(Math.Max(0, start), end);
            AddArc(Math.PI - end, Math.PI - start);

            void AddArc(double first, double last)
            {
                if (last - first > Tolerance)
                    detail.HiddenOvals.Add(new(center, radius, ratio, first, last));
            }
        }

        static IEnumerable<double> Roots(double a, double b, double c)
        {
            if (Math.Abs(a) <= Tolerance)
            {
                if (Math.Abs(b) > Tolerance) yield return -c / b;
                yield break;
            }
            var discriminant = b * b - 4 * a * c;
            if (discriminant < 0) yield break;
            var root = Math.Sqrt(discriminant);
            yield return (-b - root) / (2 * a);
            yield return (-b + root) / (2 * a);
        }
    }
}
