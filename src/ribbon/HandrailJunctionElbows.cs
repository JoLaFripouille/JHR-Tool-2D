namespace Jhr.Tool2D;

internal static partial class HandrailJunctionGeometry
{
    // Rayons à l’axe R des coudes ronds 2D et 3D selon le tableau EN 10253-2:2021
    // du fabricant Siekmann. Diamètres extérieurs en mm.
    // https://www.siekmann-rohrbogen.de/fr/
    internal static double? RoundElbowModelRadius(double diameter, bool threeD)
    {
        (double Diameter, double Short, double Long)[] sizes =
        [
            (21.3, 17.5, 28), (26.9, 25, 29), (33.7, 25, 38), (38, 32.5, 45),
            (42.4, 32, 48), (48.3, 38, 57), (51, 45, 63), (57, 52.5, 72),
            (60.3, 51, 76), (63.5, 57.5, 82.5), (70, 65, 92), (76.1, 63, 95),
            (82.5, 77.5, 107.5), (88.9, 76, 114), (101.6, 95, 133),
            (108, 100, 142.5), (114.3, 102, 152)
        ];
        foreach (var size in sizes)
            if (Math.Abs(size.Diameter - diameter) < 0.001)
                return threeD ? size.Long : size.Short;
        return null;
    }

    private static void AddRoundElbowReturn(Profile front, Profile rear, double cut, double gap,
        Section section, View view, List<Edge> edges, List<Face> faces, double radius)
    {
        if (section.Kind != SectionKind.Round || !double.IsFinite(radius) || radius <= section.Width / 2)
            throw new ArgumentException("Le coude rond doit avoir un rayon à l’axe supérieur au demi-diamètre.");
        var halfAxis = (gap + section.Width) / 2;
        if (halfAxis < radius - Tolerance)
            throw new ArgumentException("Les deux coudes se chevauchent. Le demi-entraxe doit au moins valoir le rayon à l’axe.");
        if (Math.Min(StraightLength(front.Outline), StraightLength(rear.Outline)) < radius - Tolerance)
            throw new ArgumentException("Les parties droites doivent être au moins aussi longues que le rayon des coudes.");
        if (cut >= -radius - Tolerance)
            throw new ArgumentException("Élargis le cercle de cadrage pour inclure les coudes et une partie des mains courantes.");

        AddSweep(front, cut, -radius, -halfAxis, section, view, edges, faces);
        AddSweep(rear, cut, -radius, halfAxis, section, view, edges, faces);
        AddCircularElbow(-1);
        AddCircularElbow(1);

        var halfBridge = halfAxis - radius;
        if (halfBridge > Tolerance)
        {
            Point[] bridge = [new(-halfBridge, 0), new(halfBridge, 0),
                new(halfBridge, -section.Height), new(-halfBridge, -section.Height)];
            AddSweep(new Profile(bridge), -halfBridge, halfBridge, 0,
                section, view, edges, faces, transverse: true);
        }

        void AddCircularElbow(int side)
        {
            const int sectors = 32;
            var outerRadius = section.Width / 2;
            var innerRadius = outerRadius - section.Wall;
            var pathSteps = Math.Clamp((int)Math.Ceiling(Math.PI / 4
                / Math.Acos(1 - 0.05 / (radius + outerRadius))), 8, 48);
            var outer = Ring(0, outerRadius);
            var inner = Ring(0, innerRadius);
            AddEnd(outer, inner);
            for (var i = 1; i <= pathSteps; ++i)
            {
                var angle = i * (Math.PI / 2) / pathSteps;
                var nextOuter = Ring(angle, outerRadius);
                var nextInner = Ring(angle, innerRadius);
                AddSurface(outer, nextOuter);
                AddSurface(inner, nextInner);
                outer = nextOuter;
                inner = nextInner;
            }
            AddEnd(outer, inner);

            Vertex[] Ring(double angle, double sectionRadius)
            {
                var radialX = Math.Sin(angle);
                var radialY = side * Math.Cos(angle);
                return Enumerable.Range(0, sectors).Select(i =>
                {
                    var sector = i * Math.Tau / sectors;
                    var distance = radius + sectionRadius * Math.Cos(sector);
                    return Project(new Vertex(-radius + radialX * distance,
                        side * (halfAxis - radius) + radialY * distance,
                        -section.Height / 2 + sectionRadius * Math.Sin(sector)), view);
                }).ToArray();
            }

            void AddSurface(Vertex[] a, Vertex[] b)
            {
                for (var j = 0; j < sectors; ++j)
                {
                    var next = (j + 1) % sectors;
                    var prior = (j + sectors - 1) % sectors;
                    AddQuad(a[j], a[next], b[next], b[j]);
                    var along = b[j].Plane - a[j].Plane;
                    var before = (a[j].Plane - a[prior].Plane).Cross(along);
                    var after = (a[next].Plane - a[j].Plane).Cross(along);
                    if (before * after <= 0)
                        edges.Add(new Edge(a[j], b[j]));
                }
            }

            void AddEnd(Vertex[] exterior, Vertex[] interior)
            {
                for (var j = 0; j < sectors; ++j)
                {
                    var next = (j + 1) % sectors;
                    edges.Add(new Edge(exterior[j], exterior[next]));
                    edges.Add(new Edge(interior[j], interior[next]));
                    AddQuad(exterior[j], exterior[next], interior[next], interior[j]);
                }
            }

            void AddQuad(Vertex a, Vertex b, Vertex c, Vertex d)
            {
                faces.Add(new Face(a, b, c));
                faces.Add(new Face(a, c, d));
            }
        }
    }
}
