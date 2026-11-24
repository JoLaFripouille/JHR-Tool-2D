using System;
using System.Collections.Generic;
using System.Globalization;

namespace Jhr.Ecuillers.Preview
{
    public struct V3
    {
        public readonly double X, Y, Z;
        public V3(double x, double y, double z) { X = x; Y = y; Z = z; }
    }
    public struct P2
    {
        public readonly double X, Y;
        public P2(double x, double y) { X = x; Y = y; }
    }
    public struct Placement
    {
        public readonly double X, Y, Tangent, Distance;
        public Placement(double x, double y, double tangent, double distance)
        { X = x; Y = y; Tangent = tangent; Distance = distance; }
    }
    // No Autodesk dependency: this exact file can be exercised outside AutoCAD.
    public static class PreviewMath
    {
        public static double[] ParseRow(string row, int columns)
        {
            string[] parts = row.Split((char[])null!, StringSplitOptions.RemoveEmptyEntries);
            if (parts.Length != columns) throw new ArgumentException("Nombre de colonnes invalide.");
            var result = new double[columns];
            for (int i = 0; i < columns; ++i)
            {
                if (!double.TryParse(parts[i], NumberStyles.Float, CultureInfo.InvariantCulture, out result[i]) ||
                    double.IsNaN(result[i]) || double.IsInfinity(result[i]))
                    throw new ArgumentException("Coordonnee non numerique ou non finie.");
            }
            return result;
        }
        public static Placement[] ParsePositions(string text)
        {
            if (text.Length > 2000000) throw new ArgumentException("Liste trop longue.");
            var rows = text.Split(';', StringSplitOptions.RemoveEmptyEntries);
            if (rows.Length < 1 || rows.Length > 10000) throw new ArgumentException("1 a10000 occurrences requises.");
            var output = new Placement[rows.Length];
            for (int i = 0; i < rows.Length; ++i)
            { var p = ParseRow(rows[i], 4); output[i] = new Placement(p[0], p[1], p[2], p[3]); }
            return output;
        }
        public static P2[] ParseChain(string text)
        {
            if (text.Length > 2000000) throw new ArgumentException("Chaine trop longue.");
            var rows = text.Split(';', StringSplitOptions.RemoveEmptyEntries);
            if (rows.Length < 2 || rows.Length > 10000) throw new ArgumentException("2 a10000 sommets requis.");
            var output = new P2[rows.Length];
            for (int i = 0; i < rows.Length; ++i)
            { var p = ParseRow(rows[i], 2); output[i] = new P2(p[0], p[1]); }
            return output;
        }
        public static int Side(P2[] chain, P2 point)
        {
            double best = double.PositiveInfinity; int answer = 1;
            for (int i = 1; i < chain.Length; ++i)
            {
                P2 a = chain[i - 1], b = chain[i]; double dx = b.X - a.X, dy = b.Y - a.Y;
                double length2 = dx * dx + dy * dy; if (length2 <= 1e-9) continue;
                double t = Math.Max(0, Math.Min(1, ((point.X-a.X)*dx + (point.Y-a.Y)*dy)/length2));
                double px = point.X-a.X-t*dx, py = point.Y-a.Y-t*dy, distance2 = px*px+py*py;
                if (distance2 < best)
                { best = distance2; answer = dx*(point.Y-a.Y)-dy*(point.X-a.X) < 0 ? -1 : 1; }
            }
            if (double.IsPositiveInfinity(best)) throw new ArgumentException("Chaine sans longueur.");
            return answer;
        }
        public static double Delta(double tangent, int wanted, int original)
        {
            if (Math.Abs(wanted) != 1 || Math.Abs(original) != 1) throw new ArgumentException("Cote attendu : -1 ou+1.");
            return tangent + (wanted == original ? 0 : Math.PI);
        }
        // Row-major affine matrix: R about source, followed by target-source translation.
        public static double[] RigidMatrix(V3 source, V3 target, V3 normal, double delta)
        {
            double length = Math.Sqrt(normal.X*normal.X + normal.Y*normal.Y + normal.Z*normal.Z);
            if (!(length > 1e-12) || double.IsNaN(length) || double.IsInfinity(length)) throw new ArgumentException("Normale invalide.");
            double x=normal.X/length,y=normal.Y/length,z=normal.Z/length,c=Math.Cos(delta),s=Math.Sin(delta),k=1-c;
            double[] m={c+x*x*k,x*y*k-z*s,x*z*k+y*s,0,
                y*x*k+z*s,c+y*y*k,y*z*k-x*s,0,
                z*x*k-y*s,z*y*k+x*s,c+z*z*k,0,0,0,0,1};
            m[3]=target.X-(m[0]*source.X+m[1]*source.Y+m[2]*source.Z);
            m[7]=target.Y-(m[4]*source.X+m[5]*source.Y+m[6]*source.Z);
            m[11]=target.Z-(m[8]*source.X+m[9]*source.Y+m[10]*source.Z);
            return m;
        }
        public static V3 Apply(double[] m, V3 p)
        { return new V3(m[0]*p.X+m[1]*p.Y+m[2]*p.Z+m[3],m[4]*p.X+m[5]*p.Y+m[6]*p.Z+m[7],m[8]*p.X+m[9]*p.Y+m[10]*p.Z+m[11]); }
    }
}
