using System;
using System.Collections.Generic;
using System.Linq;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Geometry;
using CadException = Autodesk.AutoCAD.Runtime.Exception;

namespace JhrMasqueTraitsCaches;

// Découpe reprise de JHR_Copie_Decoupee/CopyCrop.cs.
public sealed partial class MasqueTraitsCaches
{
    private sealed class AmbiguousCurveException : InvalidOperationException;

    private static void ClipCurve(Curve original, Curve local, CropBoundary region, List<Entity> output,
        bool keepInside = true)
    {
        try
        {
            ClipCurveNative(original, local, region, output, keepInside: keepInside);
        }
        catch (AmbiguousCurveException) when (original is Polyline)
        {
            // The same intersection can occur more than once on a retraced polyline.
            // Split each segment separately so native point-to-parameter conversion is unique.
            var polyline = (Polyline)original;
            int vertices = polyline.NumberOfVertices;
            int segmentCount = polyline.Closed ? vertices : vertices - 1;
            bool excludedSegment = false;
            for (int i = 0; i < segmentCount; i++)
            {
                int next = (i + 1) % vertices;
                if (polyline.GetSegmentType(i) is not (SegmentType.Line or SegmentType.Arc)) continue;

                using var segment = new Polyline(2)
                {
                    Normal = polyline.Normal,
                    Elevation = polyline.Elevation,
                    Thickness = polyline.Thickness
                };
                segment.SetPropertiesFrom(polyline);
                segment.AddVertexAt(0, polyline.GetPoint2dAt(i), polyline.GetBulgeAt(i),
                    polyline.GetStartWidthAt(i), polyline.GetEndWidthAt(i));
                segment.AddVertexAt(1, polyline.GetPoint2dAt(next), 0, 0, 0);
                using var probe = (Curve)segment.Clone();
                probe.TransformBy(region.ToPlane);
                try { ClipCurveNative(segment, probe, region, output, includeBoundaryVertices: true, keepInside: keepInside); }
                catch (AmbiguousCurveException) { excludedSegment = true; }
                catch (CadException) { excludedSegment = true; }
            }
            if (excludedSegment) throw new InvalidOperationException("Un tronçon de polyligne ne peut pas être découpé de façon fiable.");
        }
    }

    private static void ClipCurveNative(Curve original, Curve local, CropBoundary region, List<Entity> output,
        bool includeBoundaryVertices = false, bool keepInside = true)
    {
        var hitPoints = new Point3dCollection();
        local.IntersectWith(region.Curve, Intersect.OnBothOperands, hitPoints, IntPtr.Zero, IntPtr.Zero);
        // The native intersection may omit a coincident straight interval.
        if (includeBoundaryVertices && region.Curve is Polyline boundary)
            for (int i = 0; i < boundary.NumberOfVertices; i++)
                hitPoints.Add(boundary.GetPoint3dAt(i));
        double start = local.StartParam, end = local.EndParam;
        var parameters = new List<double>();
        foreach (Point3d point in hitPoints)
        {
            var onCurve = local.GetClosestPointTo(point, false);
            if (point.DistanceTo(onCurve) > region.Tolerance) continue;
            double parameter = local.GetParameterAtPoint(onCurve);
            if (!local.Closed && (parameter <= start + 1e-10 || parameter >= end - 1e-10)) continue;
            if (local.Closed && Math.Abs(parameter - end) < 1e-10) parameter = start;
            if (!parameters.Any(x => Math.Abs(x - parameter) <= 1e-10)) parameters.Add(parameter);
        }
        parameters.Sort();

        if (parameters.Count == 0 || (local.Closed && parameters.Count == 1))
        {
            if (region.KeepCurve(local, keepInside)) output.Add((Entity)original.Clone());
            return;
        }

        // Split the original WCS entity to retain exact bulges and arc/spline segments.
        var splitPoints = new Point3dCollection();
        foreach (double parameter in parameters)
            splitPoints.Add(local.GetPointAtParameter(parameter).TransformBy(region.FromPlane));
        var parts = original.GetSplitCurves(splitPoints);
        var accepted = new List<Curve>();
        try
        {
            foreach (DBObject item in parts)
            {
                if (item is not Curve part) continue;
                using var probe = (Curve)part.Clone();
                probe.TransformBy(region.ToPlane);
                if (!region.KeepCurve(probe, keepInside)) continue;
                part.SetPropertiesFrom(original);
                accepted.Add(part);
            }
            output.AddRange(accepted);
        }
        finally
        {
            foreach (DBObject item in parts)
                if (item is not Curve part || !output.Contains(part)) item.Dispose();
        }
    }

    private sealed class CropBoundary : IDisposable
    {
        internal Curve Curve { get; }
        internal Matrix3d ToPlane { get; }
        internal Matrix3d FromPlane { get; }
        internal double Tolerance { get; }
        internal Point3d Anchor { get; }
        internal Extents3d Bounds => extents;
        private readonly Extents3d extents;

        internal CropBoundary(Curve boundary)
        {
            using var plane = boundary.GetPlane();
            // Keep the current WCS axes for horizontal drawings, regardless of
            // which direction the selected polyline was drawn in.
            Vector3d normal = plane.Normal;
            if (normal.DotProduct(Vector3d.ZAxis) < 0) normal = -normal;
            FromPlane = Matrix3d.Displacement(boundary.StartPoint.GetAsVector()) *
                        Matrix3d.PlaneToWorld(normal);
            ToPlane = FromPlane.Inverse();
            Curve = (Curve)boundary.Clone();
            Curve.TransformBy(ToPlane);
            extents = Curve.GeometricExtents;
            Tolerance = Math.Max(1e-8, extents.MinPoint.DistanceTo(extents.MaxPoint) * 1e-9);
            Anchor = new Point3d(extents.MinPoint.X, extents.MinPoint.Y, 0).TransformBy(FromPlane);
        }
        public void Dispose() => Curve.Dispose();

        internal bool Overlaps(Extents3d b) =>
            b.MaxPoint.X >= extents.MinPoint.X - Tolerance && b.MinPoint.X <= extents.MaxPoint.X + Tolerance &&
            b.MaxPoint.Y >= extents.MinPoint.Y - Tolerance && b.MinPoint.Y <= extents.MaxPoint.Y + Tolerance;

        internal bool KeepCurve(Curve piece, bool keepInside)
        {
            int location = 0;
            foreach (double fraction in new[] { .2, .5, .8 })
            {
                double parameter = piece.StartParam + (piece.EndParam - piece.StartParam) * fraction;
                int sample = Locate(piece.GetPointAtParameter(parameter));
                if (sample == 0) continue;
                if (location != 0 && location != sample)
                    throw new AmbiguousCurveException();
                location = sample;
            }
            return keepInside ? location >= 0 : location < 0;
        }

        internal int Locate(Point3d point)
        {
            point = new Point3d(point.X, point.Y, 0);
            if (point.DistanceTo(Curve.GetClosestPointTo(point, false)) <= Tolerance) return 0;
            // Retry a ray through a vertex or tangent to avoid double counting.
            foreach (double angle in new[] { .271, .913, 1.73, 2.671, 3.497, 4.423, 5.73 })
            {
                var direction = new Vector3d(Math.Cos(angle), Math.Sin(angle), 0);
                using var ray = new Ray { BasePoint = point, UnitDir = direction };
                var intersections = new Point3dCollection();
                ray.IntersectWith(Curve, Intersect.OnBothOperands, intersections, IntPtr.Zero, IntPtr.Zero);
                var distinct = new List<Point3d>();
                bool retry = false;
                foreach (Point3d hit in intersections)
                {
                    double parameter = Curve.GetParameterAtPoint(Curve.GetClosestPointTo(hit, false));
                    if ((Curve is Polyline or Polyline2d && Math.Abs(parameter - Math.Round(parameter)) < 1e-8) ||
                        Math.Abs(Curve.GetFirstDerivative(parameter).GetNormal().CrossProduct(direction).Z) < 1e-7)
                    {
                        retry = true;
                        break;
                    }
                    if (!distinct.Any(p => p.DistanceTo(hit) <= Tolerance)) distinct.Add(hit);
                }
                if (!retry) return distinct.Count % 2 == 1 ? 1 : -1;
            }
            throw new AmbiguousCurveException();
        }
    }
}
