using System.Text.Json;
using System.Windows;
using System.Windows.Media;
using Brush = System.Windows.Media.Brush;
using Brushes = System.Windows.Media.Brushes;
using Pen = System.Windows.Media.Pen;
using Point = System.Windows.Point;

namespace Jhr.Tool2D.Graphics;

internal static class RibbonIcons
{
    private sealed record Stroke(Geometry Geometry, Brush Brush, double Width);
    private static readonly Lazy<Dictionary<string, Stroke[]>> Catalog = new(LoadCatalog);
    private static readonly Dictionary<(string Key, int Size), ImageSource> Images = new();

    internal static ImageSource Get(string key, int size)
    {
        if (Images.TryGetValue((key, size), out var cached))
            return cached;

        var group = new DrawingGroup();
        using (var drawing = group.Open())
        {
            drawing.DrawRectangle(Brushes.Transparent, null, new Rect(0, 0, size, size));
            var scale = size / 32.0;
            drawing.PushTransform(new ScaleTransform(scale, scale));
            foreach (var stroke in Catalog.Value[key])
            {
                // Preserve fine CAD lines on 32px buttons and compensate below one pixel.
                var width = size == 16 ? Math.Max(stroke.Width, 1.25) : stroke.Width;
                var pen = new Pen(stroke.Brush, width) { LineJoin = PenLineJoin.Round };
                drawing.DrawGeometry(null, pen, stroke.Geometry);
            }
            drawing.Pop();
        }

        group.Freeze();
        var image = new DrawingImage(group);
        image.Freeze();
        Images.Add((key, size), image);
        return image;
    }

    internal static bool IsLargeImage(string key, object? image) =>
        Images.TryGetValue((key, 32), out var expected) && ReferenceEquals(image, expected);

    private static Dictionary<string, Stroke[]> LoadCatalog()
    {
        using var stream = typeof(RibbonIcons).Assembly.GetManifestResourceStream("Jhr.Tool2D.Icons.json")
            ?? throw new System.IO.InvalidDataException("Catalogue des icones JHR Tool 2D absent.");
        using var document = JsonDocument.Parse(stream);
        var catalog = document.RootElement;
        var colors = catalog.GetProperty("palette").EnumerateObject().ToDictionary(
            entry => entry.Name, entry => MakeBrush(entry.Value.GetString()!));
        var defaultWidth = catalog.GetProperty("epaisseur").GetDouble();
        return catalog.GetProperty("icones").EnumerateObject().ToDictionary(
            icon => icon.Name,
            icon => icon.Value.EnumerateArray().Select(shape => new Stroke(
                ReadGeometry(shape),
                colors[shape.GetProperty("ton").GetString()!],
                shape.TryGetProperty("epaisseur", out var width) ? width.GetDouble() : defaultWidth
            )).ToArray(),
            StringComparer.Ordinal);
    }

    private static Brush MakeBrush(string hex)
    {
        var brush = new SolidColorBrush((System.Windows.Media.Color)System.Windows.Media.ColorConverter.ConvertFromString(hex)!);
        brush.Freeze();
        return brush;
    }

    private static Geometry ReadGeometry(JsonElement shape) =>
        shape.GetProperty("forme").GetString() switch
        {
            "chemin" => Geometry.Parse(shape.GetProperty("d").GetString()!),
            "cercle" => ReadCircle(shape),
            "trait" => ReadPolyline(shape.GetProperty("points")),
            var type => throw new System.IO.InvalidDataException($"Forme graphique inconnue : {type}.")
        };

    private static Geometry ReadCircle(JsonElement shape)
    {
        var radius = shape.GetProperty("rayon").GetDouble();
        return new EllipseGeometry(ReadPoint(shape.GetProperty("centre")), radius, radius);
    }

    private static Geometry ReadPolyline(JsonElement coordinates)
    {
        var points = coordinates.EnumerateArray().Select(ReadPoint).ToArray();
        var geometry = new StreamGeometry();
        using var path = geometry.Open();
        path.BeginFigure(points[0], false, false);
        path.PolyLineTo(points[1..], true, true);
        return geometry;
    }

    private static Point ReadPoint(JsonElement point) => new(point[0].GetDouble(), point[1].GetDouble());
}
