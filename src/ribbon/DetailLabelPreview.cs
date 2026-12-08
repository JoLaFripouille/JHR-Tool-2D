using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using WorldDraw = Autodesk.AutoCAD.GraphicsInterface.WorldDraw;

[assembly: CommandClass(typeof(Jhr.Tool2D.DetailLabelPreview))]

namespace Jhr.Tool2D;

public static class DetailLabelPreview
{
    private readonly record struct Glyph(DBText Text, double Offset, double Advance);

    [LispFunction("JHR_DETAIL_ORIENT_REPERE")]
    public static ResultBuffer? Orient(ResultBuffer? arguments)
    {
        var document = App.DocumentManager.MdiActiveDocument;
        if (document == null || arguments == null) return null;

        var editor = document.Editor;
        var values = arguments.AsArray();
        if (values.Length < 10 || (values.Length - 8) % 2 != 0) return null;
        var glyphs = new List<Glyph>();
        try
        {
            double Number(int index) => Convert.ToDouble(values[index].Value);
            var center = new Point3d(Number(0), Number(1), Number(2));
            double radius = Number(3);
            double height = Number(4);
            if (radius <= 0 || height <= 0) return null;

            var db = document.Database;
            ObjectId styleId;
            ObjectId layerId;
            using (var read = db.TransactionManager.StartOpenCloseTransaction())
            {
                var styles = (TextStyleTable)read.GetObject(db.TextStyleTableId, OpenMode.ForRead);
                var layers = (LayerTable)read.GetObject(db.LayerTableId, OpenMode.ForRead);
                styleId = styles[(string)values[5].Value];
                layerId = layers[(string)values[6].Value];
            }

            double spacing = 0.2 * height;
            int glyphCount = (values.Length - 8) / 2;
            double total = spacing * (glyphCount - 1);
            for (int i = 9; i < values.Length; i += 2) total += Number(i);

            double baseline = Math.Max(radius + 0.35 * height, total / (2 * Math.PI / 3));
            double cursor = -total / 2;
            for (int i = 8; i < values.Length; i += 2)
            {
                double advance = Number(i + 1);
                var character = (string)values[i].Value;
                if (!string.IsNullOrWhiteSpace(character))
                {
                    var text = new DBText();
                    try
                    {
                        text.SetDatabaseDefaults(db);
                        text.TextStyleId = styleId;
                        text.LayerId = layerId;
                        text.Height = height;
                        text.TextString = character;
                        glyphs.Add(new Glyph(text, cursor + advance / 2, advance));
                    }
                    catch { text.Dispose(); throw; }
                }
                cursor += advance + spacing;
            }

            using var view = editor.GetCurrentView();
            var up = Vector3d.YAxis.TransformBy(Matrix3d.PlaneToWorld(view.ViewDirection))
                .RotateBy(-view.ViewTwist, view.ViewDirection);
            var jig = new LabelJig(glyphs, center, radius, baseline, height, up, Number(7) != 0);
            var result = editor.Drag(jig);
            if (result.Status is not (PromptStatus.OK or PromptStatus.None)) return null;
            return new ResultBuffer(
                new TypedValue((int)LispDataType.Double, jig.Angle),
                new TypedValue((int)LispDataType.Int16, (short)(jig.Inward ? 2 : 1)));
        }
        catch (System.Exception error)
        {
            editor.WriteMessage("\nAperçu du repère interrompu : " + error.Message);
            return null;
        }
        finally
        {
            foreach (var glyph in glyphs) glyph.Text.Dispose();
        }
    }

    private sealed class LabelJig(IReadOnlyList<Glyph> glyphs, Point3d center, double radius,
        double baseline, double height, Vector3d up, bool showCircle) : DrawJig
    {
        internal double Angle { get; private set; } = Math.PI / 2;
        internal bool Inward { get; private set; }

        protected override SamplerStatus Sampler(JigPrompts prompts)
        {
            var result = prompts.AcquirePoint(new JigPromptPointOptions(
                "\nOrienter DETAIL - X, puis cliquer. Entrée valide, Échap annule.")
            {
                UserInputControls = UserInputControls.Accept3dCoordinates |
                                    UserInputControls.NullResponseAccepted
            });
            if (result.Status == PromptStatus.None) return SamplerStatus.NoChange;
            if (result.Status != PromptStatus.OK) return SamplerStatus.Cancel;

            var offset = new Vector3d(result.Value.X - center.X, result.Value.Y - center.Y, 0);
            if (offset.Length <= 1e-8) return SamplerStatus.NoChange;
            double angle = Math.Atan2(offset.Y, offset.X);
            bool inward = offset.DotProduct(up) < 0;
            if (Math.Abs(angle - Angle) < 1e-5 && inward == Inward) return SamplerStatus.NoChange;
            Angle = angle;
            Inward = inward;
            return SamplerStatus.OK;
        }

        protected override bool WorldDraw(WorldDraw draw)
        {
            var geometry = draw.Geometry;
            if (geometry == null) return true;
            if (showCircle) geometry.Circle(center, radius, Vector3d.ZAxis);

            double travel = Inward ? 1 : -1;
            double glyphRadius = baseline + (Inward ? height : 0);
            foreach (var glyph in glyphs)
            {
                double theta = Angle + travel * glyph.Offset / glyphRadius;
                double angle = theta + travel * Math.PI / 2;
                var position = center + new Vector3d(Math.Cos(theta) * glyphRadius, Math.Sin(theta) * glyphRadius, 0)
                    - new Vector3d(Math.Cos(angle) * glyph.Advance / 2, Math.Sin(angle) * glyph.Advance / 2, 0);
                geometry.PushModelTransform(Matrix3d.Displacement(position.GetAsVector()) *
                    Matrix3d.Rotation(angle, Vector3d.ZAxis, Point3d.Origin));
                try { geometry.Draw(glyph.Text); }
                finally { geometry.PopModelTransform(); }
            }
            return true;
        }
    }
}
