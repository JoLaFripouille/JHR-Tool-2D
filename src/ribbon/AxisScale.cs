using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Application;
using Polyline = Autodesk.AutoCAD.DatabaseServices.Polyline;

[assembly: CommandClass(typeof(Jhr.Tool2D.AxisScale))]

namespace Jhr.Tool2D;

public sealed class AxisScale
{
    private static string lastAxis = "X";

    // Scale along the selected UCS axis about a fixed world-space point.
    internal static Matrix3d Matrix(Point3d origin, Vector3d axis, double factor)
    {
        var u = axis.GetNormal();
        double k = factor - 1, x = u.X, y = u.Y, z = u.Z;
        double d = origin.GetAsVector().DotProduct(u);
        return new Matrix3d(new[] {
            1+k*x*x, k*x*y, k*x*z, -k*d*x,
            k*y*x, 1+k*y*y, k*y*z, -k*d*y,
            k*z*x, k*z*y, 1+k*z*z, -k*d*z,
            0.0, 0.0, 0.0, 1.0 });
    }

    internal static double Factor(Point3d origin, Point3d reference, Point3d target, Vector3d axis)
    {
        var u = axis.GetNormal();
        double initial = (reference-origin).DotProduct(u);
        double final = (target-origin).DotProduct(u);
        if (Math.Abs(initial) < 1e-9)
            throw new ArgumentException("La référence doit être distincte de la base sur l'axe choisi.");
        double factor = final / initial;
        if (!double.IsFinite(factor) || Math.Abs(factor) < 1e-9)
            throw new ArgumentException("Le point final ne doit pas ramener l'axe à zéro.");
        return factor;
    }

    [CommandMethod("JHR_ECHELLE_AXE", CommandFlags.Modal | CommandFlags.UsePickSet)]
    public static void Run()
    {
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc == null) return;
        var ed = doc.Editor;
        var selection = ed.GetSelection(new PromptSelectionOptions {
            MessageForAdding = "\nSélectionnez les objets pour Échelle axe : " });
        if (selection.Status != PromptStatus.OK) return;
        var ids = selection.Value.GetObjectIds();
        var previews = new List<Entity>();
        try
        {
            using (var tr = doc.Database.TransactionManager.StartTransaction())
            {
                foreach (var id in ids)
                {
                    var entity = (Entity)tr.GetObject(id, OpenMode.ForRead);
                    var layer = (LayerTableRecord)tr.GetObject(entity.LayerId, OpenMode.ForRead);
                    if (layer.IsLocked) throw new ArgumentException("Un objet sélectionné est sur un calque verrouillé.");
                    previews.Add((Entity)entity.Clone());
                    entity.Highlight();
                }
                tr.Commit();
            }
            ed.UpdateScreen();
            var options = new PromptKeywordOptions("\nAxe du repère courant [X/Y/Z] <" + lastAxis + "> : ", "X Y Z") { AllowNone = true };
            var choice = ed.GetKeywords(options);
            if (choice.Status != PromptStatus.OK && choice.Status != PromptStatus.None) return;
            if (choice.Status == PromptStatus.OK) lastAxis = choice.StringResult;
            var cs = ed.CurrentUserCoordinateSystem.CoordinateSystem3d;
            var axis = lastAxis == "Y" ? cs.Yaxis : lastAxis == "Z" ? cs.Zaxis : cs.Xaxis;
            var baseResult = ed.GetPoint("\nPoint de base fixe : ");
            if (baseResult.Status != PromptStatus.OK) return;
            var origin = baseResult.Value;
            var referenceResult = ed.GetPoint(new PromptPointOptions("\nPoint de référence actuel : ") {
                BasePoint = origin, UseBasePoint = true });
            if (referenceResult.Status != PromptStatus.OK) return;
            var reference = referenceResult.Value;
            _ = Factor(origin, reference, reference, axis);
            var jig = new ScaleJig(previews, origin, reference, axis);
            if (ed.Drag(jig).Status != PromptStatus.OK) return;
            if (!jig.ValidTarget) throw new ArgumentException("Le point final ne doit pas ramener l'axe à zéro.");
            Apply(doc.Database, ids, jig.Transform);
            ed.Regen();
            ed.WriteMessage("\nÉchelle axe " + lastAxis + " appliquée, facteur " + jig.Scale.ToString("0.######") + ".");
        }
        catch (Autodesk.AutoCAD.Runtime.Exception ex) when (ex.ErrorStatus == ErrorStatus.UserBreak) { }
        catch (System.Exception ex)
        {
            ed.WriteMessage("\nÉchelle axe : aucune modification appliquée. " + ex.Message);
        }
        finally
        {
            using var tr = doc.Database.TransactionManager.StartOpenCloseTransaction();
            foreach (var id in ids)
                if (id.IsValid && !id.IsErased && tr.GetObject(id, OpenMode.ForRead) is Entity entity)
                    entity.Unhighlight();
            tr.Commit();
            foreach (var entity in previews) entity.Dispose();
            ed.SetImpliedSelection(Array.Empty<ObjectId>());
            ed.UpdateScreen();
        }
    }

    // One transaction: a rejected entity leaves the entire selection unchanged.
    internal static void Apply(Database db, ObjectId[] ids, Matrix3d transform)
    {
        using var tr = db.TransactionManager.StartTransaction();
        var entities = ids.Select(id => (Entity)tr.GetObject(id, OpenMode.ForWrite)).ToArray();
        // Check detached copies before touching any selected geometry.
        foreach (var entity in entities)
        {
            using var copy = (Entity)entity.Clone();
            TransformEntity(copy, transform, tr);
        }
        foreach (var entity in entities) TransformEntity(entity, transform, tr);
        tr.Commit();
    }

    private static void TransformEntity(Entity entity, Matrix3d transform, Transaction tr)
    {
            if (entity is Line line)
            {
                line.StartPoint = line.StartPoint.TransformBy(transform);
                line.EndPoint = line.EndPoint.TransformBy(transform);
                return;
            }
            if (entity is Polyline polyline && !polyline.HasBulges && polyline.ConstantWidth == 0)
            {
                // Preserve the original plane and vertex identities for straight 2D contours.
                var plane = Matrix3d.PlaneToWorld(polyline.Normal);
                var inverse = plane.Inverse();
                var points = Enumerable.Range(0, polyline.NumberOfVertices)
                    .Select(i => polyline.GetPoint3dAt(i).TransformBy(transform).TransformBy(inverse)).ToArray();
                if (points.Any(p => Math.Abs(p.Z-polyline.Elevation)>1e-8))
                    throw new ArgumentException("Cette déformation sort la polyligne de son plan. Utilisez un bloc.");
                for (int i=0;i<points.Length;i++)
                {
                    if (polyline.GetStartWidthAt(i)!=0 || polyline.GetEndWidthAt(i)!=0)
                        throw new ArgumentException("Une polyligne avec largeur doit être mise en bloc.");
                    polyline.SetPointAt(i,new Point2d(points[i].X,points[i].Y));
                }
                return;
            }
            if (entity is BlockReference block)
            {
                var definition = (BlockTableRecord)tr.GetObject(block.BlockTableRecord, OpenMode.ForRead);
                if (definition.BlockScaling != BlockScaling.Any)
                {
                    definition.UpgradeOpen();
                    definition.BlockScaling = BlockScaling.Any;
                }
                block.BlockTransform = transform * block.BlockTransform;
                return;
            }
            try { entity.TransformBy(transform); }
            catch (Autodesk.AutoCAD.Runtime.Exception ex) when (ex.ErrorStatus == ErrorStatus.CannotScaleNonUniformly)
            {
                throw new ArgumentException(entity.GetType().Name + " ne supporte pas cette déformation. Utilisez une référence de bloc à axes libres.");
            }
    }

    private sealed class ScaleJig(List<Entity> entities, Point3d origin, Point3d reference, Vector3d axis) : DrawJig
    {
        private Point3d? previous;
        public bool ValidTarget { get; private set; } = true;
        public double Scale { get; private set; } = 1;
        public Matrix3d Transform => Matrix(origin, axis, Scale);

        protected override SamplerStatus Sampler(JigPrompts prompts)
        {
            var result = prompts.AcquirePoint(new JigPromptPointOptions("\nPoint d'arrivée souhaité : ") {
                BasePoint = origin, UseBasePoint = true,
                UserInputControls = UserInputControls.Accept3dCoordinates | UserInputControls.GovernedByOrthoMode });
            if (result.Status != PromptStatus.OK) return SamplerStatus.Cancel;
            if (previous.HasValue && result.Value.IsEqualTo(previous.Value)) return SamplerStatus.NoChange;
            previous = result.Value;
            try { Scale = Factor(origin, reference, result.Value, axis); ValidTarget = true; }
            catch (ArgumentException) { ValidTarget = false; return SamplerStatus.NoChange; }
            return SamplerStatus.OK;
        }

        protected override bool WorldDraw(WorldDraw draw)
        {
            draw.Geometry.PushModelTransform(Transform);
            try { foreach (var entity in entities) draw.Geometry.Draw(entity); }
            finally { draw.Geometry.PopModelTransform(); }
            return true;
        }

    }
}
