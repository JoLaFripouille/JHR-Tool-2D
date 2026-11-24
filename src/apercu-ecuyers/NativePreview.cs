using System.Globalization;
using System.IO;
using System.Text.Json;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Geometry;
using Autodesk.AutoCAD.GraphicsInterface;
using Autodesk.AutoCAD.Runtime;
using AcApp = Autodesk.AutoCAD.ApplicationServices.Core.Application;

namespace Jhr.Ecuillers.Preview;

// Experimental read-only preview. Placement remains the responsibility of the LISP wrapper.
public sealed class NativePreview
{
    public const string Version = "0.1.0";

    private sealed class Input
    {
        public ObjectId Source;
        public Placement[] Positions = [];
        public P2[] Chain = [];
        public int Original;
        public Vector3d Normal;
        public double Elevation;
        public string Drawing = "";
    }

    private static Input ReadInput(ResultBuffer args)
    {
        var a = args.AsArray();
        if (a.Length != 9) throw new ArgumentException("Neuf arguments sont requis.");
        if (a[0].Value is not ObjectId id || id.IsNull || id.IsErased)
            throw new ArgumentException("Reference de bloc invalide.");
        double Number(int i)
        {
            double n = Convert.ToDouble(a[i].Value, CultureInfo.InvariantCulture);
            if (!double.IsFinite(n)) throw new ArgumentException("Valeur non finie.");
            return n;
        }
        int original = Convert.ToInt32(a[3].Value, CultureInfo.InvariantCulture);
        if (original != -1 && original != 1) throw new ArgumentException("Cote source invalide.");
        var normal = new Vector3d(Number(4), Number(5), Number(6));
        if (!double.IsFinite(normal.Length) || normal.Length < 1e-12) throw new ArgumentException("Normale invalide.");
        var input = new Input
        {
            Source = id,
            Positions = PreviewMath.ParsePositions((string)a[1].Value),
            Chain = PreviewMath.ParseChain((string)a[2].Value),
            Original = original, Normal = normal.GetNormal(), Elevation = Number(7),
            Drawing = (string)a[8].Value
        };
        PreviewMath.Side(input.Chain, input.Chain[0]); // Reject a fully degenerate chain before Drag.
        return input;
    }

    private static void CheckDrawing(Input input, Autodesk.AutoCAD.ApplicationServices.Document doc)
    {
        if (string.IsNullOrWhiteSpace(input.Drawing) || string.IsNullOrWhiteSpace(doc.Database.Filename) ||
            !string.Equals(Path.GetFullPath(input.Drawing), Path.GetFullPath(doc.Database.Filename), StringComparison.OrdinalIgnoreCase) ||
            input.Source.Database != doc.Database)
            throw new ArgumentException("Le dessin actif ne correspond pas au dessin attendu.");
    }

    public static Matrix3d Transform(Point3d source, Vector3d normal, Placement position, double elevation, int wanted, int original)
    {
        Point3d target = new Point3d(position.X, position.Y, elevation).TransformBy(Matrix3d.PlaneToWorld(normal));
        return Matrix3d.Displacement(source.GetVectorTo(target)) *
            Matrix3d.Rotation(PreviewMath.Delta(position.Tangent, wanted, original), normal, source);
    }

    private static ResultBuffer Text(object value) =>
        new(new TypedValue((int)LispDataType.Text, JsonSerializer.Serialize(value)));

    [LispFunction("JHEC_PREVIEW_NATIVE")]
    public static ResultBuffer? Preview(ResultBuffer args)
    {
        var doc = AcApp.DocumentManager.MdiActiveDocument;
        if (doc == null) return null;
        try
        {
            Input input = ReadInput(args);
            CheckDrawing(input, doc);
            using var transaction = doc.Database.TransactionManager.StartOpenCloseTransaction();
            var source = transaction.GetObject(input.Source, OpenMode.ForRead) as BlockReference
                ?? throw new ArgumentException("La source doit etre une insertion de bloc.");
            if (!source.Normal.GetNormal().IsEqualTo(input.Normal, new Tolerance(1e-8, 1e-8)))
                throw new ArgumentException("Le bloc et la polyligne doivent partager la meme normale.");
            var attributes = new List<AttributeReference>();
            foreach (ObjectId id in source.AttributeCollection)
                if (transaction.GetObject(id, OpenMode.ForRead) is AttributeReference attribute) attributes.Add(attribute);
            // All DB reads and transform calculations end before the interactive callbacks.
            var positive = input.Positions.Select(p => Transform(source.Position, input.Normal, p, input.Elevation, 1, input.Original)).ToArray();
            var negative = input.Positions.Select(p => Transform(source.Position, input.Normal, p, input.Elevation, -1, input.Original)).ToArray();
            var jig = new SideJig(source, attributes.ToArray(), input.Chain, input.Normal, input.Original, positive, negative);
            PromptResult result = doc.Editor.Drag(jig);
            if (jig.Failure != null) throw new InvalidOperationException("Echec de l'apercu natif.", jig.Failure);
            if (result.Status != PromptStatus.OK) return null;
            if (AcApp.DocumentManager.MdiActiveDocument != doc) throw new InvalidOperationException("Le dessin actif a change.");
            CheckDrawing(input, doc);
            return new ResultBuffer(new TypedValue((int)LispDataType.Int16, (short)jig.Wanted));
        }
        catch (System.Exception ex)
        {
            doc.Editor.WriteMessage("\nApercu ECUILLERS annule : " + ex.Message);
            return null;
        }
    }

    private sealed class SideJig : DrawJig
    {
        private readonly BlockReference source;
        private readonly AttributeReference[] attributes;
        private readonly P2[] chain;
        private readonly Matrix3d worldToPlane;
        private readonly Matrix3d[] positive, negative;
        private bool hasSample;
        public int Wanted { get; private set; }
        public System.Exception? Failure { get; private set; }
        public SideJig(BlockReference source, AttributeReference[] attributes, P2[] chain, Vector3d normal,
            int original, Matrix3d[] positive, Matrix3d[] negative)
        {
            this.source=source; this.attributes=attributes; this.chain=chain;
            worldToPlane=Matrix3d.WorldToPlane(normal); Wanted=original;
            this.positive=positive; this.negative=negative;
        }
        protected override SamplerStatus Sampler(JigPrompts prompts)
        {
            try
            {
                var options = new JigPromptPointOptions("\nChoisir le cote des ecuillers <annuler> : ")
                {
                    UseBasePoint=false,
                    UserInputControls=UserInputControls.Accept3dCoordinates | UserInputControls.NullResponseAccepted |
                        UserInputControls.DoNotUpdateLastPoint | UserInputControls.NoDwgLimitsChecking
                };
                PromptPointResult point = prompts.AcquirePoint(options);
                if (point.Status != PromptStatus.OK) return SamplerStatus.Cancel;
                Point3d local = point.Value.TransformBy(worldToPlane);
                int side = PreviewMath.Side(chain, new P2(local.X,local.Y));
                if (hasSample && side == Wanted) return SamplerStatus.NoChange;
                hasSample=true;
                Wanted=side;
                return SamplerStatus.OK;
            }
            catch (System.Exception ex) { Failure=ex; return SamplerStatus.Cancel; }
        }
        protected override bool WorldDraw(WorldDraw draw)
        {
            try
            {
                foreach (Matrix3d transform in Wanted == 1 ? positive : negative)
                {
                    draw.Geometry.PushModelTransform(transform);
                    try
                    {
                        draw.Geometry.Draw(source);
                        foreach (AttributeReference attribute in attributes) draw.Geometry.Draw(attribute);
                    }
                    finally { draw.Geometry.PopModelTransform(); }
                }
                return true;
            }
            catch (System.Exception ex) { Failure=ex; return false; }
        }
    }

    // No prompt, no entity access, no drawing writes: exercises the actual SDK matrix convention.
    [LispFunction("JHEC_PREVIEW_NATIVE_SELFTEST")]
    public static ResultBuffer SelfTest(ResultBuffer unused)
    {
        try
        {
            var chain = new[] {new P2(0,0), new P2(1000,0), new P2(1400,400)};
            int above=PreviewMath.Side(chain,new P2(500,100)), below=PreviewMath.Side(chain,new P2(500,-100));
            var source=new Point3d(50,70,20); var normal=Vector3d.ZAxis;
            var placement=new Placement(300,450,0.6,150); var target=new Point3d(300,450,0);
            double maximumError=0;
            foreach(int wanted in new[]{-1,1})
            {
                var native=Transform(source,normal,placement,0,wanted,1);
                var pure=PreviewMath.RigidMatrix(new V3(source.X,source.Y,source.Z),new V3(target.X,target.Y,target.Z),
                    new V3(0,0,1),PreviewMath.Delta(placement.Tangent,wanted,1));
                foreach(var sample in new[]{source,source+new Vector3d(-2,0,0),source+new Vector3d(0,3,0),source+Vector3d.ZAxis})
                {
                    var a=sample.TransformBy(native); var b=PreviewMath.Apply(pure,new V3(sample.X,sample.Y,sample.Z));
                    maximumError=Math.Max(maximumError,a.DistanceTo(new Point3d(b.X,b.Y,b.Z)));
                }
                maximumError=Math.Max(maximumError,source.TransformBy(native).DistanceTo(target));
            }
            return Text(new {version=Version,ok=above==1 && below==-1 && maximumError<1e-8,above,below,maximumError});
        }
        catch(System.Exception ex) { return Text(new {version=Version,ok=false,error=ex.Message}); }
    }

    // Same nine arguments as preview; validates actual reference transforms without starting Drag.
    [LispFunction("JHEC_PREVIEW_NATIVE_CHECK")]
    public static ResultBuffer Check(ResultBuffer args)
    {
        try
        {
            var doc=AcApp.DocumentManager.MdiActiveDocument ?? throw new InvalidOperationException("Aucun dessin.");
            var input=ReadInput(args); CheckDrawing(input,doc);
            using var transaction=doc.Database.TransactionManager.StartOpenCloseTransaction();
            var source=transaction.GetObject(input.Source,OpenMode.ForRead) as BlockReference ?? throw new ArgumentException("Pas un bloc.");
            var position=source.Position; var rotation=source.Rotation; var scale=source.ScaleFactors; var definition=source.BlockTableRecord;
            var ms=(BlockTableRecord)transaction.GetObject(SymbolUtilityServices.GetBlockModelSpaceId(doc.Database),OpenMode.ForRead);
            int before=ms.Cast<ObjectId>().Count(); double error=0;
            foreach(int wanted in new[]{-1,1}) foreach(var p in input.Positions)
            {
                var matrix=Transform(position,input.Normal,p,input.Elevation,wanted,input.Original);
                var target=new Point3d(p.X,p.Y,input.Elevation).TransformBy(Matrix3d.PlaneToWorld(input.Normal));
                error=Math.Max(error,position.TransformBy(matrix).DistanceTo(target));
            }
            bool unchanged=source.Position==position && source.Rotation==rotation && source.ScaleFactors==scale &&
                source.BlockTableRecord==definition && ms.Cast<ObjectId>().Count()==before && !source.IsWriteEnabled;
            return Text(new {version=Version,ok=unchanged && error<1e-8,unchanged,maximumPlacementError=error,
                occurrences=input.Positions.Length,modelEntities=before,sourceRotation=rotation,
                sourceScale=new[]{scale.X,scale.Y,scale.Z},sourceHandle=source.Handle.ToString()});
        }
        catch(System.Exception ex) {return Text(new {version=Version,ok=false,error=ex.Message});}
    }
}
