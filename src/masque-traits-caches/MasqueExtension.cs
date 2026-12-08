using System;
using System.Collections.Generic;
using System.Linq;
using System.Windows.Input;
using System.Windows.Media;
using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.EditorInput;
using Autodesk.AutoCAD.Runtime;
using Autodesk.Windows;
using App = Autodesk.AutoCAD.ApplicationServices.Core.Application;
using CadException = Autodesk.AutoCAD.Runtime.Exception;

[assembly: CommandClass(typeof(JhrMasqueTraitsCaches.MasqueExtension))]

namespace JhrMasqueTraitsCaches;

public sealed class MasqueExtension : IExtensionApplication
{
    private const string ButtonId = "JHR_2D_MASQUE_TRAITS_CACHES";
    private static readonly Dictionary<Document, DrawingMasks> Drawings = new();

    public void Initialize()
    {
        App.Idle += OnIdle;
        App.DocumentManager.DocumentCreated += OpenDrawing;
        App.DocumentManager.DocumentToBeDestroyed += CloseDrawing;
        foreach (Document doc in App.DocumentManager) GetDrawing(doc);
    }

    public void Terminate()
    {
        App.Idle -= OnIdle;
        App.DocumentManager.DocumentCreated -= OpenDrawing;
        App.DocumentManager.DocumentToBeDestroyed -= CloseDrawing;
        foreach (var drawing in Drawings.Values) drawing.Dispose();
        Drawings.Clear();
    }

    internal static void Reload(Document doc)
    {
        GetDrawing(doc).Invalidate();
    }

    private static DrawingMasks GetDrawing(Document doc)
    {
        if (!Drawings.TryGetValue(doc, out var drawing))
            Drawings.Add(doc, drawing = new DrawingMasks(doc));
        return drawing;
    }

    private static void CloseDrawing(object sender, DocumentCollectionEventArgs e)
    {
        if (Drawings.Remove(e.Document, out var drawing)) drawing.Dispose();
    }

    private static void OpenDrawing(object sender, DocumentCollectionEventArgs e) => GetDrawing(e.Document);

    private static void OnIdle(object? sender, EventArgs e)
    {
        EnsureButton();
        var doc = App.DocumentManager.MdiActiveDocument;
        if (doc == null || !doc.Editor.IsQuiescent) return;
        try
        {
            if (Convert.ToInt32(App.GetSystemVariable("CMDACTIVE")) != 0 ||
                Convert.ToInt32(App.GetSystemVariable("BLOCKEDITOR")) != 0) return;
            GetDrawing(doc).Update();
        }
        catch (CadException ex) when (ex.ErrorStatus == ErrorStatus.LockViolation)
        {
            // The drawing is still being edited. Pending objects remain queued.
        }
    }

    private sealed class DrawingMasks : IDisposable
    {
        private readonly Document document;
        private readonly Database db;
        private MasqueTraitsCaches.Mask[] masks = [];
        private readonly HashSet<ObjectId> watched = new();
        private readonly HashSet<ObjectId> changed = new();
        private readonly HashSet<ObjectId> automaticSpaces = new();
        private readonly HashSet<ObjectId> generated = new();
        private readonly Dictionary<ObjectId, HashSet<ObjectId>> dependencies = new();
        private readonly Dictionary<ObjectId, ObjectId> drawOrders = new();
        private readonly Dictionary<ObjectId, ObjectId> layoutOrders = new();
        private readonly Dictionary<ObjectId, HashSet<ObjectId>> projectedDefinitions = new();
        private readonly HashSet<ObjectId> scannedLayouts = new();
        private readonly HashSet<ObjectId> projectionPending = new();
        private bool reload = true;
        private bool writing;

        internal DrawingMasks(Document doc)
        {
            document = doc;
            db = doc.Database;
            doc.CommandEnded += AfterCommand;
            doc.CommandCancelled += AfterCommand;
            doc.CommandFailed += AfterCommand;
            db.ObjectAppended += ObjectAppended;
            db.ObjectModified += ObjectModified;
            db.ObjectErased += ObjectErased;
        }

        public void Dispose()
        {
            document.CommandEnded -= AfterCommand;
            document.CommandCancelled -= AfterCommand;
            document.CommandFailed -= AfterCommand;
            db.ObjectAppended -= ObjectAppended;
            db.ObjectModified -= ObjectModified;
            db.ObjectErased -= ObjectErased;
        }

        internal void Invalidate() => reload = true;

        private void AfterCommand(object sender, CommandEventArgs e)
        {
            bool reorder = e.GlobalCommandName == "DRAWORDER";
            if (writing || (!reorder && !reload && changed.Count == 0 && projectionPending.Count == 0)) return;
            try
            {
                if (db.TransactionManager.NumberOfActiveTransactions == 0 &&
                    Convert.ToInt32(App.GetSystemVariable("BLOCKEDITOR")) == 0)
                {
                    if (reorder)
                    {
                        using var read = db.TransactionManager.StartOpenCloseTransaction();
                        var space = (BlockTableRecord)read.GetObject(db.CurrentSpaceId, OpenMode.ForRead);
                        if (watched.Contains(space.DrawOrderTableId)) changed.Add(space.DrawOrderTableId);
                        if (projectedDefinitions.ContainsKey(space.ObjectId)) projectionPending.Add(space.ObjectId);
                    }
                    Update();
                }
            }
            catch (CadException ex) when (ex.ErrorStatus == ErrorStatus.LockViolation)
            {
                // In the full application, Idle retries after the command releases its lock.
            }
        }

        private void ObjectAppended(object sender, ObjectEventArgs e) => Mark(e.DBObject, inserted: true);
        private void ObjectModified(object sender, ObjectEventArgs e) => Mark(e.DBObject);
        private void ObjectErased(object sender, ObjectErasedEventArgs e) => Mark(e.DBObject);

        private void Mark(DBObject entity, bool inserted = false)
        {
            if (writing) return;
            var id = entity.ObjectId;
            var owner = entity.OwnerId;
            if (layoutOrders.ContainsKey(owner) && MasqueTraitsCaches.Eligible(entity) &&
                ((inserted && entity is BlockReference) || projectedDefinitions.ContainsKey(owner)))
                projectionPending.Add(owner);
            foreach (var (space, definitions) in projectedDefinitions)
                if (entity is LayerTableRecord || definitions.Contains(owner) || definitions.Contains(id) ||
                    (layoutOrders.TryGetValue(space, out var order) && id == order))
                    projectionPending.Add(space);
            if (entity is Entity && watched.Contains(entity.OwnerId)) changed.Add(entity.OwnerId);
            if (watched.Contains(id) ||
                (!generated.Contains(id) && MasqueTraitsCaches.Eligible(entity) && automaticSpaces.Contains(entity.OwnerId)))
                changed.Add(id);
        }

        private void Read()
        {
            using var transaction = db.TransactionManager.StartOpenCloseTransaction();
            masks = MasqueTraitsCaches.ReadMasks(db, transaction).ToArray();
            watched.Clear();
            automaticSpaces.Clear();
            generated.Clear();
            dependencies.Clear();
            drawOrders.Clear();
            layoutOrders.Clear();
            var layouts = (DBDictionary)transaction.GetObject(db.LayoutDictionaryId, OpenMode.ForRead);
            foreach (DBDictionaryEntry entry in layouts)
            {
                var layout = (Layout)transaction.GetObject(entry.Value, OpenMode.ForRead);
                var space = (BlockTableRecord)transaction.GetObject(layout.BlockTableRecordId, OpenMode.ForRead);
                layoutOrders[space.ObjectId] = space.DrawOrderTableId;
            }
            foreach (var mask in masks)
            {
                watched.Add(mask.Contour);
                if (mask.Output.Length != 0) watched.Add(mask.Output[0]);
                watched.UnionWith(mask.Sources);
                var inputs = new HashSet<ObjectId>();
                var definitions = new HashSet<ObjectId>();
                foreach (var id in mask.Sources.Where(MasqueTraitsCaches.Usable))
                    if (transaction.GetObject(id, OpenMode.ForRead) is Entity source)
                        TrackSource(transaction, source, inputs, definitions);
                dependencies[mask.Contour] = inputs;
                watched.UnionWith(inputs);
                generated.UnionWith(mask.Output);
                if (!MasqueTraitsCaches.Usable(mask.Contour)) continue;
                var owner = transaction.GetObject(mask.Contour, OpenMode.ForRead).OwnerId;
                var space = (BlockTableRecord)transaction.GetObject(owner, OpenMode.ForRead);
                drawOrders[mask.Contour] = space.DrawOrderTableId;
                watched.Add(space.DrawOrderTableId);
                if (mask.Automatic) automaticSpaces.Add(owner);
            }
            reload = false;
        }

        private static void TrackSource(Transaction read, Entity entity, HashSet<ObjectId> inputs, HashSet<ObjectId> definitions)
        {
            inputs.Add(entity.LayerId);
            if (entity is not BlockReference block) return;
            if (block.IsDynamicBlock) inputs.Add(block.DynamicBlockTableRecord);
            var definition = block.BlockTableRecord;
            if (!MasqueTraitsCaches.Usable(definition) || !definitions.Add(definition)) return;
            inputs.Add(definition);
            var record = (BlockTableRecord)read.GetObject(definition, OpenMode.ForRead);
            foreach (var id in record)
                if (MasqueTraitsCaches.Usable(id) && read.GetObject(id, OpenMode.ForRead) is Entity member)
                    TrackSource(read, member, inputs, definitions);
        }

        internal void Update()
        {
            if (!scannedLayouts.Contains(db.CurrentSpaceId)) projectionPending.Add(db.CurrentSpaceId);
            if (!reload && changed.Count == 0 && projectionPending.Count == 0) return;
            using var locked = document.LockDocument();
            if (reload) Read();
            var modified = changed.ToHashSet();
            MasqueTraitsCaches.Mask[] affected = [];
            if (modified.Count > 0)
            {
                using var read = db.TransactionManager.StartOpenCloseTransaction();
                var candidates = changed.Where(MasqueTraitsCaches.Usable)
                    .Select(id => read.GetObject(id, OpenMode.ForRead))
                    .OfType<Entity>().Where(entity => entity.Visible && MasqueTraitsCaches.Eligible(entity))
                    .Select(entity => (entity.OwnerId, Unbounded: MasqueTraitsCaches.NeedsUnboundedCheck(entity),
                        Bounds: BoundsOf(entity)))
                    .ToArray();
                affected = masks.Where(mask => modified.Contains(mask.Contour) || mask.Sources.Any(modified.Contains) ||
                    (mask.Output.Length != 0 && modified.Contains(mask.Output[0])) ||
                    dependencies[mask.Contour].Overlaps(modified) ||
                    (drawOrders.TryGetValue(mask.Contour, out var tableId) && modified.Contains(tableId) &&
                     MasqueTraitsCaches.OrderNeedsRefresh(read, mask, tableId)) ||
                    (mask.Automatic && MasqueTraitsCaches.Usable(mask.Contour) &&
                     read.GetObject(mask.Contour, OpenMode.ForRead) is Polyline contour &&
                     BoundsOf(contour) is { } bounds &&
                     candidates.Any(candidate => candidate.OwnerId == contour.OwnerId &&
                         (candidate.Unbounded || candidate.Bounds is { } candidateBounds &&
                          Overlaps(bounds, candidateBounds))))).ToArray();
            }
            changed.Clear();
            if (affected.Length == 0 && projectionPending.Count == 0) return;

            writing = true;
            try
            {
                foreach (var mask in affected)
                {
                    try
                    {
                        using var transaction = db.TransactionManager.StartTransaction();
                        bool nativeEdited = mask.Output.Length != 0 && modified.Contains(mask.Output[0]);
                        if (!MasqueTraitsCaches.Usable(mask.Contour) ||
                            (nativeEdited && !MasqueTraitsCaches.Usable(mask.Output[0])))
                            MasqueTraitsCaches.Remove(db, transaction, mask);
                        else
                        {
                            if (nativeEdited && !modified.Contains(mask.Contour))
                                MasqueTraitsCaches.FollowNativeMask(transaction, mask);
                            MasqueTraitsCaches.Apply(db, transaction, mask);
                        }
                        transaction.Commit();
                    }
                    catch (System.Exception ex) when (ex is CadException or InvalidOperationException)
                    {
                        document.Editor.WriteMessage("\nMasque JHR : actualisation différée. " + ex.Message);
                    }
                }
                if (affected.Length > 0) Read();
                ProjectNestedMasks();
            }
            finally { writing = false; }
        }

        private void ProjectNestedMasks()
        {
            foreach (var space in projectionPending)
            {
                scannedLayouts.Add(space);
                if (!MasqueTraitsCaches.Usable(space) || !layoutOrders.ContainsKey(space)) continue;
                try
                {
                    using var transaction = db.TransactionManager.StartTransaction();
                    var definitions = new HashSet<ObjectId>();
                    bool found = MasqueTraitsCaches.ProjectBlockMasks(db, transaction, space, definitions);
                    transaction.Commit();
                    if (found) projectedDefinitions[space] = definitions;
                    else projectedDefinitions.Remove(space);
                }
                catch (System.Exception ex) when (ex is CadException or InvalidOperationException)
                {
                    document.Editor.WriteMessage("\nMasque JHR dans un bloc : " + ex.Message);
                }
            }
            projectionPending.Clear();
        }

        private static Extents3d? BoundsOf(Entity entity)
        {
            try { return entity.GeometricExtents; }
            catch (CadException) { return null; }
        }

        private static bool Overlaps(Extents3d a, Extents3d b) =>
            a.MinPoint.X <= b.MaxPoint.X && a.MaxPoint.X >= b.MinPoint.X &&
            a.MinPoint.Y <= b.MaxPoint.Y && a.MaxPoint.Y >= b.MinPoint.Y;
    }

    private static RibbonPanelSource? FindPanel() =>
        ComponentManager.Ribbon?.Tabs.FirstOrDefault(tab => tab.Id == "JHR_TOOL_2D_PORTABLE")?
            .Panels.FirstOrDefault(panel => panel.Source.Id == "JHR_2D_PRACTICAL")?.Source;

    private static void EnsureButton()
    {
        var panel = FindPanel();
        if (panel == null || panel.Items.OfType<RibbonButton>().Any(button => button.Id == ButtonId)) return;
        var icon = new DrawingGroup();
        using (var context = icon.Open())
        {
            var border = new Pen(Brushes.SlateGray, 1);
            var line = new Pen(Brushes.SteelBlue, 1.8);
            context.DrawRectangle(Brushes.Transparent, null, new System.Windows.Rect(0, 0, 32, 32));
            context.DrawRectangle(Brushes.Transparent, border, new System.Windows.Rect(10, 7, 12, 18));
            context.DrawLine(line, new System.Windows.Point(3, 16), new System.Windows.Point(10, 16));
            context.DrawLine(line, new System.Windows.Point(22, 16), new System.Windows.Point(29, 16));
            context.DrawLine(line, new System.Windows.Point(12, 16), new System.Windows.Point(15, 16));
            context.DrawLine(line, new System.Windows.Point(17, 16), new System.Windows.Point(20, 16));
        }
        var image = new DrawingImage(icon);
        image.Freeze();
        var button = new RibbonButton
        {
            Id = ButtonId, Text = "Masque traits\ncachés", ShowText = true, ShowImage = true,
            ToolTip = "Couvrir les hachures et voir en traits cachés les parties des traits situées sous le masque.",
            Image = image, LargeImage = image, Size = RibbonItemSize.Large,
            Orientation = System.Windows.Controls.Orientation.Vertical, CommandHandler = new MaskCommand()
        };
        var existingMask = panel.Items.OfType<RibbonButton>().FirstOrDefault(candidate => candidate.Id == "JHR_2D_MASQUECOURBE");
        if (existingMask == null) panel.Items.Add(button);
        else panel.Items.Insert(panel.Items.IndexOf(existingMask) + 1, button);
    }

    [LispFunction("JHR2D_MASQUE_TRAITS_CACHES_PRESENT")]
    public static ResultBuffer ButtonPresent(ResultBuffer? args) =>
        new(new TypedValue((int)LispDataType.Int32, FindPanel()?.Items.OfType<RibbonButton>().Any(button => button.Id == ButtonId) == true ? 1 : 0));

    private sealed class MaskCommand : ICommand
    {
        public event EventHandler? CanExecuteChanged
        {
            add => CommandManager.RequerySuggested += value;
            remove => CommandManager.RequerySuggested -= value;
        }

        public bool CanExecute(object? parameter) =>
            App.DocumentManager.MdiActiveDocument?.Editor.IsQuiescent == true;

        public void Execute(object? parameter)
        {
            if (!CanExecute(parameter)) return;
            App.DocumentManager.MdiActiveDocument?.SendStringToExecute(MasqueTraitsCaches.CommandName + " ", true, false, true);
        }
    }
}
