using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.AutoCAD.Runtime;
using App = Autodesk.AutoCAD.ApplicationServices.Core.Application;

[assembly: ExtensionApplication(typeof(Jhr.Tool2D.Pagination.CartouchePagination))]
[assembly: CommandClass(typeof(Jhr.Tool2D.Pagination.CartouchePagination))]

namespace Jhr.Tool2D.Pagination;

public sealed class CartouchePagination : IExtensionApplication
{
    private const string PageTag = "JHR_PAGE";
    private const string TotalProperty = "NB DE PAGES";
    private bool refreshPending;
    private Document? observedDocument;

    public void Initialize()
    {
        var layouts = LayoutManager.Current;
        layouts.LayoutCreated += LayoutChanged;
        layouts.LayoutCopied += LayoutCopied;
        layouts.LayoutRemoved += LayoutChanged;
        layouts.LayoutsReordered += LayoutsReordered;
        App.DocumentManager.DocumentBecameCurrent += DocumentChanged;
        App.Idle += RefreshAtIdle;
        FollowDocument(App.DocumentManager.MdiActiveDocument);
    }

    public void Terminate()
    {
        var layouts = LayoutManager.Current;
        layouts.LayoutCreated -= LayoutChanged;
        layouts.LayoutCopied -= LayoutCopied;
        layouts.LayoutRemoved -= LayoutChanged;
        layouts.LayoutsReordered -= LayoutsReordered;
        App.DocumentManager.DocumentBecameCurrent -= DocumentChanged;
        App.Idle -= RefreshAtIdle;
        FollowDocument(null);
    }

    private void LayoutChanged(object sender, Autodesk.AutoCAD.DatabaseServices.LayoutEventArgs args) => refreshPending = true;
    private void LayoutCopied(object sender, LayoutCopiedEventArgs args) => refreshPending = true;
    private void LayoutsReordered(object? sender, EventArgs args) => refreshPending = true;
    private void DocumentChanged(object sender, DocumentCollectionEventArgs args) => FollowDocument(args.Document);

    private void FollowDocument(Document? document)
    {
        if (observedDocument != null) observedDocument.CommandEnded -= CommandFinished;
        observedDocument = document;
        if (observedDocument != null) observedDocument.CommandEnded += CommandFinished;
        refreshPending = document != null;
    }

    private void CommandFinished(object sender, CommandEventArgs args)
    {
        var command = args.GlobalCommandName.TrimStart('-', '_', '.').ToUpperInvariant();
        if (command is "LAYOUT" or "U" or "UNDO" or "REDO" or "MREDO" or "INSERT" or "PASTECLIP")
            refreshPending = true;
        if (observedDocument != null) RefreshDocument(observedDocument);
    }

    private void RefreshAtIdle(object? sender, EventArgs args)
    {
        if (refreshPending && observedDocument?.Editor.IsQuiescent == true)
            RefreshDocument(observedDocument);
    }

    private void RefreshDocument(Document document)
    {
        if (!refreshPending || document != App.DocumentManager.MdiActiveDocument ||
            Convert.ToInt32(App.GetSystemVariable("BLOCKEDITOR")) != 0 ||
            !string.IsNullOrEmpty(Convert.ToString(App.GetSystemVariable("REFEDITNAME")))) return;

        refreshPending = false;
        try
        {
            using var documentLock = document.LockDocument();
            if (UpdatePages(document.Database)) document.Editor.Regen();
        }
        catch (System.Exception ex)
        {
            document.Editor.WriteMessage("\nPagination JHR : " + ex.Message);
        }
    }

    [LispFunction("JHR_PAGINATION_PREPARER")]
    public static int PrepareTemplate(ResultBuffer arguments)
    {
        var document = App.DocumentManager.MdiActiveDocument
            ?? throw new InvalidOperationException("Aucun dessin actif.");
        var database = document.Database;
        var ids = arguments.AsArray().Select(value => value.Value).OfType<ObjectId>().Distinct().ToArray();
        if (ids.Length == 0) throw new ArgumentException("Sélectionner le texte de pagination du cartouche.");

        using (var transaction = database.TransactionManager.StartOpenCloseTransaction())
        {
            var sources = ids.Select(id =>
            {
                var text = transaction.GetObject(id, OpenMode.ForRead) as MText;
                if (text == null || !text.HasFields)
                    throw new InvalidOperationException("Le texte sélectionné doit être un MText avec champ.");
                var block = (BlockTableRecord)transaction.GetObject(text.OwnerId, OpenMode.ForRead);
                if (block.IsLayout || block.IsFromExternalReference || block.IsDynamicBlock ||
                    FindPageDefinition(block, transaction) != null)
                    throw new InvalidOperationException("Le cartouche sélectionné doit être un bloc local non dynamique sans attribut de pagination JHR.");
                return (Text: text, Block: block);
            }).ToArray();
            if (sources.Select(source => source.Block.ObjectId).Distinct().Count() != sources.Length)
                throw new InvalidOperationException("Sélectionner un seul texte de pagination par modèle de cartouche.");

            foreach (var (text, block) in sources)
            {
                var definition = MakePageDefinition(text);
                block.UpgradeOpen();
                block.AppendEntity(definition);
                transaction.AddNewlyCreatedDBObject(definition, true);
                text.UpgradeOpen();
                text.Erase();
            }

            transaction.Commit();
        }

        UpdatePages(database);
        document.Editor.Regen();
        return ids.Length;
    }

    private static AttributeDefinition MakePageDefinition(MText original)
    {
        var definition = new AttributeDefinition();
        definition.SetDatabaseDefaults(original.Database);
        definition.SetPropertiesFrom(original);
        definition.Tag = PageTag;
        definition.Prompt = "Pagination";
        definition.TextString = "-/-";
        definition.Preset = true;
        definition.LockPositionInBlock = true;
        definition.Normal = original.Normal;
        definition.Rotation = original.Rotation;
        definition.TextStyleId = original.TextStyleId;
        definition.Height = original.TextHeight;
        definition.Justify = original.Attachment;
        definition.Position = original.Location;
        if (definition.Justify != AttachmentPoint.BaseLeft)
            definition.AlignmentPoint = original.Location;
        return definition;
    }

    private static IEnumerable<Layout> PaperLayouts(Database database, Transaction transaction)
    {
        var dictionary = (DBDictionary)transaction.GetObject(database.LayoutDictionaryId, OpenMode.ForRead);
        return dictionary.Cast<System.Collections.DictionaryEntry>()
            .Select(item => (Layout)transaction.GetObject((ObjectId)item.Value!, OpenMode.ForRead))
            .Where(layout => !layout.ModelType)
            .OrderBy(layout => layout.TabOrder);
    }

    private static AttributeDefinition? FindPageDefinition(BlockTableRecord definition, Transaction transaction)
    {
        foreach (ObjectId id in definition)
        {
            if (transaction.GetObject(id, OpenMode.ForRead) is AttributeDefinition attribute &&
                string.Equals(attribute.Tag, PageTag, StringComparison.OrdinalIgnoreCase))
                return attribute;
        }
        return null;
    }

    private static bool UpdatePages(Database database)
    {
        using var transaction = database.TransactionManager.StartOpenCloseTransaction();
        var layouts = PaperLayouts(database, transaction).ToArray();
        var total = layouts.Length.ToString("00");
        var definitions = new Dictionary<ObjectId, AttributeDefinition?>();
        var hasPagination = false;
        var changed = false;
        for (var index = 0; index < layouts.Length; index++)
        {
            var page = $"{index + 1:00}/{total}";
            var paper = (BlockTableRecord)transaction.GetObject(layouts[index].BlockTableRecordId, OpenMode.ForRead);
            foreach (ObjectId id in paper)
            {
                if (transaction.GetObject(id, OpenMode.ForRead) is not BlockReference block) continue;
                var definitionId = block.BlockTableRecord;
                if (!definitions.TryGetValue(definitionId, out var definition))
                {
                    var table = (BlockTableRecord)transaction.GetObject(definitionId, OpenMode.ForRead);
                    definition = FindPageDefinition(table, transaction);
                    definitions.Add(definitionId, definition);
                }
                if (definition == null) continue;
                hasPagination = true;
                changed |= SetPage(block, definition, page, transaction);
            }
        }
        transaction.Commit();

        if (!hasPagination) return false;
        var summary = new DatabaseSummaryInfoBuilder(database.SummaryInfo);
        var properties = summary.CustomPropertyTable;
        if (!Equals(properties[TotalProperty], total))
        {
            properties[TotalProperty] = total;
            database.SummaryInfo = summary.ToDatabaseSummaryInfo();
            changed = true;
        }
        return changed;
    }

    private static bool SetPage(BlockReference block, AttributeDefinition definition, string page, Transaction transaction)
    {
        foreach (ObjectId id in block.AttributeCollection)
        {
            if (transaction.GetObject(id, OpenMode.ForRead) is not AttributeReference attribute ||
                !string.Equals(attribute.Tag, PageTag, StringComparison.OrdinalIgnoreCase)) continue;
            if (attribute.TextString == page) return false;
            attribute.UpgradeOpen();
            attribute.TextString = page;
            return true;
        }

        block.UpgradeOpen();
        using var added = new AttributeReference();
        added.SetAttributeFromBlock(definition, block.BlockTransform);
        added.TextString = page;
        block.AttributeCollection.AppendAttribute(added);
        transaction.AddNewlyCreatedDBObject(added, true);
        return true;
    }
}
