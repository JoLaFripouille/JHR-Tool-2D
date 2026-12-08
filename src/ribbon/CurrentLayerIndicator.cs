using Autodesk.AutoCAD.ApplicationServices;
using Autodesk.Windows;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

namespace Jhr.Tool2D.Ribbon;

internal sealed class CurrentLayerIndicator : IDisposable
{
    private const string PanelId = "JHR_2D_CURRENT_LAYER";
    private RibbonLabel? label;
    private bool refreshNeeded;

    public void Subscribe()
    {
        App.SystemVariableChanged += OnSystemVariableChanged;
        App.DocumentManager.DocumentBecameCurrent += OnDocumentChanged;
        App.DocumentManager.DocumentDestroyed += OnDocumentDestroyed;
    }

    public void Dispose()
    {
        App.SystemVariableChanged -= OnSystemVariableChanged;
        App.DocumentManager.DocumentBecameCurrent -= OnDocumentChanged;
        App.DocumentManager.DocumentDestroyed -= OnDocumentDestroyed;
        label = null;
    }

    public void Attach(RibbonTab tab)
    {
        var panel = tab.Panels.FirstOrDefault(item => item.Source.Id == PanelId);
        if (panel == null)
        {
            var source = new RibbonPanelSource { Id = PanelId, Title = "Calque courant" };
            source.Items.Add(new RibbonLabel { Text = "—", ShowText = true });
            panel = new RibbonPanel { Source = source };
            tab.Panels.Insert(0, panel);
        }

        label = panel.Source.Items.OfType<RibbonLabel>().First();
        refreshNeeded = true;
        Update();
    }

    public void Update()
    {
        if (label == null || !refreshNeeded) return;

        try
        {
            var name = App.DocumentManager.MdiActiveDocument == null
                ? "—"
                : App.GetSystemVariable("CLAYER") as string ?? "—";
            if (label.Text != name) label.Text = name;
            refreshNeeded = false;
        }
        catch (Autodesk.AutoCAD.Runtime.Exception)
        {
            // AutoCAD may still be activating the drawing. Try at the next idle event.
        }
    }

    private void OnSystemVariableChanged(object sender, Autodesk.AutoCAD.ApplicationServices.SystemVariableChangedEventArgs args)
    {
        if (string.Equals(args.Name, "CLAYER", StringComparison.OrdinalIgnoreCase)) refreshNeeded = true;
    }

    private void OnDocumentChanged(object sender, DocumentCollectionEventArgs args) => refreshNeeded = true;

    private void OnDocumentDestroyed(object sender, DocumentDestroyedEventArgs args) => refreshNeeded = true;
}
