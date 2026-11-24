using System.IO;
using System.Text.Json;
using System.Text.RegularExpressions;
using System.Windows.Input;
using System.Windows.Media;
using Autodesk.AutoCAD.Runtime;
using Autodesk.Windows;
using Pen = System.Windows.Media.Pen;
using Brushes = System.Windows.Media.Brushes;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

[assembly: ExtensionApplication(typeof(Jhr.Tool2D.Ribbon2D))]

namespace Jhr.Tool2D;

public sealed class Ribbon2D : IExtensionApplication
{
    // Installations de test et développement historique peuvent coexister.
    public const string TabId = "JHR_TOOL_2D_PORTABLE";
    private static readonly string Contents =
        Path.GetFullPath(Path.Combine(Path.GetDirectoryName(typeof(Ribbon2D).Assembly.Location)!, ".."));
    private RibbonControl? attachedRibbon;
    private RibbonTab? attachedTab;

    public void Initialize() => App.Idle += OnIdle;

    public void Terminate()
    {
        App.Idle -= OnIdle;
        if (attachedTab is not null) attachedRibbon?.Tabs.Remove(attachedTab);
    }

    private void OnIdle(object? sender, EventArgs args)
    {
        var ribbon = ComponentManager.Ribbon;
        if (ribbon is null ||
            (ReferenceEquals(ribbon, attachedRibbon) && attachedTab is not null && ribbon.Tabs.Contains(attachedTab)))
            return;

        try
        {
            var tab = CreateTab(Contents);
            ribbon.Tabs.Add(tab);
            attachedRibbon = ribbon;
            attachedTab = tab;
        }
        catch (System.Exception ex)
        {
            App.Idle -= OnIdle;
            App.DocumentManager.MdiActiveDocument?.Editor.WriteMessage(
                "\nJHR Tool 2D : le ruban n’a pas pu charger ses commandes. " + ex.Message);
        }
    }

    internal static RibbonTab CreateTab(string contents)
    {
        var commands = JsonSerializer.Deserialize<List<RibbonCommand>>(
            File.ReadAllText(Path.Combine(contents, "commands.json")), JsonSerializerOptions.Web)
            ?? throw new InvalidDataException("Liste des commandes absente.");
        var tab = new RibbonTab { Id = TabId, Title = "JHR Tool 2D" };
        var panel = new RibbonPanelSource { Id = "JHR_TOOL_2D_DRAWING", Title = "Dessin 2D" };
        foreach (var command in commands.Where(command => !string.IsNullOrWhiteSpace(command.Label)))
        {
            if (!Regex.IsMatch(command.Command, "^[A-Z][A-Z0-9_]*$") ||
                !Regex.IsMatch(command.File, "^[A-Za-z0-9_]+[.]lsp$"))
                throw new InvalidDataException("Une commande a un nom ou un nom de fichier invalide.");
            var file = Path.Combine(contents, "Lisp", command.File);
            if (!File.Exists(file)) throw new FileNotFoundException(command.File);
            var icon = CreateIcon(command.Icon);
            panel.Items.Add(new RibbonButton
            {
                Id = $"JHR_TOOL_2D_{command.Command}", Text = command.Label, ToolTip = command.Description,
                ShowText = true, ShowImage = true, Image = icon, LargeImage = icon,
                Size = RibbonItemSize.Large, Orientation = System.Windows.Controls.Orientation.Vertical,
                CommandHandler = new RunCommand(command.Command, file)
            });
        }
        tab.Panels.Add(new RibbonPanel { Source = panel });
        return tab;
    }

    private static ImageSource CreateIcon(string? icon)
    {
        var path = icon switch
        {
            "stairs" => "M4,28 L4,22 L12,22 L12,16 L20,16 L20,10 L28,10 L28,4",
            "handrail" => "M2,22 L8,22 L23,9 L30,9 M8,22 L8,29 M23,9 L23,24",
            _ => "M15,8 L18,8 L18,22 L15,22 Z M25,16 A9,9 0 1 1 7,16 A9,9 0 1 1 25,16"
        };
        var drawing = new GeometryDrawing(null, new Pen(Brushes.Goldenrod, 2), Geometry.Parse(path));
        drawing.Freeze();
        var image = new DrawingImage(drawing);
        image.Freeze();
        return image;
    }

    private sealed record RibbonCommand(string? Label, string Command, string File, string? Description, string? Icon);

    private sealed class RunCommand(string command, string file) : ICommand
    {
        public event EventHandler? CanExecuteChanged
        {
            add => CommandManager.RequerySuggested += value;
            remove => CommandManager.RequerySuggested -= value;
        }

        public bool CanExecute(object? parameter)
        {
            try
            {
                return App.DocumentManager.MdiActiveDocument is not null &&
                       Convert.ToInt32(App.GetSystemVariable("CMDACTIVE")) == 0;
            }
            catch { return false; }
        }

        public void Execute(object? parameter)
        {
            if (!CanExecute(parameter)) return;
            var path = file.Replace('\\', '/');
            App.DocumentManager.MdiActiveDocument?.SendStringToExecute(
                $"(progn (load \"{path}\") (c:{command}))\n", true, false, true);
        }
    }
}
