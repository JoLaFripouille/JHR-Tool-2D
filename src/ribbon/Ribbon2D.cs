using System.IO;
using System.Windows.Input;
using Autodesk.AutoCAD.Runtime;
using Autodesk.AutoCAD.DatabaseServices;
using Autodesk.Windows;
using Jhr.Tool2D.Graphics;
using Jhr.Tool2D.Ribbon;
using App = Autodesk.AutoCAD.ApplicationServices.Application;

[assembly: ExtensionApplication(typeof(Jhr.Tool2D.Ribbon2D))]
[assembly: CommandClass(typeof(Jhr.Tool2D.Ribbon2D))]

namespace Jhr.Tool2D;

public sealed class Ribbon2D : IExtensionApplication
{
    public const string TabId = "JHR_TOOL_2D_PORTABLE";
    public const string TabTitle = "JHR Tool 2D";
    private static readonly string RuntimeDirectory =
        Path.GetFullPath(Path.Combine(Path.GetDirectoryName(typeof(Ribbon2D).Assembly.Location)!, "..", "Runtime"));
    private static readonly string RuntimeRoot = RuntimeDirectory.Replace('\\', '/') + "/";
    private static readonly string RuntimeDispatcher = RuntimeRoot + "tools.lsp";
    private readonly CurrentLayerIndicator currentLayer = new();
    private RibbonControl? attachedRibbon;
    private RibbonTab? attachedTab;
    private bool ownsTab;
    private static bool chainCommandLoaded;
    private static readonly List<(RibbonSplitButton Menu, RibbonButton Button)> chainEntries = [];

    public void Initialize()
    {
        currentLayer.Subscribe();
        App.Idle += OnIdle;
    }

    public void Terminate()
    {
        App.Idle -= OnIdle;
        currentLayer.Dispose();
        if (ownsTab && attachedRibbon != null && attachedTab != null)
            attachedRibbon.Tabs.Remove(attachedTab);
        foreach (var entry in chainEntries) entry.Menu.Items.Remove(entry.Button);
        chainEntries.Clear();
    }

    private void OnIdle(object? sender, EventArgs args)
    {
        currentLayer.Update();
        var ribbon = ComponentManager.Ribbon;
        if (ribbon == null || (ReferenceEquals(ribbon, attachedRibbon) &&
            attachedTab != null && ribbon.Tabs.Contains(attachedTab))) return;
        try
        {
            var existingTab = ribbon.Tabs.FirstOrDefault(t => t.Id == TabId);
            var tab = existingTab ?? CreateTab();
            if (existingTab != null) RefreshTab(tab, CreateTab());
            currentLayer.Attach(tab);
            if (existingTab == null) ribbon.Tabs.Add(tab);
            attachedTab = tab;
            ownsTab = existingTab == null;
            attachedRibbon = ribbon;
            if (chainCommandLoaded) AttachDimensionMenus(ribbon);
        }
        catch (System.Exception ex)
        {
            // Do not fail the idle loop repeatedly or cancel a user's drawing command.
            App.Idle -= OnIdle;
            App.DocumentManager.MdiActiveDocument?.Editor.WriteMessage("\nRuban JHR 2D : " + ex.Message);
        }
    }

    internal static void RefreshTab(RibbonTab attached, RibbonTab desired)
    {
        for (var index = 0; index < desired.Panels.Count; index++)
        {
            var panel = desired.Panels[index];
            var current = attached.Panels.FirstOrDefault(candidate => candidate.Source.Id == panel.Source.Id);
            if (current == null)
            {
                current = new RibbonPanel
                {
                    Source = new RibbonPanelSource { Id = panel.Source.Id, Title = panel.Source.Title }
                };
                attached.Panels.Insert(Math.Min(index, attached.Panels.Count), current);
            }

            foreach (var item in panel.Source.Items.OfType<RibbonButton>().ToArray())
            {
                var existing = current.Source.Items.OfType<RibbonButton>()
                    .FirstOrDefault(candidate => candidate.Id == item.Id);
                if (panel.Source.Id is "JHR_2D_MESH" or "JHR_2D_LAYOUT")
                {
                    var previous = attached.Panels.FirstOrDefault(candidate => candidate.Source.Id == "JHR_2D_DRAWING");
                    var moved = previous?.Source.Items.OfType<RibbonButton>()
                        .FirstOrDefault(candidate => candidate.Id == item.Id);
                    if (moved != null)
                    {
                        previous!.Source.Items.Remove(moved);
                        if (existing == null)
                        {
                            current.Source.Items.Add(moved);
                            existing = moved;
                        }
                    }
                }
                if (existing == null)
                {
                    panel.Source.Items.Remove(item);
                    current.Source.Items.Add(item);
                    continue;
                }

                existing.Image = item.Image;
                existing.LargeImage = item.LargeImage;
                if (item.Id == "JHR_2D_COTEARRACHEMENT") existing.Text = item.Text;
                if (item.Id is "JHR_2D_COTEARRACHEMENT" or "JHR_2D_ARETESCACHEESTUBE")
                    existing.ToolTip = item.ToolTip;
                if (item.Id is "JHR_2D_ARETESCACHEESTUBE" or "JHR_2D_ECHELLEAXE")
                    existing.CommandHandler = item.CommandHandler;
            }
        }
    }

    // Called only after the dimension module's native command is registered.
    // Loading this ribbon alone deliberately creates no unfinished dimension button.
    [LispFunction("JHR2D_ENABLE_DIMCHAIN_NATIVE")]
    public static ResultBuffer EnableDimensionChain(ResultBuffer? arguments)
    {
        chainCommandLoaded = true;
        var count = ComponentManager.Ribbon is RibbonControl ribbon ? AttachDimensionMenus(ribbon) : 0;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, count));
    }

    private static IEnumerable<RibbonItem> Descendants(IEnumerable<RibbonItem> items)
    {
        foreach (var item in items)
        {
            yield return item;
            IEnumerable<RibbonItem> children = item switch
            {
                RibbonRowPanel row => row.Items,
                RibbonSplitButton split => split.Items,
                RibbonMenuButton menu => menu.Items,
                _ => Array.Empty<RibbonItem>()
            };
            foreach (var child in Descendants(children)) yield return child;
        }
    }

    private static int AttachDimensionMenus(RibbonControl ribbon)
    {
        var menus = ribbon.Tabs.SelectMany(t => t.Panels)
            .SelectMany(p => Descendants(p.Source.Items))
            .OfType<RibbonSplitButton>().Where(menu =>
                menu.Id?.EndsWith("RBN_201_5707A", StringComparison.Ordinal) == true ||
                menu.Id?.EndsWith("ID_RBN_SPLITBTN_DIMENSION", StringComparison.Ordinal) == true)
            .Distinct().ToList();
        foreach (var menu in menus)
        {
            if (menu.Items.OfType<RibbonButton>().FirstOrDefault(item => item.Id == "JHR_DIMCHAIN_NATIVE_MENU") is { } existing)
            {
                existing.Image = RibbonIcons.Get("CHAINECOTES", 16);
                existing.LargeImage = RibbonIcons.Get("CHAINECOTES", 32);
                continue;
            }
            var button = new RibbonButton
            {
                Id = "JHR_DIMCHAIN_NATIVE_MENU", Text = "Chaîne JHR",
                ToolTip = "Créer une chaîne de cotes JHR associatives.",
                ShowText = true, ShowImage = true,
                Image = RibbonIcons.Get("CHAINECOTES", 16), LargeImage = RibbonIcons.Get("CHAINECOTES", 32),
                CommandParameter = "JHR_COTES", CommandHandler = new DimensionCommand()
            };
            menu.Items.Add(button);
            chainEntries.Add((menu, button));
        }
        return menus.Count;
    }

    private sealed class DimensionCommand : ICommand
    {
        public event EventHandler? CanExecuteChanged
        {
            add => CommandManager.RequerySuggested += value;
            remove => CommandManager.RequerySuggested -= value;
        }
        public bool CanExecute(object? parameter)
        {
            try { return chainCommandLoaded && App.DocumentManager.MdiActiveDocument != null &&
                Convert.ToInt32(App.GetSystemVariable("CMDACTIVE")) == 0; }
            catch { return false; }
        }
        public void Execute(object? parameter)
        {
            if (CanExecute(parameter))
                App.DocumentManager.MdiActiveDocument?.SendStringToExecute("_JHR_COTES ", true, false, true);
        }
    }

    internal static RibbonTab CreateTab()
    {
        var tab = new RibbonTab { Id = TabId, Title = TabTitle };
        AddPanel(tab, "JHR_2D_DRAWING", "Dessin 2D",
            ("COREPROP", "Core\nProp", "Copier les paramètres dynamiques du bloc modèle vers les blocs de même nom."),
            ("SOUDURETUBE", "Soudure\ntube", "Représenter une soudure d’angle tube–platine vue de côté, avec écailles projetées et masquage optionnel."),
            ("ARETESCACHEESTUBE", "Arêtes cachées\nsur tube", "Cliquer dans le tube et saisir l’épaisseur pour tracer les deux arêtes sur le calque CACHE."),
            ("ISOLANT", "Isolant", "Cliquer dans une bande fermée pour y tracer les replis de l’isolant."),
            ("CADRE", "Cadres", "Créer un cadre avec remplissage et coupes horizontales ou verticales."),
            ("COPIEDECOUPEE", "Copie\ndécoupée", "Copier l'intérieur d'un contour et découper les courbes et les blocs qui le traversent."),
            ("ESCALIER", "Escalier\n2D", "Ouvrir l'escalier compilé avec les réglages du dessin."),
            ("CREMAILLERE", "Crémaillère", "Tracer le profil des marches en deux points."),
            ("MAINCOURANTE", "Main\ncourante", "Tracer des mains courantes en élévation à partir des nez de marche."),
            ("JONCTIONMC", "Jonction\nMC", "Représenter la jonction de deux mains courantes en isométrie, de dessus ou de dessous."),
            ("ECUILLERS", "Écuyers", "Répartir les écuyers avec l'aperçu natif et le choix du côté."));
        AddPanel(tab, "JHR_2D_MESH", "Représentation maillage",
            ("ENLACEMENT", "Enlacement", "Représenter les demi-spires autour d’un profil : longueur, espacement, diamètre du câble et masque."),
            ("FILETCOUPE", "Filet en\ncoupe", "Créer un filet entre deux ronds : pas fixe des raccords et boucles d’extrémité en miroir."),
            ("MAILLE", "Maille\n2D", "Créer un remplissage 2D : filet, maille carrée, métal déployé ou tôle perforée."));
        AddPanel(tab, "JHR_2D_LAYOUT", "Mise en plan",
            ("COTESFENETRE", "Cotes de la\nfenêtre", "Afficher les calques de cotes de la bonne échelle dans la fenêtre sélectionnée."),
            ("ECHELLESCARTOUCHE", "Échelles du\ncartouche", "Reporter automatiquement les échelles des fenêtres de la présentation dans son cartouche."),
            ("VUE_ARRACHEE", "Vue\nraccourcie", "Assembler plusieurs zones dans une presentation, a l'echelle, avec des arrachements."),
            ("DETAIL", "Détail\n2D", "Créer un détail rond 2D avec l'outil JHR existant."),
            ("REPERECOUPE", "Repère de\ncoupe", "Choisir une échelle, tracer la coupe et cliquer du côté des flèches. Le repère s’incrémente automatiquement."));
        AddPanel(tab, "JHR_2D_BARS", "Barreaudage",
            ("BARREAUDAGE", "Répartition", "Répartir les barreaux le long d'une polyligne."),
            ("PANNEAUX", "Remplir des\npanneaux", "Remplir les panneaux par clics successifs."));
        AddPanel(tab, "JHR_2D_CUTLIST", "Repères et débit",
            ("REPERER", "Repérer", "Attribuer ou réutiliser les repères des barreaux du dessin."),
            ("TABLEAU", "Tableau\nde débit", "Placer ou actualiser le tableau AutoCAD des barreaux."),
            ("CSV", "Exporter\nle débit", "Exporter la liste des barreaux au format CSV."));
        AddPanel(tab, "JHR_2D_PRACTICAL", "Outils pratiques",
            ("ARRACHEMENT", "Arrachement", "Transformer le segment droit choisi en zigzag sans modifier le reste du contour."),
            ("MASQUECOURBE", "Masque\ncourbe", "Créer un masque suivant un contour courbe fermé, en conservant sa source."),
            ("DDC", "Double\ndécalage", "Décaler de part et d'autre d'un contour avec l'outil JHR existant."),
            ("ESPACEXY", "Espacement\nX / Y", "Ajouter ou égaliser les espaces entre objets suivant X ou Y."),
            ("ECHELLEAXE", "Échelle\naxe", "Déformer suivant X, Y ou Z : base, référence et arrivée, avec aperçu dynamique."),
            ("DEFORMERBLOC", "Déformer\nbloc", "Adapter le bloc et sa visibilité active à une polyligne fermée à quatre côtés."),
            ("LBLOC", "Étiquette\nde bloc", "Placer un repère avec le nom réel du bloc sélectionné."),
            ("COTEARRACHEMENT", "Déplacer texte\nde cote", "Positionner le texte à une distance donnée du départ de la cote."),
            ("COPIETEXTECOTE", "Copier texte\nde cote", "Recopier le texte personnalisé en gardant la mesure de chaque cote."));
        return tab;
    }

    private static void AddPanel(RibbonTab tab, string id, string title,
        params (string Key, string Label, string Tip)[] entries)
    {
        var source = new RibbonPanelSource { Id = id, Title = title };
        foreach (var entry in entries)
        {
            source.Items.Add(new RibbonButton
            {
                Id = "JHR_2D_" + entry.Key, Text = entry.Label,
                ToolTip = entry.Tip, ShowText = true, ShowImage = true,
                Size = RibbonItemSize.Large,
                Orientation = System.Windows.Controls.Orientation.Vertical,
                Image = RibbonIcons.Get(entry.Key, 16), LargeImage = RibbonIcons.Get(entry.Key, 32),
                CommandParameter = entry.Key, CommandHandler = new ToolCommand(entry.Key)
            });
        }
        tab.Panels.Add(new RibbonPanel { Source = source });
    }

    private sealed class ToolCommand(string key) : ICommand
    {
        public event EventHandler? CanExecuteChanged
        {
            add => CommandManager.RequerySuggested += value;
            remove => CommandManager.RequerySuggested -= value;
        }
        public bool CanExecute(object? parameter)
        {
            try { return App.DocumentManager.MdiActiveDocument != null &&
                Convert.ToInt32(App.GetSystemVariable("CMDACTIVE")) == 0; }
            catch { return false; }
        }
        public void Execute(object? parameter)
        {
            if (!CanExecute(parameter)) return;
            var doc = App.DocumentManager.MdiActiveDocument;
            if (doc == null) return;
            if (key == "ECHELLESCARTOUCHE")
            {
                doc.SendStringToExecute("_" + TitleBlockScales.CommandName + " ", true, false, true);
                return;
            }
            if (key == "REPERECOUPE")
            {
                doc.SendStringToExecute("_JHR_REPERE_COUPE ", true, false, true);
                return;
            }
            if (key == "ECHELLEAXE")
            {
                doc.SendStringToExecute("_JHR_ECHELLE_AXE ", true, false, true);
                return;
            }
            if (key == "ARETESCACHEESTUBE")
            {
                doc.SendStringToExecute("_JHR_ARETES_CACHEES_TUBE_CALQUE ", true, false, true);
                return;
            }
            if (key == "ISOLANT")
            {
                doc.SendStringToExecute("_JHR_ISOLANT ", true, false, true);
                return;
            }
            if (key == "JONCTIONMC")
            {
                doc.SendStringToExecute("_JHR_JONCTION_MC ", true, false, true);
                return;
            }
            if (!File.Exists(RuntimeDispatcher))
            {
                doc.Editor.WriteMessage("\nJHR Tool 2D : le script tools.lsp est absent du paquet.");
                return;
            }
            // Queue in document command context and preserve any command already in progress.
            doc.SendStringToExecute(
                $"(progn (setq *jhr2d-runtime-root* \"{RuntimeRoot}\") " +
                $"(load \"{RuntimeDispatcher}\") (jhr2d:run \"{key}\"))\n", true, false, true);
        }
    }

    [LispFunction("JHR2D_MAINCOURANTE_PRESENT")]
    public static ResultBuffer MainCourantePresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var present = tab?.Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .Any(b => b.Id == "JHR_2D_MAINCOURANTE" && b.LargeImage != null) == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_CREMAILLERE_PRESENT")]
    public static ResultBuffer CremaillerePresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var present = tab?.Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .Any(b => b.Id == "JHR_2D_CREMAILLERE" && b.LargeImage != null) == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_ENLACEMENT_PRESENT")]
    public static ResultBuffer EnlacementPresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var present = tab?.Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .Any(b => b.Id == "JHR_2D_ENLACEMENT" && b.LargeImage != null) == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_COREPROP_PRESENTE")]
    public static ResultBuffer CorePropPresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var button = tab?.Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_COREPROP");
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32,
            button?.CommandParameter as string == "COREPROP" && button.LargeImage != null ? 1 : 0));
    }

    [LispFunction("JHR2D_ECUYER_ICONE")]
    public static ResultBuffer EcuyerIconPresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var button = tab?.Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_ECUILLERS");
        var present = ReferenceEquals(button?.LargeImage, RibbonIcons.Get("ECUILLERS", 32));
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_MAILLE_PRESENTE")]
    public static ResultBuffer MaillePresent(ResultBuffer? arguments)
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var present = tab?.Panels.SelectMany(p => p.Source.Items)
            .Any(item => item.Id == "JHR_2D_MAILLE") == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_DEFORMER_PRESENT")]
    public static ResultBuffer DeformerPresent(ResultBuffer? arguments)
    {
        var panel = ComponentManager.Ribbon?.Tabs.FirstOrDefault(tab => tab.Id == TabId)?
            .Panels.FirstOrDefault(p => p.Source.Id == "JHR_2D_PRACTICAL");
        var present = panel?.Source.Items.OfType<RibbonButton>().Any(button =>
            button.Id == "JHR_2D_DEFORMERBLOC" && button.CommandHandler != null) == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_CADRE_PRESENT")]
    public static ResultBuffer CadrePresent(ResultBuffer? arguments)
    {
        var button = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_CADRE");
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32,
            button?.CommandParameter as string == "CADRE" && button.LargeImage != null ? 1 : 0));
    }

    [LispFunction("JHR2D_FILETCOUPE_PRESENT")]
    public static ResultBuffer FiletCoupePresent(ResultBuffer? arguments)
    {
        var button = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_FILETCOUPE");
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32,
            button?.CommandParameter as string == "FILETCOUPE" && button.LargeImage != null ? 1 : 0));
    }

    [LispFunction("JHR2D_SOUDURETUBE_PRESENT")]
    public static ResultBuffer SoudureTubePresent(ResultBuffer? arguments)
    {
        var button = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.SelectMany(p => p.Source.Items).OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_SOUDURETUBE");
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32,
            button?.CommandParameter as string == "SOUDURETUBE" && button.LargeImage != null ? 1 : 0));
    }

    [LispFunction("JHR2D_COPIE_DECOUPEE_PRESENTE")]
    public static ResultBuffer CopyCropPresent(ResultBuffer? arguments)
    {
        var panel = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.FirstOrDefault(p => p.Source.Id == "JHR_2D_DRAWING");
        bool present = panel?.Source.Items.OfType<RibbonButton>().Any(b =>
            b.Id == "JHR_2D_COPIEDECOUPEE" && b.CommandHandler != null && b.LargeImage != null) == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, present ? 1 : 0));
    }

    [LispFunction("JHR2D_COTES_FENETRE_PRESENT")]
    public static ResultBuffer ViewportDimensionsPresent(ResultBuffer? arguments)
    {
        var panel = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.FirstOrDefault(p => p.Source.Id == "JHR_2D_LAYOUT");
        var button = panel?.Source.Items.OfType<RibbonButton>()
            .FirstOrDefault(b => b.Id == "JHR_2D_COTESFENETRE");
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32,
            button?.CommandHandler != null && button.LargeImage != null ? 1 : 0));
    }

    [LispFunction("JHR2D_COPIE_TEXTE_COTE_PRESENT")]
    public static ResultBuffer CopyDimensionTextPresent(ResultBuffer? arguments)
    {
        var panel = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId)?
            .Panels.FirstOrDefault(p => p.Source.Id == "JHR_2D_PRACTICAL");
        var buttons = panel?.Source.Items.OfType<RibbonButton>();
        bool copy = buttons?.Any(b => b.Id == "JHR_2D_COPIETEXTECOTE" &&
            b.CommandHandler != null && b.LargeImage != null) == true;
        bool move = buttons?.Any(b => b.Id == "JHR_2D_COTEARRACHEMENT" &&
            b.Text == "Déplacer texte\nde cote") == true;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, (copy ? 1 : 0) + (move ? 2 : 0)));
    }

    [LispFunction("JHR2D_ICONE_TRAIT_DE_PLAN_NOMBRE")]
    public static ResultBuffer CountTraitDePlanIcons(ResultBuffer? arguments)
    {
        var count = ComponentManager.Ribbon?.Tabs.FirstOrDefault(tab => tab.Id == TabId)?
            .Panels.SelectMany(panel => panel.Source.Items).OfType<RibbonButton>()
            .Count(button => button.CommandParameter is string key &&
                RibbonIcons.IsLargeImage(key, button.LargeImage)) ?? 0;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, count));
    }

    [LispFunction("JHR2D_MISE_EN_PLAN_NOMBRE")]
    public static ResultBuffer CountLayoutButtons(ResultBuffer? arguments)
    {
        var panel = ComponentManager.Ribbon?.Tabs.FirstOrDefault(tab => tab.Id == TabId)?
            .Panels.FirstOrDefault(group => group.Source.Id == "JHR_2D_LAYOUT");
        var count = panel?.Source.Items.OfType<RibbonButton>()
            .Count(button => button.CommandHandler != null && button.CommandParameter is "COTESFENETRE" or "ECHELLESCARTOUCHE" or "VUE_ARRACHEE" or "DETAIL" or "REPERECOUPE") ?? 0;
        return new ResultBuffer(new TypedValue((int)LispDataType.Int32, count));
    }

    [CommandMethod("JHR2D_RUBAN_ETAT", CommandFlags.Modal)]
    public static void Status()
    {
        var tab = ComponentManager.Ribbon?.Tabs.FirstOrDefault(t => t.Id == TabId);
        var buttons = tab?.Panels.Sum(p => p.Source.Items.OfType<RibbonButton>().Count()) ?? 0;
        App.DocumentManager.MdiActiveDocument?.Editor.WriteMessage(tab == null
            ? "\nJHR Tool 2D : ruban non disponible."
            : $"\n{tab.Title} : {tab.Panels.Count} panneaux, {buttons} boutons. Chaîne JHR dans " +
              $"{chainEntries.Count(e => e.Menu.Items.Contains(e.Button))} menus natifs.");
    }
}
