# Organisation de JHR Tool 2D

Le projet historique regroupe le ruban et plusieurs modules natifs, tandis que son répartiteur charge les autres commandes dans plusieurs dossiers. Certaines utilisent OneDrive, le profil de la session AutoCAD ou une autre version du ruban. Le paquet autonome réunit dans un même dossier les fichiers nécessaires aux commandes distribuées.

~~~mermaid
flowchart LR
    Source["Sources AutoLISP et .NET"] --> Build["Construction du paquet"]
    List["Liste des commandes"] --> Build
    Build --> Bundle["Paquet Autodesk JHR.Tool2D.bundle"]
    Bundle --> Installer["Installateur Windows"]
    Installer --> Host["Ruban dans AutoCAD ou Advance Steel 2027"]
~~~

| Emplacement | Rôle |
|---|---|
| src/commands.json | Déclare les boutons, les commandes clavier et les scripts du paquet. |
| src/lisp | Regroupe les sources par fonctionnalité (escalier et écuyers). Le paquet installe les scripts dans un dossier commun pour AutoCAD. |
| src/ribbon | Construit le ruban et résout les scripts dans le paquet installé. |
| src/masque-traits-caches | Contient le module .NET du masque et le recalcul des traits selon l’ordre de tracé des blocs. |
| src/insulation, src/pagination et src/apercu-ecuyers | Contiennent les modules .NET d’isolation, de pagination et d’aperçu des écuyers. |
| packaging et scripts | Déclarent la compatibilité Autodesk, construisent le paquet et contrôlent ses fichiers. |
| installer | Déploie et désinstalle le paquet sur Windows. |
| dist | Contient les fichiers générés pour distribution. |

L’installation se fait dans le dossier standard des applications Autodesk. La construction compile le ruban et l’aperçu natif en .NET. Les commandes AutoLISP restent en source. AutoCAD et Advance Steel fournissent leurs propres bibliothèques. Le paquet référence la série R26.0 et l’installateur respecte les réglages de sécurité d’AutoCAD.

Les choix d’icônes et leurs tracés sont documentés dans la [direction graphique du ruban](icones/README.md).

## État de migration

Les scripts, dialogues et modules chargés à la demande sont dans `src/runtime` et sont installés dans `Contents/Runtime`. Le ruban calcule leur emplacement à partir de sa propre DLL.

Le contrôle de construction vérifie les modules déclarés, les commandes et les chemins des scripts.

« Chaîne JHR » appartient à un module ObjectARX distinct et s’ajoute aux menus natifs de cotation. Son portage nécessite le SDK Autodesk correspondant et une vérification séparée.

## Ajouter une commande

1. Garder les scripts et données qui évoluent ensemble dans un même module.
2. Déclarer l’entrée dans **src/commands.json** après vérification de ses dépendances.
3. Recompiler le paquet, vérifier ses chemins et exercer la commande sur un dessin de test.
4. Quand une fonction nécessite des données externes, définir d’où elles viennent et ce que fait la commande si elles sont absentes.

Le code JHR utilise la [licence MIT](../LICENSE). Les dessins de chantier, gabarits privés et bibliothèques propriétaires restent hors du dépôt public.
