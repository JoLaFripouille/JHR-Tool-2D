# JHR Tool 2D

Outils de dessin 2D pour AutoCAD et Advance Steel 2027, sous Windows 64 bits.
Projet de Josselin (JHR), développé avec l’aide de Codex.

## Installation

1. Télécharger le fichier `.exe` sur la [page de la dernière version](https://github.com/JoLaFripouille/JHR-Tool-2D/releases/latest).
2. Fermer AutoCAD et Advance Steel, puis lancer l’installateur. Windows demande les droits administrateur.
3. Relancer AutoCAD ou Advance Steel et ouvrir l’onglet **JHR Tool 2D**.

Sur un poste équipé de l’ancien ruban JHR, désactiver celui-ci avant l’installation pour éviter deux onglets. La désinstallation se fait dans les applications installées de Windows.

## Outils

- **Masque traits cachés**. Dessiner le contour ou sélectionner une polyligne avec l’option **Garder** pour la conserver en trait normal. Le masque suit l’ordre de tracé, y compris dans les blocs, et conserve l’épaisseur des traits cachés. Le calque `CACHE` est utilisé par défaut. Actualiser les anciens masques avant de les inclure dans un bloc.
- **Crémaillères**. Création de développés et de volées béton avec paliers réglables.
- **Mains courantes et Jonction MC**. Tracé, écuyers et détails de jonction droite ou en angle.

La chaîne de cotation native est distribuée séparément.

## Crémaillère béton

Si une volée dynamique existante a déjà les bons nez et que seule une longueur de palier change, régler sa poignée ou sa propriété.

Pour créer ou remplacer une volée droite dans une coupe :

1. Relever le pied de la première contremarche et le nez du palier d’arrivée sur les niveaux et les droites de construction. Deux points suffisent à la commande pour tracer les marches. Relever aussi les nus de maçonnerie si les paliers doivent s’y raccorder.
2. Activer le calque de contour de la coupe de référence. Garder `CONSTRUCTION` pour les guides. Lancer `JHR_CREMAILLERE` → **Béton**, saisir les deux points, puis valider la saisie des points avec Entrée.
3. Régler le palier d’arrivée avec **Gauche** ou **Droite**. Si le palier de départ appartient à la même volée, choisir **Ajouter palier de départ** pour obtenir un seul bloc en Z. Vérifier dans l’aperçu que chaque palier atteint le nu prévu.
4. Choisir **Hachures** → **Motif** et sélectionner dans le dessin la hachure du même matériau, par exemple `AR-CONC` pour le béton. Contrôler le motif affiché dans l’aperçu, puis valider la commande complète pour créer les poignées.
5. Contrôler le calque, le motif, le sens de la volée et les poignées des paliers. Pour un remplacement, supprimer aussitôt les anciens objets identifiés, y compris le bout de dalle devenu redondant. Si le résultat est incorrect, retirer l’insertion d’essai avant de recommencer. En pilotage par la console, envoyer des saisies courtes et contrôler la fin de commande avant la suivante.

La poignée de longueur déplace le chant du palier. Si le palier est raccourci au-delà du raccord du biais sous la paillasse, ce raccord peut dépasser du chant.

## Construction pour les développeurs

Le poste de compilation doit disposer du SDK .NET 10 et d’AutoCAD 2027. Pour produire l’EXE, il faut aussi Inno Setup. Le poste de l’utilisateur n’a besoin ni du SDK, ni de OneDrive.

Depuis la racine du projet, exécuter sous PowerShell.

~~~powershell
.\scripts\Construire-Paquet.ps1
.\installer\Build-Installer.ps1
~~~

Le dossier **dist** contient le paquet Autodesk et l’installateur. Le script de construction accepte des chemins explicites avec **-AutoCADRoot** et **-DotNet**. Le script de vérification accepte aussi un paquet déplacé avec **-Bundle**.

[L’organisation du projet et l’inventaire de migration](docs/architecture.md)

## Licence

Le code JHR est sous [licence MIT](LICENSE). Conserver la mention de Josselin (JHR) et le texte de la licence dans les copies ou reprises substantielles du logiciel. Pour citer le projet, utiliser **JHR Tool 2D par Josselin (JHR)**.
