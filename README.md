# JHR Tool 2D

Outils de dessin 2D pour AutoCAD et Advance Steel 2027, sous Windows 64 bits.
Développé avec l’aide de Codex.

## Installation

Fermer AutoCAD et Advance Steel, puis lancer le fichier d’installation EXE. Accepter la demande administrateur Windows si elle apparaît. Après réouverture d’AutoCAD, l’onglet **JHR Tool 2D** affiche les commandes disponibles dans le paquet. La désinstallation se fait dans les applications installées de Windows.

Cette première version autonome inclut **Crémaillère**, **Main courante** et **Écuyers**. L’installation historique et la version autonome utilisent deux paquets distincts. Pour tester le ruban seul, utiliser une installation AutoCAD qui ne charge pas déjà le paquet historique.

## Construction pour les développeurs

Le poste de compilation doit disposer du SDK .NET 10 et d’AutoCAD 2027. Pour produire l’EXE, il faut aussi Inno Setup. Le poste de l’utilisateur n’a besoin ni du SDK, ni de OneDrive.

Depuis la racine du projet, exécuter sous PowerShell.

~~~powershell
.\scripts\Construire-Paquet.ps1
.\installer\Build-Installer.ps1
~~~

Le dossier **dist** contient le paquet Autodesk et l’installateur. Le script de construction accepte des chemins explicites avec **-AutoCADRoot** et **-DotNet**. Le script de vérification accepte aussi un paquet déplacé avec **-Bundle**.

[L’organisation du projet et l’inventaire de migration](docs/architecture.md)
