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
| src/apercu-ecuyers | Contient le module .NET de l’aperçu d’Écuyers, chargé sur demande. |
| packaging et scripts | Déclarent la compatibilité Autodesk, construisent le paquet et contrôlent ses fichiers. |
| installer | Déploie et désinstalle le paquet sur Windows. |
| dist | Contient les fichiers générés pour distribution. |

L’installation se fait dans le dossier standard des applications Autodesk. La construction compile le ruban et l’aperçu natif en .NET. Les commandes AutoLISP restent en source. AutoCAD et Advance Steel fournissent leurs propres bibliothèques. Le paquet référence la série R26.0 et l’installateur respecte les réglages de sécurité d’AutoCAD.

## État de migration

**Première version autonome.** Crémaillère, Main courante et Écuyers font partie du paquet, avec le placement d’écuyers sous une main courante existante. La liste ci-dessous couvre les 29 boutons du ruban historique.

| Groupe | Commandes | Travail restant |
|---|---|---|
| Autonomes | Crémaillère, Main courante, Écuyers | Essai d’installation dans un profil neuf. |
| AutoLISP à reprendre | Core Prop, Enlacement, Filet en coupe, Soudure tube, Arrachement, Masque courbe, Double décalage, Espacement X/Y, Déformer bloc, Étiquette de bloc, Déplacer texte de cote, Copier texte de cote | Regrouper les scripts et exercer chaque commande depuis un paquet déplacé. |
| Modules à plusieurs fichiers | Vue raccourcie, Détail 2D, Cotes de la fenêtre | Regrouper scripts et dialogues. Détail 2D doit appeler le module d’aperçu de la version empaquetée. |
| Barreaudage et débit | Répartition, Remplir des panneaux, Repérer, Tableau de débit, Exporter le débit | Porter le code partagé et ses fichiers auxiliaires. |
| Modules compilés | Arêtes cachées sur tube, Copie découpée, Échelle axe | Intégrer les sources et vérifier le chargement natif dans une installation neuve. |
| Modules et données externes | Maille 2D, Cadres, Escalier 2D | Isoler catalogues, profils et gabarits. Vérifier les droits de redistribution et compléter les essais AutoCAD. |

« Chaîne JHR » appartient à un module ObjectARX distinct et s’ajoute aux menus natifs de cotation. Son portage nécessite le SDK Autodesk correspondant et une vérification séparée.

## Ajouter une commande

1. Garder les scripts et données qui évoluent ensemble dans un même module.
2. Déclarer l’entrée dans **src/commands.json** après vérification de ses dépendances.
3. Recompiler le paquet, vérifier ses chemins et exercer la commande sur un dessin de test.
4. Quand une fonction nécessite des données externes, définir d’où elles viennent et ce que fait la commande si elles sont absentes.

Pour une publication, choisir la licence du code JHR et valider la redistribution des catalogues, profils et blocs externes. Garder les dessins de chantier, gabarits privés et bibliothèques propriétaires hors du dépôt public.
