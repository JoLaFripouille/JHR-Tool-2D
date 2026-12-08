# Direction graphique des icônes JHR Tool 2D

## Style retenu · Trait de plan

La piste A sert de référence pour les prochaines icônes du ruban. Les contours sont en blanc froid et le cyan désigne l’action ou son résultat. Le [dessin de référence AutoCAD](reference-trait-de-plan.dxf) reprend les mêmes tracés et les mêmes couleurs par calque que la [planche des sept icônes validée le 25 novembre 2026](trait-de-plan.png).

[Voir les 29 icônes intégrées au ruban](ruban-complet.png). Le panneau **Représentation maillage** regroupe **Enlacement**, **Filet en coupe** et **Maille 2D**. **Mise en plan** regroupe **Cotes de la fenêtre**, **Vue raccourcie** et **Détail 2D**. **Répartition** montre des sections rondes, leurs axes et la cote d’entraxe.

Le [catalogue graphique compilé dans les deux rubans](../../src/icones/trait-de-plan.json) réutilise les sept tracés validés et contient le reste des commandes.

[Voir le comparatif initial](planche.png)

| Piste | Traitement |
|---|---|
| A · Trait de plan | Tracé blanc froid et cyan. Contours fins et fond transparent. Le cyan indique le résultat ou la zone d’action. |
| B · Silhouettes | Aplats lilas, formes plus compactes et détails découpés dans la silhouette. |
| C · Repères d’atelier | Contours ivoire et repères cuivre inspirés des tracés de montage, des coupes et des cordons. |

## Géométrie et tailles

- Dessiner sur une grille de 32 × 32 avec un fond transparent. Contrôler les formes à 32 px et 16 px, sur le fond du ruban.
- Dans **Remplir des panneaux**, le contour du bas suit celui du haut avec un décalage vertical constant. Le retour est horizontal des deux côtés et les barreaux sont verticaux et régulièrement espacés.
- Dans **Vue raccourcie**, les deux bords sont interrompus par deux traits de rupture parallèles.
- Dans **Arêtes cachées sur tube**, les pointillés suivent les parois longitudinales.

La planche compare des maquettes, y compris des exemples pour Soudure tube, Filet en coupe, Maille 2D et Détail 2D. Les 21 tracés sont disponibles dans le [fichier des variantes](variantes.json).
