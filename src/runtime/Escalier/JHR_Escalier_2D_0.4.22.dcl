e2dnum : edit_box { edit_width = 10; width = 38; fixed_width = true; }
jhr_esc2d_side : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22";
 : row {
  : button { label = "Cote / calculs (actif)"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Geometrie - millimetres";
    : e2dnum { label = "Hauteur a gravir H"; key = "H"; }
    : text { label = "Encombrement a partir du premier nez de marche"; }
    : e2dnum { label = "Longueur horizontale L"; key = "L"; }
    : e2dnum { label = "Giron modifiable"; key = "G"; }
    : e2dnum { label = "Recouvrement des marches"; key = "R"; }
    : e2dnum { label = "Jeu arriere derniere (sans paliere)"; key = "reargap"; }
    : toggle { label = "Marche paliere a l'arrivee"; key = "landing"; }
    : text { label = "Arrivee : nez de paliere ou nez de dalle"; }
    : e2dnum { label = "Profondeur paliere P (au-dela de L)"; key = "P"; }
    : e2dnum { label = "Epaisseur graphique (bloc neuf)"; key = "thick"; }
   }
   : boxed_column { label = "Controle dimensionnel";
    : toggle { label = "ERP neuf - article 7-1 (h / g seulement)"; key = "erp"; }
    : e2dnum { label = "Hauteur maximale"; key = "hm"; }
    : e2dnum { label = "Giron minimal"; key = "gm"; }
   }
   : boxed_column { label = "Confort - valeurs utilisateur";
    : toggle { label = "Exiger la plage Blondel ci-dessous"; key = "strict"; }
    : e2dnum { label = "Blondel minimum (2h + g)"; key = "bm"; }
    : e2dnum { label = "Blondel maximum"; key = "bx"; }
    : e2dnum { label = "Blondel cible"; key = "bt"; }
    : e2dnum { label = "Pente minimale (optionnelle, deg)"; key = "am"; }
    : e2dnum { label = "Pente maximale (optionnelle, deg)"; key = "ax"; }
   }
   : boxed_column { label = "Bloc de marche";
    : toggle { label = "Marche vue de cote en cache"; key = "tread_symbol_side_enabled"; }
    : button { label = "Choisir le bloc marche de cote"; key = "pick_tread_side"; }
    : toggle { label = "Derniere marche / paliere vue de cote"; key = "tread_symbol_last_side_enabled"; }
    : button { label = "Choisir le bloc derniere de cote"; key = "pick_tread_last_side"; }
   }
  }
  : column {
   : boxed_column { label = "Apercu de repartition - aucun objet cree";
    : image { key = "preview"; width = 72; height = 19; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats du calcul - mise a jour automatique";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
   : boxed_column { label = "Limon - esquisse de cote";
    : toggle { label = "Tracer les deux bords du limon"; key = "limon"; }
    : e2dnum { label = "Decalage du limon (+ vers le haut)"; key = "gap"; }
    : edit_box { label = "Section proposee, modifiable"; key = "section"; edit_width = 18; }
    : popup_list { label = "Catalogue ArcelorMittal"; key = "catalogue"; width = 40; }
    : e2dnum { label = "Hauteur de section (catalogue)"; key = "sd"; }
    : popup_list { label = "Depart au sol"; key = "basemode"; width = 40; }
    : e2dnum { label = "Recul premier nez / pied (+ vers arriere)"; key = "startsetback"; }
    : popup_list { label = "Terminaison arrivee"; key = "endmode"; width = 40; }
    : popup_list { label = "Niveau du retour"; key = "endlevel"; width = 40; }
    : toggle { label = "Retour lie automatiquement a la paliere"; key = "returnauto"; }
    : e2dnum { label = "Longueur retour (mini profondeur paliere)"; key = "returnlen"; }
    : e2dnum { label = "Fermeture haute : tole epaisseur"; key = "capthick"; }
    : row {
     : popup_list { label = "Platine basse"; key = "baseplate"; width = 42; }
     : edit_box { label = "Epaisseur"; key = "fixthick"; edit_width = 8; }
    }
    : row {
     : popup_list { label = "Platine haute"; key = "headplate"; width = 42; }
     : edit_box { label = "Epaisseur"; key = "headthick"; edit_width = 8; }
    }
    : text { label = "Section non calculee : charges, appuis et largeur non renseignes."; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : text { label = "Vue 2D : largeur, mains courantes et autres exigences ERP ne sont pas verifies."; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer la vue de cote"; key = "accept"; is_default = true; width = 32; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}

jhr_esc2d_top : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur (actif)"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Vue de dessus - millimetres";
    : e2dnum { label = "Angle A a l'arrivee (rive haute)"; key = "angleA"; }
    : e2dnum { label = "Angle B a l'arrivee (rive basse)"; key = "angleB"; }
    : e2dnum { label = "Longueur marche a l'arrivee"; key = "width"; }
    : e2dnum { label = "Largeur totale a l'arrivee"; key = "overall"; }
    : e2dnum { label = "Longueur marche au depart"; key = "width_start"; }
    : e2dnum { label = "Largeur totale au depart"; key = "overall_start"; }
    : e2dnum { label = "Largeur limon (catalogue)"; key = "b"; }
    : toggle { label = "Numeroter les marches (depart = 1)"; key = "top_tread_numbers"; }
    : e2dnum { label = "Hauteur texte Arial (mm)"; key = "top_number_height"; }
    : toggle { label = "Ligne de foulee et fleche de montee"; key = "top_walking_line"; }
    : text { label = "La derniere largeur saisie reste fixe ; angles conserves."; }
    : text { label = "A = B = 90 degres : limons paralleles."; }
    : text { label = "Hauteur et repartition : onglet Cote / calculs."; }
   }
   spacer;
  }
  : column {
   : boxed_column { label = "Apercu de dessus - aucun objet cree";
    : image { key = "preview"; width = 72; height = 19; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats du calcul - mise a jour automatique";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : text { label = "Vue 2D : largeur, mains courantes et autres exigences ERP ne sont pas verifies."; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer la vue de dessus"; key = "accept"; is_default = true; width = 34; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}


jhr_esc2d_cutA : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22 - Coupe A";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Coupe A - transversale";
    : toggle { label = "Afficher le repere dans la vue de dessus"; key = "cutA_enabled"; }
    : e2dnum { label = "Distance depuis le nez de dalle"; key = "cutA_pos"; }
    : popup_list { label = "Sens de regard"; key = "cutA_dir"; width = 40; }
    : popup_list { label = "Representation"; key = "cutA_mode"; width = 40; }
    : e2dnum { label = "Profondeur de regard"; key = "cutA_depth"; }
    : text { label = "Position et profondeur en millimetres."; }
   }
   spacer;
  }
  : column {
   : boxed_column { label = "Apercu de la coupe A";
    : image { key = "preview"; width = 72; height = 25; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats - mise a jour automatique";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : text { label = "Section seule : plan de coupe. Profondeur / complete : projection filaire en arriere-plan."; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer la coupe A"; key = "accept"; is_default = true; width = 32; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}


jhr_esc2d_cutB : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22 - Coupe B";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Coupe B - longitudinale";
    : toggle { label = "Afficher le repere dans la vue de dessus"; key = "cutB_enabled"; }
    : e2dnum { label = "Distance depuis rive haute exterieure"; key = "cutB_pos"; }
    : popup_list { label = "Sens de regard"; key = "cutB_dir"; width = 40; }
    : popup_list { label = "Representation"; key = "cutB_mode"; width = 40; }
    : e2dnum { label = "Profondeur de regard"; key = "cutB_depth"; }
    : text { label = "Position et profondeur en millimetres."; }
   }
   : boxed_column { label = "Blocs de marches";
    : toggle { label = "Marche coupee"; key = "tread_symbol_cut_enabled"; }
    : button { label = "Choisir le bloc marche coupee"; key = "pick_tread_cut"; }
    : toggle { label = "Derniere marche / paliere coupee"; key = "tread_symbol_last_cut_enabled"; }
    : button { label = "Choisir le bloc derniere coupee"; key = "pick_tread_last_cut"; }
    : toggle { label = "Marche projetee en cache"; key = "tread_symbol_side_enabled"; }
    : button { label = "Choisir le bloc marche de cote"; key = "pick_tread_side"; }
    : toggle { label = "Derniere marche / paliere vue de cote"; key = "tread_symbol_last_side_enabled"; }
    : button { label = "Choisir le bloc derniere de cote"; key = "pick_tread_last_side"; }
   }
   spacer;
  }
  : column {
   : boxed_column { label = "Apercu de la coupe B";
    : image { key = "preview"; width = 72; height = 25; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats - mise a jour automatique";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : text { label = "Section seule : plan de coupe. Profondeur / complete : projection filaire en arriere-plan."; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer la coupe B"; key = "accept"; is_default = true; width = 32; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}


jhr_esc2d_anchorFoot : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22 - Ancrage au pied";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Platine au pied - millimetres";
    : popup_list { label = "Position de la platine"; key = "baseplate"; width = 40; }
    : e2dnum { label = "Epaisseur"; key = "fixthick"; }
    : toggle { label = "Dimensions automatiques"; key = "foot_plate_auto"; }
    : e2dnum { label = "Longueur X"; key = "foot_plateU"; }
    : e2dnum { label = "Largeur Y"; key = "foot_plateV"; }
    : e2dnum { label = "Position platine X"; key = "foot_plate_shiftU"; }
    : e2dnum { label = "Position platine Y"; key = "foot_plate_shiftV"; }
    : row { : button { label = "Choisir platine dessinee"; key = "pick_plate"; } : button { label = "Retour au calcul"; key = "clear_plate"; } }
    : text { key = "custom_plate_name"; width = 42; fixed_width = true; }
    : e2dnum { label = "Rotation de la platine (deg)"; key = "foot_custom_angle"; }
    : row { : toggle { label = "Miroir X"; key = "foot_custom_mirrorU"; } : toggle { label = "Miroir Y"; key = "foot_custom_mirrorV"; } }
    : popup_list { label = "Accrochage sur le U"; key = "foot_custom_anchor"; width = 40; }
   }
   : boxed_column { label = "Percages";
    : toggle { label = "Ajouter les percages d'ancrage"; key = "foot_holes"; }
    : e2dnum { label = "Diametre des trous"; key = "foot_dia"; }
    : e2dnum { label = "Nombre suivant X"; key = "foot_cols"; }
    : e2dnum { label = "Nombre suivant Y"; key = "foot_rows"; }
    : e2dnum { label = "Entraxe X"; key = "foot_pitchU"; }
    : e2dnum { label = "Entraxe Y"; key = "foot_pitchV"; }
    : e2dnum { label = "Decalage trous X"; key = "foot_shiftU"; }
    : e2dnum { label = "Decalage trous Y"; key = "foot_shiftV"; }
    : toggle { label = "Afficher les blocs aux percages"; key = "foot_symbol_enabled"; }
    : row { : e2dnum { label = "Rotation face (deg)"; key = "foot_symbol_angle"; } : e2dnum { label = "Rotation profil (deg)"; key = "foot_symbol_profile_angle"; } }
    : popup_list { label = "Face d appui du bloc"; key = "foot_symbol_side"; width = 40; }
    : row { : button { label = "Choisir bloc face"; key = "pick_face"; } : button { label = "Choisir bloc profil"; key = "pick_profile"; } }
   }
  }
  : column {
   : boxed_column { label = "Vue de face - limon rive A en cyan";
    : image { key = "preview"; width = 72; height = 15; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Vue de cote - implantation reelle";
    : image { key = "preview_profile"; width = 72; height = 17; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer le detail d'ancrage"; key = "accept"; is_default = true; width = 32; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}


jhr_esc2d_anchorHead : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22 - Ancrage en tete";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques"; key = "layers_tab"; width = 20; }
  spacer;
 }
 : row {
  : column {
   : boxed_column { label = "Platine en tete - millimetres";
    : popup_list { label = "Position de la platine"; key = "headplate"; width = 40; }
    : e2dnum { label = "Epaisseur"; key = "headthick"; }
    : toggle { label = "Dimensions automatiques"; key = "head_plate_auto"; }
    : e2dnum { label = "Largeur X"; key = "head_plateU"; }
    : e2dnum { label = "Hauteur Y"; key = "head_plateV"; }
    : e2dnum { label = "Position platine X"; key = "head_plate_shiftU"; }
    : e2dnum { label = "Position platine Y"; key = "head_plate_shiftV"; }
    : row { : button { label = "Choisir platine dessinee"; key = "pick_plate"; } : button { label = "Retour au calcul"; key = "clear_plate"; } }
    : text { key = "custom_plate_name"; width = 42; fixed_width = true; }
    : e2dnum { label = "Rotation de la platine (deg)"; key = "head_custom_angle"; }
    : row { : toggle { label = "Miroir X"; key = "head_custom_mirrorU"; } : toggle { label = "Miroir Y"; key = "head_custom_mirrorV"; } }
    : popup_list { label = "Accrochage sur le U"; key = "head_custom_anchor"; width = 40; }
   }
   : boxed_column { label = "Percages";
    : toggle { label = "Ajouter les percages d'ancrage"; key = "head_holes"; }
    : e2dnum { label = "Diametre des trous"; key = "head_dia"; }
    : e2dnum { label = "Nombre suivant X"; key = "head_cols"; }
    : e2dnum { label = "Nombre suivant Y"; key = "head_rows"; }
    : e2dnum { label = "Entraxe X"; key = "head_pitchU"; }
    : e2dnum { label = "Entraxe Y"; key = "head_pitchV"; }
    : e2dnum { label = "Decalage trous X"; key = "head_shiftU"; }
    : e2dnum { label = "Decalage trous Y"; key = "head_shiftV"; }
    : toggle { label = "Afficher les blocs aux percages"; key = "head_symbol_enabled"; }
    : row { : e2dnum { label = "Rotation face (deg)"; key = "head_symbol_angle"; } : e2dnum { label = "Rotation profil (deg)"; key = "head_symbol_profile_angle"; } }
    : popup_list { label = "Face d appui du bloc"; key = "head_symbol_side"; width = 40; }
    : row { : button { label = "Choisir bloc face"; key = "pick_face"; } : button { label = "Choisir bloc profil"; key = "pick_profile"; } }
   }
  }
  : column {
   : boxed_column { label = "Vue de face - limon rive A en cyan";
    : image { key = "preview"; width = 72; height = 15; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Vue de cote - implantation reelle";
    : image { key = "preview_profile"; width = 72; height = 17; color = 0; fixed_width = true; fixed_height = true; }
   }
   : boxed_column { label = "Resultats";
    : text { key = "profileinfo"; width = 88; fixed_width = true; }
    : text { key = "driver"; width = 88; fixed_width = true; }
    : text { key = "answer"; width = 88; fixed_width = true; }
    : text { key = "sizes"; width = 88; fixed_width = true; }
    : text { key = "comfort"; width = 88; fixed_width = true; }
   }
  }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; width = 30; }
  spacer;
  : button { label = "Placer le detail d'ancrage"; key = "accept"; is_default = true; width = 32; }
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}

jhr_esc2d_layers : dialog {
 label = "JHR - Escalier droit 2D - 0.4.22";
 : row {
  : button { label = "Cote / calculs"; key = "side_tab"; width = 20; }
  : button { label = "Dessus / largeur"; key = "top_tab"; width = 20; }
  : button { label = "Coupe A"; key = "cutA_tab"; width = 18; }
  : button { label = "Coupe B"; key = "cutB_tab"; width = 18; }
  : button { label = "Ancrage pied"; key = "anchorFoot_tab"; width = 18; }
  : button { label = "Ancrage tete"; key = "anchorHead_tab"; width = 18; }
  : button { label = "Lignes et calques (actif)"; key = "layers_tab"; width = 20; }
  spacer;

 }
 : boxed_column { label = "Calques du dessin";
  : popup_list { label = "Traits visibles"; key = "layer_visible"; width = 80; }
  : popup_list { label = "Traits caches"; key = "layer_hidden"; width = 80; }
  : popup_list { label = "Contours coupes"; key = "layer_cut"; width = 80; }
  : popup_list { label = "Hachures des limons"; key = "layer_hatch"; width = 80; }
  : text { label = "Couleur, type de ligne et epaisseur : DuCalque."; }
 }
 : boxed_column { label = "Resultats";
  : text { key = "profileinfo"; width = 88; fixed_width = true; }
  : text { key = "driver"; width = 88; fixed_width = true; }
  : text { key = "answer"; width = 88; fixed_width = true; }
  : text { key = "sizes"; width = 88; fixed_width = true; }
  : text { key = "comfort"; width = 88; fixed_width = true; }
 }
 : text { key = "status"; width = 128; fixed_width = true; }
 : row {
  : button { label = "Conventions / limites"; key = "help"; }
  : button { label = "Actualiser les vues existantes"; key = "refresh"; is_default = true; width = 30; }
  spacer;
  : button { label = "Fermer"; key = "cancel"; is_cancel = true; width = 14; }
 }
}
