jhr_detail_rond : dialog {
 label = "JHR - Detail rond";
 : row {
  : boxed_column { label = "Reglages du detail";
   : edit_box { key = "label"; label = "Repere"; edit_width = 18; }
   : popup_list { key = "scale"; label = "Echelle sur la feuille"; width = 34; }
   : popup_list { key = "layout"; label = "Presentation de destination"; width = 44; }
   : popup_list { key = "layer"; label = "Calque du cercle et du repere (Objet)"; width = 44; }
   : toggle { key = "mask_repere"; label = "Masquer derriere le repere (espace Objet)"; value = "0"; }
   : text { label = "Les autres calques de cotes sont geles dans cette fenetre seule."; }
   spacer;
   : text { key = "paper_size"; width = 62; fixed_width = true; }
  }
  : boxed_column { label = "Apercu du cadrage";
   : image { key = "preview"; width = 60; height = 24; color = 0; fixed_width = true; fixed_height = true; }
   : text { key = "preview_note"; width = 76; fixed_width = true; }
  }
 }
 : text { label = "Apres validation, le cercle suivra le curseur sur la presentation choisie."; }
 : row {
  spacer;
  : button { key = "accept"; label = "Placer le detail"; is_default = true; width = 24; }
  : button { key = "cancel"; label = "Annuler"; is_cancel = true; width = 18; }
 }
}
