jhr_vue_arrachee : dialog {
 label = "JHR - Vue avec arrachements";
 : text { key = "zones"; width = 68; }
 : row {
  : boxed_column { label = "Mise en page";
   : popup_list { key = "layout"; label = "Presentation"; width = 37; }
   : popup_list { key = "scale"; label = "Echelle"; width = 37; }
   : edit_box { key = "denominator"; label = "Valeur n pour 1:n"; edit_width = 12; }
   : popup_list { key = "axis"; label = "Assemblage"; width = 37; }
   : edit_box { key = "gap"; label = "Ecart sur le papier (mm)"; edit_width = 12; }
   : toggle { key = "zigzag"; label = "Ruptures en zigzag"; }
   spacer;
   : text { key = "paper_size"; width = 42; fixed_width = true; }
  }
  : boxed_column { label = "Apercu de la coupe";
   : image { key = "preview"; width = 54; height = 20; color = 0; fixed_width = true; fixed_height = true; }
   : text { key = "preview_note"; width = 54; fixed_width = true; }
   : text { label = "Les fenetres finales conservent le contenu du modele."; }
  }
 }
 : text { key = "error"; width = 90; fixed_width = true; }
 : text { label = "Apres validation, cliquer le coin bas-gauche sur la presentation choisie."; }
 : row { spacer;
  : button { key = "accept"; label = "Placer la vue"; is_default = true; width = 22; }
  : button { key = "cancel"; label = "Annuler"; is_cancel = true; width = 16; }
 }
}
