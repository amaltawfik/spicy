# a French table with the narrow space is pinned: console and Typst

    Code
      cat(ps_show(ps_print(table_categorical(d, g, by = h, style = narrow))))
    Output
      Tableau des variables catégorielles selon h
      
                             x            y           Total                     
                        ───────────  ────────────  ───────────                  
       Variable       │  n     %      n      %      n     %        p       φ    
      ────────────────┼─────────────────────────────────────────────────────────
       g              │                                          0,400    0,67  
         a            │  2    66,7    0      0,0    2    40,0                   
         b            │  1    33,3    2    100,0    3    60,0                   
         (Manquant)   │  0            1             1                           
      
      Note. N<U+00A0>=<U+00A0>6<U+202F>: x (n<U+00A0>=<U+00A0>3), y (n<U+00A0>=<U+00A0>3). Pourcentages en colonne. Valeur<U+00A0>p<U+202F>: test exact de Fisher.

---

    Code
      cat(ps_show(note))
    Output
          table.cell(align: left, colspan: 9, text(size: 0.9em, [#emph[Note.] N<U+00A0>\=<U+00A0>6<U+202F>: x (n<U+00A0>\=<U+00A0>3), y (n<U+00A0>\=<U+00A0>3). Pourcentages en colonne. Valeur<U+00A0>p<U+202F>: test exact de Fisher.])),

