# the console prints the table in French

    Code
      table_battery_svy(des, tidyselect::all_of(.BSVY_ITEMS), by = stype, top = "Yes")
    Output
      Batterie d'items selon stype
      
                          E             H             M                 
                    ─────────────  ────────────  ────────────           
       Variable   │  Yes      n     Yes     n     Yes     n       p     
      ────────────┼─────────────────────────────────────────────────────
       awards     │  73,0    100    32,0    50    48,0    50    <0,001  
       sch.wide   │  91,0    100    52,0    50    70,0    50    <0,001  
       comp.imp   │  75,0    100    34,0    50    48,0    50    <0,001  
       both       │  73,0    100    32,0    50    48,0    50    <0,001  
      
      Note. Plan de sondage : stratifié (stype), avec correction pour population finie ; 197 degrés de liberté. Pourcentages en ligne estimés sous le plan de sondage. Base : personnes ayant répondu à l'item. Valeurs p des items, chaque item selon le groupe : khi-deux de Pearson fondé sur le plan de sondage (correction de Rao-Scott du second ordre). Ajustées pour 4 tests (méthode de Holm). n = effectif observé (non pondéré).

# the twin prints its short headers

    Code
      print(table_battery_svy(des, c(q1, q2), by = g, level_headers = "codes"))
    Output
      Item battery by g
      
                             A                          B                   
                  ────────────────────────  ─────────────────────────       
       Variable │  1     2     3     4   n   1     2     3     4    n   p   
      ──────────┼───────────────────────────────────────────────────────────
       q1       │ 30.0  40.0  30.0  0.0  4  12.5   0.0  62.5  25.0  4  .722 
       q2       │ 90.0  10.0   0.0  0.0  4  66.7  22.2  11.1   0.0  4  .722 
      
      Note. Design: simple random sample; 9 degrees of freedom. Percentages are row percentages estimated under the design. Base: respondents who answered the item. Missing values removed: 1 for g. Item p-values, each item by group: design-based Pearson chi-squared (Rao-Scott second-order correction). Adjusted for 2 tests (Holm method). n = observed (unweighted) count. 1 = Agree; 2 = Neutral; 3 = Disagree; 4 = DK.

