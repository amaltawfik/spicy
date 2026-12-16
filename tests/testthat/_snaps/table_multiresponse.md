# the console table is pinned

    Code
      print(.mr_farm_tbl())
    Output
      Multiple responses by ed
      
                         HS            VS           2YC            4YC          Other          Total             
                    ────────────  ────────────  ────────────  ─────────────  ────────────  ─────────────         
       Variable   │  n      %      n      %      n      %       n      %      n      %       n      %       p    
      ────────────┼──────────────────────────────────────────────────────────────────────────────────────────────
       A          │  19    21.6     2    12.5     1     3.2     19    16.8     3    21.4     44    16.8    .447  
       B          │  38    43.2     6    37.5    13    41.9     29    25.7     4    28.6     90    34.4    .352  
       C          │  29    33.0     8    50.0    10    32.3     40    35.4     8    57.1     95    36.3    .658  
       D          │  47    53.4     8    50.0    17    54.8     53    46.9     6    42.9    131    50.0    .841  
       E          │  40    45.5     4    25.0    14    45.2     29    25.7     6    42.9     93    35.5    .123  
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base       │  88            16            31            113            14            262                  
      
      Note. Multiple answers possible: percentages can sum to more than 100%. Base: respondents who answered the question. Item p-values: Pearson chi-squared test (C, D); Fisher exact test (A, B, E). Adjusted for 5 tests (Holm method). Overall group comparison: Rao-Scott second-order corrected chi-squared test of multiple marginal independence, χ²(18.60) = 28.68, p = .063.

---

    Code
      print(table_multiresponse(.mr_toy(), c(x1, x2, x3, x4), by = g, percent = "both", statistic = TRUE))
    Output
      Multiple responses by g
      
                                a                              b                            Total                          
                  ─────────────────────────────  ─────────────────────────────  ─────────────────────────────              
       Variable │ n  % of cases  % of responses  n  % of cases  % of responses  n  % of cases  % of responses  Test    p   
      ──────────┼──────────────────────────────────────────────────────────────────────────────────────────────────────────
       x1       │ 2     66.7          40.0       1     33.3          14.3       3     50.0          25.0        –    1.000 
       x2       │ 0      0.0           0.0       3    100.0          42.9       3     50.0          25.0        –     .200 
       x3       │ 0      0.0           0.0       0      0.0           0.0       0      0.0           0.0        –     –    
       x4       │ 3    100.0          60.0       3    100.0          42.9       6    100.0          50.0        –     –    
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base     │ 3                              3                              6                                          
      
      Note. Multiple answers possible: percentages of cases can sum to more than 100%, and percentages of responses sum to 100%. Base: respondents who answered the question (excluded: 1 with no answer to the question). Missing values removed: 1 for g. Item p-values: Fisher exact test of each item by group. Adjusted for 2 tests (Holm method). Not tested (no variation, shown as –): x3, x4. Overall group comparison: Rao-Scott second-order corrected chi-squared test of multiple marginal independence, χ²(5.06) = 16.87, p = .005.

---

    Code
      print(table_multiresponse(.mr_toy(), c(x1, x2, x3), by = g, none_row = FALSE))
    Output
      Réponses multiples selon g
      
                         a            b           Total             
                    ───────────  ────────────  ───────────          
       Variable   │  n     %      n      %      n     %        p    
      ────────────┼─────────────────────────────────────────────────
       x1         │  2    66,7    1     33,3    3    50,0    1,000  
       x2         │  0     0,0    3    100,0    3    50,0    0,200  
       x3         │  0     0,0    0      0,0    0     0,0     –     
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base       │  3            3             6                   
      
      Note. Plusieurs réponses possibles : les pourcentages peuvent totaliser plus de 100 %. Base : personnes ayant répondu à la question, dont 1 sans aucun item coché (hors base : 1 sans réponse à la question). Valeurs manquantes retirées : 1 pour g. Valeurs p des items : test exact de Fisher de chaque item selon le groupe. Ajustées pour 2 tests (méthode de Holm). Non testé (sans variation, signalé par –) : x3. Comparaison globale des groupes : test du khi-deux d'indépendance marginale multiple avec correction de Rao-Scott du second ordre, χ²(5,06) = 16,87 ; p = 0,005.

---

    Code
      print(table_multiresponse(.mr_toy(), c(x1, x2, x3), by = g))
    Output
      Réponses multiples selon g
      
                                   a            b           Total             
                              ───────────  ────────────  ───────────          
       Variable             │  n     %      n      %      n     %        p    
      ──────────────────────┼─────────────────────────────────────────────────
       x1                   │  2    66,7    1     33,3    3    50,0    1,000  
       x2                   │  0     0,0    3    100,0    3    50,0    0,200  
       x3                   │  0     0,0    0      0,0    0     0,0     –     
       (Aucun item coché)   │  1    33,3    0      0,0    1    16,7     –     
      ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base                 │  3            3             6                   
      
      Note. Plusieurs réponses possibles : les pourcentages peuvent totaliser plus de 100 %. Base : personnes ayant répondu à la question (hors base : 1 sans réponse à la question). Valeurs manquantes retirées : 1 pour g. Valeurs p des items : test exact de Fisher de chaque item selon le groupe. Ajustées pour 2 tests (méthode de Holm). Non testé (sans variation, signalé par –) : x3. Comparaison globale des groupes : test du khi-deux d'indépendance marginale multiple avec correction de Rao-Scott du second ordre, χ²(5,06) = 16,87 ; p = 0,005.

---

    Code
      print(table_multiresponse(.mr_none(), c(x1, x2), by = g, base = "all", percent = "both", statistic = TRUE, test = "chisq"))
    Output
      Multiple responses by g
      
                                                   a                              b               
                                     ─────────────────────────────  ───────────────────────────── 
       Variable                    │ n  % of cases  % of responses  n  % of cases  % of responses 
      ─────────────────────────────┼──────────────────────────────────────────────────────────────
       x1                          │ 1     33.3         100.0       2     66.7          66.7      
       x2                          │ 0      0.0           0.0       1     33.3          33.3      
       (No item chosen)            │ 1     33.3            –        1     33.3            –       
       (No answer to the question) │ 1     33.3            –        0      0.0            –       
      ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base                        │ 3                              3                             
      
                                                 Total                                  
                                     ─────────────────────────────                      
       Variable                    │ n  % of cases  % of responses      Test        p   
      ─────────────────────────────┼────────────────────────────────────────────────────
       x1                          │ 3     50.0          75.0       χ²(1) = 0.67   .547 
       x2                          │ 1     16.7          25.0       χ²(1) = 1.20   .547 
       (No item chosen)            │ 2     33.3            –                 –     –    
       (No answer to the question) │ 1     16.7            –                 –     –    
      ╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       Base                        │ 6                                                  
      
      Note. Multiple answers possible: percentages of cases can sum to more than 100%, and percentages of responses sum to 100%. Base: all respondents. Missing values removed: 1 for g. Item p-values: Pearson chi-squared test of each item by group. Adjusted for 2 tests (Holm method). Overall group comparison: Rao-Scott second-order corrected chi-squared test of multiple marginal independence, χ²(2.49) = 2.32, p = .410.

