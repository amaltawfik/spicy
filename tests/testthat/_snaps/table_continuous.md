# p_adjust under holm is pinned, in English and in French

    Code
      print(table_continuous(mtcars, c(mpg, hp, qsec), by = am, p_adjust = "holm"))
    Output
      Descriptive statistics by am
      
                                                                         95% CI                     
                                                                   ──────────────────               
       Variable   │ Group       M        SD       Min      Max        LL        UL      n      p    
      ────────────┼─────────────────────────────────────────────────────────────────────────────────
       mpg        │ 0          17.15     3.83    10.40     24.40     15.30     19.00    19    .004  
                  │ 1          24.39     6.17    15.00     33.90     20.67     28.12    13          
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       hp         │ 0         160.26    53.91    62.00    245.00    134.28    186.25    19    .419  
                  │ 1         126.85    84.06    52.00    335.00     76.05    177.64    13          
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       qsec       │ 0          18.18     1.75    15.41     22.90     17.34     19.03    19    .419  
                  │ 1          17.36     1.79    14.50     19.90     16.28     18.44    13          
      
      Note. N = 32: 0 (n = 19), 1 (n = 13). P-values: Welch t-test. Adjusted for 3 tests (Holm method). CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

---

    Code
      print(table_continuous(mtcars, c(mpg, hp, qsec), by = am, p_adjust = "holm"))
    Output
      Statistiques descriptives selon am
      
                                                                        IC à 95 %                     
                                                                    ──────────────────                
       Variable   │ Groupe       M        ET       Min      Max        LI        LS      n       p    
      ────────────┼───────────────────────────────────────────────────────────────────────────────────
       mpg        │ 0           17,15     3,83    10,40     24,40     15,30     19,00    19    0,004  
                  │ 1           24,39     6,17    15,00     33,90     20,67     28,12    13           
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       hp         │ 0          160,26    53,91    62,00    245,00    134,28    186,25    19    0,419  
                  │ 1          126,85    84,06    52,00    335,00     76,05    177,64    13           
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       qsec       │ 0           18,18     1,75    15,41     22,90     17,34     19,03    19    0,419  
                  │ 1           17,36     1,79    14,50     19,90     16,28     18,44    13           
      
      Note. N = 32 : 0 (n = 19), 1 (n = 13). Valeurs p : test t de Welch. Ajustées pour 3 tests (méthode de Holm). IC = intervalle de confiance de la moyenne ; LI = limite inférieure ; LS = limite supérieure.

