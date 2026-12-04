# the default rendering is frozen under snapshot

    Code
      table_continuous(d, select = c(x, y), by = g)
    Output
      Descriptive statistics by g
      
                                                    95% CI             
                                                 ────────────          
       Variable │ Group   M     SD   Min   Max    LL     UL    n   p   
      ──────────┼──────────────────────────────────────────────────────
       x        │ A      3.00  1.83  1.00  5.00   0.09   5.91  4  .565 
                │ B      4.33  3.21  2.00  8.00  -3.65  12.32  3       
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       y        │ A      2.25  1.50  1.00  4.00  -0.14   4.64  4  .264 
                │ B      5.33  3.51  2.00  9.00  -3.39  14.06  3       
      
      Note. N = 7: A (n = 4), B (n = 3). P-values: Welch t-test. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

---

    Code
      table_categorical(d, select = c(bin, k3), by = g)
    Output
      Categorical table by g
      
                         A            B          Total                            
                    ───────────  ───────────  ───────────                         
       Variable   │  n     %      n     %      n     %        p      Effect size  
      ────────────┼───────────────────────────────────────────────────────────────
       bin        │                                          .486        .42      
         no       │  3    75.0    1    33.3    4    57.1                          
         yes      │  1    25.0    2    66.7    3    42.9                          
      ╌╌╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       k3         │                                         1.000        .47      
         a        │  2    50.0    1    33.3    3    42.9                          
         b        │  1    25.0    2    66.7    3    42.9                          
         c        │  1    25.0    0     0.0    1    14.3                          
      
      Note. N = 7: A (n = 4), B (n = 3). Percentages are column percentages. P-values: Fisher exact test. Phi: bin. Cramér's V: k3.

