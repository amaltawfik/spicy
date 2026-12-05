# the console table, in English and in French

    Code
      table_outcome_svy(d, api00, select = c(stype, sch.wide))
    Output
      Descriptive statistics of api00
      
                                                      95% CI                
                                                  ──────────────            
       Variable │   M       SD     Min     Max      LL      UL     n    p   
      ──────────┼───────────────────────────────────────────────────────────
       Overall  │ 644.17  105.75  411.00  905.00  593.68  694.66  183       
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       stype    │                                                      .314 
         E      │ 648.87  106.16  436.00  905.00  600.91  696.83  144       
         H      │ 618.57   96.74  443.00  724.00  528.67  708.48   14       
         M      │ 631.44  109.06  411.00  847.00  561.87  701.01   25       
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       sch.wide │                                                      .055 
         No     │ 608.04   89.56  411.00  759.00  542.47  673.62   23       
         Yes    │ 649.36  107.12  436.00  905.00  599.12  699.61  160       
      
      Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; degrees of freedom vary by group (7–14). Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. P-values: design-based Wald test (stype); design-based t-test (sch.wide). The group comparison uses 12 (stype) and 13 (sch.wide) degrees of freedom (observed groups only). Each block compares api00 across the levels of one variable, without controlling for the other variables. Overall = the whole analytic sample. CI = confidence interval of the mean; LL = lower limit; UL = upper limit.

---

    Code
      table_outcome_svy(d, api00, select = stype, show_columns = c("m", "se", "ci",
        "n", "deff"), deff = TRUE, statistic = TRUE)
    Output
      Descriptive statistics of api00
      
                                     95% CI                                       
                                 ──────────────                                   
       Variable │   M      SE      LL      UL     n   DEff       Test         p   
      ──────────┼─────────────────────────────────────────────────────────────────
       Overall  │ 644.17  23.54  593.68  694.66  183  9.35                        
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       stype    │                                           F(2, 12) = 1.28  .314 
         E      │ 648.87  22.36  600.91  696.83  144  6.58                        
         H      │ 618.57  38.02  528.67  708.48   14  2.23                        
         M      │ 631.44  31.61  561.87  701.01   25  2.16                        
      
      Note. N = 183 (weighted 6194). Design: cluster (dnum), 15 PSUs, with finite population correction; degrees of freedom vary by group (7–14). Std. errors: design-based (Taylor linearization). Confidence intervals and tests use the design degrees of freedom. P-value: design-based Wald test. The group comparison uses 12 degrees of freedom (observed groups only). Each block compares api00 across the levels of one variable, without controlling for the other variables. Overall = the whole analytic sample. SE = design-based standard error of the mean; CI = confidence interval of the mean; LL = lower limit; UL = upper limit; DEff = design effect.

---

    Code
      x
    Output
      Statistiques descriptives pour api00
      
                                                    IC à 95 %                
                                                  ──────────────             
       Variable │   M       ET     Min     Max      LI      LS     n     p   
      ──────────┼────────────────────────────────────────────────────────────
       Ensemble │ 644,17  105,75  411,00  905,00  593,68  694,66  183        
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       stype    │                                                      0,314 
         E      │ 648,87  106,16  436,00  905,00  600,91  696,83  144        
         H      │ 618,57   96,74  443,00  724,00  528,67  708,48   14        
         M      │ 631,44  109,06  411,00  847,00  561,87  701,01   25        
      ╌╌╌╌╌╌╌╌╌╌┼╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌╌
       sch.wide │                                                      0,055 
         No     │ 608,04   89,56  411,00  759,00  542,47  673,62   23        
         Yes    │ 649,36  107,12  436,00  905,00  599,12  699,61  160        
      
      Note. N = 183 (N pondéré = 6194). Plan de sondage : par grappes (dnum), 15 UPS, avec correction pour population finie ; les degrés de liberté varient selon le groupe (7-14). Erreurs standards : fondées sur le plan de sondage (linéarisation de Taylor). Les intervalles de confiance et les tests utilisent les degrés de liberté du plan de sondage. Valeurs p : test de Wald fondé sur le plan de sondage (stype) ; test t fondé sur le plan de sondage (sch.wide). La comparaison des groupes utilise 12 (stype) et 13 (sch.wide) degrés de liberté (groupes observés uniquement). Chaque bloc compare api00 entre les modalités d'une variable, sans tenir compte des autres variables. Ensemble = l'échantillon d'analyse complet. IC = intervalle de confiance de la moyenne ; LI = limite inférieure ; LS = limite supérieure.

