# mixed scales head the column Estimate and name each measure

    Code
      print(tbl)
    Output
      Regression of each outcome on trt
      
       Outcome          │  n   Estimate      95% CI        p   
      ──────────────────┼──────────────────────────────────────
       Death (OR):      │ 300                                  
         Placebo (ref.) │           –          –          –    
         Drug           │          1.30  [ 0.81,  2.10]   .563 
       Event (HR):      │ 300                                  
         Placebo (ref.) │           –          –          –    
         Drug           │          0.89  [ 0.70,  1.14]   .563 
       SBP (B):         │ 285                                  
         Placebo (ref.) │           –          –          –    
         Drug           │         -5.56  [-7.79, -3.34]  <.001 
      
      Note. Death: logistic regression; Event: Cox proportional hazards regression; SBP: linear regression. One model per outcome, fitted separately. Adjusted for age. Death, Event: coefficients exponentiated and displayed as OR / HR (per family); CI bounds exponentiated. Each model is fit on its own sample; n varies by outcome (285–300). Std. errors: Death, Event: classical (Fisher information); SBP: classical (OLS). P-values adjusted across the 3 outcomes for 3 tests (Holm method). CI = confidence interval; HR = hazard ratio.

# the table of fitted models is translated

    Code
      print(tbl)
    Output
      Régression de chaque variable dépendante sur trt
      
       Variable dépendante │  n   Estimation    IC à 95 %       p    
      ─────────────────────┼─────────────────────────────────────────
       Deces (OR) :        │ 300                                     
         Placebo (réf.)    │             –          –           –    
         Drug              │            1,30  [ 0,81;  2,10]   0,281 
       Pression (B) :      │ 285                                     
         Placebo (réf.)    │             –          –           –    
         Drug              │           -5,32  [-7,62; -3,02]  <0,001 
      
      Note. Deces : régression logistique ; Pression : régression linéaire. Un modèle par variable dépendante, estimé séparément. Deces : ajusté sur age. Pression : non ajusté. Deces : coefficients exponentiés et affichés en OR ; bornes de l'IC exponentiées. Chaque modèle est estimé sur son propre échantillon. L'effectif n varie selon la variable dépendante (285-300). Erreurs standards : Deces : classiques (information de Fisher), Pression : classiques (MCO). Valeurs p ajustées sur les 2 variables dépendantes pour 2 tests (méthode de Holm). IC = intervalle de confiance.

