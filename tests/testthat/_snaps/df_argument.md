# the note of several models under df, in English and French

    Code
      notes()
    Output
      Note. Linear regression models. Std. errors: classical (OLS). P-values: t distribution with 30 df (set by the df argument). 
      
      Note. Linear regression models. Std. errors: classical (OLS). Model 1: p-values: t distribution with 30 df (set by the df argument). 
      
      Note. Linear regression models. Std. errors: classical (OLS). Model 1: p-values: normal distribution (set by the df argument). Model 2: p-values: t distribution with 197 residual df (set by the df argument). 
      
      Note. Logistic regression. Std. errors: cluster-robust (CR2), clusters by cl. P-values: normal distribution (set by the df argument). AME of a continuous predictor: average slope (dY/dX). AME = average marginal effect; AIC = Akaike information criterion. 
      

---

    Code
      notes()
    Output
      Note. Modèles de régression linéaire. Erreurs standards : classiques (MCO). Valeurs p : loi t à 30 degrés de liberté (fixée par l'argument df). 
      
      Note. Modèles de régression linéaire. Erreurs standards : classiques (MCO). Modèle 1 : valeurs p : loi t à 30 degrés de liberté (fixée par l'argument df). 
      
      Note. Modèles de régression linéaire. Erreurs standards : classiques (MCO). Modèle 1 : valeurs p : loi normale (fixée par l'argument df). Modèle 2 : valeurs p : loi t à 197 degrés de liberté résiduels (fixée par l'argument df). 
      
      Note. Régression logistique. Erreurs standards : robustes aux grappes (CR2), grappes définies par cl. Valeurs p : loi normale (fixée par l'argument df). AME d'un prédicteur continu : pente moyenne (dY/dX). AME = effet marginal moyen ; AIC = critère d'information d'Akaike. 
      

# df refuses what it cannot set

    Code
      table_regression(fl, df = "satterthwaite")
    Condition
      Error in `table_regression()`:
      ! `df` must be NULL, `Inf`, a number of at least 1, "clusters" or "residual", or a list of these with one element per model.
      i `Inf` gives the normal distribution, a number the t distribution with that many degrees of freedom, "clusters" the t distribution with G - 1 df (G the clusters of a cluster-robust variance), "residual" the t distribution with the residual df of the model.
    Code
      table_regression(list(fl, fl), df = list(30))
    Condition
      Error in `table_regression()`:
      ! `df` is a list of length 1 but `models` has length 2.
      i Pass one value (recycled to all models) or a list of length(models), with NULL for a model left at its default.
    Code
      table_regression(fl, df = "clusters")
    Condition
      Error in `table_regression()`:
      ! `df = "clusters"` needs a variance computed by clusters, and this model class (`lm`) has `vcov = "classical"` without `cluster`.
      i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2", "CR3", "CR1S", "bootstrap" or "jackknife".
      i Pass `cluster` with one of these `vcov`, or give the df as a number.
    Code
      table_regression(fg, ci_method = "profile", df = Inf)
    Condition
      Error in `table_regression()`:
      ! `df = Inf` does not apply to the profile-likelihood intervals of this model class (`glm`).
      i `df` sets the distribution of a Wald test and of its interval, the estimate plus or minus a quantile times the standard error. These intervals are not of that form.
      i Use `ci_method = "wald"` with `df`.
    Code
      table_regression(fl, vcov = "bootstrap", ci_method = "boot_percentile", df = 30)
    Condition
      Error in `table_regression()`:
      ! `df = 30` does not apply to the bootstrap percentile intervals of this model class (`lm`).
      i `df` sets the distribution of a Wald test and of its interval, the estimate plus or minus a quantile times the standard error. These intervals are not of that form.
      i Use `ci_method = "wald"` with `df`.
    Code
      table_regression(fc, df = "residual")
    Condition
      Error in `table_regression()`:
      ! `df = "residual"` is not available for this model class (`coxph`).
      i This class has no residual df to test on: give the df as a number.
      i `table_regression_models()` lists the values of `df` each class takes.
      i Leave `df` at NULL for this model (in a list, NULL in its place).
    Code
      table_regression(fq, vcov = "rank", df = 30)
    Condition
      Error in `table_regression()`:
      ! `df = 30` is not available for this model class (`rq`).
      i `vcov = "rank"` gives rank-inversion intervals, without a standard error to test.
      i Choose another `vcov` for this `rq` fit, or leave `df` at NULL for it.
    Code
      table_regression(sat, df = "residual")
    Condition
      Error in `table_regression()`:
      ! `df = "residual"` gives no degrees of freedom for this `lm` fit.
      i The residual df, or the clusters less one, must be at least 1.
      i Give the df as a number, or `df = Inf` for the normal distribution.

