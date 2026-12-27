# the refusals of the vcov sweep keep their text and class

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_invalid_input, spicy_error
        Cluster-robust SE for an rms `Glm` fit need the model matrices.
        i Refit with `x = TRUE, y = TRUE` (e.g. `Glm(..., x = TRUE, y = TRUE)`) so rms::robcov() can form the sandwich.
      Received by 2:
        vcov = "CR0": rms_Glm, rms_Glm_logit
      ----
      error: spicy_invalid_input, spicy_error
        Cluster-robust SE for an rms `cph` fit need the model matrices.
        i Refit with `x = TRUE, y = TRUE` (e.g. `cph(..., x = TRUE, y = TRUE)`) so rms::robcov() can form the sandwich.
      Received by 1:
        vcov = "CR0": cph
      ----
      error: spicy_invalid_input, spicy_error
        Cluster-robust SE for an rms `lrm` fit need the model matrices.
        i Refit with `x = TRUE, y = TRUE` (e.g. `lrm(..., x = TRUE, y = TRUE)`) so rms::robcov() can form the sandwich.
      Received by 2:
        vcov = "CR0": lrm, lrm_ordinal
      ----
      error: spicy_invalid_input, spicy_error
        Cluster-robust SE for an rms `ols` fit need the model matrices.
        i Refit with `x = TRUE, y = TRUE` (e.g. `ols(..., x = TRUE, y = TRUE)`) so rms::robcov() can form the sandwich.
      Received by 1:
        vcov = "CR0": ols
      ----
      error: spicy_invalid_input, spicy_error
        `vcov = "CR0"` is not available for this `lme` fit.
        x The fit uses other contrasts than the session default, and `clubSandwich::vcovCR()` rebuilds its design with the default ones: the variance would not match the coefficients.
        i Refit with the default contrasts, or set the same contrasts with `options(contrasts = )` before calling.
      Received by 1:
        vcov = "CR0": lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `vcov = "CR1"` is not available for this `lme` fit.
        x The fit uses other contrasts than the session default, and `clubSandwich::vcovCR()` rebuilds its design with the default ones: the variance would not match the coefficients.
        i Refit with the default contrasts, or set the same contrasts with `options(contrasts = )` before calling.
      Received by 1:
        vcov = "CR1": lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `vcov = "CR2"` is not available for this `lme` fit.
        x The fit uses other contrasts than the session default, and `clubSandwich::vcovCR()` rebuilds its design with the default ones: the variance would not match the coefficients.
        i Refit with the default contrasts, or set the same contrasts with `options(contrasts = )` before calling.
      Received by 1:
        vcov = "CR2": lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `vcov = "CR3"` is not available for this `lme` fit.
        x The fit uses other contrasts than the session default, and `clubSandwich::vcovCR()` rebuilds its design with the default ones: the variance would not match the coefficients.
        i Refit with the default contrasts, or set the same contrasts with `options(contrasts = )` before calling.
      Received by 1:
        vcov = "CR3": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `bam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `betareg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR0": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `clm` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR0": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "CR0": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "CR0": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR0": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "CR0": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR0": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "CR0": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `gam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR0": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "CR0": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "CR0": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `glmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR0": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR0": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `hurdle` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "CR0": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "CR0": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `lmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR0": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR0": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "CR0": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `mlogit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")` gives CR0; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "CR0": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `multinom` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR0": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "CR0": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `polr` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR0": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "CR0": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "CR0": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `rlm` models.
        i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR0": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `rq` models.
        i There is no cluster-robust sandwich for quantile regression: clubSandwich has no method for `rq`, and no estimating functions are available to build one.
        i Use `vcov = "bootstrap"` with `cluster =`: the wild gradient cluster bootstrap, the route available for clustered data.
      Received by 1:
        vcov = "CR0": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "CR0": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `survreg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR0": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR0": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "CR0": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR0": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `tobit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for `zeroinfl` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR0": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "CR0": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR0": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR0": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "CR0": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR0": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for this panel model (`plm`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "CR0": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not available for this panel model (`plm`).
        i For a weighted within model, the Satterthwaite df of CR0 and CR1 and the adjustment of CR2 and CR3 would come from clubSandwich, which reads a panel model without its weights; on the model with the effects as dummies, CR2 is another number and CR3 cannot be computed.
        i Use `vcov = "CR1S"`, tested on t(G - 1).
      Received by 1:
        vcov = "CR0": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR1": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR1": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "CR1": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `coxph` models.
        i The Lin-Wei sandwich of `coxph(cluster = )` is one cluster-robust estimator, with no small-sample factor: CR0.
        i This class supports: classical, CR0.
      Received by 3:
        vcov = "CR1": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR1": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "CR1": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "CR1": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "CR1": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "CR1": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "CR1": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `glmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "CR1": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "CR1": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `lmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR1": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR1": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 2:
        vcov = "CR1": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR1": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "CR1": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "CR1": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "CR1": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR1": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "CR1": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "CR1": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `rlm` models.
        i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR1": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `rq` models.
        i There is no cluster-robust sandwich for quantile regression: clubSandwich has no method for `rq`, and no estimating functions are available to build one.
        i Use `vcov = "bootstrap"` with `cluster =`: the wild gradient cluster bootstrap, the route available for clustered data.
      Received by 1:
        vcov = "CR1": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "CR1": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR1": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "CR1": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR1": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "CR1": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "CR1": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for this panel model (`plm`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "CR1": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not available for this panel model (`plm`).
        i For a weighted within model, the Satterthwaite df of CR0 and CR1 and the adjustment of CR2 and CR3 would come from clubSandwich, which reads a panel model without its weights; on the model with the effects as dummies, CR2 is another number and CR3 cannot be computed.
        i Use `vcov = "CR1S"`, tested on t(G - 1).
      Received by 1:
        vcov = "CR1": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is available for `lm` fits only.
        i "CR1S" reproduces Stata's `regress, vce(cluster)` (CR1S scaling, t(G-1)). Stata's ML commands use a different convention (G/(G-1) scaling, z), so the label would not match Stata output for a glm.
        i Use `vcov = "CR2"` (Bell-McCaffrey with Satterthwaite df, the recommended default) or "CR0"-"CR3" with `cluster`.
      Received by 9:
        vcov = "CR1S": brglm_mean, brglm_ml, glm.nb, glm_gamma, glm_gaussian,
            glm_logit, glm_poisson, glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1S": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR1S": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `bam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `betareg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `clm` models.
        i "CR1S" is the scaling of a linear regression. For a model fitted by maximum likelihood, Stata's `vce(cluster)` is "CR1".
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR1S": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "CR1S": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `coxph` models.
        i The Lin-Wei sandwich of `coxph(cluster = )` is one cluster-robust estimator, with no small-sample factor: CR0.
        i This class supports: classical, CR0.
      Received by 3:
        vcov = "CR1S": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1S": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR1S": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "CR1S": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1S": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "CR1S": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1S": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "CR1S": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `gam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR1S": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "CR1S": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "CR1S": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `glmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR1S": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1S": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `hurdle` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "CR1S": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "CR1S": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1S": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1S": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1S": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "CR1S": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR1S": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR1S": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 2:
        vcov = "CR1S": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR1S": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "CR1S": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `mlogit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "CR1S": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `multinom` models.
        i "CR1S" is the scaling of a linear regression. For a model fitted by maximum likelihood, Stata's `vce(cluster)` is "CR1".
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR1S": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "CR1S": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR1S": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR1S": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `polr` models.
        i "CR1S" is the scaling of a linear regression. For a model fitted by maximum likelihood, Stata's `vce(cluster)` is "CR1".
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR1S": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "CR1S": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "CR1S": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `rlm` models.
        i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR1S": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `rq` models.
        i There is no cluster-robust sandwich for quantile regression: clubSandwich has no method for `rq`, and no estimating functions are available to build one.
        i Use `vcov = "bootstrap"` with `cluster =`: the wild gradient cluster bootstrap, the route available for clustered data.
      Received by 1:
        vcov = "CR1S": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "CR1S": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `survreg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR1S": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR1S": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "CR1S": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR1S": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `tobit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `vglm` models.
        i "CR1S" is the scaling of a linear regression. For a model fitted by maximum likelihood, Stata's `vce(cluster)` is "CR1".
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "CR1S": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for `zeroinfl` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR1S": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "CR1S": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1S": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1S": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "CR1S": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "CR1S": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR1S": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not available for this panel model (`plm`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "CR1S": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR2": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR2": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `bam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `betareg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR2": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR2": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "CR2": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `coxph` models.
        i The Lin-Wei sandwich of `coxph(cluster = )` is one cluster-robust estimator, with no small-sample factor: CR0.
        i This class supports: classical, CR0.
      Received by 3:
        vcov = "CR2": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR2": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR2": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "CR2": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR2": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "CR2": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR2": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "CR2": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `gam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR2": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "CR2": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "CR2": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `glmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR2": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR2": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `hurdle` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "CR2": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "CR2": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `lmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR2": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR2": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 2:
        vcov = "CR2": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR2": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "CR2": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `mlogit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical-Bias-Reduced")` gives CR2; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "CR2": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR2": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "CR2": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR2": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR2": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR2": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "CR2": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "CR2": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `rlm` models.
        i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR2": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `rq` models.
        i There is no cluster-robust sandwich for quantile regression: clubSandwich has no method for `rq`, and no estimating functions are available to build one.
        i Use `vcov = "bootstrap"` with `cluster =`: the wild gradient cluster bootstrap, the route available for clustered data.
      Received by 1:
        vcov = "CR2": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "CR2": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `survreg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR2": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR2": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "CR2": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR2": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `tobit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "CR2": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for `zeroinfl` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR2": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "CR2": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR2": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR2": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "CR2": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich has one score per cluster, the gradient of the cluster's marginal log-likelihood: with no residuals and no hat values, the CR2 and CR3 corrections cannot be formed.
        i Use `vcov = "CR0"` or `"CR1"`.
      Received by 7:
        vcov = "CR2": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR2": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this panel model (`plm`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "CR2": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this panel model (`plm`).
        i For a weighted within model, the Satterthwaite df of CR0 and CR1 and the adjustment of CR2 and CR3 would come from clubSandwich, which reads a panel model without its weights; on the model with the effects as dummies, CR2 is another number and CR3 cannot be computed.
        i Use `vcov = "CR1S"`, tested on t(G - 1).
      Received by 1:
        vcov = "CR2": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not available for this panel model (`plm`).
        i The bias-reduced CR2 and CR3 are not computed for a panel model with instruments: the computation available for them (clubSandwich) misses the first stage.
        i Use "CR0", "CR1" or "CR1S".
      Received by 1:
        vcov = "CR2": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR3": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `Glm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR3": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `bam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `betareg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR3": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR3": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "CR3": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `coxph` models.
        i The Lin-Wei sandwich of `coxph(cluster = )` is one cluster-robust estimator, with no small-sample factor: CR0.
        i This class supports: classical, CR0.
      Received by 3:
        vcov = "CR3": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR3": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `cph` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR3": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "CR3": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR3": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "CR3": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR3": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "CR3": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `gam` models.
        i spicy computes one cluster-robust estimator for mgcv fits, from their GLM score and penalized covariance: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR3": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "CR3": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "CR3": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `glmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "CR3": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "CR3": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `hurdle` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "CR3": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "CR3": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `lmrob` models.
        i No cluster-robust variance is validated for this estimator: clubSandwich has no method for it and would compute the variance of a weighted least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR3": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "CR3": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 2:
        vcov = "CR3": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `lrm` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "CR3": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "CR3": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `mlogit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical-Jackknife")` gives CR3; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "CR3": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR3": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "CR3": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This class supports: classical, CR0.
      Received by 1:
        vcov = "CR3": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `ols` models.
        i An rms fit has one cluster-robust estimator here: CR0, the sandwich without a small-sample factor.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "CR3": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "CR3": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "CR3": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "CR3": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `rlm` models.
        i clubSandwich has no `rlm` method: it would compute the cluster-robust variance of a least-squares fit.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "CR3": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `rq` models.
        i There is no cluster-robust sandwich for quantile regression: clubSandwich has no method for `rq`, and no estimating functions are available to build one.
        i Use `vcov = "bootstrap"` with `cluster =`: the wild gradient cluster bootstrap, the route available for clustered data.
      Received by 1:
        vcov = "CR3": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "CR3": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `survreg` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 3:
        vcov = "CR3": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR3": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "CR3": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "CR3": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `tobit` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "CR3": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for `zeroinfl` models.
        i sandwich::vcovCL() computes one cluster-robust estimator for this class: CR1, the CR0 sandwich scaled by G/(G-1).
        i This class supports: classical, CR1.
      Received by 1:
        vcov = "CR3": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "CR3": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR3": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR3": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "CR3": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich has one score per cluster, the gradient of the cluster's marginal log-likelihood: with no residuals and no hat values, the CR2 and CR3 corrections cannot be formed.
        i Use `vcov = "CR0"` or `"CR1"`.
      Received by 7:
        vcov = "CR3": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "CR3": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this panel model (`plm`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "CR3": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this panel model (`plm`).
        i For a weighted within model, the Satterthwaite df of CR0 and CR1 and the adjustment of CR2 and CR3 would come from clubSandwich, which reads a panel model without its weights; on the model with the effects as dummies, CR2 is another number and CR3 cannot be computed.
        i Use `vcov = "CR1S"`, tested on t(G - 1).
      Received by 1:
        vcov = "CR3": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not available for this panel model (`plm`).
        i The bias-reduced CR2 and CR3 are not computed for a panel model with instruments: the computation available for them (clubSandwich) misses the first stage.
        i Use "CR0", "CR1" or "CR1S".
      Received by 1:
        vcov = "CR3": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC0": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC0": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC0": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC0": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC0": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC0": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC0": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC0": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC0": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC0": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC0": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC0": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC0": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC0": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC0": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC0": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC0": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC0": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC0": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC0": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC0": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC0": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC0": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC0": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC0": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC0": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC0": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC0": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC0": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC0": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC0": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC0": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC0": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC0": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC0": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC0": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC0": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC0": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC0": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC0": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC0": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC0": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC0": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC0": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC0": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC0": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC0": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC0": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC0": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC0": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC0": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC0": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC0": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC0": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC0": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC0": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC1": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC1": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC1": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC1": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC1": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `clm` models.
        i HC1 scales HC0 by n / (n - k), a factor defined for a model with one equation.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC1": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC1": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC1": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC1": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC1": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC1": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC1": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC1": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC1": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC1": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC1": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC1": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC1": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC1": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC1": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC1": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC1": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC1": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC1": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC1": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC1": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC1": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC1": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC1": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC1": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC1": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC1": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC1": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC1": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `multinom` models.
        i HC1 scales HC0 by n / (n - k), a factor defined for a model with one equation.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC1": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC1": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC1": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC1": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `polr` models.
        i HC1 scales HC0 by n / (n - k), a factor defined for a model with one equation.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC1": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC1": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC1": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC1": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC1": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC1": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC1": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC1": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC1": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC1": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC1": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `vglm` models.
        i HC1 scales HC0 by n / (n - k), a factor defined for a model with one equation.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "HC1": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC1": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC1": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC1": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC1": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC1": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC1": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC1": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC1": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC1": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC1": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC2": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC2": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC2": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC2": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC2": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC2": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC2": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC2": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC2": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC2": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC2": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC2": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC2": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC2": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC2": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC2": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC2": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC2": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC2": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC2": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC2": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC2": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC2": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC2": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC2": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC2": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC2": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC2": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC2": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC2": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC2": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC2": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC2": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC2": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC2": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC2": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC2": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC2": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC2": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC2": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC2": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC2": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC2": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC2": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC2": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC2": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC2": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC2": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC2": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "HC2": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC2": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC2": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC2": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC2": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for an `AER::ivreg()` fit.
        i HC2-HC5 weight each residual by its leverage, which `ivreg::ivreg()` and `estimatr::iv_robust()` take from the second stage and `AER::ivreg()` from both (standard errors up to 6 percent apart). Refit with `ivreg::ivreg()`, which gives the same estimates.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "HC2": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC2": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC2": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC2": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC2": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC2": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC2": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC3": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC3": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC3": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC3": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC3": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC3": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC3": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC3": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC3": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC3": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC3": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC3": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC3": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC3": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC3": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC3": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC3": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC3": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC3": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC3": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC3": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC3": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC3": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC3": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC3": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC3": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC3": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC3": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC3": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC3": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC3": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC3": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC3": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC3": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC3": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC3": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC3": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC3": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC3": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC3": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC3": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC3": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC3": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC3": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC3": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC3": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC3": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC3": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC3": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "HC3": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC3": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC3": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC3": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC3": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for an `AER::ivreg()` fit.
        i HC2-HC5 weight each residual by its leverage, which `ivreg::ivreg()` and `estimatr::iv_robust()` take from the second stage and `AER::ivreg()` from both (standard errors up to 6 percent apart). Refit with `ivreg::ivreg()`, which gives the same estimates.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "HC3": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC3": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC3": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC3": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC3": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC3": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC3": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC4": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC4": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC4": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC4": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC4": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC4": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC4": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC4": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC4": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC4": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC4": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC4": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC4": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC4": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC4": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC4": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC4": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC4": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC4": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC4": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC4": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC4": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC4": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC4": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC4": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC4": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC4": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC4": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC4": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC4": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC4": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC4": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC4": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC4": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC4": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC4": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC4": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC4": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC4": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC4": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC4": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC4": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC4": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC4": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC4": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC4": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC4": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC4": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC4": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "HC4": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC4": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC4": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC4": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC4": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for an `AER::ivreg()` fit.
        i HC2-HC5 weight each residual by its leverage, which `ivreg::ivreg()` and `estimatr::iv_robust()` take from the second stage and `AER::ivreg()` from both (standard errors up to 6 percent apart). Refit with `ivreg::ivreg()`, which gives the same estimates.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "HC4": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC4": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC4": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC4": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC4": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC4": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC4": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "HC5": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC5": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "HC5": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "HC5": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC5": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `clm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC5": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "HC5": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "HC5": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "HC5": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "HC5": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "HC5": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC5": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "HC5": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC5": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "HC5": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "HC5": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "HC5": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "HC5": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `glmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "HC5": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC5": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC5": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "HC5": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "HC5": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC5": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC5": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "HC5": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "HC5": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lmrob` models.
        i sandwich has no score function for this robust estimator. The table shows the variance the fit computed.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC5": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "HC5": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "HC5": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "HC5": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "HC5": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `mlogit` models.
        i sandwich::vcovHC() computes a result for mlogit but silently mis-scales the meat for its per-chooser score structure.
        i Cluster-robust "CR1" with `cluster` is supported for this class.
      Received by 1:
        vcov = "HC5": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "HC5": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `multinom` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC5": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "HC5": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "HC5": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "HC5": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `polr` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR1.
      Received by 1:
        vcov = "HC5": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `pvgam` models.
        i The smooth terms of `vgam()` are penalized: the scores of the fit do not sum to 0 at its estimates. `mgcv::gam()` fits such smooths and has "CR1".
        i This class supports: classical.
      Received by 1:
        vcov = "HC5": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `rivreg` models.
        i The scores sandwich reads for this fit leave out its robustness weights: they are those of two-stage least squares.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "HC5": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `rlm` models.
        i sandwich builds these estimators for `rlm` from its psi function and takes the leverages of HC2-HC5 from the last reweighted least-squares step. spicy has not validated them for an M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "HC5": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `rq` models.
        i Quantile regression has no working residuals or hat values, so the HC* meat cannot be formed.
        i It carries its own sandwich family instead: "nid" (the default) is the heteroskedasticity-robust estimator here -- a sparsity-based quantile sandwich, not an HC variant under another name. "iid", "ker" and "rank" are the other estimators.
      Received by 1:
        vcov = "HC5": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC5": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "HC5": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC5": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "HC5": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "HC5": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "HC5": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `vglm` models.
        i This estimator corrects each residual by its leverage, which is not defined for a model with several linear predictors.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "HC5": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "HC5": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for a `clm` fit with a scale or nominal component.
        i `ordinal` provides no estimating functions for the scale / nominal parts, so no sandwich can be built. A plain proportional-odds `clm` supports "CR1" with `cluster`.
        i Use the model-based default, or refit without `scale` / `nominal`.
      Received by 2:
        vcov = "HC5": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for a negative-binomial `hurdle` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC5": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for a negative-binomial `zeroinfl` fit.
        i The sandwich of these fits leaves out the score of theta, so it is not the full sandwich of the fit.
        i Fit the model with glmmTMB, family `nbinom2` with `ziformula` (`truncated_nbinom2` for a hurdle), for which spicy computes the full sandwich with `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC5": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for an `AER::ivreg()` fit.
        i HC2-HC5 weight each residual by its leverage, which `ivreg::ivreg()` and `estimatr::iv_robust()` take from the second stage and `AER::ivreg()` from both (standard errors up to 6 percent apart). Refit with `ivreg::ivreg()`, which gives the same estimates.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "HC5": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this `glmmTMB` fit.
        i Observations that share random effects have no scores of their own, so there is no per-observation (HC) sandwich.
        i Use `vcov = "CR0"` or `"CR1"`, clustered by default on the top-level grouping factor.
      Received by 7:
        vcov = "HC5": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "HC5": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "HC5": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "HC5": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor) or `"CR1"`, without `cluster` or with `cluster = ~<individual index>`.
      Received by 6:
        vcov = "HC5": plm_fd, plm_iv, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not available for this panel model (`plm`).
        i For panel data the heteroskedasticity-robust variance is the cluster-robust variance by individual, which is also robust to serial correlation within an individual (Stata's `xtreg, vce(robust)` is `vce(cluster panelvar)`).
        i Use `vcov = "CR1S"` (Stata's small-sample factor), without `cluster` or with `cluster = ~<individual index>`.
      Received by 1:
        vcov = "HC5": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "bootstrap": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "bootstrap": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "bootstrap": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "bootstrap": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "bootstrap": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "bootstrap": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "bootstrap": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "bootstrap": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "bootstrap": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "bootstrap": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "bootstrap": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "bootstrap": fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "bootstrap": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "bootstrap": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "bootstrap": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "bootstrap": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "bootstrap": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "bootstrap": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "bootstrap": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `glmrob` models.
        i spicy never refits a robustbase model: the S step of `lmrob()` draws random subsamples, so each refit would give other estimates.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "bootstrap": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "bootstrap": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "bootstrap": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "bootstrap": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "bootstrap": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `ivreg` models.
        i The resamplers refit an `lm()`, not the two-stage least-squares model.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "bootstrap": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `ivreg` models.
        i The resamplers refit an `lm()`, not the two-stage least-squares model.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "bootstrap": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "bootstrap": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "bootstrap": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "bootstrap": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "bootstrap": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "bootstrap": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lmrob` models.
        i spicy never refits a robustbase model: the S step of `lmrob()` draws random subsamples, so each refit would give other estimates.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "bootstrap": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "bootstrap": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "bootstrap": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "bootstrap": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "bootstrap": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "bootstrap": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "bootstrap": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "bootstrap": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "bootstrap": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "bootstrap": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "bootstrap": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "bootstrap": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `pvgam` models.
        i The resamplers refit `lm()` and `glm()` models only.
        i This class supports: classical.
      Received by 1:
        vcov = "bootstrap": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `rivreg` models.
        i The bootstrap and the jackknife refit an `lm()`, not the two-stage M-estimator.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "bootstrap": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `rlm` models.
        i The bootstrap and the jackknife refit by least squares, not by the M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "bootstrap": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "bootstrap": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "bootstrap": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "bootstrap": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "bootstrap": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "bootstrap": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "bootstrap": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `vglm` models.
        i The resamplers refit `lm()` and `glm()` models only.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "bootstrap": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "bootstrap": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "bootstrap": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "bootstrap": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "bootstrap": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "bootstrap": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "bootstrap": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR0", "CR1" or "CR1S".
      Received by 1:
        vcov = "bootstrap": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR0", "CR1", "CR2", "CR3" or "CR1S".
      Received by 5:
        vcov = "bootstrap": plm_fd, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR1S".
      Received by 1:
        vcov = "bootstrap": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "iid": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "iid": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "iid": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "iid": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "iid": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "iid": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "iid": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "iid": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "iid": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "iid": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "iid": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "iid": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "iid": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "iid": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "iid": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "iid": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "iid": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "iid": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `glm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 6:
        vcov = "iid": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "iid": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `glmrob` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "iid": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "iid": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "iid": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "iid": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "iid": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `ivreg` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "iid": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `ivreg` models.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "iid": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "iid": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S, bootstrap, jackknife. See ?table_regression_lm.
      Received by 2:
        vcov = "iid": lm, lm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "iid": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "iid": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "iid": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "iid": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lmrob` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "iid": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "iid": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "iid": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "iid": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "iid": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "iid": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "iid": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "iid": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `negbin` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 1:
        vcov = "iid": glm.nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "iid": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "iid": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "iid": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "iid": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `pvgam` models.
        i This class supports: classical.
      Received by 1:
        vcov = "iid": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `rivreg` models.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "iid": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `rlm` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "iid": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "iid": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "iid": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "iid": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "iid": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "iid": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "iid": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `vglm` models.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "iid": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "iid": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "iid": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "iid": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "iid": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "iid": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this panel model (`plm`).
        i This class supports: classical, CR0, CR1, CR2, CR3, CR1S.
      Received by 5:
        vcov = "iid": plm_fd, plm_pooling, plm_random, plm_twoways, plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR0, CR1, CR1S. Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "iid": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR1S. Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "iid": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not available for this panel model (`plm`).
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "iid": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "jackknife": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "jackknife": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "jackknife": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "jackknife": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "jackknife": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "jackknife": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "jackknife": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "jackknife": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "jackknife": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "jackknife": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "jackknife": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "jackknife": fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "jackknife": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "jackknife": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "jackknife": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "jackknife": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "jackknife": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "jackknife": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "jackknife": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `glmrob` models.
        i spicy never refits a robustbase model: the S step of `lmrob()` draws random subsamples, so each refit would give other estimates.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "jackknife": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "jackknife": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "jackknife": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "jackknife": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "jackknife": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `ivreg` models.
        i The resamplers refit an `lm()`, not the two-stage least-squares model.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "jackknife": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `ivreg` models.
        i The resamplers refit an `lm()`, not the two-stage least-squares model.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "jackknife": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "jackknife": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "jackknife": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "jackknife": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "jackknife": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "jackknife": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lmrob` models.
        i spicy never refits a robustbase model: the S step of `lmrob()` draws random subsamples, so each refit would give other estimates.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "jackknife": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "jackknife": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "jackknife": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "jackknife": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "jackknife": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "jackknife": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "jackknife": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "jackknife": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "jackknife": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "jackknife": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "jackknife": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "jackknife": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `pvgam` models.
        i The resamplers refit `lm()` and `glm()` models only.
        i This class supports: classical.
      Received by 1:
        vcov = "jackknife": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `rivreg` models.
        i The bootstrap and the jackknife refit an `lm()`, not the two-stage M-estimator.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "jackknife": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `rlm` models.
        i The bootstrap and the jackknife refit by least squares, not by the M-estimator.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "jackknife": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `rq` models.
        i The leave-one-out jackknife is inconsistent for non-smooth estimators: the quantile objective is not differentiable, so dropping one observation can move the fit discontinuously.
        i Use `vcov = "bootstrap"` (quantreg's own xy-pair resampling), or the analytic "nid" / "ker" sandwiches.
      Received by 1:
        vcov = "jackknife": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "jackknife": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "jackknife": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "jackknife": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "jackknife": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "jackknife": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "jackknife": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `vglm` models.
        i The resamplers refit `lm()` and `glm()` models only.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "jackknife": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "jackknife": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "jackknife": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "jackknife": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "jackknife": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "jackknife": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i A between model has one row per individual: its classical variance is the only one the table reports.
      Received by 1:
        vcov = "jackknife": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR0", "CR1" or "CR1S".
      Received by 1:
        vcov = "jackknife": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR0", "CR1", "CR2", "CR3" or "CR1S".
      Received by 5:
        vcov = "jackknife": plm_fd, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not available for this panel model (`plm`).
        i The resamplers refit an `lm()`, not the panel model.
        i Use a cluster-robust variance: "CR1S".
      Received by 1:
        vcov = "jackknife": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `Glm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "kenward-roger": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `Glm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "kenward-roger": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `bam` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "kenward-roger": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `betareg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "kenward-roger": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `brglmFit` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "kenward-roger": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `clm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "kenward-roger": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `clm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "kenward-roger": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `clmm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "kenward-roger": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `coxph` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "kenward-roger": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `cph` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "kenward-roger": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `cph` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "kenward-roger": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "kenward-roger": fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `flac` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "kenward-roger": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `flexsurvreg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "kenward-roger": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `flic` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "kenward-roger": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `gam` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "kenward-roger": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `gam` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "kenward-roger": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "kenward-roger": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `glm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 6:
        vcov = "kenward-roger": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `glmerMod` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "kenward-roger": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `glmrob` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "kenward-roger": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `gls` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "kenward-roger": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `hurdle` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "kenward-roger": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `hurdle` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "kenward-roger": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "kenward-roger": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `ivreg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "kenward-roger": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `ivreg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "kenward-roger": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "kenward-roger": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S, bootstrap, jackknife. See ?table_regression_lm.
      Received by 2:
        vcov = "kenward-roger": lm, lm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lme` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "kenward-roger": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lme` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "kenward-roger": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lmrob` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "kenward-roger": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `logistf` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "kenward-roger": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lrm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "kenward-roger": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `lrm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "kenward-roger": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `mblogit` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "kenward-roger": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `mlogit` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "kenward-roger": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "kenward-roger": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `multinom` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "kenward-roger": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `negbin` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 1:
        vcov = "kenward-roger": glm.nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `nls` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "kenward-roger": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `ols` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "kenward-roger": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `ols` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "kenward-roger": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `polr` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "kenward-roger": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `pvgam` models.
        i This class supports: classical.
      Received by 1:
        vcov = "kenward-roger": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `rivreg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "kenward-roger": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `rlm` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "kenward-roger": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `rq` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, nid, iid, ker, rank, bootstrap. See ?table_regression_quantile.
      Received by 1:
        vcov = "kenward-roger": rq
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `selection` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "kenward-roger": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `survreg` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "kenward-roger": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "kenward-roger": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "kenward-roger": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "kenward-roger": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `tobit` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "kenward-roger": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `vglm` models.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "kenward-roger": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `zeroinfl` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "kenward-roger": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for `zeroinfl` models.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "kenward-roger": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this `glmmTMB` fit.
        i The Kenward-Roger method is available for the linear mixed models of `lme4::lmer()` and `lmerTest::lmer()`, fitted by REML.
      Received by 9:
        vcov = "kenward-roger": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal,
            glmmTMB_reml, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this `lmerMod` fit.
        i The Kenward-Roger method is defined for a fit by REML, and this one is by maximum likelihood.
        i Refit with `REML = TRUE`, the default of `lmer()`.
      Received by 1:
        vcov = "kenward-roger": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this panel model (`plm`).
        i This class supports: classical, CR0, CR1, CR2, CR3, CR1S.
      Received by 5:
        vcov = "kenward-roger": plm_fd, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR0, CR1, CR1S. Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "kenward-roger": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR1S. Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "kenward-roger": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not available for this panel model (`plm`).
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "kenward-roger": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "ker": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "ker": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "ker": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "ker": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "ker": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "ker": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "ker": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "ker": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "ker": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "ker": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "ker": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "ker": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "ker": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "ker": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "ker": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "ker": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "ker": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "ker": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `glm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 6:
        vcov = "ker": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "ker": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `glmrob` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "ker": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "ker": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "ker": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "ker": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "ker": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `ivreg` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "ker": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `ivreg` models.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "ker": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "ker": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S, bootstrap, jackknife. See ?table_regression_lm.
      Received by 2:
        vcov = "ker": lm, lm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "ker": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "ker": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "ker": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "ker": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lmrob` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "ker": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "ker": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "ker": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "ker": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "ker": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "ker": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "ker": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "ker": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `negbin` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 1:
        vcov = "ker": glm.nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "ker": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "ker": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "ker": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "ker": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `pvgam` models.
        i This class supports: classical.
      Received by 1:
        vcov = "ker": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `rivreg` models.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "ker": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `rlm` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "ker": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "ker": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "ker": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "ker": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "ker": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "ker": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "ker": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `vglm` models.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "ker": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "ker": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "ker": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "ker": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "ker": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "ker": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this panel model (`plm`).
        i This class supports: classical, CR0, CR1, CR2, CR3, CR1S.
      Received by 5:
        vcov = "ker": plm_fd, plm_pooling, plm_random, plm_twoways, plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR0, CR1, CR1S. Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "ker": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR1S. Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "ker": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not available for this panel model (`plm`).
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "ker": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "nid": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "nid": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "nid": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "nid": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "nid": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "nid": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "nid": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "nid": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "nid": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "nid": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "nid": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "nid": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "nid": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "nid": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "nid": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "nid": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "nid": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "nid": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `glm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 6:
        vcov = "nid": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "nid": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `glmrob` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "nid": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "nid": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "nid": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "nid": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "nid": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `ivreg` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "nid": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `ivreg` models.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "nid": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "nid": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S, bootstrap, jackknife. See ?table_regression_lm.
      Received by 2:
        vcov = "nid": lm, lm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "nid": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "nid": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "nid": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "nid": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lmrob` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "nid": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "nid": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "nid": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "nid": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "nid": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "nid": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "nid": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "nid": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `negbin` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 1:
        vcov = "nid": glm.nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "nid": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "nid": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "nid": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "nid": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `pvgam` models.
        i This class supports: classical.
      Received by 1:
        vcov = "nid": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `rivreg` models.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "nid": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `rlm` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "nid": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "nid": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "nid": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "nid": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "nid": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "nid": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "nid": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `vglm` models.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "nid": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "nid": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "nid": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "nid": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "nid": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "nid": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this panel model (`plm`).
        i This class supports: classical, CR0, CR1, CR2, CR3, CR1S.
      Received by 5:
        vcov = "nid": plm_fd, plm_pooling, plm_random, plm_twoways, plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR0, CR1, CR1S. Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "nid": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR1S. Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "nid": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not available for this panel model (`plm`).
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "nid": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `Glm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 1:
        vcov = "rank": rms_Glm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `Glm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "rank": rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `bam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 1:
        vcov = "rank": bam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `betareg` models.
        i This class supports: classical, CR1. See ?table_regression_betareg.
      Received by 1:
        vcov = "rank": betareg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `brglmFit` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "rank": brglm_mean, brglm_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `clm` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "rank": clm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `clm` models.
        i This fit supports: classical. Its class also supports HC0, CR1 (classical only with scale or nominal terms). See ?table_regression_ordinal.
      Received by 2:
        vcov = "rank": clm_nominal, clm_scale
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `clmm` models.
        i This class supports: classical. See ?table_regression_ordinal.
      Received by 1:
        vcov = "rank": clmm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `coxph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 3:
        vcov = "rank": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `cph` models.
        i This class supports: classical, CR0. See ?table_regression_survival.
      Received by 1:
        vcov = "rank": cph_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `cph` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_survival.
      Received by 1:
        vcov = "rank": cph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `fixest` models.
        i fixest computes its own standard errors, which spicy reports unchanged; the footer names the estimator the fit carries.
        i Choose it through fixest: at estimation with `fixest::feols(..., vcov = ~cluster_var)` or `vcov = "hetero"`, or afterwards with `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        vcov = "rank": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `flac` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "rank": flac
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `flexsurvreg` models.
        i This class supports: classical. See ?table_regression_survival.
      Received by 1:
        vcov = "rank": flexsurvreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `flic` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "rank": flic
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `gam` models.
        i This class supports: classical, CR1. See ?table_regression_gam.
      Received by 3:
        vcov = "rank": gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `gam` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for an mgcv extended family other than nb). See ?table_regression_gam.
      Received by 1:
        vcov = "rank": gam_betar
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `geeglm` models.
        i GEE inference is robust by construction: the fit's own sandwich standard errors, clustered on its `id =` variable, are the default display.
        i To change the estimator, refit with geeglm's `std.err =` option ("san.se", "jack", "j1s", "fij"); spicy reads the fit's choice.
      Received by 1:
        vcov = "rank": geeglm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `glm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 6:
        vcov = "rank": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `glmerMod` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 2:
        vcov = "rank": glmer, glmer_nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `glmrob` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 1:
        vcov = "rank": glmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `gls` models.
        i This class supports: classical. See ?table_regression_mixed.
      Received by 1:
        vcov = "rank": gls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `hurdle` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "rank": hurdle
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `hurdle` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "rank": hurdle_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `iv_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::iv_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 1:
        vcov = "rank": iv_robust
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `ivreg` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S. See ?table_regression_iv.
      Received by 1:
        vcov = "rank": ivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `ivreg` models.
        i This fit supports: classical, HC0, HC1, CR0, CR1, CR2, CR3, CR1S. Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit). See ?table_regression_iv.
      Received by 1:
        vcov = "rank": ivreg_AER
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lm_robust` models.
        i estimatr fixes the variance estimator at fit time and spicy reports the fit's own standard errors unchanged.
        i Refit with the standard errors you want: `estimatr::lm_robust(..., se_type = "HC3")`, or `se_type = "CR2"` with `clusters =`.
      Received by 2:
        vcov = "rank": lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lm` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, CR1S, bootstrap, jackknife. See ?table_regression_lm.
      Received by 2:
        vcov = "rank": lm, lm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lme` models.
        i This class supports: classical, CR0, CR1, CR2, CR3. See ?table_regression_mixed.
      Received by 1:
        vcov = "rank": lme
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lme` models.
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's). See ?table_regression_mixed.
      Received by 1:
        vcov = "rank": lme_contrasts
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lmerMod` models.
        i This class supports: classical, CR0, CR1, CR2, CR3, kenward-roger. See ?table_regression_mixed.
      Received by 1:
        vcov = "rank": lmer
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lmerMod` models.
        i This fit supports: classical, CR0, CR1, CR2, CR3. Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance). See ?table_regression_mixed.
      Received by 1:
        vcov = "rank": lmer_ml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lmrob` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "rank": lmrob
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `logistf` models.
        i This class supports: classical. See ?table_regression_glm.
      Received by 2:
        vcov = "rank": logistf, logistf_wald
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lrm` models.
        i This class supports: classical, CR0. See ?table_regression_glm.
      Received by 2:
        vcov = "rank": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `lrm` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_glm.
      Received by 2:
        vcov = "rank": lrm, lrm_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `mblogit` models.
        i This class supports: classical. See ?table_regression_multinomial.
      Received by 1:
        vcov = "rank": mblogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `mlogit` models.
        i This class supports: classical, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "rank": mlogit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `mmrm` models.
        i The variance of an mmrm fit is chosen when the model is fitted, and the table shows the one the fit carries.
        i Refit the model: `mmrm(..., vcov = "Empirical")`, `"Empirical-Bias-Reduced"` or `"Empirical-Jackknife"` give the CR0, CR2 or CR3 sandwich by subject; `method = "Kenward-Roger"` gives the Kenward-Roger adjustment.
      Received by 2:
        vcov = "rank": mmrm, mmrm_empirical
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `multinom` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_multinomial.
      Received by 1:
        vcov = "rank": multinom
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `negbin` models.
        i This class supports: classical, HC0, HC1, HC2, HC3, HC4, HC5, CR0, CR1, CR2, CR3, bootstrap, jackknife. See ?table_regression_glm.
      Received by 1:
        vcov = "rank": glm.nb
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `nls` models.
        i This class supports: classical. See ?table_regression_nls.
      Received by 1:
        vcov = "rank": nls
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `ols` models.
        i This class supports: classical, CR0. See ?table_regression_lm.
      Received by 1:
        vcov = "rank": ols_xy
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `ols` models.
        i This fit supports: classical. Its class also supports CR0 (classical only without x = TRUE, y = TRUE). See ?table_regression_lm.
      Received by 1:
        vcov = "rank": ols
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `polr` models.
        i This class supports: classical, HC0, CR1. See ?table_regression_ordinal.
      Received by 1:
        vcov = "rank": polr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `pvgam` models.
        i This class supports: classical.
      Received by 1:
        vcov = "rank": pvgam
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `rivreg` models.
        i This class supports: classical. See ?table_regression_iv.
      Received by 1:
        vcov = "rank": rivreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `rlm` models.
        i This class supports: classical. See ?table_regression_lm.
      Received by 1:
        vcov = "rank": rlm
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `selection` models.
        i This class supports: classical. See ?table_regression_tobit.
      Received by 1:
        vcov = "rank": selection
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `survreg` models.
        i This class supports: classical, CR1. See ?table_regression_survival.
      Received by 3:
        vcov = "rank": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `svycoxph` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "rank": svycoxph
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `svyglm` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 3:
        vcov = "rank": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `svyolr` models.
        i The fit's own design-based (Taylor / replicate) variance is already the robust variance for the declared design.
        i To account for clustering, declare it in the design: survey::svydesign(ids = ~cluster, ...), then refit.
      Received by 1:
        vcov = "rank": svyolr
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `tobit` models.
        i This class supports: classical, CR1. See ?table_regression_tobit.
      Received by 1:
        vcov = "rank": tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `vglm` models.
        i This class supports: classical, HC0, CR0, CR1.
      Received by 6:
        vcov = "rank": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `zeroinfl` models.
        i This class supports: classical, CR1. See ?table_regression_counts.
      Received by 1:
        vcov = "rank": zeroinfl
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for `zeroinfl` models.
        i This fit supports: classical. Its class also supports CR1 (classical only for a negative-binomial part). See ?table_regression_counts.
      Received by 1:
        vcov = "rank": zeroinfl_negbin
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this `glmmTMB` fit.
        i This class supports `vcov = "classical"`, `"CR0"` and `"CR1"`.
      Received by 7:
        vcov = "rank": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich does not cover the cut-points of the ordinal family.
      Received by 1:
        vcov = "rank": glmmTMB_ordinal
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this `glmmTMB` fit.
        i glmmTMB's sandwich is defined for maximum-likelihood fits only.
        i Refit with `REML = FALSE` to use `vcov = "CR0"` or `"CR1"`.
      Received by 1:
        vcov = "rank": glmmTMB_reml
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this panel model (`plm`).
        i This class supports: classical, CR0, CR1, CR2, CR3, CR1S.
      Received by 5:
        vcov = "rank": plm_fd, plm_pooling, plm_random, plm_twoways, plm_within
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR0, CR1, CR1S. Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "rank": plm_iv
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this panel model (`plm`).
        i This fit supports: classical, CR1S. Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "rank": plm_weighted
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not available for this panel model (`plm`).
        i This fit supports: classical. Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "rank": plm_between

# the refusals of the vcov sweep keep their text and class: Stan

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR0": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR0"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR0": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR1": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR1": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR1S": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR1S"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR1S": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR2": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR2"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR2": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR3": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "CR3"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "CR3": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC0": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC0"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC0": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC1": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC1"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC1": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC2": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC2"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC2": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC3": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC3"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC3": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC4": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC4"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC4": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC5": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "HC5"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "HC5": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "bootstrap": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "bootstrap"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "bootstrap": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "iid": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "iid"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "iid": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "jackknife": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "jackknife"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "jackknife": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "kenward-roger": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "kenward-roger"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "kenward-roger": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "ker": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "ker"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "ker": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "nid": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "nid"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "nid": stanreg
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not defined for Bayesian fits (`brmsfit`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "rank": brmsfit
      ----
      error: spicy_unsupported_vcov, spicy_error
        `vcov = "rank"` is not defined for Bayesian fits (`stanreg`).
        i A posterior has no sandwich analog: the displayed uncertainty comes from the posterior draws, not from an estimating equation.
        i Model the clustering or heteroskedasticity instead (rstanarm::stan_glmer(), brms group-level or distributional terms).
      Received by 1:
        vcov = "rank": stanreg

# the cluster and unknown-vcov messages keep their text and class

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_invalid_input, spicy_error
        Model 1: `cluster` is not used for `geeglm` models.
        i Clustering in GEE is defined by the model's own `id =` argument, and the sandwich covariance over those clusters is already the default inference.
        i Refit with a different `id =` to change the clustering.
      Received by 1:
        cluster with vcov = "classical": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Model 1: `cluster` is not used for `mmrm` models.
        i The clusters of an mmrm fit are the subjects of its covariance term, `us(visit | subject)`.
        i For a sandwich by subject, refit with `mmrm(..., vcov = "Empirical")`.
      Received by 2:
        cluster with vcov = "classical": mmrm, mmrm_empirical
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `Glm`: "classical", "CR0".
      Received by 1:
        vcov = "HC9": rms_Glm_xy
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `Glm`: "classical". Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "HC9": rms_Glm, rms_Glm_logit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `bam`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": bam
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `betareg`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": betareg
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `brglmFit`: "classical".
      Received by 2:
        vcov = "HC9": brglm_mean, brglm_ml
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `clm`: "classical", "HC0", "CR1".
      Received by 1:
        vcov = "HC9": clm
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `clm`: "classical". Its class also supports HC0, CR1 (classical only with scale or nominal terms).
      Received by 2:
        vcov = "HC9": clm_nominal, clm_scale
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `clmm`: "classical".
      Received by 1:
        vcov = "HC9": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `coxph`: "classical", "CR0".
      Received by 3:
        vcov = "HC9": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `cph`: "classical", "CR0".
      Received by 1:
        vcov = "HC9": cph_xy
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `cph`: "classical". Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "HC9": cph
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `fixest`: "classical".
      Received by 6:
        vcov = "HC9": fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `flac`: "classical".
      Received by 1:
        vcov = "HC9": flac
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `flexsurvreg`: "classical".
      Received by 1:
        vcov = "HC9": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `flic`: "classical".
      Received by 1:
        vcov = "HC9": flic
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `gam`: "classical", "CR1".
      Received by 3:
        vcov = "HC9": gam, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `gam`: "classical". Its class also supports CR1 (classical only for an mgcv extended family other than nb).
      Received by 1:
        vcov = "HC9": gam_betar
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `geeglm`: "classical".
      Received by 1:
        vcov = "HC9": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `glm`: "classical", "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "bootstrap", "jackknife".
      Received by 6:
        vcov = "HC9": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `glmerMod`: "classical".
      Received by 2:
        vcov = "HC9": glmer, glmer_nb
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `glmmTMB`: "classical", "CR0", "CR1".
      Received by 7:
        vcov = "HC9": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `glmmTMB`: "classical". Its class also supports CR0, CR1 (classical only for REML or the ordinal family).
      Received by 2:
        vcov = "HC9": glmmTMB_ordinal, glmmTMB_reml
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `glmrob`: "classical".
      Received by 1:
        vcov = "HC9": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `gls`: "classical".
      Received by 1:
        vcov = "HC9": gls
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `hurdle`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `hurdle`: "classical". Its class also supports CR1 (classical only for a negative-binomial part).
      Received by 1:
        vcov = "HC9": hurdle_negbin
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `iv_robust`: "classical".
      Received by 1:
        vcov = "HC9": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `ivreg`: "classical", "HC0", "HC1", "CR0", "CR1", "CR2", "CR3", "CR1S". Its class also supports HC2, HC3, HC4, HC5 (no HC2-HC5 for an AER::ivreg fit).
      Received by 1:
        vcov = "HC9": ivreg_AER
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `ivreg`: "classical", "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "CR1S".
      Received by 1:
        vcov = "HC9": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lm_robust`: "classical".
      Received by 2:
        vcov = "HC9": lm_robust, lm_robust_fe
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lm`: "classical", "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "CR1S", "bootstrap", "jackknife".
      Received by 2:
        vcov = "HC9": lm, lm_weighted
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lme`: "classical", "CR0", "CR1", "CR2", "CR3".
      Received by 1:
        vcov = "HC9": lme
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lme`: "classical". Its class also supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's).
      Received by 1:
        vcov = "HC9": lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lmerMod`: "classical", "CR0", "CR1", "CR2", "CR3", "kenward-roger".
      Received by 1:
        vcov = "HC9": lmer
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lmerMod`: "classical", "CR0", "CR1", "CR2", "CR3". Its class also supports kenward-roger (no kenward-roger for a fit by ML, with weights or with a structured covariance).
      Received by 1:
        vcov = "HC9": lmer_ml
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lmrob`: "classical".
      Received by 1:
        vcov = "HC9": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `logistf`: "classical".
      Received by 2:
        vcov = "HC9": logistf, logistf_wald
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lrm`: "classical", "CR0".
      Received by 2:
        vcov = "HC9": lrm_robcov, lrm_xy
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `lrm`: "classical". Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 2:
        vcov = "HC9": lrm, lrm_ordinal
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `mblogit`: "classical".
      Received by 1:
        vcov = "HC9": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `mlogit`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `mmrm`: "classical".
      Received by 2:
        vcov = "HC9": mmrm, mmrm_empirical
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `multinom`: "classical", "HC0", "CR1".
      Received by 1:
        vcov = "HC9": multinom
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `negbin`: "classical", "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "bootstrap", "jackknife".
      Received by 1:
        vcov = "HC9": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `nls`: "classical".
      Received by 1:
        vcov = "HC9": nls
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `ols`: "classical", "CR0".
      Received by 1:
        vcov = "HC9": ols_xy
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `ols`: "classical". Its class also supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 1:
        vcov = "HC9": ols
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `plm`: "classical", "CR0", "CR1", "CR1S". Its class also supports CR2, CR3 (no CR2 or CR3 for an IV fit).
      Received by 1:
        vcov = "HC9": plm_iv
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `plm`: "classical", "CR0", "CR1", "CR2", "CR3", "CR1S".
      Received by 5:
        vcov = "HC9": plm_fd, plm_pooling, plm_random, plm_twoways, plm_within
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `plm`: "classical", "CR1S". Its class also supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        vcov = "HC9": plm_weighted
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `plm`: "classical". Its class also supports CR0, CR1, CR2, CR3, CR1S (classical only for a between model or a model with random individual and time effects).
      Received by 1:
        vcov = "HC9": plm_between
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `polr`: "classical", "HC0", "CR1".
      Received by 1:
        vcov = "HC9": polr
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `pvgam`: "classical".
      Received by 1:
        vcov = "HC9": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `rivreg`: "classical".
      Received by 1:
        vcov = "HC9": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `rlm`: "classical".
      Received by 1:
        vcov = "HC9": rlm
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `rq`: "classical", "bootstrap", "nid", "iid", "ker", "rank".
      Received by 1:
        vcov = "HC9": rq
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `selection`: "classical".
      Received by 1:
        vcov = "HC9": selection
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `survreg`: "classical", "CR1".
      Received by 3:
        vcov = "HC9": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `svycoxph`: "classical".
      Received by 1:
        vcov = "HC9": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `svyglm`: "classical".
      Received by 3:
        vcov = "HC9": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `svyolr`: "classical".
      Received by 1:
        vcov = "HC9": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `tobit`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `vglm`: "classical", "HC0", "CR0", "CR1".
      Received by 6:
        vcov = "HC9": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `zeroinfl`: "classical", "CR1".
      Received by 1:
        vcov = "HC9": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `zeroinfl`: "classical". Its class also supports CR1 (classical only for a negative-binomial part).
      Received by 1:
        vcov = "HC9": zeroinfl_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `cluster` has length 180 but a panel model needs one value per row of its data (240 rows).
        i plm reads its rows from the data, those with missing values included: give the vector on those rows, or the column name (`cluster = ~region`).
      Received by 1:
        cluster with vcov = "classical": plm_fd
      ----
      error: spicy_invalid_input, spicy_error
        `cluster` has length 60 but a panel model needs one value per row of its data (240 rows).
        i plm reads its rows from the data, those with missing values included: give the vector on those rows, or the column name (`cluster = ~region`).
      Received by 1:
        cluster with vcov = "classical": plm_between
      ----
      error: spicy_unsupported_vcov, spicy_error
        Model 1: `cluster` with `vcov = "classical"` is not available for quantile regression.
        i rq has no analytic cluster-robust estimator; use `vcov = "bootstrap"` with `cluster =` (wild gradient cluster bootstrap).
      Received by 1:
        cluster with vcov = "classical": rq
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i Set `vcov` to `"CR0"` or `"CR1"` to use the cluster vector for cluster-robust SE.
      Received by 14:
        cluster with vcov = "classical": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi, plm_iv,
            vglm, vglm_betabinomial, vglm_multinomial, vglm_negbinomial,
            vglm_ordinal, vglm_tobit
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i Set `vcov` to `"CR0"` to use the cluster vector for cluster-robust SE.
      Received by 8:
        cluster with vcov = "classical": coxph, coxph_cluster, coxph_strata,
            cph_xy, lrm_robcov, lrm_xy, ols_xy, rms_Glm_xy
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i Set `vcov` to `"CR0"`, `"CR1"`, `"CR2"`, or `"CR3"` to use the cluster vector for cluster-robust SE.
      Received by 18:
        cluster with vcov = "classical": glm.nb, glm_gamma, glm_gaussian,
            glm_logit, glm_poisson, glm_probit, glm_quasi, ivreg, ivreg_AER, lm,
            lm_weighted, lme, lmer, lmer_ml, plm_pooling, plm_random,
            plm_twoways, plm_within
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i Set `vcov` to `"CR1"` to use the cluster vector for cluster-robust SE.
      Received by 15:
        cluster with vcov = "classical": bam, betareg, clm, gam, gam_logit,
            gam_nb, hurdle, mlogit, multinom, polr, survreg, survreg_robust,
            survreg_strata, tobit, zeroinfl
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i The survey design carries the clustering: declare it with survey::svydesign(ids = ~cluster_var, ...) and refit. The fit's own design-based variance is already cluster-robust for the declared design.
      Received by 5:
        cluster with vcov = "classical": svycoxph, svyglm, svyglm_binomial,
            svyglm_quasibinomial, svyolr
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports CR0 (classical only without x = TRUE, y = TRUE).
      Received by 6:
        cluster with vcov = "classical": cph, lrm, lrm_ordinal, ols, rms_Glm,
            rms_Glm_logit
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports CR0, CR1 (classical only for REML or the ordinal family).
      Received by 2:
        cluster with vcov = "classical": glmmTMB_ordinal, glmmTMB_reml
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports CR0, CR1, CR2, CR3 (classical only with contrasts other than the session's).
      Received by 1:
        cluster with vcov = "classical": lme_contrasts
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports CR0, CR1, CR2, CR3 (no CR0, CR1, CR2 or CR3 for a weighted within fit).
      Received by 1:
        cluster with vcov = "classical": plm_weighted
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports CR1 (classical only for an mgcv extended family other than nb).
      Received by 1:
        cluster with vcov = "classical": gam_betar
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This fit has no cluster-robust `vcov`. Its class supports HC0, CR1 (classical only with scale or nominal terms).
      Received by 2:
        cluster with vcov = "classical": clm_nominal, clm_scale
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i This negative-binomial fit has no cluster-robust `vcov`: fit it with glmmTMB to use `vcov = "CR1"` with the cluster vector.
      Received by 2:
        cluster with vcov = "classical": hurdle_negbin, zeroinfl_negbin
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `brglmFit` models have no cluster-robust `vcov`.
      Received by 2:
        cluster with vcov = "classical": brglm_mean, brglm_ml
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `clmm` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": clmm
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `flac` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": flac
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `flexsurvreg` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": flexsurvreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `flic` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": flic
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `glmerMod` models have no cluster-robust `vcov`.
      Received by 2:
        cluster with vcov = "classical": glmer, glmer_nb
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `glmrob` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": glmrob
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `gls` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": gls
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `lmrob` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": lmrob
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `logistf` models have no cluster-robust `vcov`.
      Received by 2:
        cluster with vcov = "classical": logistf, logistf_wald
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `mblogit` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": mblogit
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `nls` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": nls
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `pvgam` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": pvgam
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `rivreg` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": rivreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `rlm` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": rlm
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `selection` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": selection
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i estimatr clusters at fit time: `estimatr::iv_robust(..., clusters = <var>, se_type = "CR2")`.
      Received by 1:
        cluster with vcov = "classical": iv_robust
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i estimatr clusters at fit time: `estimatr::lm_robust(..., clusters = <var>, se_type = "CR2")`.
      Received by 2:
        cluster with vcov = "classical": lm_robust, lm_robust_fe
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i fixest clusters through its own `vcov` interface: `fixest::feols(..., vcov = ~cluster_var)`, or `summary(fit, vcov = ~cluster_var)`.
      Received by 6:
        cluster with vcov = "classical": fenegbin, feols, feols_iv, feols_nofe,
            fepois, fepois_nofe

# the cluster and unknown-vcov messages keep their text and class: Stan

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `brmsfit`: "classical".
      Received by 1:
        vcov = "HC9": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        Unknown `vcov` type(s): "HC9".
        i Valid types for `stanreg`: "classical".
      Received by 1:
        vcov = "HC9": stanreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `brmsfit` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": brmsfit
      ----
      warning: spicy_ignored_arg, spicy_warning
        Model 1: `cluster` supplied but `vcov = "classical"` is not cluster-robust; the cluster vector is ignored.
        i `stanreg` models have no cluster-robust `vcov`.
      Received by 1:
        cluster with vcov = "classical": stanreg

