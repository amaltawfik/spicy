# the refusals and warnings of the argument sweep keep their text and class

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_empty_table, spicy_error
        Model 1 has no rows to show: it has fixed effects only.
        i fixest absorbs fixed effects instead of reporting them as coefficients.
        i Add a predictor before the `|` of the formula.
      Received by 2:
        nested = TRUE: feols, fepois
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `clmm`.
        i No average-marginal-effects backend exists for this class (see ?table_regression_models, column AME).
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": clmm
        show_columns = "ame_ci": clmm
        show_columns = "ame_df": clmm
        show_columns = "ame_p": clmm
        show_columns = "ame_se": clmm
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `fixest`.
        i Model 1: marginaleffects, which computes the AME, refuses a fixest GLM with fixed effects (`feglm()`, `fepois()`, `femlm()`, `fenegbin()`, whatever the family): it cannot take into account the uncertainty of the fixed effects, which fixest does not estimate. The AME is available for `feols()` and for a GLM without fixed effects.
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": fepois
        show_columns = "ame_ci": fepois
        show_columns = "ame_df": fepois
        show_columns = "ame_p": fepois
        show_columns = "ame_se": fepois
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `flexsurvreg`.
        i No average-marginal-effects backend exists for this class (see ?table_regression_models, column AME).
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": flexsurvreg
        show_columns = "ame_ci": flexsurvreg
        show_columns = "ame_df": flexsurvreg
        show_columns = "ame_p": flexsurvreg
        show_columns = "ame_se": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `flic`.
        i The covariance of the corrected intercept of a FLIC fit with its slopes is not given by the fit (Puhr et al. 2017, section 5), and the standard error of the AME needs it.
        i `logistf::flac()` also corrects the predicted probabilities, and its AME is available.
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": flic
        show_columns = "ame_ci": flic
        show_columns = "ame_df": flic
        show_columns = "ame_p": flic
        show_columns = "ame_se": flic
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `glmmTMB`.
        i No average-marginal-effects backend exists for this class (see ?table_regression_models, column AME).
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": glmmTMB_ordinal
        show_columns = "ame_ci": glmmTMB_ordinal
        show_columns = "ame_df": glmmTMB_ordinal
        show_columns = "ame_p": glmmTMB_ordinal
        show_columns = "ame_se": glmmTMB_ordinal
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `nls`.
        i No average-marginal-effects backend exists for this class (see ?table_regression_models, column AME).
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": nls
        show_columns = "ame_ci": nls
        show_columns = "ame_df": nls
        show_columns = "ame_p": nls
        show_columns = "ame_se": nls
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `pvgam`.
        i The AME of a `vgam()` fit with `sm.os()` or `sm.ps()` terms is not computed. `mgcv::gam()` fits such smooths and has the AME.
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": pvgam
        show_columns = "ame_ci": pvgam
        show_columns = "ame_df": pvgam
        show_columns = "ame_p": pvgam
        show_columns = "ame_se": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `selection`.
        i No average-marginal-effects backend exists for this class (see ?table_regression_models, column AME).
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": selection
        show_columns = "ame_ci": selection
        show_columns = "ame_df": selection
        show_columns = "ame_p": selection
        show_columns = "ame_se": selection
      ----
      error: spicy_invalid_input, spicy_error
        AME columns are not available for `vglm`.
        i The fitted values of a family are not always a mean or a probability (`laplace()` gives a median, `gev()` quantiles). The AME is computed for the families with the table of their model (see ?table_regression_vglm), and `uninormal()` is not one of them.
        i Drop the AME token(s) from `show_columns`.
      Received by 5:
        show_columns = "ame": vglm
        show_columns = "ame_ci": vglm
        show_columns = "ame_df": vglm
        show_columns = "ame_p": vglm
        show_columns = "ame_se": vglm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for a stratified survreg fit.
        i Per-stratum scale parameters are not standardized; refit without `strata()`.
      Received by 8:
        show_columns = "risk_diff": survreg_strata
        show_columns = "risk_diff_ci": survreg_strata
        show_columns = "risk_diff_p": survreg_strata
        show_columns = "risk_diff_se": survreg_strata
        show_columns = "rmst": survreg_strata
        show_columns = "rmst_ci": survreg_strata
        show_columns = "rmst_p": survreg_strata
        show_columns = "rmst_se": survreg_strata
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for a tobit fit.
        i A tobit models a censored response, not a time to event.
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": tobit
        show_columns = "risk_diff_ci": tobit
        show_columns = "risk_diff_p": tobit
        show_columns = "risk_diff_se": tobit
        show_columns = "rmst": tobit
        show_columns = "rmst_ci": tobit
        show_columns = "rmst_p": tobit
        show_columns = "rmst_se": tobit
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`Glm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": rms_Glm
        show_columns = "risk_diff_ci": rms_Glm
        show_columns = "risk_diff_p": rms_Glm
        show_columns = "risk_diff_se": rms_Glm
        show_columns = "rmst": rms_Glm
        show_columns = "rmst_ci": rms_Glm
        show_columns = "rmst_p": rms_Glm
        show_columns = "rmst_se": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`bam`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": bam
        show_columns = "risk_diff_ci": bam
        show_columns = "risk_diff_p": bam
        show_columns = "risk_diff_se": bam
        show_columns = "rmst": bam
        show_columns = "rmst_ci": bam
        show_columns = "rmst_p": bam
        show_columns = "rmst_se": bam
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`betareg`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": betareg
        show_columns = "risk_diff_ci": betareg
        show_columns = "risk_diff_p": betareg
        show_columns = "risk_diff_se": betareg
        show_columns = "rmst": betareg
        show_columns = "rmst_ci": betareg
        show_columns = "rmst_p": betareg
        show_columns = "rmst_se": betareg
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`brglmFit`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": brglm_mean
        show_columns = "risk_diff_ci": brglm_mean
        show_columns = "risk_diff_p": brglm_mean
        show_columns = "risk_diff_se": brglm_mean
        show_columns = "rmst": brglm_mean
        show_columns = "rmst_ci": brglm_mean
        show_columns = "rmst_p": brglm_mean
        show_columns = "rmst_se": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`clm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": clm
        show_columns = "risk_diff_ci": clm
        show_columns = "risk_diff_p": clm
        show_columns = "risk_diff_se": clm
        show_columns = "rmst": clm
        show_columns = "rmst_ci": clm
        show_columns = "rmst_p": clm
        show_columns = "rmst_se": clm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`clmm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": clmm
        show_columns = "risk_diff_ci": clmm
        show_columns = "risk_diff_p": clmm
        show_columns = "risk_diff_se": clmm
        show_columns = "rmst": clmm
        show_columns = "rmst_ci": clmm
        show_columns = "rmst_p": clmm
        show_columns = "rmst_se": clmm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`cph`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": cph
        show_columns = "risk_diff_ci": cph
        show_columns = "risk_diff_p": cph
        show_columns = "risk_diff_se": cph
        show_columns = "rmst": cph
        show_columns = "rmst_ci": cph
        show_columns = "rmst_p": cph
        show_columns = "rmst_se": cph
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`fixest`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": feols
        show_columns = "risk_diff_ci": feols
        show_columns = "risk_diff_p": feols
        show_columns = "risk_diff_se": feols
        show_columns = "rmst": feols
        show_columns = "rmst_ci": feols
        show_columns = "rmst_p": feols
        show_columns = "rmst_se": feols
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`flac`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": flac
        show_columns = "risk_diff_ci": flac
        show_columns = "risk_diff_p": flac
        show_columns = "risk_diff_se": flac
        show_columns = "rmst": flac
        show_columns = "rmst_ci": flac
        show_columns = "rmst_p": flac
        show_columns = "rmst_se": flac
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`flexsurvreg`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": flexsurvreg
        show_columns = "risk_diff_ci": flexsurvreg
        show_columns = "risk_diff_p": flexsurvreg
        show_columns = "risk_diff_se": flexsurvreg
        show_columns = "rmst": flexsurvreg
        show_columns = "rmst_ci": flexsurvreg
        show_columns = "rmst_p": flexsurvreg
        show_columns = "rmst_se": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`flic`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": flic
        show_columns = "risk_diff_ci": flic
        show_columns = "risk_diff_p": flic
        show_columns = "risk_diff_se": flic
        show_columns = "rmst": flic
        show_columns = "rmst_ci": flic
        show_columns = "rmst_p": flic
        show_columns = "rmst_se": flic
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`gam`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 32:
        show_columns = "risk_diff": gam, gam_betar, gam_logit, gam_nb
        show_columns = "risk_diff_ci": gam, gam_betar, gam_logit, gam_nb
        show_columns = "risk_diff_p": gam, gam_betar, gam_logit, gam_nb
        show_columns = "risk_diff_se": gam, gam_betar, gam_logit, gam_nb
        show_columns = "rmst": gam, gam_betar, gam_logit, gam_nb
        show_columns = "rmst_ci": gam, gam_betar, gam_logit, gam_nb
        show_columns = "rmst_p": gam, gam_betar, gam_logit, gam_nb
        show_columns = "rmst_se": gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`geeglm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": geeglm
        show_columns = "risk_diff_ci": geeglm
        show_columns = "risk_diff_p": geeglm
        show_columns = "risk_diff_se": geeglm
        show_columns = "rmst": geeglm
        show_columns = "rmst_ci": geeglm
        show_columns = "rmst_p": geeglm
        show_columns = "rmst_se": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`glm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": glm_gaussian
        show_columns = "risk_diff_ci": glm_gaussian
        show_columns = "risk_diff_p": glm_gaussian
        show_columns = "risk_diff_se": glm_gaussian
        show_columns = "rmst": glm_gaussian
        show_columns = "rmst_ci": glm_gaussian
        show_columns = "rmst_p": glm_gaussian
        show_columns = "rmst_se": glm_gaussian
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`glmerMod`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": glmer
        show_columns = "risk_diff_ci": glmer
        show_columns = "risk_diff_p": glmer
        show_columns = "risk_diff_se": glmer
        show_columns = "rmst": glmer
        show_columns = "rmst_ci": glmer
        show_columns = "rmst_p": glmer
        show_columns = "rmst_se": glmer
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`glmmTMB`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": glmmTMB
        show_columns = "risk_diff_ci": glmmTMB
        show_columns = "risk_diff_p": glmmTMB
        show_columns = "risk_diff_se": glmmTMB
        show_columns = "rmst": glmmTMB
        show_columns = "rmst_ci": glmmTMB
        show_columns = "rmst_p": glmmTMB
        show_columns = "rmst_se": glmmTMB
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`glmrob`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": glmrob
        show_columns = "risk_diff_ci": glmrob
        show_columns = "risk_diff_p": glmrob
        show_columns = "risk_diff_se": glmrob
        show_columns = "rmst": glmrob
        show_columns = "rmst_ci": glmrob
        show_columns = "rmst_p": glmrob
        show_columns = "rmst_se": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`gls`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": gls
        show_columns = "risk_diff_ci": gls
        show_columns = "risk_diff_p": gls
        show_columns = "risk_diff_se": gls
        show_columns = "rmst": gls
        show_columns = "rmst_ci": gls
        show_columns = "rmst_p": gls
        show_columns = "rmst_se": gls
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`hurdle`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": hurdle
        show_columns = "risk_diff_ci": hurdle
        show_columns = "risk_diff_p": hurdle
        show_columns = "risk_diff_se": hurdle
        show_columns = "rmst": hurdle
        show_columns = "rmst_ci": hurdle
        show_columns = "rmst_p": hurdle
        show_columns = "rmst_se": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`iv_robust`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": iv_robust
        show_columns = "risk_diff_ci": iv_robust
        show_columns = "risk_diff_p": iv_robust
        show_columns = "risk_diff_se": iv_robust
        show_columns = "rmst": iv_robust
        show_columns = "rmst_ci": iv_robust
        show_columns = "rmst_p": iv_robust
        show_columns = "rmst_se": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`ivreg`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": ivreg
        show_columns = "risk_diff_ci": ivreg
        show_columns = "risk_diff_p": ivreg
        show_columns = "risk_diff_se": ivreg
        show_columns = "rmst": ivreg
        show_columns = "rmst_ci": ivreg
        show_columns = "rmst_p": ivreg
        show_columns = "rmst_se": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lm_robust`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lm_robust
        show_columns = "risk_diff_ci": lm_robust
        show_columns = "risk_diff_p": lm_robust
        show_columns = "risk_diff_se": lm_robust
        show_columns = "rmst": lm_robust
        show_columns = "rmst_ci": lm_robust
        show_columns = "rmst_p": lm_robust
        show_columns = "rmst_se": lm_robust
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lm
        show_columns = "risk_diff_ci": lm
        show_columns = "risk_diff_p": lm
        show_columns = "risk_diff_se": lm
        show_columns = "rmst": lm
        show_columns = "rmst_ci": lm
        show_columns = "rmst_p": lm
        show_columns = "rmst_se": lm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lme`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lme
        show_columns = "risk_diff_ci": lme
        show_columns = "risk_diff_p": lme
        show_columns = "risk_diff_se": lme
        show_columns = "rmst": lme
        show_columns = "rmst_ci": lme
        show_columns = "rmst_p": lme
        show_columns = "rmst_se": lme
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lmerMod`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lmer
        show_columns = "risk_diff_ci": lmer
        show_columns = "risk_diff_p": lmer
        show_columns = "risk_diff_se": lmer
        show_columns = "rmst": lmer
        show_columns = "rmst_ci": lmer
        show_columns = "rmst_p": lmer
        show_columns = "rmst_se": lmer
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lmrob`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lmrob
        show_columns = "risk_diff_ci": lmrob
        show_columns = "risk_diff_p": lmrob
        show_columns = "risk_diff_se": lmrob
        show_columns = "rmst": lmrob
        show_columns = "rmst_ci": lmrob
        show_columns = "rmst_p": lmrob
        show_columns = "rmst_se": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`logistf`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": logistf
        show_columns = "risk_diff_ci": logistf
        show_columns = "risk_diff_p": logistf
        show_columns = "risk_diff_se": logistf
        show_columns = "rmst": logistf
        show_columns = "rmst_ci": logistf
        show_columns = "rmst_p": logistf
        show_columns = "rmst_se": logistf
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`lrm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": lrm
        show_columns = "risk_diff_ci": lrm
        show_columns = "risk_diff_p": lrm
        show_columns = "risk_diff_se": lrm
        show_columns = "rmst": lrm
        show_columns = "rmst_ci": lrm
        show_columns = "rmst_p": lrm
        show_columns = "rmst_se": lrm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`mblogit`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": mblogit
        show_columns = "risk_diff_ci": mblogit
        show_columns = "risk_diff_p": mblogit
        show_columns = "risk_diff_se": mblogit
        show_columns = "rmst": mblogit
        show_columns = "rmst_ci": mblogit
        show_columns = "rmst_p": mblogit
        show_columns = "rmst_se": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`mlogit`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": mlogit
        show_columns = "risk_diff_ci": mlogit
        show_columns = "risk_diff_p": mlogit
        show_columns = "risk_diff_se": mlogit
        show_columns = "rmst": mlogit
        show_columns = "rmst_ci": mlogit
        show_columns = "rmst_p": mlogit
        show_columns = "rmst_se": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`mmrm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": mmrm
        show_columns = "risk_diff_ci": mmrm
        show_columns = "risk_diff_p": mmrm
        show_columns = "risk_diff_se": mmrm
        show_columns = "rmst": mmrm
        show_columns = "rmst_ci": mmrm
        show_columns = "rmst_p": mmrm
        show_columns = "rmst_se": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`multinom`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": multinom
        show_columns = "risk_diff_ci": multinom
        show_columns = "risk_diff_p": multinom
        show_columns = "risk_diff_se": multinom
        show_columns = "rmst": multinom
        show_columns = "rmst_ci": multinom
        show_columns = "rmst_p": multinom
        show_columns = "rmst_se": multinom
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`negbin`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": glm.nb
        show_columns = "risk_diff_ci": glm.nb
        show_columns = "risk_diff_p": glm.nb
        show_columns = "risk_diff_se": glm.nb
        show_columns = "rmst": glm.nb
        show_columns = "rmst_ci": glm.nb
        show_columns = "rmst_p": glm.nb
        show_columns = "rmst_se": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`nls`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": nls
        show_columns = "risk_diff_ci": nls
        show_columns = "risk_diff_p": nls
        show_columns = "risk_diff_se": nls
        show_columns = "rmst": nls
        show_columns = "rmst_ci": nls
        show_columns = "rmst_p": nls
        show_columns = "rmst_se": nls
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`ols`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": ols
        show_columns = "risk_diff_ci": ols
        show_columns = "risk_diff_p": ols
        show_columns = "risk_diff_se": ols
        show_columns = "rmst": ols
        show_columns = "rmst_ci": ols
        show_columns = "rmst_p": ols
        show_columns = "rmst_se": ols
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`plm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": plm_within
        show_columns = "risk_diff_ci": plm_within
        show_columns = "risk_diff_p": plm_within
        show_columns = "risk_diff_se": plm_within
        show_columns = "rmst": plm_within
        show_columns = "rmst_ci": plm_within
        show_columns = "rmst_p": plm_within
        show_columns = "rmst_se": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`polr`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": polr
        show_columns = "risk_diff_ci": polr
        show_columns = "risk_diff_p": polr
        show_columns = "risk_diff_se": polr
        show_columns = "rmst": polr
        show_columns = "rmst_ci": polr
        show_columns = "rmst_p": polr
        show_columns = "rmst_se": polr
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`pvgam`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": pvgam
        show_columns = "risk_diff_ci": pvgam
        show_columns = "risk_diff_p": pvgam
        show_columns = "risk_diff_se": pvgam
        show_columns = "rmst": pvgam
        show_columns = "rmst_ci": pvgam
        show_columns = "rmst_p": pvgam
        show_columns = "rmst_se": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`rivreg`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": rivreg
        show_columns = "risk_diff_ci": rivreg
        show_columns = "risk_diff_p": rivreg
        show_columns = "risk_diff_se": rivreg
        show_columns = "rmst": rivreg
        show_columns = "rmst_ci": rivreg
        show_columns = "rmst_p": rivreg
        show_columns = "rmst_se": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`rlm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": rlm
        show_columns = "risk_diff_ci": rlm
        show_columns = "risk_diff_p": rlm
        show_columns = "risk_diff_se": rlm
        show_columns = "rmst": rlm
        show_columns = "rmst_ci": rlm
        show_columns = "rmst_p": rlm
        show_columns = "rmst_se": rlm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`rq`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": rq
        show_columns = "risk_diff_ci": rq
        show_columns = "risk_diff_p": rq
        show_columns = "risk_diff_se": rq
        show_columns = "rmst": rq
        show_columns = "rmst_ci": rq
        show_columns = "rmst_p": rq
        show_columns = "rmst_se": rq
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`selection`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": selection
        show_columns = "risk_diff_ci": selection
        show_columns = "risk_diff_p": selection
        show_columns = "risk_diff_se": selection
        show_columns = "rmst": selection
        show_columns = "rmst_ci": selection
        show_columns = "rmst_p": selection
        show_columns = "rmst_se": selection
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`svyglm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": svyglm
        show_columns = "risk_diff_ci": svyglm
        show_columns = "risk_diff_p": svyglm
        show_columns = "risk_diff_se": svyglm
        show_columns = "rmst": svyglm
        show_columns = "rmst_ci": svyglm
        show_columns = "rmst_p": svyglm
        show_columns = "rmst_se": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`svyolr`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": svyolr
        show_columns = "risk_diff_ci": svyolr
        show_columns = "risk_diff_p": svyolr
        show_columns = "risk_diff_se": svyolr
        show_columns = "rmst": svyolr
        show_columns = "rmst_ci": svyolr
        show_columns = "rmst_p": svyolr
        show_columns = "rmst_se": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`vglm`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": vglm
        show_columns = "risk_diff_ci": vglm
        show_columns = "risk_diff_p": vglm
        show_columns = "risk_diff_se": vglm
        show_columns = "rmst": vglm
        show_columns = "rmst_ci": vglm
        show_columns = "rmst_p": vglm
        show_columns = "rmst_se": vglm
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`zeroinfl`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": zeroinfl
        show_columns = "risk_diff_ci": zeroinfl
        show_columns = "risk_diff_p": zeroinfl
        show_columns = "risk_diff_se": zeroinfl
        show_columns = "rmst": zeroinfl
        show_columns = "rmst_ci": zeroinfl
        show_columns = "rmst_p": zeroinfl
        show_columns = "rmst_se": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `Glm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 3:
        show_columns = "partial_chi2": rms_Glm
        show_columns = "partial_f": rms_Glm
        show_columns = "partial_p": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `betareg`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": betareg
        show_columns = "partial_eta2": betareg
        show_columns = "partial_eta2_ci": betareg
        show_columns = "partial_f": betareg
        show_columns = "partial_f2": betareg
        show_columns = "partial_f2_ci": betareg
        show_columns = "partial_omega2": betareg
        show_columns = "partial_omega2_ci": betareg
        show_columns = "partial_p": betareg
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `clm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": clm
        show_columns = "partial_eta2": clm
        show_columns = "partial_eta2_ci": clm
        show_columns = "partial_f": clm
        show_columns = "partial_f2": clm
        show_columns = "partial_f2_ci": clm
        show_columns = "partial_omega2": clm
        show_columns = "partial_omega2_ci": clm
        show_columns = "partial_p": clm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `clmm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 3:
        show_columns = "partial_chi2": clmm
        show_columns = "partial_f": clmm
        show_columns = "partial_p": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `cph`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": cph
        show_columns = "partial_eta2": cph
        show_columns = "partial_eta2_ci": cph
        show_columns = "partial_f": cph
        show_columns = "partial_f2": cph
        show_columns = "partial_f2_ci": cph
        show_columns = "partial_omega2": cph
        show_columns = "partial_omega2_ci": cph
        show_columns = "partial_p": cph
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `fixest`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": feols
        show_columns = "partial_eta2": feols
        show_columns = "partial_eta2_ci": feols
        show_columns = "partial_f": feols
        show_columns = "partial_f2": feols
        show_columns = "partial_f2_ci": feols
        show_columns = "partial_omega2": feols
        show_columns = "partial_omega2_ci": feols
        show_columns = "partial_p": feols
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `flac`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i A FLIC or FLAC fit corrects the predicted probabilities of a Firth fit, and spicy computes no term-level test for it. The slopes of a FLIC fit are those of its Firth fit: `partial_chi2` of the `logistf()` fit tests them. For a FLAC fit, `drop1()` of logistf tests each term on the augmented data.
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": flac
        show_columns = "partial_eta2": flac
        show_columns = "partial_eta2_ci": flac
        show_columns = "partial_f": flac
        show_columns = "partial_f2": flac
        show_columns = "partial_f2_ci": flac
        show_columns = "partial_omega2": flac
        show_columns = "partial_omega2_ci": flac
        show_columns = "partial_p": flac
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `flexsurvreg`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": flexsurvreg
        show_columns = "partial_eta2": flexsurvreg
        show_columns = "partial_eta2_ci": flexsurvreg
        show_columns = "partial_f": flexsurvreg
        show_columns = "partial_f2": flexsurvreg
        show_columns = "partial_f2_ci": flexsurvreg
        show_columns = "partial_omega2": flexsurvreg
        show_columns = "partial_omega2_ci": flexsurvreg
        show_columns = "partial_p": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `flic`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i A FLIC or FLAC fit corrects the predicted probabilities of a Firth fit, and spicy computes no term-level test for it. The slopes of a FLIC fit are those of its Firth fit: `partial_chi2` of the `logistf()` fit tests them. For a FLAC fit, `drop1()` of logistf tests each term on the augmented data.
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": flic
        show_columns = "partial_eta2": flic
        show_columns = "partial_eta2_ci": flic
        show_columns = "partial_f": flic
        show_columns = "partial_f2": flic
        show_columns = "partial_f2_ci": flic
        show_columns = "partial_omega2": flic
        show_columns = "partial_omega2_ci": flic
        show_columns = "partial_p": flic
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `gam`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 15:
        show_columns = "partial_chi2": bam, gam, gam_betar, gam_logit, gam_nb
        show_columns = "partial_f": bam, gam, gam_betar, gam_logit, gam_nb
        show_columns = "partial_p": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `glmrob`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 3:
        show_columns = "partial_chi2": glmrob
        show_columns = "partial_f": glmrob
        show_columns = "partial_p": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `gls`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": gls
        show_columns = "partial_eta2": gls
        show_columns = "partial_eta2_ci": gls
        show_columns = "partial_f": gls
        show_columns = "partial_f2": gls
        show_columns = "partial_f2_ci": gls
        show_columns = "partial_omega2": gls
        show_columns = "partial_omega2_ci": gls
        show_columns = "partial_p": gls
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `hurdle`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": hurdle
        show_columns = "partial_eta2": hurdle
        show_columns = "partial_eta2_ci": hurdle
        show_columns = "partial_f": hurdle
        show_columns = "partial_f2": hurdle
        show_columns = "partial_f2_ci": hurdle
        show_columns = "partial_omega2": hurdle
        show_columns = "partial_omega2_ci": hurdle
        show_columns = "partial_p": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `iv_robust`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": iv_robust
        show_columns = "partial_eta2": iv_robust
        show_columns = "partial_eta2_ci": iv_robust
        show_columns = "partial_f": iv_robust
        show_columns = "partial_f2": iv_robust
        show_columns = "partial_f2_ci": iv_robust
        show_columns = "partial_omega2": iv_robust
        show_columns = "partial_omega2_ci": iv_robust
        show_columns = "partial_p": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `ivreg`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": ivreg
        show_columns = "partial_eta2": ivreg
        show_columns = "partial_eta2_ci": ivreg
        show_columns = "partial_f": ivreg
        show_columns = "partial_f2": ivreg
        show_columns = "partial_f2_ci": ivreg
        show_columns = "partial_omega2": ivreg
        show_columns = "partial_omega2_ci": ivreg
        show_columns = "partial_p": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `lm_robust`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": lm_robust
        show_columns = "partial_eta2": lm_robust
        show_columns = "partial_eta2_ci": lm_robust
        show_columns = "partial_f": lm_robust
        show_columns = "partial_f2": lm_robust
        show_columns = "partial_f2_ci": lm_robust
        show_columns = "partial_omega2": lm_robust
        show_columns = "partial_omega2_ci": lm_robust
        show_columns = "partial_p": lm_robust
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `lmrob`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": lmrob
        show_columns = "partial_eta2": lmrob
        show_columns = "partial_eta2_ci": lmrob
        show_columns = "partial_f": lmrob
        show_columns = "partial_f2": lmrob
        show_columns = "partial_f2_ci": lmrob
        show_columns = "partial_omega2": lmrob
        show_columns = "partial_omega2_ci": lmrob
        show_columns = "partial_p": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `lrm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 3:
        show_columns = "partial_chi2": lrm
        show_columns = "partial_f": lrm
        show_columns = "partial_p": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `mblogit`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": mblogit
        show_columns = "partial_eta2": mblogit
        show_columns = "partial_eta2_ci": mblogit
        show_columns = "partial_f": mblogit
        show_columns = "partial_f2": mblogit
        show_columns = "partial_f2_ci": mblogit
        show_columns = "partial_omega2": mblogit
        show_columns = "partial_omega2_ci": mblogit
        show_columns = "partial_p": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `mlogit`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": mlogit
        show_columns = "partial_eta2": mlogit
        show_columns = "partial_eta2_ci": mlogit
        show_columns = "partial_f": mlogit
        show_columns = "partial_f2": mlogit
        show_columns = "partial_f2_ci": mlogit
        show_columns = "partial_omega2": mlogit
        show_columns = "partial_omega2_ci": mlogit
        show_columns = "partial_p": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `multinom`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": multinom
        show_columns = "partial_eta2": multinom
        show_columns = "partial_eta2_ci": multinom
        show_columns = "partial_f": multinom
        show_columns = "partial_f2": multinom
        show_columns = "partial_f2_ci": multinom
        show_columns = "partial_omega2": multinom
        show_columns = "partial_omega2_ci": multinom
        show_columns = "partial_p": multinom
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `nls`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": nls
        show_columns = "partial_eta2": nls
        show_columns = "partial_eta2_ci": nls
        show_columns = "partial_f": nls
        show_columns = "partial_f2": nls
        show_columns = "partial_f2_ci": nls
        show_columns = "partial_omega2": nls
        show_columns = "partial_omega2_ci": nls
        show_columns = "partial_p": nls
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `ols`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": ols
        show_columns = "partial_eta2": ols
        show_columns = "partial_eta2_ci": ols
        show_columns = "partial_f": ols
        show_columns = "partial_f2": ols
        show_columns = "partial_f2_ci": ols
        show_columns = "partial_omega2": ols
        show_columns = "partial_omega2_ci": ols
        show_columns = "partial_p": ols
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `plm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": plm_within
        show_columns = "partial_eta2": plm_within
        show_columns = "partial_eta2_ci": plm_within
        show_columns = "partial_f": plm_within
        show_columns = "partial_f2": plm_within
        show_columns = "partial_f2_ci": plm_within
        show_columns = "partial_omega2": plm_within
        show_columns = "partial_omega2_ci": plm_within
        show_columns = "partial_p": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `pvgam`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": pvgam
        show_columns = "partial_eta2": pvgam
        show_columns = "partial_eta2_ci": pvgam
        show_columns = "partial_f": pvgam
        show_columns = "partial_f2": pvgam
        show_columns = "partial_f2_ci": pvgam
        show_columns = "partial_omega2": pvgam
        show_columns = "partial_omega2_ci": pvgam
        show_columns = "partial_p": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `rivreg`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": rivreg
        show_columns = "partial_eta2": rivreg
        show_columns = "partial_eta2_ci": rivreg
        show_columns = "partial_f": rivreg
        show_columns = "partial_f2": rivreg
        show_columns = "partial_f2_ci": rivreg
        show_columns = "partial_omega2": rivreg
        show_columns = "partial_omega2_ci": rivreg
        show_columns = "partial_p": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `rlm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": rlm
        show_columns = "partial_eta2": rlm
        show_columns = "partial_eta2_ci": rlm
        show_columns = "partial_f": rlm
        show_columns = "partial_f2": rlm
        show_columns = "partial_f2_ci": rlm
        show_columns = "partial_omega2": rlm
        show_columns = "partial_omega2_ci": rlm
        show_columns = "partial_p": rlm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `rq`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": rq
        show_columns = "partial_eta2": rq
        show_columns = "partial_eta2_ci": rq
        show_columns = "partial_f": rq
        show_columns = "partial_f2": rq
        show_columns = "partial_f2_ci": rq
        show_columns = "partial_omega2": rq
        show_columns = "partial_omega2_ci": rq
        show_columns = "partial_p": rq
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `selection`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": selection
        show_columns = "partial_eta2": selection
        show_columns = "partial_eta2_ci": selection
        show_columns = "partial_f": selection
        show_columns = "partial_f2": selection
        show_columns = "partial_f2_ci": selection
        show_columns = "partial_omega2": selection
        show_columns = "partial_omega2_ci": selection
        show_columns = "partial_p": selection
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `svycoxph`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
        i For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`.
      Received by 9:
        show_columns = "partial_chi2": svycoxph
        show_columns = "partial_eta2": svycoxph
        show_columns = "partial_eta2_ci": svycoxph
        show_columns = "partial_f": svycoxph
        show_columns = "partial_f2": svycoxph
        show_columns = "partial_f2_ci": svycoxph
        show_columns = "partial_omega2": svycoxph
        show_columns = "partial_omega2_ci": svycoxph
        show_columns = "partial_p": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `svyglm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
        i For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`.
      Received by 3:
        show_columns = "partial_chi2": svyglm
        show_columns = "partial_f": svyglm
        show_columns = "partial_p": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `svyolr`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
        i For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`.
      Received by 9:
        show_columns = "partial_chi2": svyolr
        show_columns = "partial_eta2": svyolr
        show_columns = "partial_eta2_ci": svyolr
        show_columns = "partial_f": svyolr
        show_columns = "partial_f2": svyolr
        show_columns = "partial_f2_ci": svyolr
        show_columns = "partial_omega2": svyolr
        show_columns = "partial_omega2_ci": svyolr
        show_columns = "partial_p": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `vglm`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": vglm
        show_columns = "partial_eta2": vglm
        show_columns = "partial_eta2_ci": vglm
        show_columns = "partial_f": vglm
        show_columns = "partial_f2": vglm
        show_columns = "partial_f2_ci": vglm
        show_columns = "partial_omega2": vglm
        show_columns = "partial_omega2_ci": vglm
        show_columns = "partial_p": vglm
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `zeroinfl`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": zeroinfl
        show_columns = "partial_eta2": zeroinfl
        show_columns = "partial_eta2_ci": zeroinfl
        show_columns = "partial_f": zeroinfl
        show_columns = "partial_f2": zeroinfl
        show_columns = "partial_f2_ci": zeroinfl
        show_columns = "partial_omega2": zeroinfl
        show_columns = "partial_omega2_ci": zeroinfl
        show_columns = "partial_p": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` has no value for any model in the table: the column gives the R<U+00B2> of each univariable model of `table_regression_uv()`.
        i The adjusted R<U+00B2> of a model is the fit statistic `"adj_r2"` of `show_fit_stats`.
      Received by 3:
        show_columns = "adj_r2": lm, ols, rlm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `Glm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"r2_deviance"`.
      Received by 1:
        show_columns = "adj_r2": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `betareg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_ferrari")`.
      Received by 1:
        show_columns = "adj_r2": betareg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `brglmFit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "adj_r2": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `clm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "adj_r2": clm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `clmm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `coxph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy. Its concordance is a fit-statistics row: `show_fit_stats = "concordance"`.
      Received by 1:
        show_columns = "adj_r2": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `cph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `fixest` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"`, `"adj_r2"` or `"within_r2"`.
      Received by 1:
        show_columns = "adj_r2": feols
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `flac` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "adj_r2": flac
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `flexsurvreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `flic` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "adj_r2": flic
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `geeglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `glm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_deviance")`.
      Received by 1:
        show_columns = "adj_r2": glm_gaussian
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `glmerMod` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "adj_r2": glmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `glmmTMB` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "adj_r2": glmmTMB
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `glmrob` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `gls` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": gls
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `hurdle` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `iv_robust` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "adj_r2": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `ivreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "adj_r2": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `lm_robust` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "adj_r2": lm_robust
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `lme` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "adj_r2": lme
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `lmerMod` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "adj_r2": lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `lmrob` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_robust"` or `"adj_r2_robust"`.
      Received by 1:
        show_columns = "adj_r2": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `logistf` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "adj_r2": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `lrm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"pseudo_r2_tjur"`.
      Received by 1:
        show_columns = "adj_r2": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mblogit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "adj_r2": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"`, `"r2_deviance"`.
      Received by 2:
        show_columns = "adj_r2": bam, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"pseudo_r2_tjur"`, `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "adj_r2": gam_logit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"r2_deviance"`.
      Received by 1:
        show_columns = "adj_r2": gam
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`.
      Received by 1:
        show_columns = "adj_r2": gam_betar
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mlogit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `mmrm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `multinom` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "adj_r2": multinom
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `negbin` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"r2_deviance"`.
      Received by 1:
        show_columns = "adj_r2": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `nls` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": nls
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `plm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"`, `"within_r2"`, `"between_r2"` or `"overall_r2"`.
      Received by 1:
        show_columns = "adj_r2": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `polr` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "adj_r2": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `pvgam` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `rivreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "adj_r2": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `rq` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": rq
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `selection` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": selection
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `survreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `svycoxph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy. Its concordance is a fit-statistics row: `show_fit_stats = "concordance"`.
      Received by 1:
        show_columns = "adj_r2": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `svyglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `svyolr` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `tobit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `vglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": vglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `zeroinfl` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "adj_r2": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame"` in `show_columns` is not available for `mlogit` models.
        i marginaleffects computes predictions but not slopes (average marginal effects) for mlogit's one-row-per-choice data structure.
      Received by 1:
        show_columns = "ame": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
      Received by 1:
        show_columns = "ame": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For a design-based Cox model, test a term with `survey::regTermTest(fit, ~term)` and read a marginal survival curve with `survey::svykm()`.
      Received by 1:
        show_columns = "ame": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For absolute effects, use the survival estimand columns: `show_columns = c("b", "rmst")` with `tau = `, or `"risk_diff"` with `at_time = ` (coxph).
      Received by 1:
        show_columns = "ame": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_ci"` in `show_columns` is not available for `mlogit` models.
        i marginaleffects computes predictions but not slopes (average marginal effects) for mlogit's one-row-per-choice data structure.
      Received by 1:
        show_columns = "ame_ci": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_ci"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
      Received by 1:
        show_columns = "ame_ci": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_ci"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For a design-based Cox model, test a term with `survey::regTermTest(fit, ~term)` and read a marginal survival curve with `survey::svykm()`.
      Received by 1:
        show_columns = "ame_ci": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_ci"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For absolute effects, use the survival estimand columns: `show_columns = c("b", "rmst")` with `tau = `, or `"risk_diff"` with `at_time = ` (coxph).
      Received by 1:
        show_columns = "ame_ci": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` has no value for any model in the table: its tests are z tests, which have no degrees of freedom.
        i The column gives the degrees of freedom of the t tests of the AME, those of a model whose coefficients are tested on a t distribution.
      Received by 28:
        show_columns = "ame_df": bam, betareg, brglm_mean, clm, flac, gam_betar,
            gam_logit, gam_nb, geeglm, glm.nb, glm_logit, glm_poisson,
            glm_probit, glmer, glmmTMB, glmrob, hurdle, lmer, logistf, lrm,
            mblogit, multinom, polr, rlm, rms_Glm, survreg, tobit, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` is not available for `mlogit` models.
        i marginaleffects computes predictions but not slopes (average marginal effects) for mlogit's one-row-per-choice data structure.
      Received by 1:
        show_columns = "ame_df": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
      Received by 1:
        show_columns = "ame_df": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For a design-based Cox model, test a term with `survey::regTermTest(fit, ~term)` and read a marginal survival curve with `survey::svykm()`.
      Received by 1:
        show_columns = "ame_df": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For absolute effects, use the survival estimand columns: `show_columns = c("b", "rmst")` with `tau = `, or `"risk_diff"` with `at_time = ` (coxph).
      Received by 1:
        show_columns = "ame_df": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_p"` in `show_columns` is not available for `mlogit` models.
        i marginaleffects computes predictions but not slopes (average marginal effects) for mlogit's one-row-per-choice data structure.
      Received by 1:
        show_columns = "ame_p": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_p"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
      Received by 1:
        show_columns = "ame_p": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_p"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For a design-based Cox model, test a term with `survey::regTermTest(fit, ~term)` and read a marginal survival curve with `survey::svykm()`.
      Received by 1:
        show_columns = "ame_p": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_p"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For absolute effects, use the survival estimand columns: `show_columns = c("b", "rmst")` with `tau = `, or `"risk_diff"` with `at_time = ` (coxph).
      Received by 1:
        show_columns = "ame_p": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_se"` in `show_columns` is not available for `mlogit` models.
        i marginaleffects computes predictions but not slopes (average marginal effects) for mlogit's one-row-per-choice data structure.
      Received by 1:
        show_columns = "ame_se": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_se"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
      Received by 1:
        show_columns = "ame_se": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_se"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For a design-based Cox model, test a term with `survey::regTermTest(fit, ~term)` and read a marginal survival curve with `survey::svykm()`.
      Received by 1:
        show_columns = "ame_se": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_se"` in `show_columns` is not defined for Cox models.
        i Average marginal effects on a Cox proportional-hazards fit are on an ambiguous survival / hazard scale with unreliable standard errors. Report hazard ratios instead with `exponentiate = TRUE`.
        i For absolute effects, use the survival estimand columns: `show_columns = c("b", "rmst")` with `tau = `, or `"risk_diff"` with `at_time = ` (coxph).
      Received by 1:
        show_columns = "ame_se": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"df"` in `show_columns` has no value for any model in the table: its tests are z tests, which have no degrees of freedom.
        i The column gives the degrees of freedom of t tests (`lm`, a `glm` whose dispersion is estimated, `nlme::lme`, a survey design, a cluster-robust `vcov = "CR2"`, ...).
      Received by 34:
        show_columns = "df": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            fepois, flexsurvreg, gam_betar, gam_logit, gam_nb, geeglm, glm.nb,
            glm_logit, glm_poisson, glm_probit, glmer, glmmTMB, glmrob, hurdle,
            lmer, lrm, mblogit, mlogit, multinom, polr, pvgam, rlm, rms_Glm,
            survreg, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ess_bulk"` in `show_columns` is shown only when every model is Bayesian.
        i R-hat, ESS and MCSE are sampler diagnostics of the posterior draws; frequentist fits have none.
        i In a mixed table the automatic convergence guard already reports sampler problems per model in the footer.
      Received by 53:
        show_columns = "ess_bulk": bam, betareg, brglm_mean, clm, clmm, coxph,
            cph, feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit,
            gam_nb, geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls,
            hurdle, iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf,
            lrm, mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr,
            pvgam, rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph,
            svyglm, svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ess_tail"` in `show_columns` is shown only when every model is Bayesian.
        i R-hat, ESS and MCSE are sampler diagnostics of the posterior draws; frequentist fits have none.
        i In a mixed table the automatic convergence guard already reports sampler problems per model in the footer.
      Received by 53:
        show_columns = "ess_tail": bam, betareg, brglm_mean, clm, clmm, coxph,
            cph, feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit,
            gam_nb, geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls,
            hurdle, iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf,
            lrm, mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr,
            pvgam, rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph,
            svyglm, svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"mcse"` in `show_columns` is shown only when every model is Bayesian.
        i R-hat, ESS and MCSE are sampler diagnostics of the posterior draws; frequentist fits have none.
        i In a mixed table the automatic convergence guard already reports sampler problems per model in the footer.
      Received by 53:
        show_columns = "mcse": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb,
            geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls, hurdle,
            iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf, lrm,
            mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr, pvgam,
            rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph, svyglm,
            svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"n"` in `show_columns` has no value for any model in the table: the column gives the sample size of each univariable model of `table_regression_uv()`.
        i The sample size of a model is the fit statistic `"nobs"` of `show_fit_stats`, its number of events `"n_events"` there (Cox) or in `show_columns` (binary outcome).
      Received by 53:
        show_columns = "n": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb,
            geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls, hurdle,
            iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf, lrm,
            mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr, pvgam,
            rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph, svyglm,
            svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_chi2"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_chi2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_chi2"` in `show_columns` is not defined for `lm` models.
        i `"partial_chi2"` is the likelihood-ratio chi-square of a `glm` whose dispersion is fixed (binomial, Poisson, `MASS::glm.nb()`), of `coxph`, `survreg` and `polr`, the penalized likelihood-ratio chi-square of `logistf`, and the Wald chi-square of a mixed-effects model, of a bias-reduced `brglmFit` fit or under a robust variance.
        i Use `"partial_f"`, or `"partial_f2"`, `"partial_eta2"` or `"partial_omega2"` for the variance-explained partials of an `lm`.
      Received by 1:
        show_columns = "partial_chi2": lm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_chi2"` in `show_columns` is not defined for this model class (`glm`, Gamma).
        i `"partial_chi2"` is the likelihood-ratio chi-square of a `glm` whose dispersion is fixed (binomial, Poisson, `MASS::glm.nb()`), of `coxph`, `survreg` and `polr`, the penalized likelihood-ratio chi-square of `logistf`, and the Wald chi-square of a mixed-effects model, of a bias-reduced `brglmFit` fit or under a robust variance.
        i Use `"partial_f"`.
      Received by 1:
        show_columns = "partial_chi2": glm_gamma
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_chi2"` in `show_columns` is not defined for this model class (`glm`, gaussian).
        i `"partial_chi2"` is the likelihood-ratio chi-square of a `glm` whose dispersion is fixed (binomial, Poisson, `MASS::glm.nb()`), of `coxph`, `survreg` and `polr`, the penalized likelihood-ratio chi-square of `logistf`, and the Wald chi-square of a mixed-effects model, of a bias-reduced `brglmFit` fit or under a robust variance.
        i Use `"partial_f"`.
      Received by 1:
        show_columns = "partial_chi2": glm_gaussian
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_chi2"` in `show_columns` is not defined for this model class (`glm`, quasipoisson).
        i `"partial_chi2"` is the likelihood-ratio chi-square of a `glm` whose dispersion is fixed (binomial, Poisson, `MASS::glm.nb()`), of `coxph`, `survreg` and `polr`, the penalized likelihood-ratio chi-square of `logistf`, and the Wald chi-square of a mixed-effects model, of a bias-reduced `brglmFit` fit or under a robust variance.
        i Use `"partial_f"`.
      Received by 1:
        show_columns = "partial_chi2": glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_eta2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_eta2": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_eta2": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_eta2": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_eta2": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_eta2": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_eta2": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_eta2": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_eta2_ci": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_eta2_ci": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_eta2_ci": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_eta2_ci": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_eta2_ci": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_eta2_ci": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_eta2_ci": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_f": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`brglmFit`, binomial).
        i `"partial_f"` is not defined for a bias-reduced `brglmFit` fit: its coefficients are tested by z, without an F distribution, and its term-level test is the Wald chi-square.
        i Use `"partial_chi2"`, the Wald test of the term.
      Received by 1:
        show_columns = "partial_f": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`coxph`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`glm`, binomial).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 2:
        show_columns = "partial_f": glm_logit, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`glm`, poisson).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": glm_poisson
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`glmerMod`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": glmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`glmmTMB`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": glmmTMB
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`lme`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": lme
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`lmerMod`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`logistf`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`mmrm`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`negbin`, Negative Binomial).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`polr`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`survreg`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f"` in `show_columns` is not defined for this model class (`tobit`).
        i `"partial_f"` is the partial F of an `lm` and of a `glm` whose dispersion is estimated (gaussian, Gamma, inverse Gaussian, Tweedie, `negative.binomial(theta)` fitted by `glm()`, the quasi families), the F that `anova(reduced, full, test = "F")` reports, and of an `lmer()` fit under `vcov = "kenward-roger"`.
        i Use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_f2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_f2": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_f2": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_f2": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_f2": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_f2": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_f2": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_f2": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_f2_ci": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_f2_ci": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_f2_ci": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_f2_ci": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_f2_ci": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_f2_ci": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_f2_ci": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_omega2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_omega2": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_omega2": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_omega2": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_omega2": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_omega2": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_omega2": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_omega2": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_omega2_ci": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `Glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `brglmFit` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial Wald chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `coxph` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 3:
        show_columns = "partial_omega2_ci": glm_logit, glm_poisson, glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `glm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The analog for a `glm` whose dispersion is estimated is `"partial_f"`, the partial F test that `anova(reduced, full, test = "F")` reports.
        i Replace with `"partial_f"` or drop the token.
      Received by 3:
        show_columns = "partial_omega2_ci": glm_gamma, glm_gaussian, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `glmrob` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `logistf` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `lrm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `mgcv` GAMs.
        i spicy computes no term-level effect size or test for a GAM: `summary()` of the GAM gives the tests of its terms.
      Received by 5:
        show_columns = "partial_omega2_ci": bam, gam, gam_betar, gam_logit,
            gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `mmrm` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `negbin` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework. The `glm`-appropriate analog is `"partial_chi2"` (Type-II partial likelihood-ratio chi-square; Long & Freese 2014 <U+00A7>3.2.2, <U+00A7>3.2.4).
        i Replace with `"partial_chi2"` or drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `polr` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `survreg` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `svyglm` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `tobit` models.
        i Variance-explained partials (partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) apply to least-squares models only.
        i For the chi-square test of each term, use `"partial_chi2"`.
      Received by 1:
        show_columns = "partial_omega2_ci": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
      Received by 1:
        show_columns = "partial_omega2_ci": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for mixed-effects models.
        i Variance-explained partials do not apply to mixed models.
        i For a partial Wald chi-square test of each term, use `"partial_chi2"`.
      Received by 4:
        show_columns = "partial_omega2_ci": glmer, glmmTMB, lme, lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_p"` in `show_columns` is not defined for GEE fits (`geeglm`).
        i The partial likelihood-ratio chi-square, the partial F and the variance-explained partials need a true likelihood, a deviance or an OLS variance partition; GEE has none of them.
      Received by 1:
        show_columns = "partial_p": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"pd"` in `show_columns` is defined only for Bayesian fits.
        i The probability of direction is a posterior-draw summary (share of draws on the dominant side of zero); frequentist fits have none.
      Received by 53:
        show_columns = "pd": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb,
            geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls, hurdle,
            iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf, lrm,
            mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr, pvgam,
            rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph, svyglm,
            svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` has no value for any model in the table: the column gives the R<U+00B2> of each univariable model of `table_regression_uv()`.
        i The R<U+00B2> of a model is the fit statistic `"r2"` of `show_fit_stats`.
      Received by 3:
        show_columns = "r2": lm, ols, rlm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `Glm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"r2_deviance"`.
      Received by 1:
        show_columns = "r2": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `betareg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_ferrari")`.
      Received by 1:
        show_columns = "r2": betareg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `brglmFit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "r2": brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `clm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "r2": clm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `clmm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": clmm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `coxph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy. Its concordance is a fit-statistics row: `show_fit_stats = "concordance"`.
      Received by 1:
        show_columns = "r2": coxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `cph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": cph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `fixest` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"`, `"adj_r2"` or `"within_r2"`.
      Received by 1:
        show_columns = "r2": feols
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `flac` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "r2": flac
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `flexsurvreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `flic` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "r2": flic
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `geeglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `glm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_deviance")`.
      Received by 1:
        show_columns = "r2": glm_gaussian
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `glmerMod` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "r2": glmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `glmmTMB` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "r2": glmmTMB
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `glmrob` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `gls` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": gls
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `hurdle` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `iv_robust` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "r2": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `ivreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "r2": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `lm_robust` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "r2": lm_robust
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `lme` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "r2": lme
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `lmerMod` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_marginal"` or `"r2_conditional"`.
      Received by 1:
        show_columns = "r2": lmer
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `lmrob` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2_robust"` or `"adj_r2_robust"`.
      Received by 1:
        show_columns = "r2": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `logistf` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "pseudo_r2_tjur")`.
      Received by 1:
        show_columns = "r2": logistf
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `lrm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"pseudo_r2_tjur"`.
      Received by 1:
        show_columns = "r2": lrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mblogit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "r2": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"`, `"r2_deviance"`.
      Received by 2:
        show_columns = "r2": bam, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"pseudo_r2_tjur"`, `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "r2": gam_logit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`, and the R<U+00B2> of the glm of its family: `"r2_deviance"`.
      Received by 1:
        show_columns = "r2": gam
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mgcv` GAMs.
        i The column reports the R<U+00B2> of each fit of a univariable screen of least-squares models. For a GAM, ask for a fit-statistics row in `show_fit_stats`.
        i A GAM shows mgcv's adjusted R<U+00B2>, `"adj_r2"`.
      Received by 1:
        show_columns = "r2": gam_betar
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mlogit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `mmrm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `multinom` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "r2": multinom
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `negbin` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"`, `"pseudo_r2_nagelkerke"` or `"r2_deviance"`.
      Received by 1:
        show_columns = "r2": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `nls` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": nls
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `plm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"`, `"within_r2"`, `"between_r2"` or `"overall_r2"`.
      Received by 1:
        show_columns = "r2": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `polr` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit. Outside it only pseudo-R<U+00B2> measures exist (McFadden 1974, Cox & Snell 1989, Nagelkerke 1991, Tjur 2009); they disagree with one another, so spicy does not print one under an R<U+00B2> header without naming it.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"pseudo_r2_mcfadden"` or `"pseudo_r2_nagelkerke"`.
      Received by 1:
        show_columns = "r2": polr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `pvgam` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `rivreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Name the R<U+00B2> you want as a fit-statistics row in `show_fit_stats`: `"r2"` or `"adj_r2"`.
      Received by 1:
        show_columns = "r2": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `rq` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": rq
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `selection` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": selection
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `survreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": survreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `svycoxph` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy. Its concordance is a fit-statistics row: `show_fit_stats = "concordance"`.
      Received by 1:
        show_columns = "r2": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `svyglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `svyolr` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `tobit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": tobit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `vglm` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": vglm
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `zeroinfl` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i This class has no R<U+00B2> in spicy (see ?table_regression_models). Drop the token.
      Received by 1:
        show_columns = "r2": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Token `"rhat"` in `show_columns` is shown only when every model is Bayesian.
        i R-hat, ESS and MCSE are sampler diagnostics of the posterior draws; frequentist fits have none.
        i In a mixed table the automatic convergence guard already reports sampler problems per model in the footer.
      Received by 53:
        show_columns = "rhat": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb,
            geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls, hurdle,
            iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf, lrm,
            mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr, pvgam,
            rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph, svyglm,
            svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        Tokens `"lrt_change"` and `"p_change"` in `show_fit_stats` are not defined for `glmrob` models.
        i M-estimation minimizes a bounded loss rather than a likelihood or a residual sum of squares, so a hierarchy of robust fits has neither a likelihood-ratio test nor a partial F to report.
        i Drop the token, or compare the least-squares fits (`lm()`) if the hierarchy itself is the question.
      Received by 1:
        nested = TRUE: glmrob
      ----
      error: spicy_invalid_input, spicy_error
        Tokens `"r2_change"`, `"f_change"` and `"p_change"` in `show_fit_stats` are not defined for `lmrob` models.
        i M-estimation minimizes a bounded loss rather than a likelihood or a residual sum of squares, so a hierarchy of robust fits has neither a likelihood-ratio test nor a partial F to report.
        i Drop the token, or compare the least-squares fits (`lm()`) if the hierarchy itself is the question.
      Received by 1:
        nested = TRUE: lmrob
      ----
      error: spicy_invalid_input, spicy_error
        Tokens `"r2_change"`, `"f_change"` and `"p_change"` in `show_fit_stats` are not defined for `rlm` models.
        i M-estimation minimizes a bounded loss rather than a likelihood or a residual sum of squares, so a hierarchy of robust fits has neither a likelihood-ratio test nor a partial F to report.
        i Drop the token, or compare the least-squares fits (`lm()`) if the hierarchy itself is the question.
      Received by 1:
        nested = TRUE: rlm
      ----
      error: spicy_invalid_input, spicy_error
        `"beta"` is in `show_columns` but `standardized = "none"`.
        i Set `standardized` to one of: "refit", "posthoc", "basic", "smart", "pseudo" ("pseudo" is `glm` only).
        i Or remove `"beta"` from `show_columns`.
      Received by 53:
        show_columns = "beta": bam, betareg, brglm_mean, clm, clmm, coxph, cph,
            feols, flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb,
            geeglm, glm.nb, glm_gaussian, glmer, glmmTMB, glmrob, gls, hurdle,
            iv_robust, ivreg, lm, lm_robust, lme, lmer, lmrob, logistf, lrm,
            mblogit, mlogit, mmrm, multinom, nls, ols, plm_within, polr, pvgam,
            rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph, svyglm,
            svyolr, tobit, vglm, zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "boot_percentile"` requires `vcov = "bootstrap"` for every model.
        i Percentile CIs are quantiles of the bootstrap replicates; they reuse the same resamples as the bootstrap SEs (no second resampling pass).
        i Set `vcov = "bootstrap"` (tune with `boot_n`), or drop `ci_method = "boot_percentile"`.
      Received by 109:
        ci_method = "boot_percentile": bam, betareg, brglm_mean, brglm_ml, clm,
            clm_nominal, clm_scale, clmm, coxph, coxph_cluster, coxph_strata,
            cph, cph_xy, fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe, flac, flexsurvreg, flic, gam, gam_betar, gam_logit,
            gam_nb, geeglm, glm.nb, glm_gamma, glm_gaussian, glm_logit,
            glm_poisson, glm_probit, glm_quasi, glmer, glmer_nb, glmmTMB,
            glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle, glmmTMB_nbinom1,
            glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml, glmmTMB_zi, glmrob,
            gls, hurdle, hurdle_negbin, iv_robust, ivreg, ivreg_AER, lm,
            lm_robust, lm_robust_fe, lm_weighted, lme, lme_contrasts, lmer,
            lmer_ml, lmrob, logistf, logistf_wald, lrm, lrm_ordinal, lrm_robcov,
            lrm_xy, mblogit, mlogit, mmrm, mmrm_empirical, multinom, nls, ols,
            ols_xy, plm_between, plm_fd, plm_iv, plm_pooling, plm_random,
            plm_twoways, plm_weighted, plm_within, polr, pvgam, rivreg, rlm,
            rms_Glm, rms_Glm_logit, rms_Glm_xy, rq, selection, survreg,
            survreg_robust, survreg_strata, svycoxph, svyglm, svyglm_binomial,
            svyglm_quasibinomial, svyolr, tobit, vglm, vglm_betabinomial,
            vglm_multinomial, vglm_negbinomial, vglm_ordinal, vglm_tobit,
            zeroinfl, zeroinfl_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `Glm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 3:
        ci_method = "hdi": rms_Glm, rms_Glm_logit, rms_Glm_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `bam` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": bam
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `betareg` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": betareg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `brglmFit` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": brglm_mean, brglm_ml
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `clm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 3:
        ci_method = "hdi": clm, clm_nominal, clm_scale
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `clmm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": clmm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `coxph` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 3:
        ci_method = "hdi": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `cph` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": cph, cph_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `fixest` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 6:
        ci_method = "hdi": fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `flac` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": flac
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `flexsurvreg` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `flic` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": flic
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `gam` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 4:
        ci_method = "hdi": gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `geeglm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `glm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 6:
        ci_method = "hdi": glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `glmerMod` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": glmer, glmer_nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `glmmTMB` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 9:
        ci_method = "hdi": glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml,
            glmmTMB_zi
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `glmrob` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `gls` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": gls
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `hurdle` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": hurdle, hurdle_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `iv_robust` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `ivreg` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": ivreg, ivreg_AER
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lm_robust` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": lm_robust, lm_robust_fe
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": lm, lm_weighted
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lme` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": lme, lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lmerMod` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": lmer, lmer_ml
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lmrob` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `logistf` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": logistf, logistf_wald
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `lrm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 4:
        ci_method = "hdi": lrm, lrm_ordinal, lrm_robcov, lrm_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `mblogit` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `mlogit` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `mmrm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": mmrm, mmrm_empirical
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `multinom` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": multinom
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `negbin` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `nls` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": nls
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `ols` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": ols, ols_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `plm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 8:
        ci_method = "hdi": plm_between, plm_fd, plm_iv, plm_pooling, plm_random,
            plm_twoways, plm_weighted, plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `polr` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": polr
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `pvgam` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `rivreg` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `rlm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": rlm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `rq` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": rq
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `selection` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": selection
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `survreg` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 3:
        ci_method = "hdi": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `svycoxph` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `svyglm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 3:
        ci_method = "hdi": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `svyolr` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `tobit` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 1:
        ci_method = "hdi": tobit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `vglm` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 6:
        ci_method = "hdi": vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "hdi"` is defined only for Bayesian fits (`stanreg` / `brmsfit`).
        x `zeroinfl` has no posterior draws to take a highest-density interval of.
        i Frequentist fits use `ci_method = "wald"` (default), `"profile"`, or `"boot_percentile"`.
      Received by 2:
        ci_method = "hdi": zeroinfl, zeroinfl_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `Glm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0".
      Received by 1:
        ci_method = "profile": rms_Glm_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `Glm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": rms_Glm, rms_Glm_logit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `bam` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": bam
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `betareg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": betareg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `brglmFit` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": brglm_mean, brglm_ml
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `clmm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": clmm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `coxph` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0".
      Received by 3:
        ci_method = "profile": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `cph` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0".
      Received by 1:
        ci_method = "profile": cph_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `cph` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": cph
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `fixest` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 6:
        ci_method = "profile": fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `flac` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": flac
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `flexsurvreg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `flic` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": flic
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `gam` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 3:
        ci_method = "profile": gam, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `gam` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": gam_betar
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `geeglm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `glmerMod` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": glmer, glmer_nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `glmmTMB` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0" or "CR1".
      Received by 7:
        ci_method = "profile": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `glmmTMB` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": glmmTMB_ordinal, glmmTMB_reml
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `glmrob` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `gls` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": gls
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `hurdle` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `hurdle` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": hurdle_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `iv_robust` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `ivreg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0", "HC1", "CR0", "CR1", "CR2", "CR3" or "CR1S".
      Received by 1:
        ci_method = "profile": ivreg_AER
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `ivreg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3" or "CR1S".
      Received by 1:
        ci_method = "profile": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lm_robust` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": lm_robust, lm_robust_fe
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "CR1S", "bootstrap" or "jackknife".
      Received by 2:
        ci_method = "profile": lm, lm_weighted
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lme` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0", "CR1", "CR2" or "CR3".
      Received by 1:
        ci_method = "profile": lme
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lme` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lmerMod` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0", "CR1", "CR2" or "CR3".
      Received by 1:
        ci_method = "profile": lmer_ml
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lmerMod` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0", "CR1", "CR2", "CR3" or "kenward-roger".
      Received by 1:
        ci_method = "profile": lmer
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lmrob` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `logistf` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": logistf, logistf_wald
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lrm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0".
      Received by 2:
        ci_method = "profile": lrm_robcov, lrm_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `lrm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": lrm, lrm_ordinal
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `mblogit` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0" or "CR1".
      Received by 1:
        ci_method = "profile": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `mlogit` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `mmrm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 2:
        ci_method = "profile": mmrm, mmrm_empirical
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `multinom` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0" or "CR1".
      Received by 1:
        ci_method = "profile": multinom
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `negbin` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "HC0", "HC1", "HC2", "HC3", "HC4", "HC5", "CR0", "CR1", "CR2", "CR3", "bootstrap" or "jackknife".
      Received by 1:
        ci_method = "profile": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `nls` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": nls
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `ols` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0".
      Received by 1:
        ci_method = "profile": ols_xy
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `ols` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": ols
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `plm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0", "CR1" or "CR1S".
      Received by 1:
        ci_method = "profile": plm_iv
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `plm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR0", "CR1", "CR2", "CR3" or "CR1S".
      Received by 5:
        ci_method = "profile": plm_fd, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `plm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1S".
      Received by 1:
        ci_method = "profile": plm_weighted
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `plm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": plm_between
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `pvgam` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `rivreg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `rlm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": rlm
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `rq` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "nid", "iid", "ker", "rank" or "bootstrap".
      Received by 1:
        ci_method = "profile": rq
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `selection` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": selection
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `survreg` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 3:
        ci_method = "profile": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `svycoxph` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `svyglm` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 3:
        ci_method = "profile": svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `svyolr` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `tobit` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": tobit
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `zeroinfl` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default), with the classical variance or another `vcov` this fit takes: "CR1".
      Received by 1:
        ci_method = "profile": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not available for `zeroinfl` fits.
        x This class has no profile-likelihood interval; its CIs would silently fall back to Wald.
        i Use `ci_method = "wald"` (default).
      Received by 1:
        ci_method = "profile": zeroinfl_negbin
      ----
      error: spicy_invalid_input, spicy_error
        `exponentiate = TRUE` is not meaningful for a model with link "probit" (Model 1).
        i Probit coefficients are shifts on a latent standard-normal scale; their exponential has no interpretation.
        i exp(B) is a ratio only for logit (odds ratio), log (rate / risk / mean ratio), and binomial or ordinal cloglog (hazard ratio) links.
        i Drop `exponentiate = TRUE` for this model (one value per model: `exponentiate = c(TRUE, FALSE)`) or report response-scale effects via the AME column (`show_columns = c("b", "ame")`).
      Received by 1:
        exponentiate = TRUE: glm_probit
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` cannot compare REML fits whose fixed effects differ.
        i The restricted likelihood depends on the fixed-effects design matrix, so the two criteria are not on a common scale and the likelihood-ratio test is not valid (Pinheiro & Bates 2000, Section 2.4.2).
        i Refit both models by maximum likelihood, e.g. `update(m1, REML = FALSE)`, then compare.
        i REML comparisons stay valid when only the random structure differs.
      Received by 1:
        nested = TRUE: glmmTMB_reml
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` cannot compare REML fits whose fixed effects differ.
        i The restricted likelihood depends on the fixed-effects design matrix, so the two criteria are not on a common scale and the likelihood-ratio test is not valid (Pinheiro & Bates 2000, Section 2.4.2).
        i Refit both models by maximum likelihood, e.g. `update(m1, method = "ML")`, then compare.
        i REML comparisons stay valid when only the random structure differs.
      Received by 3:
        nested = TRUE: gls, lme, lme_contrasts
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` cannot compare REML fits whose fixed effects differ.
        i The restricted likelihood depends on the fixed-effects design matrix, so the two criteria are not on a common scale and the likelihood-ratio test is not valid (Pinheiro & Bates 2000, Section 2.4.2).
        i Refit both models by maximum likelihood, e.g. `update(m1, reml = FALSE)`, then compare.
        i REML comparisons stay valid when only the covariance structure differs.
      Received by 1:
        nested = TRUE: mmrm
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for GEE fits (`geeglm`).
        i GEE is estimated by quasi-likelihood: there is no likelihood-ratio change test.
        i Compare working models with QIC (`show_fit_stats = c("nobs", "qic")`), or use `geepack::anova.geeglm()` Wald tests outside the table.
      Received by 1:
        nested = TRUE: geeglm
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `brglmFit`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: brglm_mean
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `clmm`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: clmm
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `flic`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: flic
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `iv_robust`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `ivreg`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 2:
        nested = TRUE: ivreg, ivreg_AER
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `lm_robust`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 2:
        nested = TRUE: lm_robust, lm_robust_fe
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `logistf`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 2:
        nested = TRUE: logistf, logistf_wald
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `plm`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 4:
        nested = TRUE: plm_between, plm_fd, plm_iv, plm_pooling
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `pvgam`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: pvgam
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `rivreg`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: rivreg
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `svycoxph`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
        i For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`. Two nested `svyglm()` or `svycoxph()` fits are compared by `anova(fit0, fit)`.
      Received by 1:
        nested = TRUE: svycoxph
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `svyglm`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
        i For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`. Two nested `svyglm()` or `svycoxph()` fits are compared by `anova(fit0, fit)`.
      Received by 3:
        nested = TRUE: svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for an mmrm fit with an Empirical `vcov` (Model 1 and Model 2).
        i The likelihood-ratio test of two fits rests on the model-based variance and ignores the sandwich their coefficient rows show.
        i Refit the models without `vcov = "Empirical"` to compare them, or use `nested = FALSE`.
      Received by 1:
        nested = TRUE: mmrm_empirical
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE`: Model 2 has no more parameters than Model 1 (3 and 3).
        i Each model must add terms to the previous one; with no added parameter there is no change to test. List the models from the smallest to the largest, or use `nested = FALSE`.
      Received by 1:
        nested = TRUE: feols_iv
      ----
      error: spicy_invalid_input, spicy_error
        `re_ci = "profile"` is available for lme4 fits (`lmer` / `glmer`) only.
        x Model 1 is not fitted with lme4.
        i glmmTMB, nlme::lme and ordinal::clmm variance-component CIs already come from their own engines (TMB's sdreport; nlme's apVar; the clmm Hessian) under the default `re_ci = "wald"`.
      Received by 3:
        re_ci = "profile": clmm, glmmTMB, lme
      ----
      error: spicy_invalid_input, spicy_error
        `re_ci = "profile"` is not available for a panel model (`plm`).
        i Its variance components are method-of-moments estimates: there is no likelihood to compare or to profile.
        i Test the random effect with `plm::plmtest()`, or fit the model with `lme4::lmer()`, which takes both arguments.
      Received by 1:
        re_ci = "profile": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `re_test = "lrt"` is not available for a panel model (`plm`).
        i Its variance components are method-of-moments estimates: there is no likelihood to compare or to profile.
        i Test the random effect with `plm::plmtest()`, or fit the model with `lme4::lmer()`, which takes both arguments.
      Received by 1:
        re_test = "lrt": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `re_test = "rlrt"` is not available for a panel model (`plm`).
        i Its variance components are method-of-moments estimates: there is no likelihood to compare or to profile.
        i Test the random effect with `plm::plmtest()`, or fit the model with `lme4::lmer()`, which takes both arguments.
      Received by 1:
        re_test = "rlrt": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`Glm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": rms_Glm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`bam`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": bam
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`betareg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": betareg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`clm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": clm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`clmm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": clmm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`cph`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": cph
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`fixest`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": feols
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`flac`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": flac
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`flexsurvreg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": flexsurvreg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`flic`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": flic
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`gam`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 4:
        show_columns = "n_events": gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`geeglm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": geeglm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`glm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 4:
        show_columns = "n_events": glm_gamma, glm_gaussian, glm_poisson,
            glm_quasi
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`glmmTMB`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": glmmTMB
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`glmrob`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": glmrob
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`gls`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": gls
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`hurdle`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": hurdle
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`iv_robust`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": iv_robust
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`ivreg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": ivreg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lm_robust`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lm_robust
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lme`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lme
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lmerMod`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lmer
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lmrob`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lmrob
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`logistf`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": logistf
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`lrm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": lrm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`mblogit`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": mblogit
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`mlogit`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": mlogit
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`mmrm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": mmrm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`multinom`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": multinom
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`negbin`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": glm.nb
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`nls`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": nls
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`ols`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": ols
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`plm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": plm_within
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`polr`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": polr
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`pvgam`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": pvgam
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`rivreg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": rivreg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`rlm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": rlm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`rq`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": rq
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`selection`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": selection
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`survreg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": survreg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`svyglm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": svyglm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`svyolr`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": svyolr
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`tobit`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": tobit
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`vglm`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": vglm
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`zeroinfl`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": zeroinfl
      ----
      error: spicy_invalid_input, spicy_error
        `standardized = "pseudo"` (Menard 2011 fully-standardized) is defined for `glm` only.
        i Use `standardized = "refit"` for `lm` (refit on z-scored data, Cohen et al. 2003) or one of `"posthoc"` / `"basic"` / `"smart"` (algebraic scaling on the fitted model).
      Received by 3:
        standardized = "pseudo" (with beta): lm, ols, rlm
      ----
      error: spicy_unsupported, spicy_error
        RMST / risk-difference columns are not available for a design-based Cox fit.
        x Their standard errors come from a bootstrap of the rows, which ignores the strata and clusters of the design. For a contrast between clusters, it understates the standard error.
        i For a marginal survival curve under the design, use `survey::svykm()`; for a design-based test of a term, `survey::regTermTest(fit, ~term)`.
      Received by 8:
        show_columns = "risk_diff": svycoxph
        show_columns = "risk_diff_ci": svycoxph
        show_columns = "risk_diff_p": svycoxph
        show_columns = "risk_diff_se": svycoxph
        show_columns = "rmst": svycoxph
        show_columns = "rmst_ci": svycoxph
        show_columns = "rmst_p": svycoxph
        show_columns = "rmst_se": svycoxph
      ----
      error: spicy_unsupported, spicy_error
        `re_test = "rlrt"` (exact restricted LRT) is only defined for a Gaussian `lmer` / `lme` fit with a single variance component.
        i Use `re_test = "lrt"` (chi-bar-squared LR test) for richer random structures.
      Received by 3:
        re_test = "rlrt": clmm, glmer, glmmTMB
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not available for GEE fits (`geeglm`).
        i There is no established convention for standardizing population-averaged coefficients: the response SD mixes within- and between-cluster variance.
        i Standardize predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "basic" (with beta): geeglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not available for `mmrm` models.
        i The response of a repeated-measures model has one SD per visit and no single scale to standardize on.
        i Standardize the predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "basic" (with beta): mmrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not available for a `glmmTMB` fit with the ordinal family.
        i An ordinal outcome has no scale to standardize, as for `ordinal::clm()` and `ordinal::clmm()` fits.
      Received by 1:
        standardized = "basic" (with beta): glmmTMB_ordinal
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`Glm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): rms_Glm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`bam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): bam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`betareg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): betareg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`clm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): clm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`clmm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): clmm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`coxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): coxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`cph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): cph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`fixest`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): feols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`flac`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): flac
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`flexsurvreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): flexsurvreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`flic`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): flic
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`gam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 4:
        standardized = "basic" (with beta): gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`glmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): glmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`gls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): gls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`hurdle`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): hurdle
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`iv_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): iv_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`ivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): ivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`lm_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): lm_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`lmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): lmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`logistf`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): logistf
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`lrm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): lrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`mblogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): mblogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`mlogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): mlogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`multinom`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): multinom
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`nls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): nls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`ols`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): ols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`plm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): plm_within
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`polr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): polr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`pvgam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): pvgam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`rivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): rivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`rlm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): rlm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`rq`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): rq
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`selection`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): selection
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`survreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): survreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`svycoxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): svycoxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`svyglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): svyglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`svyolr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): svyolr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`tobit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): tobit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`vglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "basic" (with beta): vglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "basic"` is not supported for this model class (`zeroinfl`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "basic" (with beta): zeroinfl
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not available for GEE fits (`geeglm`).
        i There is no established convention for standardizing population-averaged coefficients: the response SD mixes within- and between-cluster variance.
        i Standardize predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "posthoc" (with beta): geeglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not available for `mmrm` models.
        i The response of a repeated-measures model has one SD per visit and no single scale to standardize on.
        i Standardize the predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "posthoc" (with beta): mmrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not available for a `glmmTMB` fit with the ordinal family.
        i An ordinal outcome has no scale to standardize, as for `ordinal::clm()` and `ordinal::clmm()` fits.
      Received by 1:
        standardized = "posthoc" (with beta): glmmTMB_ordinal
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`Glm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): rms_Glm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`bam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): bam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`betareg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): betareg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`clm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): clm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`clmm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): clmm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`coxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): coxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`cph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): cph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`fixest`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): feols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`flac`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): flac
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`flexsurvreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): flexsurvreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`flic`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): flic
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`gam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 4:
        standardized = "posthoc" (with beta): gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`glmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): glmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`gls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): gls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`hurdle`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): hurdle
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`iv_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): iv_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`ivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): ivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`lm_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): lm_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`lmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): lmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`logistf`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): logistf
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`lrm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): lrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`mblogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): mblogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`mlogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): mlogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`multinom`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): multinom
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`nls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): nls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`ols`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): ols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`plm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): plm_within
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`polr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): polr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`pvgam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): pvgam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`rivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): rivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`rlm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): rlm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`rq`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): rq
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`selection`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): selection
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`survreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): survreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`svycoxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): svycoxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`svyglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): svyglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`svyolr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): svyolr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`tobit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): tobit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`vglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "posthoc" (with beta): vglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "posthoc"` is not supported for this model class (`zeroinfl`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "posthoc" (with beta): zeroinfl
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not available for GEE fits (`geeglm`).
        i There is no established convention for standardizing population-averaged coefficients: the response SD mixes within- and between-cluster variance.
        i Standardize predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "pseudo" (with beta): geeglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not available for `mmrm` models.
        i The response of a repeated-measures model has one SD per visit and no single scale to standardize on.
        i Standardize the predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "pseudo" (with beta): mmrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not available for a `glmmTMB` fit with the ordinal family.
        i An ordinal outcome has no scale to standardize, as for `ordinal::clm()` and `ordinal::clmm()` fits.
      Received by 1:
        standardized = "pseudo" (with beta): glmmTMB_ordinal
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`Glm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): rms_Glm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`bam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): bam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`betareg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): betareg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`clm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): clm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`clmm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): clmm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`coxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): coxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`cph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): cph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`fixest`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): feols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`flac`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): flac
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`flexsurvreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): flexsurvreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`flic`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): flic
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`gam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 4:
        standardized = "pseudo" (with beta): gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`glmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): glmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`gls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): gls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`hurdle`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): hurdle
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`iv_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): iv_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`ivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): ivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`lm_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): lm_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`lmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): lmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`logistf`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): logistf
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`lrm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): lrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`mblogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): mblogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`mlogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): mlogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`multinom`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): multinom
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`nls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): nls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`plm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): plm_within
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`polr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): polr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`pvgam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): pvgam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`rivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): rivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`rq`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): rq
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`selection`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): selection
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`survreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): survreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`svycoxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): svycoxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`svyglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): svyglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`svyolr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): svyolr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`tobit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): tobit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`vglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "pseudo" (with beta): vglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not supported for this model class (`zeroinfl`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "pseudo" (with beta): zeroinfl
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not available for GEE fits (`geeglm`).
        i There is no established convention for standardizing population-averaged coefficients: the response SD mixes within- and between-cluster variance.
        i Standardize predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "refit" (with beta): geeglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not available for `mmrm` models.
        i The response of a repeated-measures model has one SD per visit and no single scale to standardize on.
        i Standardize the predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "refit" (with beta): mmrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not available for a `glmmTMB` fit with the ordinal family.
        i An ordinal outcome has no scale to standardize, as for `ordinal::clm()` and `ordinal::clmm()` fits.
      Received by 1:
        standardized = "refit" (with beta): glmmTMB_ordinal
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`Glm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): rms_Glm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`bam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): bam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`betareg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): betareg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`clm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): clm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`clmm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): clmm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`coxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): coxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`cph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): cph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`fixest`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): feols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`flac`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): flac
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`flexsurvreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): flexsurvreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`flic`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): flic
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`gam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 4:
        standardized = "refit" (with beta): gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`glmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): glmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`gls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): gls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`hurdle`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): hurdle
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`iv_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): iv_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`ivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): ivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`lm_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): lm_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`lmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): lmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`logistf`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): logistf
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`lrm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): lrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`mblogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): mblogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`mlogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): mlogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`multinom`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): multinom
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`nls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): nls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`ols`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): ols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`plm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): plm_within
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`polr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): polr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`pvgam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): pvgam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`rivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): rivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`rlm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): rlm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`rq`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): rq
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`selection`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): selection
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`survreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): survreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`svycoxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): svycoxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`svyglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): svyglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`svyolr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): svyolr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`tobit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): tobit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`vglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "refit" (with beta): vglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not supported for this model class (`zeroinfl`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "refit" (with beta): zeroinfl
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not available for GEE fits (`geeglm`).
        i There is no established convention for standardizing population-averaged coefficients: the response SD mixes within- and between-cluster variance.
        i Standardize predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "smart" (with beta): geeglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not available for `mmrm` models.
        i The response of a repeated-measures model has one SD per visit and no single scale to standardize on.
        i Standardize the predictors before fitting to compare effect magnitudes.
      Received by 1:
        standardized = "smart" (with beta): mmrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not available for a `glmmTMB` fit with the ordinal family.
        i An ordinal outcome has no scale to standardize, as for `ordinal::clm()` and `ordinal::clmm()` fits.
      Received by 1:
        standardized = "smart" (with beta): glmmTMB_ordinal
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`Glm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): rms_Glm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`bam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): bam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`betareg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): betareg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`clm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): clm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`clmm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): clmm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`coxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): coxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`cph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): cph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`fixest`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): feols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`flac`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): flac
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`flexsurvreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): flexsurvreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`flic`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): flic
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`gam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 4:
        standardized = "smart" (with beta): gam, gam_betar, gam_logit, gam_nb
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`glmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): glmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`gls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): gls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`hurdle`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): hurdle
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`iv_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): iv_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`ivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): ivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`lm_robust`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): lm_robust
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`lmrob`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): lmrob
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`logistf`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): logistf
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`lrm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): lrm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`mblogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): mblogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`mlogit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): mlogit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`multinom`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): multinom
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`nls`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): nls
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`ols`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): ols
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`plm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): plm_within
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`polr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): polr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`pvgam`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): pvgam
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`rivreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): rivreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`rlm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): rlm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`rq`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): rq
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`selection`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): selection
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`survreg`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): survreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`svycoxph`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): svycoxph
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`svyglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): svyglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`svyolr`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): svyolr
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`tobit`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): tobit
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`vglm`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
      Received by 1:
        standardized = "smart" (with beta): vglm
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "smart"` is not supported for this model class (`zeroinfl`).
        i Standardized coefficients are available for `lm`, `glm` (incl. `MASS::glm.nb`), mixed models (`lmer` / `glmer` / `glmmTMB` / `nlme::lme`), and fixed-effects `stan_glm`-style and standard-formula `brm()` fits ("posthoc" / "basic" / "smart").
        i To compare predictor effects, use average marginal effects: `show_columns = c("b", "ame")`.
      Received by 1:
        standardized = "smart" (with beta): zeroinfl
      ----
      warning: spicy_caveat, spicy_warning
        Model 2 is a gaussian / identity glm.
        i This is mathematically equivalent to `lm()`. Refitting with `lm()` gives access to the variance-explained partial effect sizes (partial_f2 / <U+03B7><U+00B2> / <U+03C9><U+00B2>), which are not defined for the glm route.
      Received by 1:
        nested = TRUE: glm_gaussian
      ----
      warning: spicy_caveat, spicy_warning
        Singular fit (Model 1, Model 2): the random-effect structure is estimated at or near the boundary of the parameter space -- a variance of 0, or a correlation of <U+00B1>1.
        i Consider simplifying the random structure (drop the offending term), or test whether it belongs with `re_test = "lrt"`.
      Received by 2:
        nested = TRUE: glmmTMB_beta, glmmTMB_zi
      ----
      warning: spicy_caveat, spicy_warning
        Singular fit (Model 1, Model 2): the random-effect structure is estimated at or near the boundary of the parameter space -- a variance of 0, or a correlation of <U+00B1>1.
        i Consider simplifying the random structure (drop the offending term), or test whether it belongs with `re_test = "lrt"`. See `help("isSingular", package = "lme4")`.
      Received by 1:
        nested = TRUE: glmer
      ----
      warning: spicy_caveat, spicy_warning
        `standardized = "pseudo"` (Menard fully-standardized) is defined for binomial families with logit / probit / cloglog / log links.
        i Family `Gamma` (link `log`) is outside this scope; <U+03B2> returned as NA.
        i For non-binomial glms, use `standardized = "refit"` (Long & Freese 2014 <U+00A7>4.7.2) or one of `"posthoc"` / `"basic"` / `"smart"`.
      Received by 1:
        standardized = "pseudo" (with beta): glm_gamma
      ----
      warning: spicy_caveat, spicy_warning
        `standardized = "pseudo"` (Menard fully-standardized) is defined for binomial families with logit / probit / cloglog / log links.
        i Family `Negative Binomial` (link `log`) is outside this scope; <U+03B2> returned as NA.
        i For non-binomial glms, use `standardized = "refit"` (Long & Freese 2014 <U+00A7>4.7.2) or one of `"posthoc"` / `"basic"` / `"smart"`.
      Received by 1:
        standardized = "pseudo" (with beta): glm.nb
      ----
      warning: spicy_caveat, spicy_warning
        `standardized = "pseudo"` (Menard fully-standardized) is defined for binomial families with logit / probit / cloglog / log links.
        i Family `gaussian` (link `identity`) is outside this scope; <U+03B2> returned as NA.
        i For non-binomial glms, use `standardized = "refit"` (Long & Freese 2014 <U+00A7>4.7.2) or one of `"posthoc"` / `"basic"` / `"smart"`.
      Received by 1:
        standardized = "pseudo" (with beta): glm_gaussian
      ----
      warning: spicy_caveat, spicy_warning
        `standardized = "pseudo"` (Menard fully-standardized) is defined for binomial families with logit / probit / cloglog / log links.
        i Family `poisson` (link `log`) is outside this scope; <U+03B2> returned as NA.
        i For non-binomial glms, use `standardized = "refit"` (Long & Freese 2014 <U+00A7>4.7.2) or one of `"posthoc"` / `"basic"` / `"smart"`.
      Received by 1:
        standardized = "pseudo" (with beta): glm_poisson
      ----
      warning: spicy_caveat, spicy_warning
        `standardized = "pseudo"` (Menard fully-standardized) is defined for binomial families with logit / probit / cloglog / log links.
        i Family `quasipoisson` (link `log`) is outside this scope; <U+03B2> returned as NA.
        i For non-binomial glms, use `standardized = "refit"` (Long & Freese 2014 <U+00A7>4.7.2) or one of `"posthoc"` / `"basic"` / `"smart"`.
      Received by 1:
        standardized = "pseudo" (with beta): glm_quasi
      ----
      warning: spicy_fallback, spicy_warning
        The AME are computed on the model frame: the data of the fit were not all found again.
        i To avoid it, keep the variables of the fit in a data frame of the workspace, or attach the data to the model, for this table to read: `marginaleffects::set_modeldata(model, data)`.
      Received by 15:
        show_columns = "ame": bam, gam, gam_betar, gam_logit, gam_nb
        show_columns = "ame_df": bam, gam, gam_betar, gam_logit, gam_nb
        show_columns = "ame_p": bam, gam, gam_betar, gam_logit, gam_nb
      ----
      warning: spicy_fallback, spicy_warning
        `standardized = "basic"` is not yet implemented for mixed-effects fits; falling back to "refit".
        i Refit standardizes the variables and refits the model, which avoids the ambiguous sd(Y) decomposition that the algebraic methods rely on.
      Received by 4:
        standardized = "basic" (with beta): glmer, glmmTMB, lme, lmer
      ----
      warning: spicy_fallback, spicy_warning
        `standardized = "posthoc"` is not yet implemented for mixed-effects fits; falling back to "refit".
        i Refit standardizes the variables and refits the model, which avoids the ambiguous sd(Y) decomposition that the algebraic methods rely on.
      Received by 4:
        standardized = "posthoc" (with beta): glmer, glmmTMB, lme, lmer
      ----
      warning: spicy_fallback, spicy_warning
        `standardized = "pseudo"` is not yet implemented for mixed-effects fits; falling back to "refit".
        i Refit standardizes the variables and refits the model, which avoids the ambiguous sd(Y) decomposition that the algebraic methods rely on.
      Received by 4:
        standardized = "pseudo" (with beta): glmer, glmmTMB, lme, lmer
      ----
      warning: spicy_fallback, spicy_warning
        `standardized = "smart"` is not yet implemented for mixed-effects fits; falling back to "refit".
        i Refit standardizes the variables and refits the model, which avoids the ambiguous sd(Y) decomposition that the algebraic methods rely on.
      Received by 4:
        standardized = "smart" (with beta): glmer, glmmTMB, lme, lmer
      ----
      warning: spicy_ignored_arg, spicy_warning
        `exponentiate = TRUE` has no effect on a sample-selection model.
        i The selection equation of a sample-selection model is a probit and its outcome equation is linear (a probit for a binary outcome): exp(B) is no ratio on either, so its coefficients stay on their own scale.
      Received by 1:
        exponentiate = TRUE: selection
      ----
      warning: spicy_ignored_arg, spicy_warning
        `exponentiate = TRUE` has no effect on identity-link fits.
        i exp() is only applied to fits whose coefficients are on a log / logit scale (odds, rate, risk, hazard, or time ratios). Drop the argument for identity-link (gaussian) fits.
      Received by 21:
        exponentiate = TRUE: feols, gam, glm_gaussian, glmmTMB, gls, iv_robust,
            ivreg, lm, lm_robust, lme, lmer, lmrob, mmrm, nls, ols, plm_within,
            rivreg, rlm, rq, svyglm, tobit
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_ci = "profile"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 47:
        re_ci = "profile": bam, betareg, brglm_mean, clm, coxph, cph, feols,
            flac, flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb, geeglm,
            glm.nb, glm_gaussian, glmrob, gls, hurdle, iv_robust, ivreg, lm,
            lm_robust, lmrob, logistf, lrm, mblogit, mlogit, mmrm, multinom, nls,
            ols, polr, pvgam, rivreg, rlm, rms_Glm, rq, selection, survreg,
            svycoxph, svyglm, svyolr, tobit, vglm, zeroinfl
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_test = "lrt"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 47:
        re_test = "lrt": bam, betareg, brglm_mean, clm, coxph, cph, feols, flac,
            flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb, geeglm, glm.nb,
            glm_gaussian, glmrob, gls, hurdle, iv_robust, ivreg, lm, lm_robust,
            lmrob, logistf, lrm, mblogit, mlogit, mmrm, multinom, nls, ols, polr,
            pvgam, rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph,
            svyglm, svyolr, tobit, vglm, zeroinfl
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_test = "rlrt"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 47:
        re_test = "rlrt": bam, betareg, brglm_mean, clm, coxph, cph, feols, flac,
            flexsurvreg, flic, gam, gam_betar, gam_logit, gam_nb, geeglm, glm.nb,
            glm_gaussian, glmrob, gls, hurdle, iv_robust, ivreg, lm, lm_robust,
            lmrob, logistf, lrm, mblogit, mlogit, mmrm, multinom, nls, ols, polr,
            pvgam, rivreg, rlm, rms_Glm, rq, selection, survreg, svycoxph,
            svyglm, svyolr, tobit, vglm, zeroinfl
      ----
      warning: spicy_undefined_stat, spicy_warning
        `nested = TRUE` has no change test of Model 2 against Model 1; its statistic and p are left empty.
        x The effective degrees of freedom grow by 0.27, less than the one of an added parameter.
        i The smoothness of a GAM is estimated anew in each model. The rows of Model 2 test each of its terms.
      Received by 1:
        nested = TRUE: bam

# the refusals and warnings of the argument sweep keep their text and class: Stan

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`brmsfit`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": brmsfit
        show_columns = "risk_diff_ci": brmsfit
        show_columns = "risk_diff_p": brmsfit
        show_columns = "risk_diff_se": brmsfit
        show_columns = "rmst": brmsfit
        show_columns = "rmst_ci": brmsfit
        show_columns = "rmst_p": brmsfit
        show_columns = "rmst_se": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        RMST / risk-difference columns are not available for this model class (`stanreg`).
        i They are computed by g-computation from a `survival::coxph` fit on right-censored single-record data, or a `survival::survreg` fit.
      Received by 8:
        show_columns = "risk_diff": stanreg
        show_columns = "risk_diff_ci": stanreg
        show_columns = "risk_diff_p": stanreg
        show_columns = "risk_diff_se": stanreg
        show_columns = "rmst": stanreg
        show_columns = "rmst_ci": stanreg
        show_columns = "rmst_p": stanreg
        show_columns = "rmst_se": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `brmsfit`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 9:
        show_columns = "partial_chi2": brmsfit
        show_columns = "partial_eta2": brmsfit
        show_columns = "partial_eta2_ci": brmsfit
        show_columns = "partial_f": brmsfit
        show_columns = "partial_f2": brmsfit
        show_columns = "partial_f2_ci": brmsfit
        show_columns = "partial_omega2": brmsfit
        show_columns = "partial_omega2_ci": brmsfit
        show_columns = "partial_p": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        Term-level columns (`partial_*`) are not available for `stanreg`.
        i The partial effect sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) are defined here for the least-squares families. The term-level tests are `partial_f` for `lm` and for a `glm` whose dispersion is estimated, and `partial_chi2` for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the mixed-effects families. This class has neither (see ?table_regression_models).
        i Drop the `partial_*` token(s) from `show_columns`.
      Received by 3:
        show_columns = "partial_chi2": stanreg
        show_columns = "partial_f": stanreg
        show_columns = "partial_p": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `brmsfit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_bayes")`.
      Received by 1:
        show_columns = "adj_r2": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"adj_r2"` in `show_columns` is not defined for `stanreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_bayes")`.
      Received by 1:
        show_columns = "adj_r2": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_df"` in `show_columns` has no value for any model in the table: a posterior has no test.
        i The column gives the degrees of freedom of the t tests of the AME, those of a model whose coefficients are tested on a t distribution.
      Received by 2:
        show_columns = "ame_df": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"ame_p"` in `show_columns` is not defined for Bayesian fits.
        i A posterior has no p-value or t-statistic (for coefficients or AMEs). The probability of direction (`"pd"`) is the closest posterior summary.
      Received by 2:
        show_columns = "ame_p": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"df"` in `show_columns` has no value for any model in the table: a posterior has no test.
        i The column gives the degrees of freedom of t tests (`lm`, a `glm` whose dispersion is estimated, `nlme::lme`, a survey design, a cluster-robust `vcov = "CR2"`, ...).
      Received by 2:
        show_columns = "df": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"n"` in `show_columns` has no value for any model in the table: the column gives the sample size of each univariable model of `table_regression_uv()`.
        i The sample size of a model is the fit statistic `"nobs"` of `show_fit_stats`, its number of events `"n_events"` there (Cox) or in `show_columns` (binary outcome).
      Received by 2:
        show_columns = "n": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_eta2_ci"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_eta2_ci": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_f2_ci"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_f2_ci": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"partial_omega2_ci"` in `show_columns` is not defined for `stanreg` models.
        i Variance-explained partition (R<U+00B2> / partial f<U+00B2> / <U+03B7><U+00B2> / <U+03C9><U+00B2>) does not apply outside the least-squares framework, and this class has no term-level test in spicy (see ?table_regression_models).
        i Drop the token.
      Received by 1:
        show_columns = "partial_omega2_ci": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `brmsfit` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_bayes")`.
      Received by 1:
        show_columns = "r2": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        Token `"r2"` in `show_columns` is not defined for `stanreg` models.
        i The column reports the classical R<U+00B2> of the least-squares variance partition, fit by fit.
        i Ask for the R<U+00B2> of the fit as a fit-statistics row: `show_fit_stats = c("nobs", "r2_bayes")`.
      Received by 1:
        show_columns = "r2": stanreg
      ----
      error: spicy_invalid_input, spicy_error
        Tokens `"p"` and `"p_adj"` in `show_columns` are not defined for Bayesian fits.
        i A posterior has no p-value or t-statistic (for coefficients or AMEs). The probability of direction (`"pd"`) is the closest posterior summary.
      Received by 2:
        show_columns = "p_adj" (p_adjust = "holm"): brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `"beta"` is in `show_columns` but `standardized = "none"`.
        i Set `standardized` to one of: "refit", "posthoc", "basic", "smart", "pseudo" ("pseudo" is `glm` only).
        i Or remove `"beta"` from `show_columns`.
      Received by 2:
        show_columns = "beta": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "boot_percentile"` is not defined for Bayesian fits.
        i A posterior has no profile likelihood or bootstrap replicates; the credible interval is computed from the posterior draws.
        i Use the default equal-tailed credible interval, or `ci_method = "hdi"` for the highest-density interval.
      Received by 2:
        ci_method = "boot_percentile": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `ci_method = "profile"` is not defined for Bayesian fits.
        i A posterior has no profile likelihood or bootstrap replicates; the credible interval is computed from the posterior draws.
        i Use the default equal-tailed credible interval, or `ci_method = "hdi"` for the highest-density interval.
      Received by 2:
        ci_method = "profile": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `nested = TRUE` is not available for `stanreg`.
        i The change statistics compare each model with the one before it, and this class has no test of two nested fits here. One model that cannot be compared removes the comparison for the whole table.
        i Render the models side by side with `nested = FALSE`.
      Received by 1:
        nested = TRUE: stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `p_adjust` is not available for Bayesian fits: there are no p-values to adjust.
        i Bayesian tables report posterior medians and credible intervals; the probability-of-direction column (`show_columns = "pd"`) is the closest posterior summary.
      Received by 2:
        p_adjust = "holm": brmsfit, stanreg
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`brmsfit`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": brmsfit
      ----
      error: spicy_invalid_input, spicy_error
        `show_columns = "n_events"` is not available for this model class (`stanreg`).
        i Outcome event counts need a binary (binomial family) outcome with an ungrouped 0/1, logical, or two-level factor response -- or a coxph or svycoxph fit on right-censored single-record data.
        i The model-total event count is also available as a fit statistic for survival models: `show_fit_stats = c("nobs", "n_events")`.
      Received by 1:
        show_columns = "n_events": stanreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "pseudo"` is not available for Bayesian fits.
        i "pseudo" needs the latent variance Var(eta-hat), which varies per posterior draw; its draws-native version is planned.
        i Use "posthoc", "basic" or "smart" (exact affine rescales of the posterior draws), or standardize predictors before fitting (Gelman, Hill & Vehtari 2020, ch. 12).
      Received by 2:
        standardized = "pseudo" (with beta): brmsfit, stanreg
      ----
      error: spicy_unsupported_standardized, spicy_error
        `standardized = "refit"` is not available for Bayesian fits.
        i "refit" would re-run the MCMC sampler on z-scored data inside a table call (minutes per model).
        i Use "posthoc", "basic" or "smart" (exact affine rescales of the posterior draws), or standardize predictors before fitting (Gelman, Hill & Vehtari 2020, ch. 12).
      Received by 2:
        standardized = "refit" (with beta): brmsfit, stanreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        `exponentiate = TRUE` has no effect on identity-link fits.
        i exp() is only applied to fits whose coefficients are on a log / logit scale (odds, rate, risk, hazard, or time ratios). Drop the argument for identity-link (gaussian) fits.
      Received by 2:
        exponentiate = TRUE: brmsfit, stanreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_ci = "profile"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 2:
        re_ci = "profile": brmsfit, stanreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_test = "lrt"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 2:
        re_test = "lrt": brmsfit, stanreg
      ----
      warning: spicy_ignored_arg, spicy_warning
        `re_test = "rlrt"` has no effect: no model in the table has random effects.
        i The `re_*` arguments act on the random-effects rows of mixed models. Drop it for this table.
      Received by 2:
        re_test = "rlrt": brmsfit, stanreg

