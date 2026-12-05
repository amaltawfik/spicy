# the refusals of the df sweep keep their text and class

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`Glm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 16:
        `df = "clusters"`: rms_Glm, rms_Glm_logit, rms_Glm_xy
        `df = "clusters"` with vcov = "CR0": rms_Glm_xy
        `df = "residual"`: rms_Glm, rms_Glm_logit, rms_Glm_xy
        `df = "residual"` with vcov = "CR0": rms_Glm_xy
        `df = 30`: rms_Glm, rms_Glm_logit, rms_Glm_xy
        `df = 30` with vcov = "CR0": rms_Glm_xy
        `df = Inf`: rms_Glm, rms_Glm_logit, rms_Glm_xy
        `df = Inf` with vcov = "CR0": rms_Glm_xy
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`bam`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: bam
        `df = "clusters"` with vcov = "CR1": bam
        `df = "residual"`: bam
        `df = "residual"` with vcov = "CR1": bam
        `df = 30`: bam
        `df = 30` with vcov = "CR1": bam
        `df = Inf`: bam
        `df = Inf` with vcov = "CR1": bam
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`betareg`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: betareg
        `df = "clusters"` with vcov = "CR1": betareg
        `df = "residual"`: betareg
        `df = "residual"` with vcov = "CR1": betareg
        `df = 30`: betareg
        `df = 30` with vcov = "CR1": betareg
        `df = Inf`: betareg
        `df = Inf` with vcov = "CR1": betareg
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`clm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 16:
        `df = "clusters"`: clm, clm_nominal, clm_scale
        `df = "clusters"` with vcov = "CR1": clm
        `df = "residual"`: clm, clm_nominal, clm_scale
        `df = "residual"` with vcov = "CR1": clm
        `df = 30`: clm, clm_nominal, clm_scale
        `df = 30` with vcov = "CR1": clm
        `df = Inf`: clm, clm_nominal, clm_scale
        `df = Inf` with vcov = "CR1": clm
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`clmm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: clmm
        `df = "residual"`: clmm
        `df = 30`: clmm
        `df = Inf`: clmm
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`coxph`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 24:
        `df = "clusters"`: coxph, coxph_cluster, coxph_strata
        `df = "clusters"` with vcov = "CR0": coxph, coxph_cluster, coxph_strata
        `df = "residual"`: coxph, coxph_cluster, coxph_strata
        `df = "residual"` with vcov = "CR0": coxph, coxph_cluster, coxph_strata
        `df = 30`: coxph, coxph_cluster, coxph_strata
        `df = 30` with vcov = "CR0": coxph, coxph_cluster, coxph_strata
        `df = Inf`: coxph, coxph_cluster, coxph_strata
        `df = Inf` with vcov = "CR0": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`cph`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: cph, cph_xy
        `df = "clusters"` with vcov = "CR0": cph_xy
        `df = "residual"`: cph, cph_xy
        `df = "residual"` with vcov = "CR0": cph_xy
        `df = 30`: cph, cph_xy
        `df = 30` with vcov = "CR0": cph_xy
        `df = Inf`: cph, cph_xy
        `df = Inf` with vcov = "CR0": cph_xy
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`fixest`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 24:
        `df = "clusters"`: fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
        `df = "residual"`: fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
        `df = 30`: fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
        `df = Inf`: fenegbin, feols, feols_iv, feols_nofe, fepois, fepois_nofe
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`flexsurvreg`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: flexsurvreg
        `df = "residual"`: flexsurvreg
        `df = 30`: flexsurvreg
        `df = Inf`: flexsurvreg
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`gam`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 28:
        `df = "clusters"`: gam, gam_betar, gam_logit, gam_nb
        `df = "clusters"` with vcov = "CR1": gam, gam_logit, gam_nb
        `df = "residual"`: gam, gam_betar, gam_logit, gam_nb
        `df = "residual"` with vcov = "CR1": gam, gam_logit, gam_nb
        `df = 30`: gam, gam_betar, gam_logit, gam_nb
        `df = 30` with vcov = "CR1": gam, gam_logit, gam_nb
        `df = Inf`: gam, gam_betar, gam_logit, gam_nb
        `df = Inf` with vcov = "CR1": gam, gam_logit, gam_nb
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`geeglm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: geeglm
        `df = "residual"`: geeglm
        `df = 30`: geeglm
        `df = Inf`: geeglm
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`glmerMod`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: glmer, glmer_nb
        `df = "residual"`: glmer, glmer_nb
        `df = 30`: glmer, glmer_nb
        `df = Inf`: glmer, glmer_nb
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`glmmTMB`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 64:
        `df = "clusters"`: glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml,
            glmmTMB_zi
        `df = "clusters"` with vcov = "CR1": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
        `df = "residual"`: glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml,
            glmmTMB_zi
        `df = "residual"` with vcov = "CR1": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
        `df = 30`: glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml,
            glmmTMB_zi
        `df = 30` with vcov = "CR1": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
        `df = Inf`: glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_ordinal, glmmTMB_reml,
            glmmTMB_zi
        `df = Inf` with vcov = "CR1": glmmTMB, glmmTMB_beta, glmmTMB_disp,
            glmmTMB_hurdle, glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`gls`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: gls
        `df = "residual"`: gls
        `df = 30`: gls
        `df = Inf`: gls
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`hurdle`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: hurdle, hurdle_negbin
        `df = "clusters"` with vcov = "CR1": hurdle
        `df = "residual"`: hurdle, hurdle_negbin
        `df = "residual"` with vcov = "CR1": hurdle
        `df = 30`: hurdle, hurdle_negbin
        `df = 30` with vcov = "CR1": hurdle
        `df = Inf`: hurdle, hurdle_negbin
        `df = Inf` with vcov = "CR1": hurdle
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`iv_robust`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: iv_robust
        `df = "residual"`: iv_robust
        `df = 30`: iv_robust
        `df = Inf`: iv_robust
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`lm_robust`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: lm_robust, lm_robust_fe
        `df = "residual"`: lm_robust, lm_robust_fe
        `df = 30`: lm_robust, lm_robust_fe
        `df = Inf`: lm_robust, lm_robust_fe
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`lme`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: lme, lme_contrasts
        `df = "clusters"` with vcov = "CR1": lme
        `df = "residual"`: lme, lme_contrasts
        `df = "residual"` with vcov = "CR1": lme
        `df = 30`: lme, lme_contrasts
        `df = 30` with vcov = "CR1": lme
        `df = Inf`: lme, lme_contrasts
        `df = Inf` with vcov = "CR1": lme
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`lmerMod`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 16:
        `df = "clusters"`: lmer, lmer_ml
        `df = "clusters"` with vcov = "CR1": lmer, lmer_ml
        `df = "residual"`: lmer, lmer_ml
        `df = "residual"` with vcov = "CR1": lmer, lmer_ml
        `df = 30`: lmer, lmer_ml
        `df = 30` with vcov = "CR1": lmer, lmer_ml
        `df = Inf`: lmer, lmer_ml
        `df = Inf` with vcov = "CR1": lmer, lmer_ml
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`lrm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 24:
        `df = "clusters"`: lrm, lrm_ordinal, lrm_robcov, lrm_xy
        `df = "clusters"` with vcov = "CR0": lrm_robcov, lrm_xy
        `df = "residual"`: lrm, lrm_ordinal, lrm_robcov, lrm_xy
        `df = "residual"` with vcov = "CR0": lrm_robcov, lrm_xy
        `df = 30`: lrm, lrm_ordinal, lrm_robcov, lrm_xy
        `df = 30` with vcov = "CR0": lrm_robcov, lrm_xy
        `df = Inf`: lrm, lrm_ordinal, lrm_robcov, lrm_xy
        `df = Inf` with vcov = "CR0": lrm_robcov, lrm_xy
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`mlogit`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: mlogit
        `df = "clusters"` with vcov = "CR1": mlogit
        `df = "residual"`: mlogit
        `df = "residual"` with vcov = "CR1": mlogit
        `df = 30`: mlogit
        `df = 30` with vcov = "CR1": mlogit
        `df = Inf`: mlogit
        `df = Inf` with vcov = "CR1": mlogit
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`multinom`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: multinom
        `df = "clusters"` with vcov = "CR1": multinom
        `df = "residual"`: multinom
        `df = "residual"` with vcov = "CR1": multinom
        `df = 30`: multinom
        `df = 30` with vcov = "CR1": multinom
        `df = Inf`: multinom
        `df = Inf` with vcov = "CR1": multinom
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`nls`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: nls
        `df = "residual"`: nls
        `df = 30`: nls
        `df = Inf`: nls
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`ols`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: ols, ols_xy
        `df = "clusters"` with vcov = "CR0": ols_xy
        `df = "residual"`: ols, ols_xy
        `df = "residual"` with vcov = "CR0": ols_xy
        `df = 30`: ols, ols_xy
        `df = 30` with vcov = "CR0": ols_xy
        `df = Inf`: ols, ols_xy
        `df = Inf` with vcov = "CR0": ols_xy
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`polr`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: polr
        `df = "clusters"` with vcov = "CR1": polr
        `df = "residual"`: polr
        `df = "residual"` with vcov = "CR1": polr
        `df = 30`: polr
        `df = 30` with vcov = "CR1": polr
        `df = Inf`: polr
        `df = Inf` with vcov = "CR1": polr
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`rlm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: rlm
        `df = "residual"`: rlm
        `df = 30`: rlm
        `df = Inf`: rlm
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`rq`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: rq
        `df = "residual"`: rq
        `df = 30`: rq
        `df = Inf`: rq
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`selection`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: selection
        `df = "residual"`: selection
        `df = 30`: selection
        `df = Inf`: selection
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`survreg`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 24:
        `df = "clusters"`: survreg, survreg_robust, survreg_strata
        `df = "clusters"` with vcov = "CR1": survreg, survreg_robust,
            survreg_strata
        `df = "residual"`: survreg, survreg_robust, survreg_strata
        `df = "residual"` with vcov = "CR1": survreg, survreg_robust,
            survreg_strata
        `df = 30`: survreg, survreg_robust, survreg_strata
        `df = 30` with vcov = "CR1": survreg, survreg_robust, survreg_strata
        `df = Inf`: survreg, survreg_robust, survreg_strata
        `df = Inf` with vcov = "CR1": survreg, survreg_robust, survreg_strata
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`svycoxph`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: svycoxph
        `df = "residual"`: svycoxph
        `df = 30`: svycoxph
        `df = Inf`: svycoxph
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`svyglm`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: svyglm, svyglm_binomial, svyglm_quasibinomial
        `df = "residual"`: svyglm, svyglm_binomial, svyglm_quasibinomial
        `df = 30`: svyglm, svyglm_binomial, svyglm_quasibinomial
        `df = Inf`: svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`svyolr`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 4:
        `df = "clusters"`: svyolr
        `df = "residual"`: svyolr
        `df = 30`: svyolr
        `df = Inf`: svyolr
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`tobit`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 8:
        `df = "clusters"`: tobit
        `df = "clusters"` with vcov = "CR1": tobit
        `df = "residual"`: tobit
        `df = "residual"` with vcov = "CR1": tobit
        `df = 30`: tobit
        `df = 30` with vcov = "CR1": tobit
        `df = Inf`: tobit
        `df = Inf` with vcov = "CR1": tobit
      ----
      error: spicy_not_implemented, spicy_unsupported, spicy_error
        `df` is not yet available for this model class (`zeroinfl`).
        i It is available for `lm`, `glm`, `negbin` and `ivreg` models.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "clusters"`: zeroinfl, zeroinfl_negbin
        `df = "clusters"` with vcov = "CR1": zeroinfl
        `df = "residual"`: zeroinfl, zeroinfl_negbin
        `df = "residual"` with vcov = "CR1": zeroinfl
        `df = 30`: zeroinfl, zeroinfl_negbin
        `df = 30` with vcov = "CR1": zeroinfl
        `df = Inf`: zeroinfl, zeroinfl_negbin
        `df = Inf` with vcov = "CR1": zeroinfl
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`glm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a cluster-robust variance ("CR0" to "CR3", "CR1S") or a bootstrap or jackknife by clusters, with `cluster`.
        i Pass `cluster` with such a `vcov`, or give the df as a number.
      Received by 6:
        `df = "clusters"`: glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`ivreg`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a cluster-robust variance ("CR0" to "CR3", "CR1S") or a bootstrap or jackknife by clusters, with `cluster`.
        i Pass `cluster` with such a `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: ivreg
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a cluster-robust variance ("CR0" to "CR3", "CR1S") or a bootstrap or jackknife by clusters, with `cluster`.
        i Pass `cluster` with such a `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: lm, lm_weighted
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`negbin`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a cluster-robust variance ("CR0" to "CR3", "CR1S") or a bootstrap or jackknife by clusters, with `cluster`.
        i Pass `cluster` with such a `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: glm.nb

# the refusals of the df sweep keep their text and class: Stan

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not defined for this model class (`brmsfit`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: brmsfit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not defined for this model class (`stanreg`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: stanreg
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not defined for this model class (`brmsfit`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: brmsfit
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not defined for this model class (`stanreg`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: stanreg
      ----
      error: spicy_unsupported, spicy_error
        `df = 30` is not defined for this model class (`brmsfit`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = 30`: brmsfit
      ----
      error: spicy_unsupported, spicy_error
        `df = 30` is not defined for this model class (`stanreg`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = 30`: stanreg
      ----
      error: spicy_unsupported, spicy_error
        `df = Inf` is not defined for this model class (`brmsfit`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = Inf`: brmsfit
      ----
      error: spicy_unsupported, spicy_error
        `df = Inf` is not defined for this model class (`stanreg`).
        i A posterior has no Wald test: the credible interval comes from the posterior draws.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = Inf`: stanreg

