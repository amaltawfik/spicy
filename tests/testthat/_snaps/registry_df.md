# the refusals of the df sweep keep their text and class

    Code
      cat(.refusal_render(rows), sep = "\n")
    Output
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` cannot count the clusters of the robust variance this model class (`coxph`) computes itself.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: coxph_cluster
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` cannot count the clusters of the robust variance this model class (`lrm`) computes itself.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: lrm_robcov
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` cannot count the clusters of the robust variance this model class (`survreg`) computes itself.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: survreg_robust
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`brglmFit`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "clusters"`: brglm_mean, brglm_ml
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`clmm`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: clmm
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`fixest`).
        i G, the number of clusters, is known when the fit computed its variance by clusters, with its `cluster` or `vcov` argument.
        i Refit with `cluster = ~<variable>`, or give the df as a number.
      Received by 6:
        `df = "clusters"`: fenegbin, feols, feols_iv, feols_nofe, fepois,
            fepois_nofe
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`flac`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: flac
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`flexsurvreg`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: flexsurvreg
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`flic`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: flic
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`glmerMod`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "clusters"`: glmer, glmer_nb
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`glmrob`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: glmrob
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`gls`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: gls
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`iv_robust`).
        i G, the number of clusters, is known when the fit computed its variance by clusters, with its `clusters` argument.
        i Refit with `clusters = <variable>`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: iv_robust
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`lm_robust`).
        i G, the number of clusters, is known when the fit computed its variance by clusters, with its `clusters` argument.
        i Refit with `clusters = <variable>`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: lm_robust, lm_robust_fe
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`lmrob`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: lmrob
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`logistf`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "clusters"`: logistf, logistf_wald
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`mblogit`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: mblogit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`mmrm`).
        i G, the number of subjects, is known when the fit computed an empirical variance by subject, with its `vcov` argument.
        i Refit with `vcov = "Empirical"` (or one of its variants), or give the df as a number.
      Received by 1:
        `df = "clusters"`: mmrm
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`nls`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: nls
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`pvgam`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: pvgam
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`rivreg`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: rivreg
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`rlm`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: rlm
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`selection`).
        i This class has no variance computed by clusters, so G is unknown: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: selection
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`svycoxph`).
        i The df of a survey design are those of the design, which the default already takes: give them as a number to set others.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: svycoxph
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`svyglm`).
        i The df of a survey design are those of the design, which the default already takes: give them as a number to set others.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 3:
        `df = "clusters"`: svyglm, svyglm_binomial, svyglm_quasibinomial
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` is not available for this model class (`svyolr`).
        i The df of a survey design are those of the design, which the default already takes: give them as a number to set others.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "clusters"`: svyolr
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`Glm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: rms_Glm_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`Glm`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 2:
        `df = "clusters"`: rms_Glm, rms_Glm_logit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`bam`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: bam
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`betareg`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: betareg
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`clm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: clm
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`clm`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 2:
        `df = "clusters"`: clm_nominal, clm_scale
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`coxph`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: coxph, coxph_strata
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`cph`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: cph_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`cph`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: cph
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`gam`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 3:
        `df = "clusters"`: gam, gam_logit, gam_nb
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`gam`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: gam_betar
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`glm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2", "CR3", "bootstrap" or "jackknife".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 6:
        `df = "clusters"`: glm_gamma, glm_gaussian, glm_logit, glm_poisson,
            glm_probit, glm_quasi
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`glmmTMB`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters: "CR0" or "CR1". Without `cluster`, the clusters are the groups the model is defined on.
        i Set `vcov` to one of these, or give the df as a number.
      Received by 7:
        `df = "clusters"`: glmmTMB, glmmTMB_beta, glmmTMB_disp, glmmTMB_hurdle,
            glmmTMB_nbinom1, glmmTMB_nbinom2, glmmTMB_zi
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`glmmTMB`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 2:
        `df = "clusters"`: glmmTMB_ordinal, glmmTMB_reml
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`hurdle`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: hurdle
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`hurdle`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: hurdle_negbin
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`ivreg`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2", "CR3" or "CR1S".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: ivreg, ivreg_AER
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2", "CR3", "CR1S", "bootstrap" or "jackknife".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: lm, lm_weighted
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lme`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2" or "CR3".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: lme
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lme`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: lme_contrasts
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lmerMod`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2" or "CR3".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: lmer, lmer_ml
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lrm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: lrm_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`lrm`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 2:
        `df = "clusters"`: lrm, lrm_ordinal
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`mlogit`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: mlogit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`multinom`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: multinom
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`negbin`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0", "CR1", "CR2", "CR3", "bootstrap" or "jackknife".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: glm.nb
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`ols`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: ols_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`ols`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: ols
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`plm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters: "CR0", "CR1" or "CR1S". Without `cluster`, the clusters are the groups the model is defined on.
        i Set `vcov` to one of these, or give the df as a number.
      Received by 1:
        `df = "clusters"`: plm_iv
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`plm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters: "CR0", "CR1", "CR2", "CR3" or "CR1S". Without `cluster`, the clusters are the groups the model is defined on.
        i Set `vcov` to one of these, or give the df as a number.
      Received by 5:
        `df = "clusters"`: plm_fd, plm_pooling, plm_random, plm_twoways,
            plm_within
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`plm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters: "CR1S". Without `cluster`, the clusters are the groups the model is defined on.
        i Set `vcov` to one of these, or give the df as a number.
      Received by 1:
        `df = "clusters"`: plm_weighted
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`plm`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: plm_between
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`polr`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: polr
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`rq`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "bootstrap".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: rq
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`survreg`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 2:
        `df = "clusters"`: survreg, survreg_strata
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`tobit`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: tobit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`vglm`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR0" or "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 6:
        `df = "clusters"`: vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`zeroinfl`) has `vcov = "classical"` without `cluster`.
        i G, the number of clusters, is known for a variance computed by clusters, with `cluster`: "CR1".
        i Pass `cluster` with one of these `vcov`, or give the df as a number.
      Received by 1:
        `df = "clusters"`: zeroinfl
      ----
      error: spicy_unsupported, spicy_error
        `df = "clusters"` needs a variance computed by clusters, and this model class (`zeroinfl`) has `vcov = "classical"` without `cluster`.
        i This fit takes no variance computed by clusters: give the df as a number.
      Received by 1:
        `df = "clusters"`: zeroinfl_negbin
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`betareg`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "residual"`: betareg
        `df = "residual"` with vcov = "CR1": betareg
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`clmm`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: clmm
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`coxph`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 6:
        `df = "residual"`: coxph, coxph_cluster, coxph_strata
        `df = "residual"` with vcov = "CR0": coxph, coxph_cluster, coxph_strata
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`cph`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 3:
        `df = "residual"`: cph, cph_xy
        `df = "residual"` with vcov = "CR0": cph_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`flac`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: flac
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`flexsurvreg`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: flexsurvreg
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`flic`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: flic
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`geeglm`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: geeglm
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`glmrob`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: glmrob
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`hurdle`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 3:
        `df = "residual"`: hurdle, hurdle_negbin
        `df = "residual"` with vcov = "CR1": hurdle
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`logistf`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "residual"`: logistf, logistf_wald
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`lrm`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 6:
        `df = "residual"`: lrm, lrm_ordinal, lrm_robcov, lrm_xy
        `df = "residual"` with vcov = "CR0": lrm_robcov, lrm_xy
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`mblogit`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: mblogit
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`mlogit`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "residual"`: mlogit
        `df = "residual"` with vcov = "CR1": mlogit
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`pvgam`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: pvgam
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`rlm`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: rlm
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`survreg`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 6:
        `df = "residual"`: survreg, survreg_robust, survreg_strata
        `df = "residual"` with vcov = "CR1": survreg, survreg_robust,
            survreg_strata
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`svycoxph`).
        i The df of a survey design are those of the design, which the default already takes: give them as a number to set others.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: svycoxph
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`svyolr`).
        i The df of a survey design are those of the design, which the default already takes: give them as a number to set others.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = "residual"`: svyolr
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`tobit`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = "residual"`: tobit
        `df = "residual"` with vcov = "CR1": tobit
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`vglm`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 12:
        `df = "residual"`: vglm, vglm_betabinomial, vglm_multinomial,
            vglm_negbinomial, vglm_ordinal, vglm_tobit
        `df = "residual"` with vcov = "CR1": vglm, vglm_betabinomial,
            vglm_multinomial, vglm_negbinomial, vglm_ordinal, vglm_tobit
      ----
      error: spicy_unsupported, spicy_error
        `df = "residual"` is not available for this model class (`zeroinfl`).
        i This class has no residual df to test on: give the df as a number.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 3:
        `df = "residual"`: zeroinfl, zeroinfl_negbin
        `df = "residual"` with vcov = "CR1": zeroinfl
      ----
      error: spicy_unsupported, spicy_error
        `df = 30` is not available for this model class (`flac`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = 30`: flac
      ----
      error: spicy_unsupported, spicy_error
        `df = 30` is not available for this model class (`flic`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = 30`: flic
      ----
      error: spicy_unsupported, spicy_error
        `df = 30` is not available for this model class (`logistf`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = 30`: logistf, logistf_wald
      ----
      error: spicy_unsupported, spicy_error
        `df = Inf` is not available for this model class (`flac`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = Inf`: flac
      ----
      error: spicy_unsupported, spicy_error
        `df = Inf` is not available for this model class (`flic`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 1:
        `df = Inf`: flic
      ----
      error: spicy_unsupported, spicy_error
        `df = Inf` is not available for this model class (`logistf`).
        i This class takes no `df`: its tests are z tests or profile penalized-likelihood tests, which have no df.
        i `table_regression_models()` lists the values of `df` each class takes.
        i Leave `df` at NULL for this model (in a list, NULL in its place).
      Received by 2:
        `df = Inf`: logistf, logistf_wald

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

