# Native standardization of regression coefficients for `glm` fits.
#
# A gaussian glm with the identity link, or a quasi() one of constant
# variance, is the model of lm(): its outcome is standardized as there
# (.glm_sd_y()), and the methods the two share give
# the betas of lm(). What follows describes every other glm.
#
# Five methods, mirroring the lm dispatch + adding `"pseudo"`:
#
#   * "refit"   -- refit the glm on z-scored numeric predictors. Y stays
#                 on its observed scale (the link is fixed by the
#                 family); inference comes from the refitted glm via
#                 the user's vcov. Long & Freese (2014, \u00A74.7.2)
#                 "x-standardization".
#   * "posthoc" -- algebraic X-only scaling: \u03B2 = b x SD(X). Factor
#                 dummies keep 0/1 (no SD division). Matches
#                 `effectsize::standardize_parameters(method = "posthoc")`.
#   * "basic"   -- like posthoc but factor-derived design columns are
#                 scaled by SD(column) (treated as numeric).
#   * "smart"   -- Gelman (2008): continuous numeric inputs scaled by
#                 2 x SD(X); binary inputs (numeric 0/1 and factor
#                 dummies) unchanged. X-only.
#   * "pseudo"  -- Menard (2004, 2011) **fully** standardized:
#                 \u03B2 = b x SD(X) / SD(Y*)
#                 where Y* is the latent variable on the link scale and
#                   SD(Y*) = sqrt(var(eta^) + var_link)
#                   eta^        : linear predictor (predict, type = "link")
#                   var_link  : logit  -> pi^2/3   (~ 3.290)
#                               probit -> 1
#                               cloglog-> pi^2/6   (Gumbel)
#                               other  -> NA (returns all-NA \u03B2)
#                 Defined for binomial families; non-binomial returns
#                 NA-vector with a `spicy_caveat` warning.
#
# Inference under all algebraic methods is exact: the t (z) statistic
# and p-value are invariant under linear rescaling. CIs are recomputed
# from the scaled SE using the same critical value as the unscaled
# inference (the test summary() reports, as `compute_coef_inference`).

# ---- Public-internal dispatch --------------------------------------------

standardize_glm <- function(
  fit,
  method = c("refit", "posthoc", "basic", "smart", "pseudo"),
  vcov_type = "classical",
  cluster = NULL,
  ci_level = 0.95,
  weights = NULL,
  boot_n = 1000L
) {
  method <- match.arg(method)
  if (is.null(weights)) {
    weights <- stats::weights(fit)
  }

  out <- switch(
    method,
    refit = standardize_refit_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    ),
    posthoc = standardize_algebraic_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n,
      factor_treatment = "unscaled",
      input_scaling = "sd",
      sd_y_div = .glm_sd_y(fit)
    ),
    basic = standardize_algebraic_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n,
      factor_treatment = "scale",
      input_scaling = "sd",
      sd_y_div = .glm_sd_y(fit)
    ),
    smart = standardize_algebraic_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n,
      factor_treatment = "unscaled",
      input_scaling = "gelman",
      sd_y_div = .glm_sd_y(fit)
    ),
    pseudo = standardize_pseudo_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    )
  )
  # Record the method ACTUALLY applied (the refit path may fall back to
  # the algebraic posthoc, setting the attribute itself).
  if (is.null(attr(out, "used_method"))) {
    attr(out, "used_method") <- method
  }
  out
}


# What the betas of the shared methods divide by: SD(Y) on the rows and
# under the weights of the fit when the coefficients are on the scale of
# the outcome (.std_scales_outcome()), 1 otherwise.
.glm_sd_y <- function(fit) {
  if (!.std_scales_outcome(stats::family(fit))) {
    return(1)
  }
  y <- as.numeric(stats::model.response(stats::model.frame(fit)))
  .z_std(y, .std_weights(fit), .std_obs_rows(fit))$sd
}


# ---- Method 1: refit (Long & Freese x-standardization) -------------------

standardize_refit_glm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  mf <- stats::model.frame(fit)
  mf[["(weights)"]] <- NULL
  # The offset (`offset =` argument and `offset()` terms of the formula)
  # is taken by value (.refit_offset_by_value()), and divided by the SD of
  # the response when the response is z-scored.
  off <- .refit_offset_by_value(mf, strip_formula_env(stats::formula(fit)))
  mf <- off$mf
  offset <- off$offset

  # z-score numeric *predictors* only. The response stays on its
  # observed scale (the family / link is fixed and rescaling Y would
  # change the model), except in a linear model, z-scored as by lm().
  # Means and SDs are those of the rows of positive weight; the rows of
  # weight 0 stay in the refit, where they weigh 0.
  resp_name <- all.vars(stats::formula(fit)[[2L]])[1L]
  scale_y <- .std_scales_outcome(stats::family(fit))
  # Under weights, the weighted means and SDs of .std_weights().
  rows <- .std_obs_rows(fit)
  sw <- .std_weights(fit)
  vars <- all.vars(off$formula)
  for (nm in names(mf)) {
    if (!scale_y && identical(nm, resp_name)) {
      next
    }
    # The bases of a call (`poly(x, 2)`, `splines::ns()`) and an inline
    # `cbind()` response are left untouched: the refit then declines into
    # the algebraic fallback. A matrix that is a variable of the formula
    # has its columns z-scored.
    if (is.numeric(mf[[nm]]) && (NCOL(mf[[nm]]) == 1L || nm %in% vars)) {
      mf[[nm]] <- .z_std(mf[[nm]], sw, rows)$z
    }
  }

  # Environment stripped so variables resolve from `mf` only -- an
  # inline transform must fail into the warned fallback below, not
  # silently re-evaluate against the caller's raw unscaled vectors.
  formula <- off$formula
  fam <- stats::family(fit)
  # A PRE-BUILT two-column matrix column (`d$Y <- cbind(s, f)`, then
  # `glm(Y ~ ...)`) re-evaluates fine against `mf`, but the caller's
  # `weights` are POST-initialize (user weights times the row totals):
  # refitting on the matrix re-ran the binomial `initialize` and
  # standardized against a fit with effective weights = totals^2. Swap
  # the response column to the stored-y representation
  # (`.glm_stored_response()`, R/glm_compute.R) -- the passed weights
  # are exactly the proportion-form weights. An INLINE `cbind()` never
  # reaches this: its response column is named after the whole
  # expression, `resp_name` misses it, re-evaluation fails, and the
  # warned posthoc fallback below handles it as before.
  if (!is.null(mf[[resp_name]])) {
    cv <- .glm_stored_response(mf[[resp_name]], fam, weights)
    mf[[resp_name]] <- cv$y
    weights <- cv$wt
  }
  args <- list(formula = formula, family = fam, data = mf)
  if (!is.null(weights)) {
    args$weights <- weights
  }
  if (!is.null(offset)) {
    args$offset <- offset / .glm_sd_y(fit)
  }
  # A brglmFit fit is refitted by its own estimator: its method and the
  # settings of its control (the type of bias reduction among them).
  # The control it stores also holds derived entries (`Trans`, ...)
  # that brglmControl() does not take.
  if (inherits(fit, "brglmFit")) {
    args$method <- brglm2::brglmFit
    args$control <- fit$control[intersect(
      names(fit$control),
      names(formals(brglm2::brglmControl))
    )]
  }
  fit_std <- tryCatch(
    suppressWarnings(do.call(stats::glm, args)),
    error = function(e) NULL
  )
  if (!.refit_same_model(fit, fit_std)) {
    spicy_warn(
      c(
        paste0(
          "`standardized = \"refit\"` failed (formula likely contains ",
          "function calls such as `factor()`, `I()`, `poly()`, ",
          "`log()`, or `splines::ns()` that cannot be re-evaluated ",
          "on z-scored data)."
        ),
        "i" = paste0(
          "Falling back to `standardized = \"posthoc\"` (algebraic ",
          "scaling on the existing design matrix)."
        ),
        "i" = paste0(
          "For exact refit, pre-build the factor / transformed ",
          "column in `data` before fitting."
        )
      ),
      class = "spicy_fallback"
    )
    out <- standardize_algebraic_glm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n,
      factor_treatment = "unscaled",
      input_scaling = "sd",
      sd_y_div = .glm_sd_y(fit)
    )
    attr(out, "used_method") <- "posthoc"
    return(out)
  }

  vc_std <- compute_model_vcov(
    fit_std,
    type = vcov_type,
    cluster = cluster,
    weights = weights,
    boot_n = boot_n
  )
  # glm.nb() fixes the dispersion at 1, and theta is invariant to the
  # rescaling; but the refit is a glm on negative.binomial(theta), whose
  # summary() estimates a Pearson dispersion. Its model-based matrix is
  # therefore taken at dispersion 1, as vcov.negbin() takes it.
  if (inherits(fit, "negbin") && .is_model_vcov(vcov_type)) {
    vc_std <- stats::vcov(fit_std, dispersion = 1)
  }
  # The test is the one of the ORIGINAL fit: a glm.nb() refit would
  # otherwise report the t of its estimated dispersion.
  glm_coefs_inference_table(
    fit_std,
    vc_std,
    vcov_type,
    cluster,
    ci_level,
    intercept_to_na = FALSE,
    test = .glm_wald_test(fit)
  )
}


# ---- Algebraic methods (posthoc / basic / smart / pseudo) ----------------

# Engine for the four algebraic methods. Three switches:
#   * factor_treatment in {"scale", "unscaled"}
#       "scale"   : factor dummies scaled by sd(col)         (basic)
#       "unscaled": factor dummies left unscaled (1)         (posthoc, smart, pseudo)
#   * input_scaling in {"sd", "gelman"}
#       "sd"     : every numeric column, binary included, uses sd(X)
#                  (posthoc, basic, pseudo)
#       "gelman" : Gelman (2008) -- CONTINUOUS numeric columns use
#                  2 x sd(X); binary numeric columns and factor
#                  dummies stay unscaled (smart). The <= 0.12.0
#                  implementation had the rule inverted; see
#                  dev/smart_gelman_finding.md.
#   * sd_y_div : positive scalar divisor applied to every \u03B2
#       .glm_sd_y(fit)          : posthoc, basic, smart
#       sd(Y*) (Menard latent)  : pseudo
standardize_algebraic_glm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n,
  factor_treatment = c("scale", "unscaled"),
  input_scaling = c("sd", "gelman"),
  sd_y_div = 1
) {
  factor_treatment <- match.arg(factor_treatment)
  input_scaling <- match.arg(input_scaling)

  b <- stats::coef(fit)
  vc <- compute_model_vcov(
    fit,
    type = vcov_type,
    cluster = cluster,
    weights = weights,
    boot_n = boot_n
  )
  se_b_raw <- sqrt(diag(vc))

  # Align the standard errors to the full coefficient vector by NAME.
  # `stats::coef(fit)` always returns the full length-p vector (with NA
  # entries for aliased / perfectly-collinear terms), and the design
  # matrix `model.matrix(fit)` is likewise full width p. The variance
  # matrix, however, may DROP aliased rows/columns: classical
  # `stats::vcov.glm()` pads them with NA (length p), but robust
  # estimators (`sandwich::vcovHC`, `clubSandwich::vcovCR`, ...) return a
  # reduced length-(p - k) matrix. Multiplying a length-(p - k) `se_b`
  # against the length-p `scale_factor` would silently recycle and
  # misalign every standardized SE. Reindex by name -> guaranteed length
  # p, with NA for any coefficient the vcov omitted (which then flows
  # through to an NA standardized SE for that aliased term only).
  se_b <- se_b_raw[names(b)]
  names(se_b) <- names(b)

  mm <- stats::model.matrix(fit)
  # The rows of weight 0 are not observations: SDs on the other rows.
  rows <- .std_obs_rows(fit)
  if (!is.null(rows)) {
    mm <- mm[rows, , drop = FALSE]
  }
  # Under weights, the weighted SDs of .std_weights().
  sw <- .std_weights(fit)
  if (!is.null(sw) && !is.null(rows)) {
    sw$w <- sw$w[rows]
  }
  # Per-column scale factors from the shared single-source helper.
  scale_factor <- .algebraic_scale_factors(
    mm,
    detect_factor_design_cols(fit),
    factor_treatment = factor_treatment,
    input_scaling = input_scaling,
    sd_y_div = sd_y_div,
    sw = sw
  )

  beta <- b * scale_factor
  se_beta <- se_b * scale_factor

  # Intercept set to NA -- its standardized value is mechanical under
  # algebraic scaling and not meaningful for interpretation. Guard
  # against no-intercept models (`glm(y ~ -1 + x, ...)`): only NA the
  # first row when it actually IS the intercept.
  if (length(beta) >= 1L && identical(names(b)[1L], "(Intercept)")) {
    beta[1] <- NA_real_
    se_beta[1] <- NA_real_
  }

  # Inference reconstruction.
  #
  # Default: the test of the B rows -- t on df.residual when summary()
  # reports t (estimated dispersion) under a model-based or HC* matrix,
  # z (df = Inf) otherwise and under resampling.
  #
  # CR* + cluster: Satterthwaite-corrected df via clubSandwich,
  # parallelling `compute_coef_inference()` for the B row. Without
  # this, the beta row would silently revert to z while the B row uses
  # Satterthwaite, producing inconsistent CIs / p-values for what is
  # mathematically the same test (linear rescaling preserves the
  # statistic, so df / p / CI must follow the same regime).
  df_vec <- rep(.glm_wald_df(fit, vcov_type), length(b))
  use_satt <- startsWith(vcov_type, "CR") &&
    !is.null(cluster) &&
    !.df_in_force() &&
    spicy_pkg_available("clubSandwich")
  if (use_satt) {
    df_satt_map <- compute_satt_df_per_coef(fit, vc, cluster)
    if (!is.null(df_satt_map)) {
      hits <- match(names(b), names(df_satt_map))
      df_vec[!is.na(hits)] <- df_satt_map[hits[!is.na(hits)]]
    }
  }
  alpha <- 1 - ci_level
  ci_low <- numeric(length(beta))
  ci_high <- numeric(length(beta))
  stat <- beta / se_beta
  p_value <- numeric(length(beta))
  for (i in seq_along(beta)) {
    df_i <- df_vec[i]
    if (is.finite(df_i) && df_i > 0) {
      crit_i <- stats::qt(1 - alpha / 2, df = df_i)
      p_value[i] <- 2 * stats::pt(abs(stat[i]), df = df_i, lower.tail = FALSE)
    } else {
      crit_i <- stats::qnorm(1 - alpha / 2)
      p_value[i] <- 2 * stats::pnorm(abs(stat[i]), lower.tail = FALSE)
    }
    ci_low[i] <- beta[i] - crit_i * se_beta[i]
    ci_high[i] <- beta[i] + crit_i * se_beta[i]
  }

  data.frame(
    term = names(b),
    estimate = unname(beta),
    se = unname(se_beta),
    ci_low = unname(ci_low),
    ci_high = unname(ci_high),
    statistic = unname(stat),
    df = df_vec,
    p_value = unname(p_value),
    stringsAsFactors = FALSE
  )
}


# ---- Method 5: pseudo (Menard 2011 fully-standardized) -------------------

standardize_pseudo_glm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  sd_y_star <- compute_menard_sd_y_star(fit)
  if (!is.finite(sd_y_star) || sd_y_star <= 0) {
    spicy_warn(
      c(
        paste0(
          "`standardized = \"pseudo\"` (Menard fully-standardized) is ",
          "defined for binomial families with logit / probit / cloglog ",
          "/ log links."
        ),
        "i" = sprintf(
          "Family `%s` (link `%s`) is outside this scope; \u03B2 returned as NA.",
          .family_label(stats::family(fit)$family),
          stats::family(fit)$link
        ),
        "i" = paste0(
          "For non-binomial glms, use `standardized = \"refit\"` ",
          "(Long & Freese 2014 \u00A74.7.2) or one of ",
          "`\"posthoc\"` / `\"basic\"` / `\"smart\"`."
        )
      ),
      class = "spicy_caveat"
    )
    # Return an all-NA \u03B2 table so the renderer en-dashes the column.
    cf <- stats::coef(fit)
    return(data.frame(
      term = names(cf),
      estimate = rep(NA_real_, length(cf)),
      se = rep(NA_real_, length(cf)),
      ci_low = rep(NA_real_, length(cf)),
      ci_high = rep(NA_real_, length(cf)),
      statistic = rep(NA_real_, length(cf)),
      df = rep(Inf, length(cf)),
      p_value = rep(NA_real_, length(cf)),
      stringsAsFactors = FALSE
    ))
  }
  standardize_algebraic_glm(
    fit,
    vcov_type,
    cluster,
    ci_level,
    weights,
    boot_n,
    factor_treatment = "unscaled",
    input_scaling = "sd",
    sd_y_div = sd_y_star
  )
}


# Latent-variable SD on the link scale (Menard 2011 eq. 6 / Long &
# Freese 2014 \u00A73.6). Defined for binomial families:
#   SD(Y*) = sqrt(var(eta^) + var_link)
# where eta^ is the linear predictor and var_link is the assumed variance
# of the latent residual under each link function (logit -> logistic
# distribution, pi^2/3; probit -> standard normal, 1; cloglog -> Gumbel,
# pi^2/6). Returns NA for non-binomial families (caller emits caveat).
compute_menard_sd_y_star <- function(fit) {
  fam <- stats::family(fit)
  if (!identical(fam$family, "binomial")) {
    return(NA_real_)
  }
  eta_hat <- tryCatch(
    as.numeric(stats::predict(fit, type = "link")),
    error = function(e) NULL # nocov: predict(type="link") cannot error on
    # a converged binomial glm; defensive only.
  )
  # One value per row of the fit: a na.exclude fit reaches this point as
  # its na.omit twin (.fit_as_omit()), so predict() does not pad.
  if (is.null(eta_hat)) {
    return(NA_real_) # nocov: NULL arm unreachable (see above).
  }
  # The rows of weight 0 are not observations.
  rows <- .std_obs_rows(fit)
  sw <- .std_weights(fit)
  if (!is.null(rows)) {
    eta_hat <- eta_hat[rows]
    if (!is.null(sw)) sw$w <- sw$w[rows]
  }
  if (length(eta_hat) < 2L) {
    return(NA_real_)
  }
  # Under weights, the weighted variance of .std_weights().
  var_eta <- if (is.null(sw)) stats::var(eta_hat) else .sd_std(eta_hat, sw)^2
  var_link <- switch(
    fam$link,
    "logit" = pi^2 / 3,
    "probit" = 1,
    "cloglog" = pi^2 / 6,
    # The log link (log-binomial / relative-risk model) has NO latent-
    # threshold interpretation -- it models log(p) = X'beta multiplicatively,
    # not Y = 1{Y* > 0} with a latent residual distribution. The Menard /
    # Long & Freese latent-variable standardization is therefore undefined
    # here; return NA so the caller emits the "outside scope" caveat (use
    # standardized = "refit" for a log-binomial fit). Was wrongly pi^2/3.
    "log" = NA_real_,
    NA_real_
  )
  if (!is.finite(var_link)) {
    return(NA_real_)
  }
  sqrt(var_eta + var_link)
}


# ---- Internal: refit-method coefs table (the test summary() reports) -----

glm_coefs_inference_table <- function(
  fit_std,
  vc_std,
  vcov_type,
  cluster,
  ci_level,
  intercept_to_na = TRUE,
  test = .glm_wald_test(fit_std)
) {
  cf <- stats::coef(fit_std)
  cr_test <- .cr_coef_test(fit_std, vc_std, vcov_type, cluster)
  rows <- lapply(seq_along(cf), function(i) {
    if (is.na(cf[i])) {
      list(
        estimate = NA_real_,
        se = NA_real_,
        ci_lower = NA_real_,
        ci_upper = NA_real_,
        statistic = NA_real_,
        df = NA_real_,
        p.value = NA_real_
      )
    } else {
      compute_coef_inference(
        fit_std,
        i,
        vc_std,
        vcov_type,
        cluster,
        ci_level,
        test = test,
        cr_test = cr_test
      )
    }
  })

  out <- data.frame(
    term = names(cf),
    estimate = vapply(rows, `[[`, double(1), "estimate"),
    se = vapply(rows, `[[`, double(1), "se"),
    ci_low = vapply(rows, `[[`, double(1), "ci_lower"),
    ci_high = vapply(rows, `[[`, double(1), "ci_upper"),
    statistic = vapply(rows, `[[`, double(1), "statistic"),
    df = vapply(rows, `[[`, double(1), "df"),
    p_value = vapply(rows, `[[`, double(1), "p.value"),
    stringsAsFactors = FALSE
  )
  if (
    isTRUE(intercept_to_na) && nrow(out) >= 1L && out$term[1] == "(Intercept)"
  ) {
    out[
      1,
      c("estimate", "se", "ci_low", "ci_high", "statistic", "p_value")
    ] <- NA_real_
  }
  out
}
