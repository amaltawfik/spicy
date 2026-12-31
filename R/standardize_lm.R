# Native standardization of regression coefficients (Q3, Q15).
#
# Four methods supported, matching the dispatch of
# `effectsize::standardize_parameters()`:
#
#   * "refit"   -- refit the lm on z-scored data (gold standard,
#                 Cohen et al. 2003)
#   * "posthoc" -- algebraic scaling beta = b x sd(X) / sd(Y) on the
#                 numeric columns of model.matrix(fit); factor
#                 dummies stay 0/1 (beta = b / sd(Y))
#   * "basic"   -- like posthoc but factor-derived design columns are
#                 ALSO scaled by their column SD (the SPSS Beta
#                 definition, PSPP-pinned in the oracle tests)
#   * "smart"   -- Gelman (2008): continuous inputs scaled by
#                 2 x sd(X); binary inputs (numeric 0/1 and factor
#                 dummies) left unscaled
#
# Implementation rationale (Q3 + Q14b coherence): native rather than
# delegated to effectsize because the user's `vcov` (HC*, CR*,
# bootstrap, jackknife) must propagate to beta's SE/CI/p -- which
# effectsize doesn't expose. Cross-validated against
# effectsize::standardize_parameters() in tests as the oracle.

# ---- Shared helper ---------------------------------------------------------

# Standardization refits run on the model frame, whose columns are the
# *evaluated* terms (`log(x)`, `factor(g)`, `poly(x, 2)`, ...). The refit
# formula must therefore resolve variables from `data` only: with the
# original formula environment attached, an inline transform silently
# re-evaluates against whatever the caller's environment happens to hold
# (raw, unscaled vectors), yielding wrong betas with no warning. Stripping
# the environment turns that into an error that lands in the classed
# spicy_fallback paths.
strip_formula_env <- function(formula) {
  environment(formula) <- new.env(parent = baseenv())
  formula
}

# The rows of a fit that are observations, read from its prior weights:
# NULL when no weight is 0 (.positive_weight_rows()), so that a fit
# without such rows is standardized exactly as before. A row of weight 0
# stays in the model frame without being an observation: the SDs of
# every method are taken on the other rows, and the standardized table
# is the one of the same model fitted without them.
.std_obs_rows <- function(fit) {
  .positive_weight_rows(stats::weights(fit))
}

# z-score a numeric vector with the mean and SD of the rows `rows` (all
# rows when NULL), applied to every row. Returns the z-scores and the SD.
.z_on_rows <- function(x, rows = NULL) {
  z <- scale(if (is.null(rows)) x else x[rows])
  ctr <- attr(z, "scaled:center")
  s <- attr(z, "scaled:scale")
  list(z = if (is.null(rows)) as.numeric(z) else (x - ctr) / s, sd = s)
}

# The weights the standardization of a fit reads (.reg_wmoments()): NULL
# when the fit has none, or when every row of positive weight weighs 1,
# so that such a fit is standardized exactly as before (its rows of
# weight 0 by .std_obs_rows()). Otherwise list(w, trials), `w` the prior
# weights row for row with the model frame.
.std_weights <- function(fit, w = stats::weights(fit)) {
  w <- as.numeric(w)
  if (!length(w) || all(w[w > 0] == 1)) {
    return(NULL)
  }
  list(w = w, trials = .reg_trials_weights(fit, w))
}

# z-score `x` for a refit: with the weighted mean and SD of .std_weights()
# when `sw` is given, by .z_on_rows() otherwise. Returns list(z, sd). A matrix
# is z-scored column by column, and has an SD for each.
.z_std <- function(x, sw = NULL, rows = NULL) {
  if (NCOL(x) > 1L) {
    by_column <- lapply(seq_len(ncol(x)), function(j) .z_std(x[, j], sw, rows))
    x[] <- unlist(lapply(by_column, `[[`, "z"))
    return(list(z = x, sd = vapply(by_column, `[[`, numeric(1), "sd")))
  }
  if (is.null(sw)) {
    return(.z_on_rows(x, rows))
  }
  m <- .reg_wmoments(x, sw$w, sw$trials)
  list(z = (x - m[["mean"]]) / m[["sd"]], sd = m[["sd"]])
}

# The SD of each column of `x` (a vector or a matrix whose rows are those
# of `sw$w`), weighted when `sw` is given.
.sd_std <- function(x, sw = NULL) {
  if (is.null(sw)) {
    return(if (is.null(dim(x))) stats::sd(x) else apply(x, 2, stats::sd))
  }
  one <- function(v) .reg_wmoments(v, sw$w, sw$trials)[["sd"]]
  if (is.null(dim(x))) one(x) else apply(x, 2, one)
}

# Does the outcome enter the standardization of a model of this family?
# Only when the coefficients are on its scale: a Gaussian or Student model
# with the identity link ("student" in brms, "t" in glmmTMB), or a quasi()
# one of constant variance, whose estimates are those of lm(). Under
# another link the coefficients are on the scale of the link, where
# dividing by SD(Y) has no meaning and where a model of the z-scored
# outcome is another model: only the predictors are standardized. `fam`
# is a family, or NULL for a linear model that carries none.
.std_scales_outcome <- function(fam) {
  is.null(fam) ||
    (identical(fam$link, "identity") &&
      (fam$family %in%
        c("gaussian", "student", "t") ||
        (identical(fam$family, "quasi") && identical(fam$varfun, "constant"))))
}

# The offset of a standardized refit, by value. An `offset =` argument
# lives in the "(offset)" column of the model frame, an `offset()` term of
# the formula in a column named after it. Both are summed, as the fit
# summed them, and the `offset()` terms are removed from `formula`, where
# they would be re-evaluated on the frame (their variables are not in
# it). The columns of the terms of `formula` are read, not every column
# named `offset(...)`: glmmTMB also stores its `offset =` argument under
# such a name, next to "(offset)". Returns list(mf, formula, offset),
# `mf` without the offset columns and `offset` NULL when the fit has none.
# A formula whose offset terms cannot all be taken out (inside a function
# call, under `-`, no column of that name) keeps them, and the refit fails
# into its warning as before.
.refit_offset_by_value <- function(mf, formula) {
  is_offset <- function(e) is.call(e) && identical(e[[1L]], as.name("offset"))
  dropped <- list()
  drop_offsets <- function(e) {
    if (is_offset(e)) {
      dropped[[length(dropped) + 1L]] <<- e
      return(NULL)
    }
    if (is.call(e) && identical(e[[1L]], as.name("+")) && length(e) == 3L) {
      lhs <- drop_offsets(e[[2L]])
      rhs <- drop_offsets(e[[3L]])
      if (is.null(lhs)) {
        return(rhs)
      }
      if (is.null(rhs)) {
        return(lhs)
      }
      e[[2L]] <- lhs
      e[[3L]] <- rhs
    }
    e
  }
  rhs <- drop_offsets(formula[[length(formula)]])
  term_cols <- vapply(
    dropped,
    function(e) paste(deparse(e, width.cutoff = 500L), collapse = " "),
    character(1)
  )
  remaining <- "offset" %in% all.names(rhs %||% 1)
  if (length(dropped) && all(term_cols %in% names(mf)) && !remaining) {
    formula[[length(formula)]] <- rhs %||% 1
  } else {
    term_cols <- character(0)
  }
  off_cols <- c(term_cols, intersect("(offset)", names(mf)))
  if (!length(off_cols)) {
    return(list(mf = mf, formula = formula, offset = NULL))
  }
  offset <- Reduce(`+`, lapply(off_cols, function(nm) as.numeric(mf[[nm]])))
  mf[off_cols] <- NULL
  list(mf = mf, formula = formula, offset = offset)
}


# Is `refit`, made on the z-scored data, the model of `fit` in other units
# (.same_in_std_units())? FALSE too for a refit that failed (NULL). An lme has
# no model frame: the functions of its fixed formula are declined before.
.refit_same_model <- function(fit, refit) {
  if (is.null(refit) || inherits(fit, "lme")) {
    return(!is.null(refit))
  }
  .same_in_std_units(stats::model.frame(fit), stats::model.frame(refit))
}

# Does the model frame `new`, made on the z-scored variables, hold the model of
# the frame `old` in other units? The functions of the formula are evaluated
# again there. `I(x^2)` beside `x` is then a linear combination of the constant
# and of the columns of `old`, as `x` is. `log(x)`, `1 / x` or `cut(x, 3)` is
# another function of `x`, which the engine fits without a word, `log(x)` and
# `sqrt(x)` on the rows with a positive z-score alone. The functions of a
# random term, and of a part of the model without a beta, have the values of
# the fit, under another name (.random_scaled_copies()).
.same_in_std_units <- function(old, new) {
  called <- names(Filter(is.call, .terms_variables(attr(new, "terms"))))
  called <- intersect(called, names(old))
  if (length(called) == 0L || nrow(new) != nrow(old)) {
    return(nrow(new) == nrow(old))
  }
  columns <- qr(do.call(cbind, c(1, unname(Filter(is.numeric, as.list(old))))))
  all(vapply(
    called,
    function(v) {
      if (!is.numeric(new[[v]])) {
        return(identical(as.character(new[[v]]), as.character(old[[v]])))
      }
      x <- as.matrix(new[[v]])
      all(colSums(qr.resid(columns, x)^2) <= 1e-12 * colSums(x^2))
    },
    NA
  ))
}


# ---- Public-internal dispatch ---------------------------------------------

standardize_lm <- function(
  fit,
  method = c("refit", "posthoc", "basic", "smart"),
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
    refit = standardize_refit_lm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    ),
    posthoc = standardize_posthoc_lm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    ),
    basic = standardize_basic_lm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    ),
    smart = standardize_smart_lm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    )
  )
  # Record the method ACTUALLY applied (the refit path may fall back to
  # posthoc, setting the attribute itself) so the footer can disclose a
  # fallback instead of printing the refit wording over posthoc numbers.
  if (is.null(attr(out, "used_method"))) {
    attr(out, "used_method") <- method
  }
  out
}


# ---- Method 1: refit (gold standard) --------------------------------------

# z-score the model.frame's numeric columns (response + numeric
# predictors), refit the lm on the standardized frame, then apply
# the user's vcov to the refitted fit and compute (beta, SE, CI, t, p).
# Inference under refit is **identical** to inference on the
# original fit (linear transformation preserves t and p) -- the only
# differences are the magnitudes (beta) and SEs.
standardize_refit_lm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  mf <- stats::model.frame(fit)
  # Drop the auxiliary "(weights)" column that lm() injects when
  # weights are supplied -- passing it back as data confuses lm().
  mf[["(weights)"]] <- NULL
  # The offset (`offset =` argument and `offset()` terms of the formula)
  # is taken by value and kept out of the z-scoring loop: on the z-scored
  # response it is divided by the SD of the response, since
  # (y - mean(y)) / sd(y) = (Xb - mean(y)) / sd(y) + offset / sd(y) + e / sd(y).
  off <- .refit_offset_by_value(mf, strip_formula_env(stats::formula(fit)))
  mf <- off$mf
  offset <- off$offset
  y_sd <- 1

  # z-score numeric columns (response + numeric predictors). Factor
  # columns are kept as-is (their dummies stay 0/1 in the design
  # matrix, matching effectsize convention). The bases of a call
  # (`poly(x, 2)`, `splines::ns(x, 3)`) are left untouched: the refit
  # below then declines into the posthoc fallback. A matrix that is a
  # variable of the formula has its columns z-scored. Means and SDs are
  # those of the rows of positive weight; the rows of weight 0 stay in the
  # refit, where they weigh 0. Under weights, the weighted means and SDs of
  # .std_weights().
  rows <- .std_obs_rows(fit)
  sw <- .std_weights(fit)
  vars <- all.vars(off$formula)
  for (nm in names(mf)) {
    if (is.numeric(mf[[nm]]) && (NCOL(mf[[nm]]) == 1L || nm %in% vars)) {
      z <- .z_std(mf[[nm]], sw, rows)
      if (nm == names(mf)[1L]) {
        y_sd <- z$sd # the response is the first column
      }
      mf[[nm]] <- z$z
    }
  }

  # Refit on standardized frame, preserving weights. The formula
  # environment is stripped so variables resolve from `mf` ONLY:
  # model.frame columns named after function calls (`factor(cyl)`,
  # `I(x^2)`, `poly(x, 2)`, `log(x)`, etc.) cannot re-evaluate -- lm()
  # tries the function on the inner symbol, which must fail here rather
  # than silently pick up the caller's raw unscaled vector. On failure,
  # fall back to algebraic posthoc with a transparent spicy_fallback
  # warning so the user knows they got a different method than they
  # asked for.
  args <- list(formula = off$formula, data = mf)
  if (!is.null(weights)) {
    args$weights <- weights
  }
  if (!is.null(offset)) {
    args$offset <- offset / y_sd
  }
  fit_std <- tryCatch(
    suppressWarnings(do.call(stats::lm, args)),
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
          "column in `data` before fitting, e.g. ",
          "`data$cyl_f <- factor(data$cyl)` then ",
          "`lm(y ~ wt + cyl_f, data = data)`."
        )
      ),
      class = "spicy_fallback"
    )
    out <- standardize_posthoc_lm(
      fit,
      vcov_type,
      cluster,
      ci_level,
      weights,
      boot_n
    )
    attr(out, "used_method") <- "posthoc"
    return(out)
  }

  # Apply user's vcov to the refitted model and run per-coef inference
  vc_std <- compute_model_vcov(
    fit_std,
    type = vcov_type,
    cluster = cluster,
    weights = weights,
    boot_n = boot_n
  )
  # Keep intercept as computed: under z-scored data, the refitted
  # intercept is the predicted standardized outcome when all numeric
  # predictors are at their mean and factor predictors at the
  # reference level. Meaningful (non-zero in unbalanced designs);
  # matches effectsize::standardize_parameters(method = "refit").
  coefs_inference_table(
    fit_std,
    vc_std,
    vcov_type,
    cluster,
    ci_level,
    intercept_to_na = FALSE
  )
}


# ---- Method 2: posthoc -----------------------------------------------------

# Numerics scaled by sd(X)/sd(Y); factor-derived design columns
# scaled by 1/sd(Y) only (no X-scaling -- treat 0/1 dummies as
# already on a "standardized" scale). Matches
# `effectsize::standardize_parameters(method = "posthoc")` on ADDITIVE
# terms only: on interaction / transformed design columns this scales by
# the SD of the PRODUCT column itself -- the SPSS beta / Stata
# `regress, beta` / SAS PROC REG STB / `lm.beta` / effectsize "basic"
# convention (effectsize "posthoc" z-scores the components instead;
# Friedrich 1982 documents why the two differ when components are
# correlated). Cross-validated against lm.beta / effectsize "basic" at
# 1e-7 on interaction rows.
# Inference: SE_beta scales by the same per-column factor; t and p
# are unchanged under linear transformation; CI rebuilt from
# scaled SE.
standardize_posthoc_lm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  scale_and_rebuild(
    fit,
    vcov_type,
    cluster,
    ci_level,
    weights,
    boot_n,
    factor_treatment = "unscaled", # factors: scale by 1/sd_y only
    input_scaling = "sd" # every numeric column: sd(X)
  )
}


# ---- Method 3: basic -------------------------------------------------------

# All design-matrix columns scaled by sd(col)/sd(Y), including
# factor dummies. Matches `effectsize::standardize_parameters(
# method = "basic")` -- the "naive" / "raw" approach where every
# column gets the same algebraic treatment.
standardize_basic_lm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  scale_and_rebuild(
    fit,
    vcov_type,
    cluster,
    ci_level,
    weights,
    boot_n,
    factor_treatment = "scale", # factors: scale by sd_col/sd_y
    input_scaling = "sd" # every numeric column: sd(X)
  )
}


# ---- Method 4: smart (Gelman 2008) -----------------------------------------

# Implements **Gelman (2008) "Scaling regression inputs by dividing
# by two standard deviations"** (Stat Med 27:2865-2873):
#   * CONTINUOUS numeric inputs are scaled by 2 x sd(X) / sd(Y) --
#     the paper's rule: a +/-1 SD swing of a continuous input then
#     spans the same range as a binary's 0 -> 1 step
#   * binary inputs -- numeric 0/1 AND factor dummies -- are left
#     unscaled (1 / sd(Y)), per the paper's "untransformed binary
#     predictors" convention
#   * y is z-scored by ONE sd, the house convention shared by every
#     beta method (the paper scales inputs only; dividing by sd(Y)
#     makes the result a beta comparable to the other methods)
#
# History: the implementation shipped in <= 0.12.0 had the rule
# inverted (binaries x 2sd, continuous x 1sd) while citing the same
# paper; caught by the 2026-07-04 PSPP cross-validation pass, see
# dev/smart_gelman_finding.md.
#
# **Note**: `effectsize::standardize_parameters(two_sd = TRUE)` also
# rescales Y by 2 sd, so its numbers differ by that Y convention;
# `arm::standardize(standardize.y = FALSE)` matches on the input side
# but reports raw-Y coefficients. The tests pin the algebra directly
# and via an independent Gelman-scaled refit.
#
# Interaction / transformed design columns follow the same
# product-column convention as posthoc (SD of the column itself, not
# the components) -- and the binary rule applies to the PRODUCT
# column: a binary x binary interaction column is itself 0/1, so it
# is left unscaled like any other binary input.
standardize_smart_lm <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n
) {
  scale_and_rebuild(
    fit,
    vcov_type,
    cluster,
    ci_level,
    weights,
    boot_n,
    factor_treatment = "unscaled", # factors: scale by 1/sd_y only
    input_scaling = "gelman" # continuous x 2sd, binaries raw
  )
}


# Per-design-column algebraic scale factors -- the single source of
# truth shared by the lm engine (scale_and_rebuild), the glm engine
# (standardize_algebraic_glm) and the Bayesian draws path
# (.stan_beta_scale_factors): beta = b x factor. Pure function of the
# design.
#   * input_scaling "sd"    : every numeric column sd(col)/sd_y_div
#   * input_scaling "gelman": continuous columns 2*sd(col)/sd_y_div;
#     binary numeric columns AND factor dummies 1/sd_y_div
#   * factor_treatment routes dummies under "sd" scaling only
#     ("unscaled" -> 1/sd_y_div for posthoc/smart, "scale" -> like any
#     column for basic).
#   * sw: the weights of .std_weights(), row for row with `mm`, for
#     weighted SDs; NULL for the unweighted ones.
.algebraic_scale_factors <- function(
  mm,
  factor_cols,
  factor_treatment,
  input_scaling,
  sd_y_div = 1,
  sw = NULL
) {
  sd_x <- .sd_std(mm, sw)
  is_binary_numeric <- vapply(
    seq_len(ncol(mm)),
    function(j) {
      if (j %in% factor_cols) {
        return(FALSE)
      }
      length(unique(mm[, j])) == 2L
    },
    logical(1)
  )
  if (input_scaling == "gelman") {
    # Gelman (2008): continuous inputs x 2sd; binary inputs -- numeric
    # 0/1 and factor dummies alike -- untouched.
    scale_factor <- 2 * sd_x / sd_y_div
    scale_factor[is_binary_numeric] <- 1 / sd_y_div
    if (length(factor_cols) > 0L) scale_factor[factor_cols] <- 1 / sd_y_div
  } else {
    scale_factor <- sd_x / sd_y_div
    if (length(factor_cols) > 0L && factor_treatment == "unscaled") {
      scale_factor[factor_cols] <- 1 / sd_y_div
    }
  }
  scale_factor
}


# ---- Internal: shared algebraic-scaling implementation --------------------

# Engine for posthoc, basic, smart. Two parameters control method
# semantics:
#   * factor_treatment in {"scale", "unscaled"}
#       "scale"   : factor dummies scaled by sd(col)/sd_y (basic)
#       "unscaled": factor dummies scaled by 1/sd_y only (posthoc, smart)
#   * input_scaling in {"sd", "gelman"}
#       "sd"     : every numeric column, binary included, uses
#                  sd(X)/sd_y (posthoc, basic)
#       "gelman" : Gelman (2008) input scaling -- CONTINUOUS numeric
#                  columns use 2*sd(X)/sd_y (a +/-1 SD swing then
#                  spans the same range as a binary's 0 -> 1 step),
#                  while binary numeric columns AND factor dummies
#                  are left unscaled (1/sd_y). This is the paper's
#                  rule; the implementation shipped in <= 0.12.0 had
#                  it inverted (binaries x 2sd, continuous x 1sd).
#
# "Binary" detection here means a numeric column with exactly two
# distinct values that is NOT factor-derived. Factor-derived dummies
# (which are also 0/1) are routed via factor_treatment under "sd"
# scaling, and are always unscaled under "gelman".
scale_and_rebuild <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n,
  factor_treatment = c("scale", "unscaled"),
  input_scaling = c("sd", "gelman")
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
  # By name: a robust matrix leaves out the aliased coefficients.
  se_b <- sqrt(diag(vc))[names(b)]

  mf <- stats::model.frame(fit)
  y <- stats::model.response(mf)
  mm <- stats::model.matrix(fit)
  # The rows of weight 0 are not observations: SDs on the other rows.
  rows <- .std_obs_rows(fit)
  if (!is.null(rows)) {
    y <- y[rows]
    mm <- mm[rows, , drop = FALSE]
  }
  # Under weights, the weighted SDs of .std_weights() (lm.beta's).
  sw <- .std_weights(fit)
  if (!is.null(sw) && !is.null(rows)) {
    sw$w <- sw$w[rows]
  }
  sd_y <- .sd_std(y, sw)

  # Per-column scale factors from the shared single-source helper
  # (factor-derived columns routed via factor_treatment, binary
  # numerics via the gelman rule).
  scale_factor <- .algebraic_scale_factors(
    mm,
    detect_factor_design_cols(fit),
    factor_treatment = factor_treatment,
    input_scaling = input_scaling,
    sd_y_div = sd_y,
    sw = sw
  )

  # beta and SE_beta. Singular coefs (NA in b) propagate naturally.
  beta <- b * scale_factor
  se_beta <- se_b * scale_factor

  # Intercept set to NA -- its standardized value is mechanical
  # under algebraic scaling and not meaningful for interpretation.
  is_int <- names(b) == "(Intercept)"
  beta[is_int] <- NA_real_
  se_beta[is_int] <- NA_real_

  # Inference reconstruction. Under a linear scale, t = beta/SE_beta =
  # b/SE_b is unchanged from the original, and so is its test: the df of
  # each coefficient (Satterthwaite under a CR* matrix, Inf, the normal
  # law, under resampling).
  df <- coefs_inference_table(fit, vc, vcov_type, cluster, ci_level)$df
  df[!(df > 0)] <- Inf
  crit <- stats::qt(1 - (1 - ci_level) / 2, df = df)
  ci_low <- beta - crit * se_beta
  ci_high <- beta + crit * se_beta
  t_stat <- beta / se_beta
  p_value <- 2 * stats::pt(abs(t_stat), df = df, lower.tail = FALSE)

  data.frame(
    term = names(b),
    estimate = unname(beta),
    se = unname(se_beta),
    ci_low = unname(ci_low),
    ci_high = unname(ci_high),
    statistic = unname(t_stat),
    df = df,
    p_value = unname(p_value),
    stringsAsFactors = FALSE
  )
}


# ---- Internal: refit-method coefs table ----------------------------------

# Used by standardize_refit_lm() to compute (beta, SE, CI, t, p) from
# the refitted lm + its recomputed vcov.
coefs_inference_table <- function(
  fit_std,
  vc_std,
  vcov_type,
  cluster,
  ci_level,
  intercept_to_na = TRUE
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


# ---- Internal: detect factor-derived design columns -----------------------

# Returns the column indices in model.matrix(fit) that come from
# factor terms (main effects only, not interactions). Used by
# `standardize_basic_lm()` to NA the corresponding beta rows.
detect_factor_design_cols <- function(fit) {
  xlevels <- fit$xlevels
  if (is.null(xlevels) || length(xlevels) == 0L) {
    # stanreg objects carry no $xlevels slot (rstanarm's constructor
    # omits it), which would silently route factor dummies through the
    # continuous scaling under posthoc / smart. Rebuild it the way
    # stats does for lm -- keyed by term label, so inline factor()
    # terms are caught too. lm / glm never reach this branch (their
    # $xlevels fast path hits first).
    xlevels <- tryCatch(
      stats::.getXlevels(stats::terms(fit), stats::model.frame(fit)),
      error = function(e) NULL
    )
  }
  if (is.null(xlevels) || length(xlevels) == 0L) {
    return(integer(0))
  }

  mm <- stats::model.matrix(fit)
  assign_vec <- attr(mm, "assign")
  term_labels <- attr(stats::terms(fit), "term.labels")

  # The terms write `Arm: group` in backticks, `xlevels` does not.
  factor_terms <- .reg_tick_as_terms(names(xlevels), fit)
  out <- integer(0)
  for (i in seq_along(assign_vec)) {
    term_idx <- assign_vec[i]
    if (term_idx == 0L) {
      next
    } # intercept
    term_name <- term_labels[term_idx]
    # Pure factor main effect (no interaction with another variable)
    if (term_name %in% factor_terms) {
      out <- c(out, i)
    }
  }
  out
}


# ---- Hook: convert standardize_lm output to long-format rows -------------

# Called by extract_lm_phase1() when standardized != "none". Converts
# the standardize table into long-format rows with
# estimate_type = "beta" so it stacks via rbind() with the existing
# B rows.
extract_beta_rows <- function(
  fit,
  standardized,
  vcov_type,
  cluster,
  ci_level,
  weights,
  boot_n,
  model_id,
  outcome
) {
  # Dispatch on class: glm has its own 5-method standardize machinery
  # (5th = "pseudo", Menard 2011 fully-standardized), with X-only
  # semantics for the other four (Long & Freese 2014 Section 4.7.2) but
  # for the glm of a linear model, standardized as its lm().
  std_table <- if (inherits(fit, "glm")) {
    standardize_glm(
      fit,
      method = standardized,
      vcov_type = vcov_type,
      cluster = cluster,
      ci_level = ci_level,
      weights = weights,
      boot_n = boot_n
    )
  } else {
    standardize_lm(
      fit,
      method = standardized,
      vcov_type = vcov_type,
      cluster = cluster,
      ci_level = ci_level,
      weights = weights,
      boot_n = boot_n
    )
  }

  factor_meta <- detect_factor_term_meta(fit)
  cf <- stats::coef(fit)

  rows <- lapply(seq_len(nrow(std_table)), function(i) {
    nm <- std_table$term[i]
    fmeta <- factor_meta[[nm]]
    is_intercept <- (nm == "(Intercept)")
    is_singular <- is.na(cf[i])

    build_one_b_row(
      nm = nm,
      model_id = model_id,
      outcome = outcome,
      estimate_type = "beta",
      estimate = std_table$estimate[i],
      se = std_table$se[i],
      ci_low = std_table$ci_low[i],
      ci_high = std_table$ci_high[i],
      statistic = std_table$statistic[i],
      df = std_table$df[i],
      p_value = std_table$p_value[i],
      test_type = NA_character_,
      is_singular = is_singular,
      is_intercept = is_intercept,
      is_reference = FALSE,
      factor_term = fmeta$factor_term %||% NA_character_,
      factor_level = fmeta$factor_level %||% NA_character_,
      factor_level_pos = fmeta$factor_level_pos %||% NA_integer_
    )
  })
  out <- do.call(rbind, rows)
  # Thread the method actually applied (refit may fall back to posthoc)
  # up to the extract so the footer can disclose the fallback.
  attr(out, "used_method") <- attr(std_table, "used_method")
  # And whether the betas are on the scale of a standardized outcome.
  attr(out, "standardized_outcome") <- !inherits(fit, "glm") ||
    .std_scales_outcome(stats::family(fit))
  out
}


# ---- Phase 7c20: standardized betas for mixed-effects fits --------------
#
# Refit method only (the gold standard of Cohen et al. 2003 + Gelman 2008
# for mixed-effects too): z-score the numeric columns of the model frame,
# rebuild the same fit with the original engine + random structure, then
# extract fixed-effect coefficients in the frame schema with
# estimate_type = "beta".
#
# The posthoc / basic / smart algebraic rescalings used by the lm path
# don't transfer cleanly to mixed-effects because sd(Y) is a marginal
# quantity whose decomposition into between- vs within-cluster variance
# is ambiguous; refit avoids the ambiguity by re-estimating the model
# on the standardized data, leaving the random structure to absorb its
# share of variance.
#
# Returns a list(coefs_beta = data.frame, standardized_outcome) or NULL
# when the refit cannot be built; before returning NULL it signals the
# reason as a `spicy_refit_declined` condition (.refit_declined()), which
# .attach_beta_to_frame_coefs() turns into its warning. Under a robust
# `vcov_type` the refit gets the same estimator as the coefficient rows,
# as in the lm refit path.
#
# An lme is refitted as the same model in standardized units: the numeric
# variables of its fixed and random formulas are z-scored, on the rows of
# the model (.nlme_get_data()), and nothing else. A covariate of the
# variance function or of the correlation keeps its raw values (a raw
# copy when the mean model z-scores it), `weights` and `correlation` are
# evaluated once where the model was fitted and passed by value, and
# `subset` is dropped, the rows being already those of the model.
.compute_beta_rows_for_mixed <- function(
  fit,
  ci_level = 0.95,
  vcov_type = "model",
  cluster = NULL
) {
  # Pull the model frame and z-score numeric columns. Factor / character
  # / logical columns are kept as-is (their dummies stay 0/1 in the
  # design matrix, matching the lm path's convention).
  data <- tryCatch(
    if (inherits(fit, c("lme", "gls"))) {
      .nlme_get_data(fit)
    } else {
      stats::model.frame(fit)
    },
    error = function(e) NULL
  )
  if (is.null(data)) {
    return(.refit_declined("data")) # the data of the fit cannot be found
  }
  why <- .dot_no_data(fit)
  if (!is.null(why)) {
    return(.refit_declined("engine", why))
  }
  # A function that the formula also reads as a column of the model frame
  # (.dot_written_out()) would be z-scored there.
  if (anyDuplicated(names(.terms_variables(stats::terms(fit))))) {
    return(.refit_declined("inline"))
  }

  # The response is z-scored with the predictors for a linear model only
  # (Cohen et al. 2003 / Gelman 2008): under another family y is bounded
  # or integer-valued, and under a log link it is positive.
  scale_y <- .std_scales_outcome(
    tryCatch(stats::family(fit), error = function(e) NULL)
  )
  response_var <- tryCatch(
    as.character(stats::formula(fit)[[2L]]),
    error = function(e) NA_character_
  )[1L]
  y_sd <- 1 # divides the offset when the response is z-scored
  y_mean <- 0
  # The offset of lme4 and glmmTMB fits (`offset =` argument and
  # `offset()` terms of the formula), by value and out of the z-scoring
  # loop (.refit_offset_by_value()). lme has no offset.
  off <- NULL
  if (!inherits(fit, c("lme", "gls"))) {
    off <- .refit_offset_by_value(
      data,
      strip_formula_env(stats::formula(fit))
    )
    data <- off$mf
  }

  # The model frame of lme4 and glmmTMB holds the variables of the model
  # only. The data of an lme hold every column: z-score those of its mean
  # model alone.
  z_vars <- if (inherits(fit, "lme")) .lme_mean_vars(fit) else names(data)
  # glmer and glmmTMB give a row of prior weight 0 no weight: means and
  # SDs are those of the other rows. lmer is left as it is, lme4 counting
  # such a row in its estimates; lme has no prior weights.
  rows <- if (inherits(fit, c("glmerMod", "glmmTMB"))) {
    .positive_weight_rows(data[["(weights)"]])
  }
  # Under weights, the weighted means and SDs of .std_weights(): the prior
  # weights of the fit, which hold the trials of a cbind() response.
  w_fit <- if (inherits(fit, "glmmTMB")) {
    .glmmTMB_binomial_trials(fit) %||% data[["(weights)"]]
  } else if (inherits(fit, "merMod")) {
    stats::weights(fit)
  }
  sw <- if (length(w_fit) == nrow(data)) .std_weights(fit, w_fit)
  raw_data <- data
  z_done <- character(0)
  sd_done <- list()
  # The names a formula gives them, those a `.` stands for among them.
  vars <- if (inherits(fit, "lme")) {
    z_vars
  } else {
    all.vars(stats::terms(stats::formula(fit), data = data))
  }
  for (nm in names(data)) {
    if (
      !(nm %in% z_vars) ||
        !is.numeric(data[[nm]]) ||
        (NCOL(data[[nm]]) != 1L && !nm %in% vars) ||
        startsWith(nm, "(")
    ) {
      next # skip the bases of a call (poly(), ns())
    }
    if (!scale_y && identical(nm, response_var)) {
      next
    } # skip y on glmm
    z <- .z_std(data[[nm]], sw, rows)
    if (all(is.finite(z$sd) & z$sd > 0)) {
      data[[nm]] <- z$z
      z_done <- c(z_done, nm)
      sd_done[[nm]] <- z$sd
      if (identical(nm, response_var)) {
        y_sd <- z$sd
        y_mean <- mean(raw_data[[nm]] - data[[nm]] * z$sd)
      }
    }
  }

  # lme refits on the RAW data (nlme::getData), so an inline transform
  # in the fixed formula would re-evaluate on the z-scored raw column
  # (log of a z-scored variable, ...) -- a different model, silently.
  # Decline instead; the caller warns and omits the beta rows.
  if (inherits(fit, c("lme", "gls"))) {
    vars <- tryCatch(
      as.list(attr(stats::terms(fit), "variables"))[-1L],
      error = function(e) NULL
    )
    if (is.null(vars) || !all(vapply(vars, is.symbol, logical(1)))) {
      return(.refit_declined("inline"))
    }
  }

  # On z-scored data the values that a model holds would be in other units,
  # those of another model: its own coefficients are re-expressed.
  if (.holds_data_units(fit)) {
    std <- .std_own_coefs(
      fit,
      if (inherits(fit, "lme")) {
        stats::formula(fit)
      } else {
        .re_nobars(off$formula)
      },
      raw_data,
      data,
      c(y_mean, y_sd),
      .mixed_fixed_vcov(fit, vcov_type, cluster)
    )
    if (is.null(std)) {
      return(NULL)
    }
    return(list(
      coefs_beta = .mixed_beta_rows(fit, std$b, std$V, ci_level),
      standardized_outcome = scale_y
    ))
  }

  # The arguments of an lme by value, the covariates of its variance and
  # correlation structures on the raw scale.
  lme_structs <- NULL
  if (inherits(fit, "lme")) {
    lme_structs <- .lme_refit_structures(
      fit,
      data,
      raw_data,
      z_done,
      fallback_env = parent.frame()
    )
    if (!is.null(lme_structs$reason)) {
      return(.refit_declined(lme_structs$reason, lme_structs$detail))
    }
    data <- lme_structs$data
    if (!is.null(lme_structs$args$random)) {
      rs <- .random_scaled_copies(
        lme_structs$args$random,
        data,
        raw_data,
        sd_done,
        lme = TRUE
      )
      data <- rs$data
      lme_structs$args$random <- rs$value
    }
  } else {
    forms <- list(formula = off$formula)
    if (inherits(fit, "glmmTMB")) {
      if (scale_y && !.glmmTMB_disp_has_constant(fit)) {
        return(.refit_declined("dispersion"))
      }
      others <- fit$modelInfo$allForm[c("ziformula", "dispformula")]
      forms <- c(forms, lapply(others, strip_formula_env))
    }
    rs <- .random_scaled_copies(forms, data, raw_data, sd_done)
    data <- rs$data
    forms <- rs$value
  }

  # Engine-specific refit, manually requalified so the call works in
  # any context (the captured `getCall(fit)` would fail to resolve
  # `lmer` / `glmer` / `glmmTMB` / `lme` when those packages aren't
  # attached). lme4 fits are S4 -- use stats::getCall(), not `fit$call`.
  # The call is normalized with match.call() so the model formula can be
  # replaced by name with an environment-stripped copy: for the
  # model-frame engines (lmer / glmer / glmmTMB) the data columns are
  # the *evaluated* terms, and an intact formula environment lets an
  # inline transform silently re-evaluate against the caller's raw
  # unscaled vectors instead of erroring into the warned fallback.
  engine_error <- NULL
  fit_std <- tryCatch(
    {
      call_copy <- stats::getCall(fit)
      if (is.null(call_copy)) {
        return(NULL) # nocov (real fits always carry a call)
      }
      if (inherits(fit, "lmerModLmerTest") || inherits(fit, "lmerMod")) {
        call_copy[[1L]] <- quote(lme4::lmer)
        call_copy <- match.call(lme4::lmer, call_copy)
      } else if (inherits(fit, "glmerMod")) {
        call_copy[[1L]] <- quote(lme4::glmer)
        call_copy <- match.call(lme4::glmer, call_copy)
      } else if (inherits(fit, "glmmTMB")) {
        call_copy[[1L]] <- quote(glmmTMB::glmmTMB)
        call_copy <- match.call(glmmTMB::glmmTMB, call_copy)
      } else if (inherits(fit, "lme")) {
        call_copy[[1L]] <- quote(nlme::lme)
        call_copy <- match.call(nlme::lme, call_copy)
        call_copy$fixed <- strip_formula_env(stats::formula(fit))
      } else {
        # nocov start (only the 4 dispatched engines ever reach here)
        return(NULL)
        # nocov end
      }
      call_copy$data <- data
      if (inherits(fit, "lme")) {
        # The rows are those of the model already: `subset` would be
        # applied a second time, on z-scored columns.
        call_copy$subset <- NULL
        for (arg in names(lme_structs$args)) {
          call_copy[arg] <- list(lme_structs$args[[arg]])
        }
      } else {
        call_copy[names(forms)] <- forms
        # The model frame already holds the rows, the weights and the
        # offset of the fit: `subset` and the `weights` and `offset`
        # expressions would be evaluated on it, where their variables are
        # not (or are z-scored). The offset is divided by the SD of the
        # response when the response was z-scored.
        call_copy$subset <- NULL
        call_copy$weights <- data[["(weights)"]]
        call_copy$offset <- NULL
        if (!is.null(off$offset)) {
          call_copy$offset <- off$offset / y_sd
        }
      }
      .merMod_in_data_units(suppressMessages(suppressWarnings(eval(
        call_copy,
        envir = parent.frame()
      ))))
    },
    error = function(e) {
      engine_error <<- conditionMessage(e)
      NULL
    }
  )
  if (!.refit_same_model(fit, fit_std)) {
    called <- !is.null(fit_std) || .mixed_formula_has_call(fit)
    reason <- if (called) "inline" else "engine"
    return(.refit_declined(reason, engine_error))
  }

  # Extract fixef + vcov from the refitted model (engine-aware), then
  # build frame-schema rows with estimate_type = "beta". Inference is
  # invariant under linear transformation so the z / p of the beta rows
  # equal those of the corresponding B rows on the original fit.
  bhat <- tryCatch(
    if (inherits(fit_std, "glmmTMB")) {
      cond <- glmmTMB::fixef(fit_std)$cond
      setNames(as.numeric(cond), names(cond))
    } else if (inherits(fit_std, c("lmerMod", "glmerMod"))) {
      lme4::fixef(fit_std)
    } else {
      nlme::fixef(fit_std)
    },
    error = function(e) NULL
  )
  if (is.null(bhat) || length(bhat) == 0L) {
    return(NULL) # nocov (fixef extraction never errors/empties on a converged refit)
  }

  V <- .mixed_fixed_vcov(fit_std, vcov_type, cluster)
  list(
    coefs_beta = .mixed_beta_rows(fit, bhat, V, ci_level),
    standardized_outcome = scale_y
  )
}

# The covariance of the coefficients of a mixed model under the estimator of
# its coefficient rows. The matrix of a glmmTMB fit covers every parameter,
# those of the mean first.
.mixed_fixed_vcov <- function(fit, vcov_type, cluster) {
  if (.is_model_vcov(vcov_type)) {
    .fit_vcov(fit)
  } else {
    compute_model_vcov(fit, type = vcov_type, cluster = cluster)
  }
}

# The "beta" rows of a mixed model `fit`: its standardized coefficients
# `bhat`, of covariance `V`, tested by z.
.mixed_beta_rows <- function(fit, bhat, V, ci_level) {
  V <- as.matrix(V)[names(bhat), names(bhat), drop = FALSE]
  se <- sqrt(diag(V))
  z_crit <- stats::qnorm(0.5 + ci_level / 2)
  factor_meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) {
    list()
  })

  nm <- names(bhat)
  rows <- lapply(seq_along(bhat), function(i) {
    fmeta <- factor_meta[[nm[i]]]
    parent_var <- fmeta$factor_term %||% nm[i]
    label <- fmeta$factor_level %||% nm[i]
    pos <- fmeta$factor_level_pos %||% NA_integer_

    stat <- bhat[i] / se[i]
    p <- 2 * stats::pnorm(-abs(stat))

    data.frame(
      term = nm[i],
      parent_var = parent_var,
      label = label,
      factor_level_pos = as.integer(pos),
      is_ref = FALSE,
      estimate_type = "beta",
      estimate = as.numeric(bhat[i]),
      std_error = as.numeric(se[i]),
      df = Inf,
      statistic = as.numeric(stat),
      p_value = as.numeric(p),
      ci_lower = as.numeric(bhat[i] - z_crit * se[i]),
      ci_upper = as.numeric(bhat[i] + z_crit * se[i]),
      test_type = "z",
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


# Does a mixed model hold values in the units of its data: parameters that
# `map` holds or makes equal, priors, a covariance given to `equalto()`, the
# `sigma` of lmeControl()?
.holds_data_units <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    info <- fit$modelInfo
    blocks <- lapply(unlist(info$reStruc, recursive = FALSE), function(s) {
      names(s$blockCode)
    })
    return(
      length(info$map) > 0L ||
        !is.null(info$priors) ||
        "equalto" %in% unlist(blocks)
    )
  }
  inherits(fit, "lme") && isTRUE(attr(fit$modelStruct, "fixedSigma"))
}

# The coefficients of a glmmTMB or lme fit, of covariance `V`, on the design
# of its standardized variables: those of the refit when the model holds no
# value. `fixed` is the formula of the mean without its random terms and
# offsets, `raw_data` holds its variables in the units of the fit and `data`
# in standardized units, `y` is the mean and the SD of the response (0 and 1
# when it keeps its units). Returns list(b, V), or NULL with its reason
# signalled (.refit_declined()).
.std_own_coefs <- function(fit, fixed, raw_data, data, y, V) {
  if (inherits(fit, "lme")) {
    b <- nlme::fixef(fit)
    coded <- fit$contrasts
  } else {
    b <- glmmTMB::fixef(fit)$cond
    coded <- attr(glmmTMB::getME(fit, "X"), "contrasts")
  }
  coded <- coded[names(coded) %in% all.vars(fixed)]
  on <- names(b)[!is.na(b)]
  design <- function(data) {
    attr(data, "terms") <- NULL
    mf <- stats::model.frame(strip_formula_env(fixed), data)
    X <- stats::model.matrix(attr(mf, "terms"), mf, contrasts.arg = coded)
    list(frame = mf, X = X[, on, drop = FALSE])
  }
  stopped <- NULL
  made <- tryCatch(
    # The logarithm of a negative z-score warns.
    suppressWarnings(list(design(raw_data), design(data))),
    error = function(e) {
      stopped <<- conditionMessage(e)
      NULL
    }
  )
  if (is.null(made)) {
    reason <- if (.mixed_formula_has_call(fit)) "inline" else "engine"
    return(.refit_declined(reason, stopped))
  }
  if (!.same_in_std_units(made[[1L]]$frame, made[[2L]]$frame)) {
    return(.refit_declined("inline"))
  }
  A <- .on_std_design(made[[1L]]$X, made[[2L]]$X)
  if (is.null(A)) {
    return(.refit_declined("units"))
  }

  b[on] <- drop(A %*% c(b[on], -y[1L])) / y[2L]
  # A coefficient that `map` holds is known: it adds no variance.
  A <- A[, seq_along(on), drop = FALSE]
  V <- as.matrix(V)[names(b), names(b), drop = FALSE]
  known <- V[on, on, drop = FALSE]
  known[is.na(known)] <- 0
  V[on, on] <- A %*% known %*% t(A) / y[2L]^2
  diag(V)[diag(V) == 0] <- NA
  list(b = b, V = V)
}

# The columns of the design `X` of a model, and a constant, as combinations of
# those of the design of its standardized variables, `X_std`: one column for
# each, the constant last. The coefficients `b` on `X` are then `A %*% b` on
# `X_std`. NULL for a model that centring changes, without an intercept or
# without the main effects of an interaction.
.on_std_design <- function(X, X_std) {
  X <- cbind(X, 1)
  top <- apply(abs(X), 2L, max)
  X <- sweep(X, 2L, top, "/")
  A <- qr.coef(qr(X_std), X)
  if (anyNA(A) || max(abs(X_std %*% A - X)) > 1e-8) {
    return(NULL)
  }
  # What rounding leaves of a 0 would give a variance to a known coefficient.
  A[abs(A) < 1e-12] <- 0
  sweep(A, 2L, top, "*")
}

# Why the refit of a mixed model was not built: signalled before
# .compute_beta_rows_for_mixed() returns NULL, as a condition no one has to
# catch, so that the function keeps its NULL and the caller can say the
# cause. `reason` is one of "data", "inline", "fitted", "dispersion",
# "object", "structure", "units", "engine"; `detail` is the argument or the
# error message.
.refit_declined <- function(reason, detail = NULL) {
  signalCondition(structure(
    class = c("spicy_refit_declined", "condition"),
    list(message = reason, call = NULL, reason = reason, detail = detail)
  ))
  NULL
}

# Does the formula of a mixed model call a function other than the
# operators of a formula (`log(x)`, `I(x^2)`, `offset(z)`, `poly(x, 2)`)?
# The random part of an lme is read from its random structure.
.mixed_formula_has_call <- function(fit) {
  forms <- tryCatch(
    if (inherits(fit, "lme")) {
      c(
        list(stats::formula(fit)),
        unlist(list(stats::formula(fit$modelStruct$reStruct)))
      )
    } else {
      list(stats::formula(fit))
    },
    error = function(e) list()
  )
  calls <- function(x) {
    if (!is.call(x)) {
      return(character(0))
    }
    head <- as.character(x[[1L]])[1L]
    c(head, unlist(lapply(as.list(x)[-1L], calls)))
  }
  any(!unlist(lapply(forms, calls)) %in% .FORMULA_OPERATORS)
}

.FORMULA_OPERATORS <-
  c("~", "+", "-", "*", "/", ":", "^", "|", "||", "(", "%in%")

# A covariate of a random term is z-scored with the fixed part, but
# centring it changes the model whenever the term has no correlated
# intercept (`(0 + x | g)`, `(x || g)`, glmmTMB's `diag()`, nlme's
# `pdDiag`): the refit would be another model. In the random terms it
# reads a copy divided by its SD without centring, which leaves the
# model as it was (its likelihood changes by the Jacobian of the scale
# only). A function of the covariate reads a copy as it is: `log(x / sd)`
# is `log(x)` less a constant, and `exp(x / sd)` another function. So do the
# zero-inflation and the dispersion of a glmmTMB fit, which have no beta.
# `value` is the list of the formulas of an lme4 or glmmTMB fit (the left
# side of each `|` and `||` of its `formula` is rewritten) or the `random`
# argument of an lme (a formula, a pdMat or a list of them); `sd_done` the
# SDs of the z-scored variables. Returns list(value, data), the copies added
# to `data`. A `random` of another class is left as it is.
.random_scaled_copies <- function(value, data, raw_data, sd_done, lme = FALSE) {
  copies <- character(0)
  swap <- function(x, kind = "_sd") {
    if (is.symbol(x) && as.character(x) %in% names(sd_done)) {
      v <- as.character(x)
      copy <- paste0(v, kind)
      if (!copy %in% names(copies)) {
        copies[[copy]] <<- .unused_column_name(copy, names(data))
        by <- if (kind == "_sd") sd_done[[v]] else 1
        # Column by column in a matrix.
        data[[copies[[copy]]]] <<- raw_data[[v]] / rep(by, each = nrow(data))
      }
      return(as.name(copies[[copy]]))
    }
    if (is.call(x) && length(x) > 1L) {
      if (!as.character(x[[1L]])[1L] %in% .FORMULA_OPERATORS) {
        kind <- "_raw"
      }
      for (i in 2:length(x)) {
        x[[i]] <- swap(x[[i]], kind)
      }
    }
    x
  }
  bars <- function(x) {
    if (!is.call(x)) {
      return(x)
    }
    if (as.character(x[[1L]])[1L] %in% c("|", "||") && length(x) == 3L) {
      x[[2L]] <- swap(x[[2L]])
      return(x)
    }
    for (i in seq_along(x)[-1L]) {
      x[[i]] <- bars(x[[i]])
    }
    x
  }
  rewrite <- function(v) {
    if (inherits(v, "formula")) {
      rhs <- v[[length(v)]]
      # The random terms of a formula, or the whole of a one-sided one.
      barred <- lme && any(c("|", "||") %in% all.names(rhs))
      v[[length(v)]] <- if (length(v) == 3L || barred) {
        bars(rhs)
      } else {
        swap(rhs, if (lme) "_sd" else "_raw")
      }
    } else if (
      inherits(v, "pdMat") && inherits(attr(v, "formula"), "formula")
    ) {
      attr(v, "formula") <- rewrite(attr(v, "formula"))
    } else if (is.list(v) && !inherits(v, "pdMat")) {
      for (k in seq_along(v)) {
        v[[k]] <- rewrite(v[[k]])
      }
    }
    v
  }
  value <- rewrite(value)
  list(value = value, data = data)
}

# Does the dispersion of a glmmTMB fit follow the scale of its response? It
# does by its constant, alone or within a factor. A formula without one,
# `~ 0 + x`, is another model once the response is divided by its SD. A
# dispersion held at 0 (`~ 0`) has no scale.
.glmmTMB_disp_has_constant <- function(fit) {
  X <- stats::model.matrix(fit, component = "disp")
  ncol(X) == 0L || sum(qr.resid(qr(X), rep(1, nrow(X)))^2) < 1e-8 * nrow(X)
}

# The variables of the mean model of an lme: those of its fixed formula
# and of the formulas of its random effects (not the grouping factors).
.lme_mean_vars <- function(fit) {
  rnd <- rapply(
    list(stats::formula(fit$modelStruct$reStruct)),
    all.vars,
    how = "unlist"
  )
  unique(c(all.vars(stats::formula(fit)), unname(rnd)))
}

# The arguments of the call of an lme for its standardized refit, but
# `fixed`, `data` and `subset`. Each is evaluated once where the model was
# fitted (the environment of its formula, then `fallback_env`), so an
# object made inside a function (`weights = vf`, `na.action = f`) is
# found, and is passed by value. A covariate of the formula of `weights`
# or `correlation` that the mean model z-scores is pointed at a raw copy
# added to `data`, so the structure is the one of the fit. A variance
# function of the fitted values has no counterpart on a z-scored
# response, and a structure whose formula cannot be read could read a
# z-scored column: both decline. Returns list(args, data) or
# list(reason, detail).
.lme_refit_structures <- function(fit, data, raw_data, z_cols, fallback_env) {
  env <- environment(stats::formula(fit)) %||% fallback_env
  raw_names <- character(0)
  args <- list()
  call_args <- setdiff(names(fit$call)[-1L], c("", "fixed", "data", "subset"))
  for (arg in call_args) {
    expr <- fit$call[[arg]]
    value <- tryCatch(eval(expr, env), error = function(e) {
      tryCatch(eval(expr, fallback_env), error = function(e2) e)
    })
    if (inherits(value, "error")) {
      return(list(
        reason = "object",
        detail = c(arg, conditionMessage(value))
      ))
    }
    if (is.null(value) || !(arg %in% c("weights", "correlation"))) {
      args[arg] <- list(value)
      next
    }
    out <- .nlme_struct_raw(value, z_cols, raw_names, names(data))
    if (!is.null(out$reason)) {
      return(list(reason = out$reason, detail = c(arg, out$detail)))
    }
    for (v in setdiff(names(out$raw_names), names(raw_names))) {
      data[[out$raw_names[[v]]]] <- raw_data[[v]]
    }
    raw_names <- out$raw_names
    args[[arg]] <- out$value
  }
  list(args = args, data = data)
}

# One variance function, correlation structure or one-sided `weights`
# formula, its formula rewritten so that every variable of `z_cols` reads
# a raw copy instead. `raw_names` maps a variable to the name of its copy
# (chosen by .unused_column_name() against `columns`, those of the data,
# and the copies already made). The components of a varComb are rewritten one by one.
.nlme_struct_raw <- function(value, z_cols, raw_names, columns) {
  if (inherits(value, "varComb")) {
    for (k in seq_along(value)) {
      out <- .nlme_struct_raw(value[[k]], z_cols, raw_names, columns)
      if (!is.null(out$reason)) {
        return(out)
      }
      value[[k]] <- out$value
      raw_names <- out$raw_names
    }
    return(list(value = value, raw_names = raw_names))
  }
  form <- if (inherits(value, "formula")) {
    value
  } else if (inherits(value, c("varFunc", "corStruct"))) {
    attr(value, "formula")
  }
  if (!inherits(form, "formula")) {
    return(list(reason = "structure", detail = class(value)[1L]))
  }
  if (any(c("fitted", "resid", "residuals", ".") %in% all.names(form))) {
    return(list(reason = "fitted", detail = class(value)[1L]))
  }
  vars <- intersect(all.vars(form), z_cols)
  if (!length(vars)) {
    return(list(value = value, raw_names = raw_names))
  }
  taken <- c(columns, unname(raw_names))
  for (v in setdiff(vars, names(raw_names))) {
    raw_names[[v]] <- .unused_column_name(paste0(v, "_raw"), taken)
    taken <- c(taken, raw_names[[v]])
  }
  swap <- function(x) {
    if (is.symbol(x) && as.character(x) %in% vars) {
      return(as.name(raw_names[[as.character(x)]]))
    }
    if (is.call(x) && length(x) > 1L) {
      for (i in 2:length(x)) {
        x[[i]] <- swap(x[[i]])
      }
    }
    x
  }
  form[[length(form)]] <- swap(form[[length(form)]])
  if (inherits(value, "formula")) {
    value <- form
  } else {
    attr(value, "formula") <- form
  }
  list(value = value, raw_names = raw_names)
}

# The lines of the warning that says why the standardized refit was not
# built: the reason signalled by .compute_beta_rows_for_mixed().
.refit_declined_lines <- function(reason) {
  detail <- reason$detail
  switch(
    reason$reason %||% "",
    inline = c(
      "i" = paste0(
        "Formulas with inline function calls (`log(x)`, `poly(x, 2)`, ",
        "...) cannot be re-evaluated on z-scored data. Pre-build the ",
        "transformed column in `data` before fitting."
      )
    ),
    fitted = c(
      "i" = sprintf(
        paste0(
          "The variance function (`%s`) depends on the fitted values ",
          "(`fitted(.)`, the default of `varPower()` without `form`): it ",
          "has no counterpart on a z-scored response."
        ),
        detail[2L]
      )
    ),
    dispersion = c(
      "i" = paste0(
        "The dispersion formula (`dispformula`) has no constant: it has no ",
        "counterpart on a z-scored response."
      )
    ),
    object = c(
      "i" = sprintf(
        "The `%s` argument of the call cannot be evaluated: %s",
        detail[1L],
        detail[2L]
      )
    ),
    structure = c(
      "i" = sprintf(
        paste0(
          "The `%s` argument (class `%s`) does not give the formula of ",
          "its covariates, so they cannot be kept on their raw scale."
        ),
        detail[1L],
        detail[2L]
      )
    ),
    units = c(
      "i" = paste0(
        "The model holds values in the units of its data (`map`, `priors`, ",
        "`equalto()`, or `sigma` in `lmeControl()`). It has no intercept, or ",
        "an interaction without its main effects: centring its variables ",
        "makes it another model."
      )
    ),
    data = c("i" = "The data of the fit cannot be found."),
    engine = if (length(detail)) {
      c("i" = paste0("The refit stopped with: ", detail[1L]))
    },
    NULL
  )
}


# Attach standardized beta rows to a frame's coefs when `standardized
# != "none"`. No-op otherwise (no token requested OR no compatible
# engine). All four mixed-effects methods (lmer / glmer / glmmTMB /
# lme) currently support only the "refit" method; other choices fall
# back to refit with a spicy_fallback warning. `vcov_type` / `cluster`
# are the estimator of the coefficient rows, applied to the refit. The
# attribute `beta_extras` of the result, which the callers add to
# `info$extras`, tells the note how the betas were computed.
.attach_beta_to_frame_coefs <- function(
  coefs,
  fit,
  standardized,
  ci_level = 0.95,
  vcov_type = "model",
  cluster = NULL
) {
  if (identical(standardized, "none") || is.null(standardized)) {
    return(coefs)
  }
  if (!identical(standardized, "refit")) {
    spicy_warn(
      c(
        sprintf(
          paste0(
            "`standardized = \"%s\"` is not yet implemented for ",
            "mixed-effects fits; falling back to \"refit\"."
          ),
          standardized
        ),
        "i" = paste0(
          "Refit standardizes the variables and refits the model, which ",
          "avoids the ambiguous sd(Y) decomposition that the algebraic ",
          "methods rely on."
        )
      ),
      class = "spicy_fallback"
    )
  }
  reason <- NULL
  res <- withCallingHandlers(
    .compute_beta_rows_for_mixed(
      fit,
      ci_level = ci_level,
      vcov_type = vcov_type,
      cluster = cluster
    ),
    spicy_refit_declined = function(cnd) reason <<- cnd
  )
  if (is.null(res)) {
    spicy_warn(
      c(
        paste0(
          "Standardized coefficients unavailable: the refit on ",
          "z-scored data could not be built for this fit."
        ),
        .refit_declined_lines(reason),
        "i" = "The table shows unstandardized coefficients only."
      ),
      class = "spicy_fallback"
    )
    # No beta: the note has none to define.
    attr(coefs, "beta_extras") <- list(standardized_used = "none")
    return(coefs)
  }
  beta_rows <- res$coefs_beta

  # Finding M1: inference is invariant under the linear rescaling of a
  # refit on z-scored data (same statistic / df / p as the B rows) --
  # but the refit is a PLAIN lmer fit, so it reported Wald z (df = Inf)
  # even when the B rows carry Satterthwaite t. That printed a different
  # p for beta than for B on the same term in the same table. Carry the
  # B row's reference distribution onto the matching beta row and
  # rebuild p + CI from it.
  b_rows <- coefs[coefs$estimate_type == "B" & !coefs$is_ref, , drop = FALSE]
  idx <- match(beta_rows$term, b_rows$term)
  ok <- !is.na(idx) &
    b_rows$test_type[idx] %in% "t" &
    is.finite(b_rows$df[idx]) &
    b_rows$df[idx] > 0 &
    is.finite(beta_rows$statistic) &
    is.finite(beta_rows$std_error)
  if (any(ok)) {
    beta_rows$df[ok] <- b_rows$df[idx[ok]]
    beta_rows$test_type[ok] <- "t"
    beta_rows$p_value[ok] <- 2 *
      stats::pt(-abs(beta_rows$statistic[ok]), df = beta_rows$df[ok])
    crit <- stats::qt(0.5 + ci_level / 2, df = beta_rows$df[ok])
    beta_rows$ci_lower[ok] <- beta_rows$estimate[ok] -
      crit * beta_rows$std_error[ok]
    beta_rows$ci_upper[ok] <- beta_rows$estimate[ok] +
      crit * beta_rows$std_error[ok]
  }

  for (col in setdiff(colnames(coefs), colnames(beta_rows))) {
    beta_rows[[col]] <- coefs[[col]][NA_integer_] # nocov (beta_rows already carries the full coefs schema)
  }
  beta_rows <- beta_rows[, colnames(coefs), drop = FALSE]
  out <- rbind(coefs, beta_rows)
  attr(out, "beta_extras") <- list(
    standardized_used = "refit",
    standardized_outcome = res$standardized_outcome
  )
  out
}
