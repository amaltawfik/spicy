# Absolute survival estimands for coxph fits: RMST difference over
# [0, tau] and risk (cumulative incidence) difference at a landmark
# time, by regression standardization (g-computation) from the fitted
# model -- the survival analog of the AME column (AME itself is
# deliberately disabled for Cox: a hazard ratio has no marginal effect
# on the probability scale without a time horizon).
#
# Spec: dev/survival_estimands_spec.md (validated 2026-07-09).
# Engine (native, no runtime dependency):
#   1. H0(t) from survival::basehaz(fit, centered = FALSE);
#   2. per-subject counterfactual curves
#      S_i^a(t) = exp(-H0(t) * exp(lp_i^a)), lp on the reference =
#      "zero" scale so it matches the uncentered baseline;
#   3. standardized curve S^a(t) = mean_i S_i^a(t);
#   4. RMST^a = the exact step-function integral of S^a over [0, tau];
#      risk^a(t) = 1 - S^a(t).
# Contrasts: factor predictors get one row per non-reference level
# (level vs reference, the whole data pushed through both); numeric
# predictors get the +1-unit contrast (the AME convention).
# Inference: nonparametric bootstrap over subjects (refit + recompute
# per replicate); SE = sd of replicates, Wald z / CI / p -- the
# package's bootstrap layering.

# The tokens of `show_columns` that ask for them.
.ESTIMAND_TOKENS <- c(
  "rmst",
  "rmst_se",
  "rmst_ci",
  "rmst_p",
  "risk_diff",
  "risk_diff_se",
  "risk_diff_ci",
  "risk_diff_p"
)

# What the frame keeps of the estimand rows, for the headers and the note.
.estimand_extras <- function(estimands) {
  estimands[c(
    "tau",
    "at_time",
    "boot_n",
    "boot_valid",
    "stratified",
    "skipped_terms",
    "replicate_type"
  )]
}

# The estimates that are a contrast of a variable of the data: a row of
# theirs is named, placed and annotated by one rule, whatever the type.
.CONTRAST_TYPES <- c("ame", "rmst", "risk_diff")

# The coefficient rows `coefs` with the rows of the estimands. The contrast
# of a numeric variable goes to the coefficient row its AME would go to, by
# the functions of the AME: .ame_lm_column() names it (.estimand_vars()),
# .ame_on_coef_rows() moves it here, and .reg_key_rows() puts that of a
# term of several columns on its header.
.estimand_bind <- function(coefs, estimands, fit) {
  rows <- estimands$rows
  if (is.null(rows)) {
    return(coefs)
  }
  own <- which(is.na(rows$factor_level_pos))
  rbind(coefs, .ame_on_coef_rows(rows, own, fit, coefs))
}

# ---- Data recovery ---------------------------------------------------------

# The counterfactual push needs the fit's ORIGINAL data (raw columns,
# so factor()/log()/interaction terms re-evaluate through predict());
# the model frame's columns are named by expression and cannot be
# modified by variable. Recover from the call, then keep the rows the
# fit actually used.
#
# A call without `data`, as `with()` makes on imputed data sets, has for
# data the variables of the environment of its formula.
.coxph_estimand_data <- function(fit) {
  data <- tryCatch(
    if (is.null(fit$call$data)) {
      .cluster_data_with(fit, NULL)
    } else {
      eval(fit$call$data, environment(stats::formula(fit)))
    },
    error = function(e) NULL
  )
  if (!is.data.frame(data)) {
    spicy_abort(
      c(
        paste0(
          "RMST / risk-difference columns need the fit's original ",
          "data, and it could not be recovered from the model call."
        ),
        "i" = paste0(
          "Fit the model with a `data` argument that is ",
          "still available (a data frame in scope)."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  fvars <- all.vars(stats::formula(fit))
  # A constant of the formula (`k` of `I(x - k)`) stands around it.
  missing_vars <- .ame_without_constants(
    fit,
    setdiff(fvars, names(data)),
    data
  )
  if (length(missing_vars) > 0L) {
    spicy_abort(
      sprintf(
        "Column(s) %s of the model formula are not in the recovered data.",
        paste(.quote_val(missing_vars), collapse = ", ")
      ),
      class = "spicy_invalid_input"
    )
  }
  data <- .estimand_keep_fitted_rows(fit, data)
  # Guard against a silent mismatch between the recovered rows and the
  # fit (e.g. the data frame changed since fitting).
  n_fit <- as.integer(fit$n[length(fit$n)])
  if (nrow(data) != n_fit) {
    .estimand_abort_rows(
      sprintf("Recovered %d rows; the fit used %d.", nrow(data), n_fit)
    )
  }
  .estimand_check_rows(fit, data)
  data
}

# The refusal of recovered data whose rows are not those of the fit, with
# what differs (`detail`). The rows are read off the fit's own model
# frame, `subset` and missing values included
# (.estimand_keep_fitted_rows()), and checked against the response, the
# linear predictor and the weights the fit kept (.estimand_check_rows()),
# so recovered data that does not give them back has changed since the
# fit, or is another object of the same name, found where the formula of
# a model fitted inside a function was written (.hint_formula_outside()).
.estimand_abort_rows <- function(detail) {
  spicy_abort(
    c(
      "The recovered data does not match the fitted sample.",
      "i" = detail,
      "i" = paste0(
        "The data frame was probably modified after the model was fitted ",
        "(rows removed, reordered or renamed, or a variable changed). ",
        "Refit the model on the current data, or build the table before ",
        "changing the data."
      ),
      "i" = .hint_formula_outside()
    ),
    class = "spicy_invalid_input"
  )
}

# The recovered rows checked against what the fit kept from the day it
# was fitted: the response (`fit$y`), the linear predictor
# (`fit$linear.predictors`, offset included) and the weights
# (`fit$weights`). Row names alone cannot tell the rows apart once the
# data were reordered and renamed (`rownames(d) <- NULL`): the names of
# the fit then fall on other rows, and the estimands were computed on
# them without a word (2026-12-17). The linear predictor of a coxph is
# centered by one constant, the same in every stratum (checked by
# execution), so the two agree up to that constant. That of a survreg is
# not centered, and its predict() leaves the offset out on new data
# (.survreg_lp()): the prediction is accepted with or without it. A
# response or a linear predictor that cannot be computed on the recovered
# rows is refused with the error that stopped it.
.estimand_check_rows <- function(fit, data) {
  same <- function(a, b) {
    a <- as.numeric(a)
    b <- as.numeric(b)
    length(a) == length(b) &&
      isTRUE(all(abs(a - b) <= 1e-8 * pmax(1, abs(b))))
  }
  env <- environment(stats::formula(fit))
  if (!is.null(fit$y)) {
    y <- tryCatch(
      eval(stats::formula(fit)[[2L]], data, env),
      error = function(e) e
    )
    if (inherits(y, "error")) {
      .estimand_abort_rows(sprintf(
        "The response of the recovered rows cannot be computed: %s",
        conditionMessage(y)
      ))
    }
    if (!same(unclass(y), unclass(fit$y))) {
      .estimand_abort_rows(paste0(
        "The response of the recovered rows is not the one the model ",
        "was fitted on."
      ))
    }
  }
  lp_fit <- fit$linear.predictors
  if (!is.null(lp_fit)) {
    cox <- inherits(fit, "coxph")
    lp <- tryCatch(
      if (cox) {
        stats::predict(fit, newdata = data, type = "lp", reference = "zero")
      } else {
        list(
          .survreg_lp(fit, data, add_offset = FALSE),
          .survreg_lp(fit, data, add_offset = TRUE)
        )
      },
      error = function(e) e
    )
    if (inherits(lp, "error")) {
      .estimand_abort_rows(sprintf(
        "The linear predictor of the recovered rows cannot be computed: %s",
        conditionMessage(lp)
      ))
    }
    ok <- if (cox) {
      length(lp) == length(lp_fit) && same(lp - mean(lp - lp_fit), lp_fit)
    } else {
      same(lp[[1L]], lp_fit) || same(lp[[2L]], lp_fit)
    }
    if (!ok) {
      .estimand_abort_rows(paste0(
        "The predictors of the recovered rows do not give the linear ",
        "predictor of the fit."
      ))
    }
  }
  if (!is.null(fit$weights)) {
    w <- data[[.ESTIMAND_W]] %||% rep(1, nrow(data))
    if (!same(w, fit$weights)) {
      .estimand_abort_rows(paste0(
        "The weights of the recovered rows are not those of the fit."
      ))
    }
  }
  invisible(NULL)
}

# The refusal of a `subset` of the model call that cannot be evaluated
# where the table is made (a variable removed, or local to a function the
# formula was not built in): the rows of the fit cannot be found again.
.estimand_abort_subset <- function(fit, e) {
  spicy_abort(
    c(
      sprintf(
        paste0(
          "RMST / risk-difference columns need the rows the fit kept, and ",
          "its `subset = %s` cannot be evaluated here."
        ),
        deparse1(fit$call[["subset"]])
      ),
      "x" = conditionMessage(e),
      "i" = paste0(
        "Fit the model on the data already filtered (`data = ",
        "d[keep, ]`), without `subset =`."
      )
    ),
    class = "spicy_invalid_input"
  )
}

# The column of the recovered data that holds the weights of the fit.
.ESTIMAND_W <- ".spicy_estimand_w."

# The rows of `data` the fit used, read off the fit: the rows of its
# model frame, which model.frame() rebuilds with the `subset` of the call
# and the missing values of every variable the fit read, less the rows
# its na.action names. coxph() and survreg() take `cluster(g)` out of
# formula(), so a complete.cases() on the variables of formula() kept
# the rows where `g` is missing, and the table refused the fit
# (2026-12-17). survreg's model.frame() forgets the cluster, which its
# na.action still names.
#
# The weights of the fit come from the same frame and ride the data as a
# column (.ESTIMAND_W), so a bootstrap resample carries each row's weight
# with it: they weight the standardization (the average of the
# per-subject curves) and every refit, as the AME of a weighted model
# averages with its weights (.spicy_ame_fit_wts()). The bootstrap either
# draws the subjects that frequency weights stand for or holds the
# weights fixed (.estimand_boot_mode()). An unweighted fit, and one whose
# weights are all 1, get no column and take the unweighted path
# unchanged.
.estimand_keep_fitted_rows <- function(fit, data) {
  # The weights ride the data under reserved names (.ESTIMAND_W, and
  # `.spicy_boot_w.` in a replicate, which coxph() looks up in the data
  # first): a column of the data with one of these names is refused,
  # rather than overwritten or read as the weights.
  taken <- intersect(names(data), c(.ESTIMAND_W, ".spicy_boot_w."))
  if (length(taken) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns reserve the column name %s of the data.",
          paste(.quote_val(taken), collapse = " and ")
        ),
        "i" = "Rename that column of the data, and refit the model."
      ),
      class = "spicy_invalid_input"
    )
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) {
    .estimand_abort_frame(fit, e)
  })
  used <- .estimand_used_rows(fit, mf)
  idx <- .estimand_match_rows(rownames(mf)[used], rownames(data))
  if (anyNA(idx)) {
    .estimand_abort_rows(sprintf(
      "Recovered %d rows; the fit used %d.",
      sum(!is.na(idx)),
      sum(used)
    ))
  }
  out <- data[idx, , drop = FALSE]
  w <- mf[["(weights)"]]
  if (!is.null(w) && !all(w[used] == 1)) {
    out[[.ESTIMAND_W]] <- as.numeric(w[used])
  }
  .drop_contrasts(out)
}

# `data` without the contrasts set on its factors: the curves are coded by
# `fit$contrasts`, and the refit of a replicate gives the same curves under
# any coding. model.frame() warns of each such factor.
.drop_contrasts <- function(data) {
  data[] <- lapply(data, function(x) {
    if (is.factor(x)) {
      attr(x, "contrasts") <- NULL
    }
    x
  })
  data
}

# The rows of `data` that the row names of a model frame name. A row a
# numeric `subset` repeats is named after its first copy with a suffix
# (model.frame() names the second copy of row "1" "1.1"): a name the data
# do not hold is read as its base name, the whole name matching first.
.estimand_match_rows <- function(rn, data_rn) {
  idx <- match(rn, data_rn)
  miss <- is.na(idx)
  if (any(miss)) {
    idx[miss] <- match(sub("\\.[0-9]+$", "", rn[miss]), data_rn)
  }
  idx
}

# The rows of the model frame `mf` of `fit` that the fit used: all of
# them, but for the rows its na.action names (survreg's model frame keeps
# the rows of a missing cluster).
.estimand_used_rows <- function(fit, mf) {
  !rownames(mf) %in% names(fit$na.action)
}

# The refusal of a fit whose model frame cannot be rebuilt where the table
# is made, for the cause found: the data of the call gone (a model fitted
# in a function on local data, an object removed or renamed), then a
# `subset` that cannot be evaluated in data that can, then anything else
# (weights out of reach).
.estimand_abort_frame <- function(fit, e) {
  env <- environment(stats::formula(fit))
  cd <- fit$call[["data"]]
  data <- if (is.null(cd)) {
    NULL
  } else {
    tryCatch(eval(cd, env), error = function(e) NULL)
  }
  if (!is.null(cd) && !is.data.frame(data)) {
    spicy_abort(
      c(
        sprintf(
          paste0(
            "RMST / risk-difference columns need the data of the model ",
            "call, and `data = %s` is no longer available here."
          ),
          deparse1(cd)
        ),
        "x" = conditionMessage(e),
        "i" = paste0(
          "The model was fitted in a function on local data, or the data ",
          "object was removed or renamed since. Fit the model on a data ",
          "frame that is still in scope when the table is made."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  # A logical `subset` held outside the data and no longer of one value
  # per row (rows removed since the fit) cannot be applied either.
  s <- fit$call[["subset"]]
  if (!is.null(s)) {
    keep <- tryCatch(eval(s, data, env), error = function(e) e)
    if (inherits(keep, "error")) {
      .estimand_abort_subset(fit, keep)
    }
    if (is.logical(keep) && is.data.frame(data) && length(keep) != nrow(data)) {
      .estimand_abort_subset(fit, e)
    }
  }
  spicy_abort(
    c(
      paste0(
        "RMST / risk-difference columns need the rows the fit used, and ",
        "its model frame cannot be rebuilt here."
      ),
      "x" = conditionMessage(e),
      "i" = paste0(
        "Fit the model on a data frame that is still in scope, with its ",
        "weights as a column of it."
      )
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Structural gates ------------------------------------------------------

# How an estimand refusal names the model: " (Model 2)" in a table of
# several, nothing in a table of one, as the other refusals do. The
# display names are set by table_regression() around its frames, keyed by
# the internal model id (`.estimand_state$names`).
.estimand_state <- new.env(parent = emptyenv())
.estimand_state$names <- NULL

.estimand_model_suffix <- function(model_id) {
  nm <- .estimand_state$names[model_id]
  if (length(nm) != 1L || is.na(nm)) "" else sprintf(" (%s)", nm)
}

.coxph_estimand_gates <- function(fit, model_id) {
  # A frailty is a random effect: the standardized curves are built from
  # the baseline hazard and the fixed coefficients alone, so the estimand
  # would ignore it. (A non-sparse frailty is refused as a class before
  # this runs; see .inherited_subclass_reason().)
  pt <- fit$pterms %||% numeric(0)
  if (any(pt == 2) || any(grepl("^frailty", names(pt)))) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns are not available for a `coxph` fit with a frailty term%s.",
          .estimand_model_suffix(model_id)
        ),
        "i" = paste0(
          "The g-computation standardizes over the fixed coefficients and ",
          "the baseline hazard: the estimand would ignore the random effect."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  specials <- attr(fit$terms, "specials")
  if (!is.null(specials$tt)) {
    spicy_abort(
      sprintf(
        "RMST / risk-difference columns are not available with time-transform `tt()` terms%s.",
        .estimand_model_suffix(model_id)
      ),
      class = "spicy_invalid_input"
    )
  }
  y <- tryCatch(
    stats::model.response(stats::model.frame(fit)),
    error = function(e) .estimand_abort_frame(fit, e)
  )
  if (!inherits(y, "Surv") || ncol(y) != 2L) {
    .estimand_abort_start_stop(model_id)
  }
  invisible(NULL)
}

.estimand_abort_start_stop <- function(model_id) {
  spicy_abort(
    c(
      sprintf(
        "RMST / risk-difference columns need right-censored single-record data%s.",
        .estimand_model_suffix(model_id)
      ),
      "i" = "Counting-process (start-stop) responses have no per-subject curve."
    ),
    class = "spicy_invalid_input"
  )
}


# ---- Core curves -----------------------------------------------------------

# Baseline cumulative hazard of the fit, on a common time grid, one
# column per stratum (a single column for unstratified fits). For a
# stratified Cox model the standardization keeps each subject's OWN
# stratum baseline -- only the exposure is set counterfactually, the
# design (strata) is not -- so the helper also returns each subject's
# stratum column index (`s_idx`, NULL when unstratified). Cross-
# validated against adjustedCurves::adjusted_rmst (direct method) on
# a stratified lung fit: exact.
.coxph_baseline <- function(fit) {
  # At covariates zero, whatever the interactions: survfit()'s warning on
  # the curve at the means of the design matrix is not about this one.
  bh <- withCallingHandlers(
    survival::basehaz(.coxph_design_twin(fit), centered = FALSE),
    warning = function(w) {
      if (grepl("the model contains interactions", conditionMessage(w))) {
        invokeRestart("muffleWarning")
      }
    }
  )
  if (is.null(bh$strata)) {
    return(list(
      times = bh$time,
      H0 = matrix(bh$hazard, ncol = 1L),
      s_idx = NULL
    ))
  }
  grid <- sort(unique(bh$time))
  lv <- levels(bh$strata)
  H0 <- vapply(
    lv,
    function(sl) {
      b <- bh[bh$strata == sl, , drop = FALSE]
      # Right-continuous step interpolation; 0 before the stratum's
      # first event time.
      c(0, b$hazard)[findInterval(grid, b$time) + 1L]
    },
    numeric(length(grid))
  )
  H0 <- matrix(H0, nrow = length(grid), dimnames = list(NULL, lv))
  s_chr <- as.character(.coxph_strata(fit, stats::model.frame(fit)))
  if (!all(s_chr %in% lv)) {
    # Reachable with several separate strata() terms: survfit's basehaz
    # labels ("sex=male, agegrp=old") differ from the labels
    # survival::strata() builds from the model-frame special columns.
    spicy_abort(
      c(
        "The fit's strata labels do not match basehaz().",
        "i" = paste0(
          "Combine multiple stratification variables into a ",
          "single `strata(a, b)` term and refit."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  list(times = grid, H0 = H0, s_idx = match(s_chr, lv))
}


# The stratum of each row of the model frame `mf` of a stratified coxph.
.coxph_strata <- function(fit, mf) {
  sp <- survival::untangle.specials(stats::terms(fit), "strata")
  if (length(sp$vars) == 1L) {
    return(mf[[sp$vars]])
  }
  survival::strata(mf[, sp$vars, drop = FALSE], shortlabel = FALSE)
}

# A coxph with an interaction without one of its main effects
# (`age + age:sex`), for survfit(), which refuses it: its default curve is
# at the mean of each column of the design, which no subject has. The curve
# at covariates zero does not depend on the terms, and the same design
# given as one matrix, at the coefficients of the fit, has it. Any other
# fit is returned as it is.
.coxph_design_twin <- function(fit) {
  tt <- stats::terms(fit)
  fac <- attr(tt, "factors")
  st <- attr(tt, "specials")$strata
  if (length(st) > 0L) {
    fac <- fac[, colSums(fac[st, , drop = FALSE]) == 0, drop = FALSE]
  }
  if (!any(fac > 1)) {
    return(fit)
  }
  mf <- stats::model.frame(fit)
  X <- stats::model.matrix(fit)
  env <- new.env(parent = asNamespace("survival"))
  env$y <- stats::model.response(mf)
  env$X <- matrix(X, nrow(X))
  env$w <- stats::model.weights(mf) %||% rep(1, nrow(X))
  env$o <- stats::model.offset(mf) %||% rep(0, nrow(X))
  f <- y ~ X + offset(o)
  if (length(st) > 0L) {
    env$s <- .coxph_strata(fit, mf)
    f <- y ~ X + offset(o) + strata(s)
  }
  environment(f) <- env
  do.call(
    survival::coxph,
    list(
      f,
      weights = quote(w),
      ties = fit$method,
      init = unname(stats::coef(fit)),
      control = survival::coxph.control(iter.max = 0, timefix = FALSE)
    )
  )
}


# Standardized survival probabilities of `newdata` pushed through the
# fit, evaluated at the baseline grid. `H0` is the per-stratum matrix
# from .coxph_baseline(); `s_idx` maps each row of `newdata` to its
# stratum column (NULL = unstratified). Returns a vector S(times).
#
# `w` are the weights of the standardization POPULATION -- the mix the
# per-subject curves are averaged over: the weights of a weighted fit,
# whose rows stand for `w` subjects each (.estimand_keep_fitted_rows()).
# NULL is the unweighted average, and takes the same two expressions it
# always did.
.coxph_standardized_survival <- function(
  fit,
  newdata,
  H0,
  s_idx = NULL,
  w = NULL
) {
  lp <- stats::predict(fit, newdata = newdata, type = "lp", reference = "zero")
  elp <- exp(lp)
  if (is.null(s_idx)) {
    # S matrix would be length(times) x n; average over subjects
    # without materializing it.
    if (is.null(w)) {
      return(vapply(H0[, 1L], function(h) mean(exp(-h * elp)), numeric(1)))
    }
    sw <- sum(w)
    return(vapply(
      H0[, 1L],
      function(h) sum(w * exp(-h * elp)) / sw,
      numeric(1)
    ))
  }
  # Stratified: each subject's curve uses their own stratum baseline.
  M <- H0[, s_idx, drop = FALSE]
  S <- exp(-sweep(M, 2L, elp, "*"))
  if (is.null(w)) {
    return(rowMeans(S))
  }
  as.vector(S %*% w) / sum(w)
}


# Exact integral over [0, tau] of the right-continuous step function
# that equals `surv[k]` on [times[k], times[k+1]) and 1 on
# [0, times[1]).
.step_rmst <- function(times, surv, tau) {
  keep <- times <= tau
  t_k <- c(0, times[keep])
  s_k <- c(1, surv[keep])
  widths <- diff(c(t_k, tau))
  sum(widths * s_k)
}


# Standardized survival at a single landmark time t (step function:
# the value at the last event time <= t).
.step_surv_at <- function(times, surv, t) {
  idx <- findInterval(t, times)
  if (idx == 0L) {
    return(1)
  }
  surv[idx]
}


# ---- Point estimates -------------------------------------------------------

# One fit -> the estimand contrasts for every predictor variable.
# Returns a data.frame: term, parent_var, label, factor_level_pos,
# estimand ("rmst" / "risk_diff"), estimate.
# Callers must request at least one estimand: with both `want_*`
# FALSE the internal `max()` would warn on an empty vector. The sole
# caller today guards this in `.survival_estimand_rows()`; a second
# caller (volet 0.14) must keep that guard on its own side.
.coxph_estimand_points <- function(
  fit,
  data,
  want_rmst,
  want_risk,
  tau,
  at_time
) {
  bl <- .coxph_baseline(fit)
  # The baseline grid runs to the last event time, but nothing beyond
  # max(tau, at_time) can reach a result: .step_rmst() opens with
  # `keep <- times <= tau` and .step_surv_at() is a findInterval() at
  # `at_time`. Truncating here removes grid points that are provably
  # discarded downstream, so the estimands are unchanged EXACTLY
  # (max|d| = 0, not "small") -- a simplification, not an optimization.
  # What it saves is the fraction of the grid past the horizon, and
  # nothing more: a third of it on the vignette's own lung fit at
  # tau = 365, three quarters when tau sits at the lower quartile of
  # follow-up. Never an order of magnitude, so no speed is promised.
  #
  # `H0` is a grid x n_strata MATRIX, so the truncation subsets ROWS,
  # with `drop = FALSE`. `s_idx` maps each subject to a stratum COLUMN
  # and must not be touched.
  horizon <- max(c(if (want_rmst) tau, if (want_risk) at_time))
  keep <- bl$times <= horizon
  times <- bl$times[keep]
  H0 <- bl$H0[keep, , drop = FALSE]
  # The weights of the fit, NULL for an unweighted one: the counterfactual
  # copies of `data` keep the column, so one vector serves every curve.
  w <- data[[.ESTIMAND_W]]

  curve_stats <- function(newdata) {
    s <- .coxph_standardized_survival(fit, newdata, H0, bl$s_idx, w = w)
    c(
      rmst = if (want_rmst) .step_rmst(times, s, tau) else NA_real_,
      risk = if (want_risk) {
        1 - .step_surv_at(times, s, at_time)
      } else {
        NA_real_
      }
    )
  }

  # The variables of strata() get no row: they have no coefficient, and
  # standardization holds the stratum of each subject.
  .estimand_points(fit, data, curve_stats)
}


# The variables of the data whose contrast the estimand columns give: those
# the terms of the fit are written on, transformed (`log(x)`, `poly(x, 2)`)
# or not, alone or in an interaction, as for the AME. Those of strata() and
# of a frailty have none, nor a constant of the formula (`k` of `I(x - k)`)
# or a variable the offset alone holds. The contrast is that of the
# variable of the data: each level against the first, or one more unit.
# Each of `vars` is a list:
#   * `var`: the column of the data that moves;
#   * `values`, `levels`: the values it takes and the names of the levels
#     they are, the first one the reference; NULL for one more unit;
#   * `term`: what its rows are named after: the column of the model frame
#     its AME is named after (.ame_lm_column()), `log(x)` or `factor(x)`,
#     or the variable;
#   * `through`: the terms that transform a variable moved by one unit;
#   * `column`, `block`, `label`: for a matrix, which moves one column at a
#     time, the column and where its coefficient stands.
# `skipped` holds the terms of a variable that one more unit cannot move:
# their value depends on the other rows (`rank(x)`, `ave(x, g)`), whatever
# .freeze_terms() did.
.estimand_vars <- function(fit, data) {
  tt <- stats::terms(fit)
  env <- environment(stats::formula(fit))
  fac <- attr(tt, "factors")
  # The columns of the model frame the terms are made of, in the order of
  # the variables of the terms object.
  used <- if (length(fac) > 0L) rowSums(fac) > 0 else logical(0)
  used <- which(used & !.is_survival_special(rownames(fac)))
  cols <- rownames(fac)[used]
  exprs <- as.list(attr(tt, "variables"))[-1L][used]
  # As predict() evaluates them: `poly(x, 2)` with the basis of the fit.
  pv <- as.list(attr(tt, "predvars") %||% attr(tt, "variables"))[-1L][used]
  held <- lapply(pv, function(e) {
    tryCatch(eval(e, data, env), error = function(e) NULL)
  })
  names(held) <- cols
  inside <- lapply(exprs, all.vars)
  vars <- setdiff(unique(unlist(inside)), .coxph_strata_vars(fit))
  vars <- intersect(vars, names(data))
  out <- list(vars = list(), skipped = character(0))
  for (v in vars) {
    x <- data[[v]]
    at <- which(vapply(inside, function(w) v %in% w, logical(1)))
    bare <- vapply(exprs[at], identical, logical(1), as.name(v))
    # The column itself, in backticks when its name asks for them.
    named <- if (any(bare)) cols[at[bare]] else .ame_lm_column(v, held)
    # Levels go under a term that keeps them, not one that recodes them.
    kept <- if (.spicy_is_categorical(x)) {
      identical(as.character(held[[named]]), as.character(x))
    } else {
      !.spicy_is_categorical(held[[named]])
    }
    spec <- list(var = v, term = if (kept) named else v)
    if (!all(vapply(pv[at[!bare]], .by_row, NA, data, env))) {
      out$skipped <- c(out$skipped, cols[at[!bare]])
      next
    }
    if (is.matrix(x) && ncol(x) > 1L) {
      if (!any(bare)) {
        out$skipped <- c(out$skipped, cols[at])
        next
      }
      label <- .spicy_column_suffixes(x)
      out$vars <- c(
        out$vars,
        lapply(seq_along(label), function(j) {
          list(
            var = v,
            column = j,
            term = paste0(named, label[j]),
            block = named,
            label = label[j],
            through = cols[at[!bare]]
          )
        })
      )
      next
    }
    if (.spicy_is_categorical(x)) {
      spec$values <- if (is.logical(x)) c(FALSE, TRUE) else .spicy_cat_levels(x)
      spec$levels <- .level_names(spec$values)
    } else if (is.numeric(x) || .ame_is_time(x)) {
      # A term that holds the number as levels, `factor(k)`, gives them,
      # whatever another makes of it (`k:x`).
      for (i in at[!bare]) {
        levels <- .estimand_levels_of(fit, cols[i], pv[[i]], x, data, env)
        if (!is.null(levels)) {
          spec$term <- cols[i]
          spec$levels <- names(levels)
          spec$values <- unname(levels)
          break
        }
      }
      if (is.null(spec$levels)) {
        spec$through <- cols[at[!bare]]
      }
    } else {
      next
    }
    out$vars <- c(out$vars, list(spec))
  }
  out
}

# Which of the columns `cols` of a model frame are those of `strata()`,
# `cluster()` or a frailty, which have no coefficient.
.is_survival_special <- function(cols) {
  grepl("^(survival::)?(strata|cluster|frailty[.a-z]*)\\(", cols)
}

# The value of the numeric variable `x` that each level of the column
# `col` of the fit stands for, named by the levels, when the column gives
# one level per value (`factor(x)`); NULL otherwise.
.estimand_levels_of <- function(fit, col, expr, x, data, env) {
  f <- tryCatch(eval(expr, data, env), error = identity)
  if (!is.factor(f)) {
    return(NULL)
  }
  pairs <- unique(data.frame(x = x, f = as.character(f)))
  if (anyDuplicated(pairs$x) || anyDuplicated(pairs$f)) {
    return(NULL)
  }
  lv <- intersect(fit$xlevels[[col]] %||% levels(f), pairs$f)
  stats::setNames(pairs$x[match(lv, pairs$f)], .level_names(lv))
}


# The contrast rows of `fit` on `data`, from the engine's `curve_stats()`.
# What .estimand_vars() skipped, and a transformed variable whose terms
# have no value one unit further (`cut(x, breaks)` past the last break),
# are in the attribute "skipped_terms", for the note.
.estimand_points <- function(fit, data, curve_stats) {
  ev <- .estimand_vars(fit, data)
  rows <- .estimand_contrast_rows(data, ev$vars, curve_stats)
  skipped <- c(ev$skipped, attr(rows, "undefined"))
  attr(rows, "undefined") <- NULL
  if (length(skipped) > 0L && nrow(rows) == 0L) {
    spicy_warn(
      c(
        sprintf(
          "RMST / risk-difference columns%s: no predictor to contrast.",
          .ame_where()
        ),
        "i" = sprintf(
          "The effect of one more unit is not defined for %s: compute the variable in the data and refit.",
          paste0("`", skipped, "`", collapse = ", ")
        )
      ),
      class = "spicy_caveat"
    )
  }
  attr(rows, "skipped_terms") <- unique(skipped)
  rows
}


# The counterfactual contrast loop shared by the engines, over the
# variables of .estimand_vars(): levels contrast against the reference,
# numeric predictors take the +1-unit contrast (the AME convention). A data
# frame without rows when there is none; the terms without a value one unit
# further are in its attribute "undefined".
.estimand_contrast_rows <- function(data, vars, curve_stats) {
  rows <- list()
  undefined <- NULL
  row <- function(spec, d, j = NA_integer_) {
    data.frame(
      term = paste0(spec$term, spec$levels[j]),
      parent_var = spec$block %||% spec$term,
      label = spec$levels[j] %||% spec$label %||% spec$term,
      factor_level_pos = as.integer(j),
      ref_level = spec$levels[1L] %||% NA_character_,
      rmst = unname(d["rmst"]),
      risk = unname(d["risk"]),
      stringsAsFactors = FALSE
    )
  }
  for (spec in vars) {
    col <- data[[spec$var]]
    if (!is.null(spec$levels)) {
      at_level <- function(j) {
        alt <- data
        alt[[spec$var]] <- .replace_level(col, spec$values[[j]])
        curve_stats(alt)
      }
      ref_stats <- at_level(1L)
      for (j in seq_along(spec$levels)[-1L]) {
        rows[[length(rows) + 1L]] <- row(spec, at_level(j) - ref_stats, j)
      }
    } else {
      plus <- data
      if (is.null(spec$column)) {
        plus[[spec$var]] <- col + 1
      } else {
        plus[[spec$var]][, spec$column] <- col[, spec$column] + 1
      }
      moved <- if (is.null(spec$through)) {
        curve_stats(plus)
      } else {
        # bs() warns of the largest value, now past its last knot.
        tryCatch(
          suppressWarnings(curve_stats(plus)),
          error = function(e) NA_real_
        )
      }
      if (!is.null(spec$through) && !any(is.finite(moved))) {
        undefined <- c(undefined, spec$through)
        next
      }
      rows[[length(rows) + 1L]] <- row(spec, moved - curve_stats(data))
    }
  }
  out <- do.call(rbind, rows) %||% data.frame()
  attr(out, "undefined") <- undefined
  out
}


# ---- survreg engine --------------------------------------------------------

# Parametric (AFT) g-computation: survreg curves are closed-form, so
# the standardized survival is smooth -- S(t) = mean_i(1 - psurvreg(t;
# lp_i, scale)) -- integrated numerically to tau. Cross-validated
# against flexsurv::standsurv (type = "rmst", contrast = "difference")
# on the same Weibull fit: exact; and against the closed-form
# exponential RMST: machine precision.
.survreg_estimand_gates <- function(fit, model_id) {
  # AER::tobit, which inherits from survreg, is refused before the frames
  # are built (.reg_refuse_estimand_class()): its Surv() response is a
  # censored outcome, not a time to event.
  if (
    length(fit$scale) > 1L ||
      !is.null(attr(fit$terms, "specials")$strata)
  ) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns are not available for a stratified survreg fit%s.",
          .estimand_model_suffix(model_id)
        ),
        "i" = "Per-stratum scale parameters are not standardized; refit without `strata()`."
      ),
      class = "spicy_invalid_input"
    )
  }
  if (!is.character(fit$dist)) {
    spicy_abort(
      sprintf(
        "RMST / risk-difference columns need a named survreg distribution%s.",
        .estimand_model_suffix(model_id)
      ),
      class = "spicy_invalid_input"
    )
  }
  invisible(NULL)
}


# The offset of a survreg fit evaluated on `data`, 0 when the fit has none.
.survreg_offset <- function(fit, data) {
  tt <- stats::delete.response(stats::terms(fit))
  if (is.null(attr(tt, "offset"))) {
    return(0)
  }
  mf <- stats::model.frame(
    tt,
    data = data,
    na.action = stats::na.pass,
    xlev = fit$xlevels
  )
  as.numeric(stats::model.offset(mf))
}

# The linear predictor of a survreg fit on new data. predict() sets the
# offset of new data to 0 (survival 3.8.13, read in its source and
# checked by execution on 2026-12-18), while the linear predictor of the
# fit includes it: the curves ignored the offset, and the RMST and risk
# difference of a fit with one were those of another model (risk
# difference -0.1518 where the offset gives -0.1441, lung data).
# `add_offset` adds it back.
.survreg_lp <- function(fit, newdata, add_offset) {
  lp <- stats::predict(fit, newdata = newdata, type = "lp")
  if (add_offset) lp + .survreg_offset(fit, newdata) else lp
}

# TRUE when predict() leaves the offset of `fit` out of the linear
# predictor of new data. It is read on the rows of the fit (`data`),
# where the linear predictor is known, so a survival whose predict()
# counts the offset is not given it twice. FALSE without an offset.
.survreg_predict_drops_offset <- function(fit, data) {
  if (is.null(attr(stats::terms(fit), "offset"))) {
    return(FALSE)
  }
  lp <- .survreg_lp(fit, data, add_offset = FALSE)
  !isTRUE(all.equal(
    as.numeric(lp),
    as.numeric(fit$linear.predictors),
    tolerance = 1e-8
  ))
}


.survreg_estimand_data <- function(fit) {
  data <- tryCatch(
    eval(fit$call$data, environment(stats::formula(fit))),
    error = function(e) NULL
  )
  if (!is.data.frame(data)) {
    spicy_abort(
      c(
        paste0(
          "RMST / risk-difference columns need the fit's original ",
          "data, and it could not be recovered from the model call."
        ),
        "i" = paste0(
          "Fit the model with a `data` argument that is ",
          "still available (a data frame in scope)."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  data <- .estimand_keep_fitted_rows(fit, data)
  if (nrow(data) != length(fit$linear.predictors)) {
    .estimand_abort_rows(sprintf(
      "Recovered %d rows; the fit used %d.",
      nrow(data),
      length(fit$linear.predictors)
    ))
  }
  .estimand_check_rows(fit, data)
  data
}


.survreg_estimand_points <- function(
  fit,
  data,
  want_rmst,
  want_risk,
  tau,
  at_time
) {
  # The weights of the fit (NULL unweighted) weight the average of the
  # per-subject curves, as in the Cox engine.
  w <- data[[.ESTIMAND_W]]
  avg <- if (is.null(w)) mean else function(s) sum(w * s) / sum(w)
  # `data` holds the rows of `fit`, the fit of a replicate with its own
  # resample: whether predict() leaves the offset out is read there.
  add_offset <- .survreg_predict_drops_offset(fit, data)
  std_surv <- function(newdata) {
    lp <- .survreg_lp(fit, newdata, add_offset)
    function(tt) {
      vapply(
        tt,
        function(t1) {
          avg(
            1 -
              survival::psurvreg(
                t1,
                mean = lp,
                scale = fit$scale,
                distribution = fit$dist,
                parms = fit$parms
              )
          )
        },
        numeric(1)
      )
    }
  }
  curve_stats <- function(newdata) {
    S <- std_surv(newdata)
    c(
      rmst = if (want_rmst) {
        stats::integrate(S, 0, tau, rel.tol = 1e-8, subdivisions = 400L)$value
      } else {
        NA_real_
      },
      risk = if (want_risk) 1 - S(at_time) else NA_real_
    )
  }
  .estimand_points(fit, data, curve_stats)
}


# A weighted fit is refitted with the weight each resampled row carries
# (the .ESTIMAND_W column, read by model.frame() in `dboot`).
.survreg_refit_on <- function(fit, dboot) {
  if (is.null(dboot[[.ESTIMAND_W]])) {
    return(survival::survreg(
      stats::formula(fit),
      data = dboot,
      dist = fit$dist
    ))
  }
  f <- stats::formula(fit)
  eval(bquote(survival::survreg(
    f,
    data = dboot,
    dist = .(fit$dist),
    weights = .(as.name(.ESTIMAND_W))
  )))
}


# ---- flexsurvreg engine ----------------------------------------------------

# The survreg engine on the curves of a flexsurvreg or flexsurvspline fit:
# the parameters of the distribution for each subject, then the
# distribution function the fit holds. flexsurv::standsurv() gives the
# same estimates (test-survival_estimands_flexsurv.R) but takes no
# weights.
#
# The fit with what the engine reads of any fit: its formula (that of
# every covariate, ancillary ones included, in the environment it was
# written in), its terms and its number of rows.
.flexsurv_estimand_view <- function(fit) {
  tt <- attr(fit$data$m, "terms")
  f <- stats::formula(tt)
  environment(f) <- environment(fit$all.formulae[[fit$dlist$location]])
  fit$formula <- f
  fit$terms <- tt
  fit$n <- fit$N
  fit
}

.flexsurv_estimand_gates <- function(fit, model_id) {
  refuse <- function(what, why) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns are not available for a `flexsurvreg` fit with %s%s.",
          what,
          .estimand_model_suffix(model_id)
        ),
        "i" = why
      ),
      class = "spicy_invalid_input"
    )
  }
  if (!is.null(fit$call$bhazard)) {
    refuse(
      "background hazards (`bhazard`)",
      paste0(
        "The model is one of the excess hazard: its curves are of relative ",
        "survival, not of the survival of the subjects."
      )
    )
  }
  if (!is.null(fit$call$rtrunc)) {
    refuse(
      "right truncation (`rtrunc`)",
      paste0(
        "Subjects are in the data because their event was observed: the ",
        "curves would be averaged over them, not over the population at risk."
      )
    )
  }
  dist <- sub("\\.quiet$", "", fit$dlist$name)
  if (!dist %in% c("survspline", names(flexsurv::flexsurv.dists))) {
    refuse(
      "a user-defined distribution",
      "Fit one of the distributions of `flexsurvreg()`, or `flexsurvspline()`."
    )
  }
  if (identical(attr(fit$data$m[[1L]], "type"), "counting")) {
    .estimand_abort_start_stop(model_id)
  }
  # The bootstrap refits the call: checked once on the rows of the fit.
  data <- .flexsurv_estimand_data(fit)
  again <- tryCatch(
    suppressWarnings(.flexsurv_refit_on(fit, data)),
    error = function(e) e
  )
  why <- if (inherits(again, "error")) {
    conditionMessage(again)
  } else if (abs(again$loglik - fit$loglik) > 1e-6 * max(1, abs(fit$loglik))) {
    "The model refitted on the same rows has another log-likelihood."
  }
  if (!is.null(why)) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns need to refit the `flexsurvreg` model, which its call does not allow here%s.",
          .estimand_model_suffix(model_id)
        ),
        "x" = why,
        "i" = paste0(
          "Fit the model with the values of its arguments in the call, not ",
          "variables of a function."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  invisible(NULL)
}

.flexsurv_estimand_data <- function(fit) {
  data <- .coxph_estimand_data(fit)
  mf <- fit$data$m
  changed <- .cluster_rows_mismatch(mf, data)
  if (!is.null(changed)) {
    .estimand_abort_rows(sprintf(
      "`%s` is not the one the model was fitted on.",
      changed
    ))
  }
  # flexsurvreg() drops the levels no row of the fit has.
  for (v in intersect(names(data), names(mf))) {
    if (is.factor(data[[v]])) {
      data[[v]] <- droplevels(data[[v]])
    }
  }
  data
}

# The parameters of the distribution for each row of `newdata`, on their
# natural scale: a list, by the names of the distribution's parameters.
.flexsurv_row_pars <- function(fit, newdata) {
  mf <- fit$data$m
  nd <- stats::model.frame(
    stats::delete.response(fit$terms),
    newdata,
    na.action = stats::na.pass,
    xlev = stats::.getXlevels(fit$terms, mf)
  )
  pars <- fit$dlist$pars
  est <- fit$res.t[, "est"]
  out <- lapply(seq_along(pars), function(i) {
    p <- pars[i]
    eta <- rep(est[[i]], nrow(newdata))
    j <- fit$mx[[p]]
    if (length(j) > 0L) {
      X <- stats::model.matrix(
        stats::delete.response(stats::terms(fit$all.formulae[[p]])),
        nd,
        contrasts.arg = attr(fit$data$mml[[p]], "contrasts")
      )
      eta <- eta + drop(X[, -1L, drop = FALSE] %*% est[length(pars) + j])
    }
    fit$dlist$inv.transforms[[i]](eta)
  })
  stats::setNames(out, pars)
}

.flexsurv_estimand_points <- function(
  fit,
  data,
  want_rmst,
  want_risk,
  tau,
  at_time
) {
  w <- data[[.ESTIMAND_W]] %||% rep(1, nrow(data))
  curve_stats <- function(newdata) {
    pars <- .flexsurv_row_pars(fit, newdata)
    S <- function(tt) {
      p <- do.call(
        fit$dfns$p,
        c(
          list(rep(tt, each = length(w))),
          lapply(pars, rep, times = length(tt)),
          fit$aux
        )
      )
      1 - colSums(matrix(p, nrow = length(w)) * w) / sum(w)
    }
    c(
      rmst = if (want_rmst) {
        stats::integrate(S, 0, tau, rel.tol = 1e-8, subdivisions = 400L)$value
      } else {
        NA_real_
      },
      risk = if (want_risk) 1 - S(at_time) else NA_real_
    )
  }
  .estimand_points(fit, data, curve_stats)
}

# The call of the fit on the rows `dboot`, without its hessian. The
# formulas and the distribution are those the fit holds; the other
# arguments are read where the formula was written.
.flexsurv_refit_on <- function(fit, dboot) {
  env <- new.env(parent = environment(stats::formula(fit)))
  env$.spicy_boot_data. <- dboot
  spline <- identical(fit$dlist$name, "survspline")
  cl <- fit$call
  cl[[1L]] <- if (spline) {
    quote(flexsurv::flexsurvspline)
  } else {
    quote(flexsurv::flexsurvreg)
  }
  loc <- fit$dlist$location
  f <- fit$all.formulae[[loc]]
  environment(f) <- env
  cl$formula <- f
  cl$anc <- NULL
  anc <- fit$all.formulae[setdiff(names(fit$all.formulae), loc)]
  if (length(anc) > 0L) {
    cl$anc <- anc
  }
  if (!spline) {
    cl$dist <- sub("\\.quiet$", "", fit$dlist$name)
  }
  cl$data <- quote(.spicy_boot_data.)
  cl$subset <- NULL
  cl$na.action <- NULL
  cl$weights <- if (!is.null(dboot[[.ESTIMAND_W]])) as.name(.ESTIMAND_W)
  # An argument of flexsurvreg() in recent versions.
  if ("hessian" %in% names(formals(flexsurv::flexsurvreg))) {
    cl$hessian <- FALSE
  }
  eval(cl, env)
}

.flexsurv_estimand_rows <- function(
  fit,
  model_id,
  show_columns,
  tau,
  at_time,
  ci_level,
  boot_n
) {
  if (!any(.ESTIMAND_TOKENS %in% show_columns)) {
    return(NULL)
  }
  .survival_estimand_rows(
    .flexsurv_estimand_view(fit),
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n,
    gates_fn = .flexsurv_estimand_gates,
    data_fn = .flexsurv_estimand_data,
    points_fn = function(fit, ...) {
      .flexsurv_estimand_points(.flexsurv_estimand_view(fit), ...)
    },
    refit_fn = .flexsurv_refit_on
  )
}


# Variables absorbed by strata() terms (empty for unstratified fits).
.coxph_strata_vars <- function(fit) {
  sp <- survival::untangle.specials(stats::terms(fit), "strata")
  if (length(sp$vars) == 0L) {
    return(character(0))
  }
  all.vars(stats::reformulate(sp$vars))
}


# Counterfactual level assignment that preserves the factor structure.
.replace_level <- function(col, level) {
  if (is.factor(col)) {
    factor(rep(level, length(col)), levels = levels(col), exclude = NULL)
  } else {
    rep(level, length(col))
  }
}


# Refit the Cox model on a bootstrap resample so that DOWNSTREAM
# lookups still work: survival::basehaz() re-evaluates the fit's
# `call$data` in the formula environment, so the resampled data must
# live in an environment attached to the formula -- a plain
# `coxph(f, data = data[idx, ])` leaves every replicate's basehaz()
# unable to find `data` / `idx` and fails silently.
#
# `wboot` takes the same route, and it has to: replacing the formula's
# environment is the whole mechanism here, so EVERYTHING the call
# refers to must live in the replacement. coxph() resolves `weights`
# through model.frame(), which evaluates the extra arguments in
# `environment(formula)` -- a weights vector left in the caller's frame
# is simply not there, and the replicate dies at the FIT step with
# "object '<name>' not found" (measured), before any baseline is
# computed. Two slots in the one environment, or neither: passing NULL
# reproduces the unweighted call exactly, down to the call object the
# fit records.
.coxph_refit_on <- function(f, dboot, wboot = NULL, ties = NULL) {
  env <- new.env(parent = environment(f) %||% baseenv())
  env$.spicy_boot_data. <- dboot
  f2 <- f
  environment(f2) <- env
  cl <- substitute(survival::coxph(FF, data = .spicy_boot_data.), list(FF = f2))
  if (!is.null(wboot)) {
    env$.spicy_boot_w. <- wboot
    cl$weights <- quote(.spicy_boot_w.)
  }
  if (!is.null(ties)) {
    cl$ties <- ties
  }
  eval(cl, env)
}


# ---- Bootstrap inference ---------------------------------------------------

# What a bootstrap replicate draws, in this order:
#   * clusters, when the inference of the table is grouped: the `cluster`
#     of a robust `vcov`, or the clusters of the fit's own robust variance
#     (`cluster = `, a cluster() term, a coxph `id`), read as its label
#     reads them (.survival_own_cluster_expr()). A cluster comes with all
#     its rows, each with its weight;
#   * subjects, under integer weights and the model variance: coxph() and
#     survreg() read such weights as frequencies (the variance of the
#     replicated rows), and the bootstrap draws the subjects the rows
#     stand for;
#   * rows otherwise, each with its weight held fixed (`robust = TRUE`
#     without clusters, non-integer weights).
# Returns the mode and, for clusters, the rows of each cluster.
.estimand_boot_mode <- function(fit, data, vcov, cluster) {
  cl <- .estimand_cluster(fit, data, vcov, cluster)
  if (!is.null(cl)) {
    return(list(
      mode = "clusters",
      groups = unname(split(
        seq_len(nrow(data)),
        factor(cl, levels = unique(cl))
      ))
    ))
  }
  if (.estimand_frequency_weights(fit, data, vcov)) {
    return(list(mode = "subjects"))
  }
  list(mode = "rows")
}

.estimand_frequency_weights <- function(fit, data, vcov) {
  w <- data[[.ESTIMAND_W]]
  !is.null(w) &&
    is.null(fit$naive.var) &&
    .is_model_vcov(vcov) &&
    all(w == round(w)) &&
    sum(w) > 0
}

# The clusters of the rows of `data` (the fit's rows), NULL when the
# inference is not grouped. The table's `cluster` arrives aligned with
# those rows (resolve_cluster()).
.estimand_cluster <- function(fit, data, vcov, cluster) {
  if (!is.null(cluster) && !.is_model_vcov(vcov)) {
    if (is.atomic(cluster) && length(cluster) == nrow(data)) {
      return(cluster)
    }
    spicy_abort(
      paste0(
        "RMST / risk-difference columns need one cluster per row of the ",
        "fit to resample its clusters."
      ),
      class = "spicy_invalid_input"
    )
  }
  if (is.null(fit$naive.var)) {
    return(NULL)
  }
  expr <- .survival_own_cluster_expr(fit)
  if (is.null(expr)) {
    return(NULL)
  }
  cl <- tryCatch(
    eval(expr, data, environment(stats::formula(fit))),
    error = function(e) NULL
  )
  if (!is.atomic(cl) || length(cl) != nrow(data)) {
    why <- if (is.atomic(cl) && !is.null(cl)) {
      sprintf(
        "has %d values for the %d rows of the fit",
        length(cl),
        nrow(data)
      )
    } else {
      "could not be read in its data"
    }
    spicy_abort(
      sprintf(
        paste0(
          "RMST / risk-difference columns resample the clusters of the ",
          "fit, and `%s` %s."
        ),
        deparse1(expr),
        why
      ),
      class = "spicy_invalid_input"
    )
  }
  cl
}

# One replicate by clusters: as many clusters as there are, drawn with
# replacement, each with all its rows. sample.int(G, G) draws as the row
# bootstrap draws sample.int(n, n): with one row per cluster the two are
# the same replicate.
.estimand_draw_clusters <- function(data, groups) {
  g <- sample.int(length(groups), length(groups), replace = TRUE)
  data[unlist(groups[g], use.names = FALSE), , drop = FALSE]
}

# One replicate under frequency weights: the counts of the rows drawn from
# a multinomial of size sum(w) and probabilities w / sum(w), the bootstrap
# of the replicated rows without replicating them. A row drawn k times
# enters with weight k; a row not drawn leaves the replicate.
.estimand_draw_subjects <- function(data) {
  w <- data[[.ESTIMAND_W]]
  cnt <- as.vector(stats::rmultinom(1L, size = sum(w), prob = w))
  out <- data[cnt > 0L, , drop = FALSE]
  out[[.ESTIMAND_W]] <- as.numeric(cnt[cnt > 0L])
  out
}

.coxph_estimand_rows <- function(
  fit,
  model_id,
  outcome,
  show_columns,
  tau = NULL,
  at_time = NULL,
  ci_level = 0.95,
  boot_n = 1000L,
  vcov = "model",
  cluster = NULL
) {
  .survival_estimand_rows(
    fit,
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n,
    vcov = vcov,
    cluster = cluster,
    gates_fn = .coxph_estimand_gates,
    data_fn = .coxph_estimand_data,
    points_fn = .coxph_estimand_points,
    # Each row of the replicate carries its weight, and the refit keeps the ties
    # method of the fit (a Breslow fit is not bootstrapped under Efron).
    refit_fn = function(fit, dboot) {
      .coxph_refit_on(
        stats::formula(fit),
        dboot,
        dboot[[.ESTIMAND_W]],
        ties = fit$method
      )
    }
  )
}


# ---- rms::cph --------------------------------------------------------------

# A cph fit as the coxph() of its own call, for the engine above: rms's
# model.frame() and predict() do not serve new data here. `strat()` is
# written `strata()`, each rcs() takes the knots of the fit (placed again
# on the rows of a replicate or of a counterfactual, they would give
# another basis), and the coefficients are those of the cph: cph() stops
# at `eps = 1e-4`, short of coxph(). The twin has to give the
# log-likelihood of the fit back, or the data have changed.
.cph_estimand_twin <- function(fit, model_id) {
  if (.rms_has_own_vcov(fit)) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns are not available for a `cph` fit with the variance of `robcov()`, `bootcov()` or `cluster()`%s.",
          .estimand_model_suffix(model_id)
        ),
        "x" = paste0(
          "Their standard errors come from a bootstrap of the rows, which ",
          "would not follow that variance."
        ),
        "i" = paste0(
          "Give the fit without it. For clusters, set `vcov = \"CR0\"` and ",
          "`cluster`: the bootstrap then draws them."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (.cph_strat_left_out(fit)) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns need the strata of the formula in the fit%s.",
          .estimand_model_suffix(model_id)
        ),
        "x" = paste0(
          "`cph()` left `rms::strat()` out of the fit: the model is not ",
          "stratified."
        ),
        "i" = .CPH_STRAT_HINT
      ),
      class = "spicy_invalid_input"
    )
  }
  if (sum(fit$Design$assume == "strata") > 1L) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns need a single `strat()` term%s.",
          .estimand_model_suffix(model_id)
        ),
        "i" = "Write `strat(interaction(a, b))` for two variables, and refit."
      ),
      class = "spicy_invalid_input"
    )
  }
  f <- stats::formula(fit)
  env <- new.env(parent = environment(f) %||% globalenv())
  env$strata <- survival::strata
  rewrite <- function(e) {
    if (!is.call(e)) {
      return(e)
    }
    e <- .rms_knots_call(e, fit$Design$parms)
    if (deparse1(e[[1L]]) %in% c("strat", "rms::strat")) {
      e[[1L]] <- quote(strata)
    }
    for (i in seq_along(e)[-1L]) {
      if (is.call(e[[i]])) e[[i]] <- rewrite(e[[i]])
    }
    e
  }
  f[[3L]] <- rewrite(f[[3L]])
  environment(f) <- env
  cl <- as.list(fit$call)
  cl <- as.call(c(
    quote(survival::coxph),
    list(formula = f),
    cl[intersect(names(cl), c("data", "weights", "subset"))],
    list(
      na.action = quote(stats::na.omit),
      ties = fit$method,
      init = unname(stats::coef(fit)),
      control = quote(survival::coxph.control(iter.max = 0))
    )
  ))
  # The coefficients go by the coding of the fit, not by today's option.
  coding <- attr(.rms_contrast_specs(fit), "option") %||% "contr.treatment"
  old <- options(contrasts = c(coding, getOption("contrasts")[[2L]]))
  twin <- tryCatch(
    suppressWarnings(eval(cl, env)),
    error = function(e) .estimand_abort_frame(fit, e),
    finally = options(old)
  )
  twin <- .keep_fit_contrasts(twin)
  ll <- fit$loglik[length(fit$loglik)]
  gap <- abs(twin$loglik[length(twin$loglik)] - ll)
  if (!isTRUE(gap <= 1e-8 * max(1, abs(ll)))) {
    .estimand_abort_rows(paste0(
      "The Cox model of the recovered rows does not have the ",
      "log-likelihood of the fit."
    ))
  }
  twin
}

.cph_estimand_rows <- function(fit, model_id, outcome, show_columns, ...) {
  if (!any(.ESTIMAND_TOKENS %in% show_columns)) {
    return(NULL)
  }
  .coxph_estimand_rows(
    .cph_estimand_twin(fit, model_id),
    model_id,
    outcome,
    show_columns,
    ...
  )
}


.survreg_estimand_rows <- function(
  fit,
  model_id,
  outcome,
  show_columns,
  tau = NULL,
  at_time = NULL,
  ci_level = 0.95,
  boot_n = 1000L,
  vcov = "model",
  cluster = NULL
) {
  .survival_estimand_rows(
    fit,
    model_id,
    show_columns,
    tau,
    at_time,
    ci_level,
    boot_n,
    vcov = vcov,
    cluster = cluster,
    gates_fn = .survreg_estimand_gates,
    data_fn = .survreg_estimand_data,
    points_fn = .survreg_estimand_points,
    refit_fn = .survreg_refit_on
  )
}


# Engine-agnostic bootstrap harness shared by the coxph and survreg
# estimand paths: gates, data recovery, point estimates, and the
# resample-refit-recompute loop are identical; only the four hooks
# differ per class.
#
# `df` are the degrees of freedom of the estimand rows' own test. The
# default Inf is the normal-approximation layering the iid bootstrap
# uses: `qt(p, Inf)` and `pt(q, Inf)` are `qnorm(p)` and `pnorm(q)` to
# the last bit, so the parameterization costs nothing at the default
# (pinned by a witness, since it is arithmetic and not an API promise).
# A finite value gives a Wald-t instead, and the rows say so through
# `test_type`.
#
# `replicates_fn` gives the replicate weights of a sampling design
# (.svycoxph_replicates()): each replicate is then the rows of the fit
# under one column of weights, and the variance is that of the design.
.survival_estimand_rows <- function(
  fit,
  model_id,
  show_columns,
  tau = NULL,
  at_time = NULL,
  ci_level = 0.95,
  boot_n = 1000L,
  df = Inf,
  vcov = "model",
  cluster = NULL,
  gates_fn,
  data_fn,
  points_fn,
  refit_fn,
  replicates_fn = NULL
) {
  want_rmst <- any(
    c("rmst", "rmst_se", "rmst_ci", "rmst_p") %in%
      show_columns
  )
  want_risk <- any(
    c("risk_diff", "risk_diff_se", "risk_diff_ci", "risk_diff_p") %in%
      show_columns
  )
  if (!want_rmst && !want_risk) {
    return(NULL)
  }
  # The terms that read the other rows (`age - mean(age)`) are held at what
  # the fit read, and those of a replicate at what its own fit read.
  frozen <- .freeze_terms(fit)
  fit <- frozen$fit
  gates_fn(fit, model_id)
  # A coefficient the fit could not estimate is read as 0 by predict():
  # the contrast would be a phantom, and every replicate is refused below.
  cf <- stats::coef(fit)
  if (anyNA(cf)) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns need every coefficient of the fit estimated%s.",
          .estimand_model_suffix(model_id)
        ),
        "x" = sprintf(
          "Not estimated: %s.",
          paste0("`", names(cf)[is.na(cf)], "`", collapse = ", ")
        ),
        "i" = paste0(
          "An aliased column or a factor level without observations; ",
          "drop it from the model and refit."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  data <- data_fn(fit)
  # Each factor with the reference of its coefficients as first level, which
  # the replicates, refitted without the contrasts of the fit, keep. A term
  # that names the levels of a number, `factor(k, 1:2, c("a", "b"))`, does not
  # find it in them.
  own <- .terms_on_own_levels(fit, data)
  for (term in names(own)) {
    moved <- replace(data, own[[term]]$variable, own[[term]]["values"])
    now <- lapply(list(data, moved), .term_values, term = term, fit = fit)
    if (identical(as.character(now[[1L]]), as.character(now[[2L]]))) {
      data <- moved
    }
  }

  # tau = "minmax": the smallest, across the levels of every factor
  # predictor, of that level's largest observed time -- so the RMST
  # integral never extrapolates beyond a compared group's follow-up.
  # No factor predictor: the largest observed time.
  tau_resolved <- tau
  if (want_rmst && identical(tau, "minmax")) {
    mf <- stats::model.frame(fit)
    y <- stats::model.response(mf)
    obs_time <- as.numeric(y[.estimand_used_rows(fit, mf), 1L])
    level_max <- unlist(lapply(
      .estimand_vars(fit, data)$vars,
      function(spec) {
        if (!is.null(spec$levels)) {
          tapply(obs_time, match(data[[spec$var]], spec$values), max)
        }
      }
    ))
    tau_resolved <- if (length(level_max)) {
      min(level_max)
    } else {
      max(obs_time)
    }
  }

  pts <- points_fn(fit, data, want_rmst, want_risk, tau_resolved, at_time)
  skipped_terms <- attr(pts, "skipped_terms") %||% character(0)
  if (is.null(pts) || nrow(pts) == 0L) {
    # Supported class, but no predictor has a contrast. Return a marker
    # (not bare NULL) so the orchestrator's availability gate can tell this
    # apart from an unsupported class; .estimand_points() already warned.
    if (length(skipped_terms) > 0L) {
      return(list(
        rows = NULL,
        tau = NULL,
        at_time = NULL,
        boot_n = boot_n,
        boot_valid = 0L,
        stratified = FALSE,
        skipped_terms = skipped_terms
      ))
    }
    return(NULL)
  }

  # Bootstrap: resample, refit, recompute every contrast. A replicate
  # draws clusters, subjects or rows (.estimand_boot_mode()).
  n <- nrow(data)
  reps_design <- if (is.null(replicates_fn)) NULL else replicates_fn()
  if (is.null(reps_design)) {
    bm <- .estimand_boot_mode(fit, data, vcov, cluster)
  } else {
    bm <- list(mode = "design")
    boot_n <- ncol(reps_design$weights)
  }
  boot_est <- array(
    NA_real_,
    dim = c(boot_n, nrow(pts), 2L),
    dimnames = list(NULL, pts$term, c("rmst", "risk"))
  )
  for (b in seq_len(boot_n)) {
    dboot <- if (identical(bm$mode, "design")) {
      wb <- reps_design$weights[, b]
      d <- data
      d[[.ESTIMAND_W]] <- wb
      d[wb > 0, , drop = FALSE]
    } else if (identical(bm$mode, "clusters")) {
      .estimand_draw_clusters(data, bm$groups)
    } else if (identical(bm$mode, "subjects")) {
      .estimand_draw_subjects(data)
    } else {
      data[sample.int(n, n, replace = TRUE), , drop = FALSE]
    }
    rep_fit <- tryCatch(
      suppressWarnings(
        refit_fn(fit, dboot)
      ),
      error = function(e) NULL
    )
    # A replicate whose design lost a level (or is otherwise singular)
    # carries NA coefficients that predict() would silently treat as
    # zero -- a phantom null contrast. Count it as failed instead.
    if (is.null(rep_fit) || anyNA(stats::coef(rep_fit))) {
      next
    }
    rep_pts <- tryCatch(
      suppressWarnings(points_fn(
        if (length(frozen$found) > 0L) {
          .freeze_terms(rep_fit, dboot)$fit
        } else {
          rep_fit
        },
        dboot,
        want_rmst,
        want_risk,
        tau_resolved,
        at_time
      )),
      error = function(e) NULL
    )
    if (is.null(rep_pts)) {
      next
    }
    # A replicate that lost the reference level of a character or a
    # `factor(x)` contrasts its levels against another one: not matched.
    m <- match(
      paste(pts$term, pts$ref_level, sep = "\r"),
      paste(rep_pts$term, rep_pts$ref_level, sep = "\r")
    )
    boot_est[b, , "rmst"] <- rep_pts$rmst[m]
    boot_est[b, , "risk"] <- rep_pts$risk[m]
  }

  # Spelling follows the AME precedent (regression_ame.R): the same two
  # calls, so the two families' intervals cannot drift apart.
  crit <- stats::qt(1 - (1 - ci_level) / 2, df = df)
  test_type <- if (is.finite(df)) "t" else "z"
  build <- function(estimand_key, estimate_type) {
    est <- pts[[estimand_key]]
    reps <- matrix(boot_est[,, estimand_key], nrow = boot_n)
    n_valid <- apply(reps, 2L, function(x) sum(is.finite(x)))
    se <- if (is.null(reps_design)) {
      apply(reps, 2L, stats::sd, na.rm = TRUE)
    } else {
      .estimand_design_se(reps, reps_design, est, model_id)
    }
    if (any(n_valid < boot_n * 0.5)) {
      spicy_abort(
        sprintf(
          "More than half of the %d bootstrap replicates failed for the %s column.",
          boot_n,
          estimate_type
        ),
        class = "spicy_resampling_failed"
      )
    }
    stat <- est / se
    rows <- data.frame(
      term = pts$term,
      parent_var = pts$parent_var,
      label = pts$label,
      factor_level_pos = pts$factor_level_pos,
      is_ref = FALSE,
      estimate_type = estimate_type,
      estimate = est,
      std_error = unname(se),
      df = df,
      statistic = unname(stat),
      p_value = 2 *
        stats::pt(abs(unname(stat)), df = df, lower.tail = FALSE),
      ci_lower = est - crit * unname(se),
      ci_upper = est + crit * unname(se),
      test_type = test_type,
      stringsAsFactors = FALSE
    )
    # The level each factor is contrasted against has its own row for each
    # estimand, as for the AME: the B rows have none for a covariate of an
    # ancillary parameter, nor for a factor without treatment coding.
    refs <- which(pts$factor_level_pos == 2L)
    if (length(refs) == 0L) {
      return(rows)
    }
    ref_rows <- rows[rep(NA_integer_, length(refs)), , drop = FALSE]
    ref_rows$parent_var <- pts$parent_var[refs]
    ref_rows$label <- pts$ref_level[refs]
    ref_rows$term <- paste0(ref_rows$parent_var, ref_rows$label)
    ref_rows$factor_level_pos <- 1L
    ref_rows$is_ref <- TRUE
    ref_rows$estimate_type <- estimate_type
    rbind(rows, ref_rows)
  }

  out <- list()
  if (want_rmst) {
    out$rmst <- build("rmst", "rmst")
  }
  if (want_risk) {
    out$risk <- build("risk", "risk_diff")
  }
  keys <- c(if (want_rmst) "rmst", if (want_risk) "risk")
  boot_valid <- min(vapply(
    keys,
    function(k) {
      min(colSums(is.finite(matrix(boot_est[,, k], nrow = boot_n))))
    },
    numeric(1)
  ))
  list(
    rows = do.call(rbind, out),
    tau = if (want_rmst) tau_resolved else NULL,
    at_time = if (want_risk) at_time else NULL,
    boot_n = boot_n,
    boot_valid = as.integer(boot_valid),
    stratified = !is.null(attr(fit$terms, "specials")$strata),
    skipped_terms = skipped_terms,
    replicate_type = if (!is.null(reps_design)) reps_design$type %||% ""
  )
}

# The standard errors of the estimates `est` from their values `reps` under
# the replicate weights of a design, one row per replicate. A bootstrap
# loses a replicate that could not be estimated; a jackknife or a balanced
# scheme would lose the share of the variance that replicate carries.
.estimand_design_se <- function(reps, design, est, model_id) {
  ok <- stats::complete.cases(reps)
  if (!all(ok) && !design$bootstrap) {
    spicy_abort(
      c(
        sprintf(
          "RMST / risk-difference columns need the Cox model estimated under every replicate weight of the design%s.",
          .estimand_model_suffix(model_id)
        ),
        "x" = sprintf("%d of %d replicates failed.", sum(!ok), length(ok)),
        "i" = paste0(
          "A level observed in one primary sampling unit only has no ",
          "estimate without it: merge it with another level and refit."
        )
      ),
      class = "spicy_resampling_failed"
    )
  }
  if (!any(ok)) {
    return(rep(NA_real_, ncol(reps)))
  }
  v <- survey::svrVar(
    reps[ok, , drop = FALSE],
    scale = design$scale * length(ok) / sum(ok),
    rscales = design$rscales[ok],
    mse = design$mse,
    coef = est
  )
  sqrt(diag(as.matrix(v)))
}


# ---- Horizon rendering -----------------------------------------------------

# Internal: the estimand horizon (`tau`, `at_time`) as it is written into
# a column header, a column NAME and the footer note.
#
# The name, "dRMST (365.5)", is verbatim the column name of
# `as.data.frame()`, of `output = "data.frame"`, of the structured
# `body`, and the key of `col_meta`. That makes it a frozen key, and the
# package's rule for those is `.ci_pct_str()`'s: a user's
# `options(OutDec)` must never leak into a programmatic name, and neither
# must the table's `decimal_mark` -- the same call would otherwise return
# a data frame whose columns are named differently depending on a
# typographic argument. The name pass of build_column_spec() calls this
# with the point. The header a reader sees takes the mark of the table
# ("dRMST (365,5)"), like `.ci_pct_display()` (decision 15 of
# 2026-12-18).
#
# `format(decimal.mark = ".")` rather than `formatC()`: it is
# byte-identical to the bare `format()` it replaces on every value
# (`formatC(format = "fg")` would re-round 730.25 to "730.2" and expand
# 1e+05), so nothing but the OutDec leak changes.
#
# The footer note below quotes the same number, written with the mark of
# the table (`decimal_mark`): the note is prose, not a key.
.estimand_horizon_str <- function(x, decimal_mark = ".") {
  out <- format(x, decimal.mark = ".")
  if (!identical(decimal_mark, ".")) {
    out <- chartr(".", decimal_mark, out)
  }
  out
}


# ---- Footer ----------------------------------------------------------------

# Table note for the estimand columns, read from
# extras$survival_estimands (set by the coxph frame builder).
#
# The sentences come from the display-string registry (R/i18n.R): a
# table footnote is a string a reader of the table sees, which is what
# the registry is for, and the estimand column HEADERS are keyed there
# already. The method clause is two whole templates rather than one
# template with a "(within-stratum baselines)" hole, because a hole is
# for data and that parenthesis is words.
build_survival_estimand_footer_block_from_frames <- function(
  frames,
  column_labels = NULL,
  decimal_mark = "."
) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  # A column `column_labels` renamed is defined under the header it shows:
  # the sentence opens on the user's label instead of "dRMST" or "dRisk".
  lead <- function(txt, tk, key) {
    abbr <- spicy_str(key)
    if (tk %in% names(column_labels) && startsWith(txt, abbr)) {
      paste0(column_labels[[tk]], substring(txt, nchar(abbr) + 1L))
    } else {
      txt
    }
  }
  notes <- vapply(
    frames,
    function(f) {
      es <- f$info$extras$survival_estimands
      if (is.null(es)) {
        return(NA_character_)
      }
      parts <- character(0)
      if (!is.null(es$tau)) {
        parts <- c(
          parts,
          lead(
            spicy_fmt(
              "note_estimand_rmst",
              .estimand_horizon_str(es$tau, decimal_mark)
            ),
            "rmst",
            "header_rmst_no_horizon"
          )
        )
      }
      if (!is.null(es$at_time)) {
        parts <- c(
          parts,
          lead(
            spicy_fmt(
              "note_estimand_risk_diff",
              .estimand_horizon_str(es$at_time, decimal_mark)
            ),
            "risk_diff",
            "header_risk_diff_no_horizon"
          )
        )
      }
      skipped_note <- if (length(es$skipped_terms %||% character(0)) > 0L) {
        spicy_fmt(
          "note_estimand_skipped_terms",
          paste(es$skipped_terms, collapse = ", ")
        )
      } else {
        ""
      }
      if (length(parts) == 0L) {
        return(
          if (nzchar(skipped_note)) trimws(skipped_note) else NA_character_
        )
      }
      replicates <- if (es$boot_valid < es$boot_n) {
        .fmt_range(es$boot_valid, es$boot_n)
      } else {
        format(es$boot_n)
      }
      paste0(
        paste(parts, collapse = spicy_str("note_estimand_sep")),
        if (is.null(es$replicate_type)) {
          spicy_fmt(
            if (isTRUE(es$stratified)) {
              "note_estimand_method_stratified"
            } else {
              "note_estimand_method"
            },
            replicates
          )
        } else {
          # The scheme as the note on the standard errors writes it.
          spicy_fmt(
            if (isTRUE(es$stratified)) {
              "note_estimand_method_design_stratified"
            } else {
              "note_estimand_method_design"
            },
            paste(
              c(intersect(es$replicate_type, .SVYREP_TYPES), replicates),
              collapse = ", "
            )
          )
        },
        if (
          .ame_beside_transform(f$coefs, attr(f, "fit"), .CONTRAST_TYPES[-1L])
        ) {
          spicy_str("note_estimand_transform")
        },
        skipped_note
      )
    },
    character(1)
  )
  if (all(is.na(notes))) {
    return(NULL)
  }
  affected <- which(!is.na(notes))
  if (length(unique(notes[affected])) == 1L) {
    return(notes[affected][1L])
  }
  paste(
    vapply(
      affected,
      function(k) {
        # nocov start
        .model_line(frames, k, notes[k])
      },
      character(1)
    ),
    collapse = "\n"
  ) # nocov end
}
