# ---------------------------------------------------------------------------
# as_regression_frame() method for plm::plm() fits: the linear panel models
# pooling, within (individual, time or two-way fixed effects), random
# (Swamy-Arora, Amemiya, Wallace-Hussain or Nerlove variance components),
# first differences and between, with or without instruments given in a
# two-part formula. The decisions are in dev/decisions/2026-12-17-plm.md.
#
# Key facts (plm 2.6-7):
#   * summary(fit)$coefficients reports t on df.residual() for the least-
#     squares models and z for a random-effects model and for every
#     instrumented one. The column name is read, never assumed: plm changed
#     the random-effects statistic from t to z once.
#   * model.frame(fit) holds the rows plm used, sorted by individual then
#     period, with the index in its "index" attribute; model.matrix(fit)
#     and residuals(fit) hold the transformed design (demeaned,
#     quasi-demeaned, differenced row-wise within an individual, or one row
#     per group for a between model).
#   * A regressor the transformation removes (constant within an
#     individual for a within or first-difference model, constant within a
#     period for time effects) is dropped from coef() without a word.
#   * sandwich::vcovHC() on a plm dispatches to plm's own vcovHC(), the
#     Arellano variance clustered by individual, whatever HC type is
#     asked: spicy always computes its matrix itself and hands it to
#     marginaleffects.
# ---------------------------------------------------------------------------

.check_plm_available <- function() {
  .spicy_require("plm", "A plm fit")
}

.plm_model <- function(fit) as.character(fit$args$model %||% "within")
.plm_effect <- function(fit) as.character(fit$args$effect %||% "individual")

# TRUE for a fit with instruments: a two-part right-hand side
# (`y ~ x | z`). length() of a Formula gives the number of parts on each
# side.
.plm_is_iv <- function(fit) {
  len <- tryCatch(length(stats::formula(fit)), error = function(e) c(1L, 1L))
  length(len) >= 2L && isTRUE(len[[2L]] >= 2L)
}

# The variance-components method of a random-effects fit (NULL means
# plm's default, Swamy-Arora).
.plm_random_method <- function(fit) {
  as.character(fit$args$random.method %||% "swar")
}

.PLM_RE_METHODS <- c(
  swar = "Swamy-Arora",
  amemiya = "Amemiya",
  walhus = "Wallace-Hussain",
  nerlove = "Nerlove"
)

# The index of the rows the fit used: a data frame of two factors
# (individual, period), named as the data name them. An index may have a
# third variable, the group of the individuals: only a nested model makes an
# effect of it, and the table refuses those (.plm_scope_refusal()). It is
# given with `group`.
.plm_index <- function(fit, group = FALSE) {
  idx <- attr(stats::model.frame(fit), "index")
  if (group) idx else idx[1:2]
}

# The data the fit was called on, or those attached to it by
# marginaleffects::set_modeldata(); NULL when they cannot be found (a fit made
# inside a function whose data no longer exists). The columns of a
# `pdata.frame` lose the class and the index plm gives them ("pseries"),
# which predict() and marginaleffects do not read; its index is among them,
# with `drop.index = TRUE` too.
.plm_data <- function(fit) {
  env <- environment(stats::formula(fit)) %||% globalenv()
  d <- attr(fit, "marginaleffects_modeldata") %||%
    tryCatch(eval(fit$call$data, env), error = function(e) NULL)
  if (inherits(d, "pdata.frame")) {
    index <- as.list(attr(d, "index"))
    d <- as.data.frame(d, keep.attributes = FALSE)
    left <- setdiff(names(index), names(d))
    d[left] <- index[left]
  }
  if (is.data.frame(d)) as.data.frame(d)
}


# ---- Scope ----------------------------------------------------------------

# The plm fits outside the first version, each refused by name. Called
# by table_regression() before any argument is resolved
# (.refuse_out_of_scope_model()) and by the frame method.
.plm_scope_refusal <- function(fit) {
  stop_scope <- function(head, ...) {
    spicy_abort(c(head, ...), class = "spicy_unsupported")
  }
  head_fn <- tryCatch(
    deparse1(fit$call[[1L]]),
    error = function(e) ""
  )
  if (
    inherits(fit, "pht") ||
      identical(.plm_model(fit), "ht") ||
      identical(fit$args$random.method, "ht")
  ) {
    stop_scope(
      paste0(
        "Hausman-Taylor models (`plm::pht()`, `model = \"ht\"` or ",
        "`random.method = \"ht\"`) are not supported by `table_regression()`."
      ),
      "i" = paste0(
        "Their instruments split the regressors into time-varying and ",
        "time-invariant groups, which the table cannot disclose yet."
      )
    )
  }
  if (grepl("pldv$", head_fn) || is.null(fit$aliased)) {
    stop_scope(
      paste0(
        "Censored and truncated panel models (`plm::pldv()`) are not ",
        "supported by `table_regression()`."
      ),
      "i" = paste0(
        "They are not the linear panel model the `plm` table describes, ",
        "although they carry its class."
      )
    )
  }
  if (identical(.plm_effect(fit), "nested")) {
    stop_scope(
      "Nested effects (`effect = \"nested\"`) are not supported by `table_regression()`.",
      "i" = paste0(
        "Fit the model with `lme4::lmer(y ~ x + (1 | group/id))`, which ",
        "the table supports."
      )
    )
  }
  len <- tryCatch(length(stats::formula(fit)), error = function(e) c(1L, 1L))
  inst <- fit$args$inst.method %||% "bvk"
  if (
    isTRUE(len[[length(len)]] > 2L) ||
      (.plm_is_iv(fit) && !inst %in% c("bvk", "baltagi"))
  ) {
    stop_scope(
      "This instrument specification is not supported by `table_regression()`.",
      "i" = paste0(
        "The table takes instruments given in a two-part formula ",
        "(`y ~ x | z`), with `inst.method = \"bvk\"` (the default) or ",
        "`\"baltagi\"` for a random-effects model."
      )
    )
  }
  if (identical(.plm_model(fit), "random")) {
    rm <- .plm_random_method(fit)
    # nocov start -- plm 2.6-7 has no other method than these four and
    # "ht", refused above: a guard against a method added later.
    if (!rm %in% names(.PLM_RE_METHODS)) {
      stop_scope(
        sprintf(
          "`random.method = \"%s\"` is not supported by `table_regression()`.",
          rm
        ),
        "i" = paste0(
          "The table names the method of the variance components in its ",
          "note: \"swar\" (the default), \"amemiya\", \"walhus\" or ",
          "\"nerlove\"."
        )
      )
    }
    # nocov end
    if (!is.null(fit$args$random.models) || !is.null(fit$args$random.dfcor)) {
      stop_scope(
        paste0(
          "A random-effects `plm` fit with `random.models` or ",
          "`random.dfcor` is not supported by `table_regression()`."
        ),
        "i" = paste0(
          "They change the variance components that the method named in ",
          "the note computes. Fit the model with the defaults of ",
          "`random.method`."
        )
      )
    }
  }
  .plm_weights_refusal(fit, stop_scope)
  invisible(NULL)
}


# ---- Weights --------------------------------------------------------------

# The weights of a fit weighted by `plm(weights = )`, on the rows it used
# (fit$weights follows model.frame(fit)); NULL without weights or when
# they are all 1. plm multiplies the rows of its transformed model by
# sqrt(w) and runs least squares on them: residuals(fit) holds
# sqrt(w) e, model.matrix(fit) the unweighted transformed design.
.plm_weights <- function(fit) {
  w <- fit$weights
  if (.has_real_weights(w)) as.numeric(w)
}

# The weighted plm fits the table refuses (dev/decisions/
# 2026-12-18-plm-pondere.md). Measured with plm 2.6-7: a pooling fit is
# the weighted lm; a within fit is the weighted fixed-effects model when
# the weights do not vary within the groups of its effect, because plm
# removes the unweighted group means before weighting. Refused: rows of
# weight 0, which plm counts in n and in the residual df; a within fit
# whose weights vary within a group; a between or first-difference fit,
# whose transformed rows are not those of the weights; a random-effects
# fit, whose variance components ignore the weights. plm stops on a
# weighted instrumented fit.
.plm_weights_refusal <- function(fit, stop_scope) {
  w <- .plm_weights(fit)
  if (is.null(w)) {
    return(invisible(NULL))
  }
  .refuse_zero_weights(
    .zw_count(w),
    "A weighted `plm` fit with zero weights is not supported.",
    paste0(
      "the fit counts them in its n and its residual df: its standard ",
      "errors are not those of the model without these rows"
    )
  )
  model <- .plm_model(fit)
  # plm 2.6-7 multiplies the rows of the transformed model by the weights
  # of the rows of the data: a between or first-difference model has
  # fewer rows, and plm stops, except for a between model with one row
  # per individual.
  if (model %in% c("between", "fd")) {
    stop_scope(
      "Weighted between and first-difference panel models are not supported by `table_regression()`.",
      "x" = paste0(
        "plm applies the weights of the rows of the data to the rows of the ",
        "transformed model (the means of the individuals, or the ",
        "differences), which are other rows."
      ),
      "i" = paste0(
        "Fit the model without weights. To weight the first differences, ",
        "fit a pooling model of the differences: `plm(diff(y) ~ diff(x), ",
        "data, model = \"pooling\", weights = w)`."
      )
    )
  }
  if (identical(model, "random")) {
    stop_scope(
      "Weighted random-effects panel models are not supported by `table_regression()`.",
      "x" = paste0(
        "plm computes the variance components without the weights, and the ",
        "standard errors of the weighted fit are not those of a weighted ",
        "model."
      ),
      "i" = paste0(
        "Fit the model without weights, or a weighted pooling or within ",
        "model (`model = \"pooling\"` or `\"within\"`)."
      )
    )
  }
  if (identical(model, "within")) {
    idx <- .plm_index(fit)
    nm <- names(idx)
    effect <- .plm_effect(fit)
    if (identical(effect, "twoways")) {
      if (any(w != w[1L])) {
        stop_scope(
          "A weighted two-way within panel model whose weights vary is not supported by `table_regression()`.",
          "x" = paste0(
            "plm removes the individual and time means without the weights, ",
            "then weights the rows: unless every row has the same weight, ",
            "the estimates are not those of the weighted fixed-effects model."
          ),
          "i" = sprintf(
            "Fit the model with `fixest::feols(y ~ x | %s + %s, data, weights = ~w)`, which takes weighted means.",
            nm[1L],
            nm[2L]
          )
        )
      }
    } else {
      g <- if (identical(effect, "time")) nm[2L] else nm[1L]
      varies <- tapply(w, droplevels(idx[[g]]), function(z) any(z != z[1L]))
      if (any(varies)) {
        stop_scope(
          sprintf(
            "A weighted within panel model whose weights vary within `%s` is not supported by `table_regression()`.",
            g
          ),
          "x" = sprintf(
            paste0(
              "The weights vary within %d of the %d `%s` units: plm removes ",
              "the `%s` means without the weights, then weights the rows, ",
              "and the estimates are not those of the weighted fixed-effects ",
              "model."
            ),
            sum(varies),
            length(varies),
            g,
            g
          ),
          "i" = sprintf(
            "Fit the model with `fixest::feols(y ~ x | %s, data, weights = ~w)`, which takes weighted means.",
            g
          )
        )
      }
    }
  }
  invisible(NULL)
}

# `re_test` and `re_ci = "profile"` on a random-effects panel model: its
# variance components are method-of-moments estimates, with no
# likelihood to compare or profile.
.plm_refuse_re_args <- function(models, re_test, re_ci) {
  is_plm <- vapply(models, inherits, logical(1), "plm")
  if (!any(is_plm)) {
    return(invisible(NULL))
  }
  arg <- c(
    if (!identical(re_test, "none")) sprintf("`re_test = \"%s\"`", re_test),
    if (identical(re_ci, "profile")) "`re_ci = \"profile\"`"
  )
  if (length(arg) == 0L) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "%s %s not available for a panel model (`plm`).",
        paste(arg, collapse = " and "),
        if (length(arg) > 1L) "are" else "is"
      ),
      "i" = paste0(
        "Its variance components are method-of-moments estimates: there ",
        "is no likelihood to compare or to profile."
      ),
      "i" = paste0(
        "Test the random effect with `plm::plmtest()`, or fit the model ",
        "with `lme4::lmer()`, which takes both arguments."
      )
    ),
    class = "spicy_invalid_input"
  )
}

# The other estimators of plm, which carry the class "panelmodel" without
# a table: one sentence naming each, for the refusal of
# classify_unsupported_lm_class(). NULL for any other object.
.plm_relative_reason <- function(fit) {
  if (!inherits(fit, "panelmodel") || inherits(fit, "plm")) {
    return(NULL)
  }
  what <- c(
    pgmm = "GMM dynamic panel models",
    pvcm = "variable-coefficients panel models",
    pggls = "general FGLS panel models",
    pcce = "common correlated effects panel models",
    pmg = "mean groups panel models"
  )
  cl <- intersect(class(fit), names(what))[1L]
  if (is.na(cl)) {
    cl <- class(fit)[1L]
    return(sprintf(
      "`%s` \u2013 this plm estimator is not supported; `plm::plm()` fits are.",
      cl
    ))
  }
  sprintf(
    "`%s` \u2013 %s (`plm::%s()`) are not supported; `plm::plm()` fits are.",
    cl,
    what[[cl]],
    cl
  )
}


# ---- The frame ------------------------------------------------------------

#' `as_regression_frame()` method for `plm` fits.
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.plm <- function(
  fit,
  vcov = "model",
  vcov_label = NULL,
  cluster = NULL,
  cluster_name = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .check_plm_available()
  .plm_scope_refusal(fit)
  .plm_warn_offset(fit)

  coefs <- .plm_coefs(fit, ci_level = ci_level)
  V <- as.matrix(stats::vcov(fit))
  rob <- NULL
  if (!.is_model_vcov(vcov)) {
    rob <- .plm_robust_vcov(fit, vcov, cluster)
    V <- rob$V
    coefs <- .plm_apply_robust(coefs, rob, ci_level)
  }
  dropped <- .plm_dropped_terms(fit)
  coefs <- .plm_add_dropped_rows(coefs, fit, dropped)
  coefs <- .plm_factor_rows(fit, coefs)
  # The AME of an instrumented fit: marginaleffects cannot predict from
  # it (supports$ame below). The matrix is always spicy's own, the
  # classical one included.
  if (!.plm_is_iv(fit)) {
    coefs <- .attach_ame_to_frame_coefs(
      coefs,
      fit,
      ci_level,
      show_columns,
      vcov_type = vcov,
      cluster = NULL,
      vcov_matrix = V,
      contrast_vc = rob$club
    )
  }
  info <- .plm_info(
    fit,
    vcov_kind = vcov,
    vcov_label = vcov_label,
    ci_level = ci_level,
    ci_method = ci_method,
    rob = rob,
    cluster_name = cluster_name,
    dropped = dropped
  )
  if (!is.null(rob)) {
    info$vcov_matrix <- V
  }
  # The AME took the df of their contrasts (the note says no "smallest
  # df").
  info$extras$ame_contrast_df <- isTRUE(attr(coefs, "ame_contrast_df"))
  new_regression_frame(coefs, info, fit)
}


# The coefficient rows, with the statistic plm's summary() reports: t on
# df.residual() or z, read from the name of its column.
.plm_coefs <- function(fit, ci_level) {
  sm <- summary(fit)$coefficients
  nm <- rownames(sm)
  is_z <- any(grepl("^z", colnames(sm)[3L]))
  est <- unname(sm[, 1L])
  se <- unname(sm[, 2L])
  df <- if (is_z) Inf else as.numeric(stats::df.residual(fit))
  q <- if (is_z) {
    stats::qnorm(0.5 + ci_level / 2)
  } else {
    stats::qt(0.5 + ci_level / 2, df = df)
  }
  data.frame(
    term = nm,
    parent_var = nm,
    label = nm,
    factor_level_pos = NA_integer_,
    is_ref = FALSE,
    estimate_type = "B",
    estimate = est,
    std_error = se,
    df = rep(df, length(nm)),
    statistic = unname(sm[, 3L]),
    p_value = unname(sm[, 4L]),
    ci_lower = est - q * se,
    ci_upper = est + q * se,
    test_type = if (is_z) "z" else "t",
    stringsAsFactors = FALSE
  )
}

# The inference columns of the coefficient rows under a cluster-robust
# matrix (.plm_robust_vcov()): t on the df it gives each coefficient, or z.
.plm_apply_robust <- function(coefs, rob, ci_level) {
  for (r in which(coefs$estimate_type == "B" & !coefs$is_ref)) {
    term <- coefs$term[r]
    if (!term %in% rownames(rob$V)) {
      next # nocov -- every coefficient of the fit is a row of its matrix
    }
    se <- sqrt(rob$V[term, term])
    d <- rob$df[[term]] %||% Inf
    if (!is.finite(d) || d <= 0) {
      d <- Inf
    }
    stat <- coefs$estimate[r] / se
    q <- if (is.finite(d)) {
      stats::qt(0.5 + ci_level / 2, df = d)
    } else {
      stats::qnorm(0.5 + ci_level / 2)
    }
    coefs$std_error[r] <- se
    coefs$statistic[r] <- stat
    coefs$df[r] <- d
    coefs$p_value[r] <- if (is.finite(d)) {
      2 * stats::pt(-abs(stat), df = d)
    } else {
      2 * stats::pnorm(-abs(stat))
    }
    coefs$ci_lower[r] <- coefs$estimate[r] - q * se
    coefs$ci_upper[r] <- coefs$estimate[r] + q * se
    coefs$test_type[r] <- if (is.finite(d)) "t" else "z"
  }
  coefs
}


# ---- Dropped regressors ---------------------------------------------------

# The regressors of the formula that have no coefficient, each with the
# index within which it does not vary (`within`: the name of an index
# variable), or NA for a regressor dropped as collinear with the others.
# plm drops a regressor that its transformation removes without a word
# and without an entry in fit$aliased: a column constant within each
# individual for a within or first-difference model with individual
# effects, constant within each period for time effects.
.plm_dropped_terms <- function(fit) {
  X <- tryCatch(
    stats::model.matrix(fit, model = "pooling"),
    error = function(e) NULL
  )
  if (is.null(X)) {
    return(stats::setNames(character(0), character(0))) # nocov
  }
  model <- .plm_model(fit)
  cand <- setdiff(colnames(X), names(stats::coef(fit)))
  if (identical(model, "within")) {
    cand <- setdiff(cand, "(Intercept)")
  }
  if (length(cand) == 0L) {
    return(stats::setNames(character(0), character(0)))
  }
  idx <- .plm_index(fit)
  effect <- .plm_effect(fit)
  dims <- if (model %in% c("within", "fd")) {
    switch(
      effect,
      time = names(idx)[2L],
      twoways = names(idx),
      names(idx)[1L]
    )
  } else {
    character(0)
  }
  within <- vapply(
    cand,
    function(v) {
      for (d in dims) {
        g <- idx[[d]]
        if (all(tapply(X[, v], g, function(z) length(unique(z)) <= 1L))) {
          return(d)
        }
      }
      NA_character_
    },
    character(1)
  )
  within
}

# A B row with no estimate for each dropped regressor, in the place of its
# column in the formula: the rows of an aliased lm coefficient, shown with
# a dash (.unestimated_coefs()).
.plm_add_dropped_rows <- function(coefs, fit, dropped) {
  if (length(dropped) == 0L) {
    return(coefs)
  }
  na_row <- function(term) {
    data.frame(
      term = term,
      parent_var = term,
      label = term,
      factor_level_pos = NA_integer_,
      is_ref = FALSE,
      estimate_type = "B",
      estimate = NA_real_,
      std_error = NA_real_,
      df = NA_real_,
      statistic = NA_real_,
      p_value = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      test_type = NA_character_,
      stringsAsFactors = FALSE
    )
  }
  out <- rbind(coefs, do.call(rbind, lapply(names(dropped), na_row)))
  ord <- colnames(stats::model.matrix(fit, model = "pooling"))
  out[order(match(out$term, ord)), , drop = FALSE]
}

# The rows of a factor predictor laid out as lm lays them out: each level
# under its factor (parent_var, label, factor_level_pos), dropped levels
# included, and a reference row. A factor whose every level plm dropped
# (constant within the individual under within) keeps its block and its
# reference, in dashes, as lm shows an aliased factor.
.plm_factor_rows <- function(fit, coefs) {
  xlevels <- .spicy_get_xlevels(fit)
  if (is.null(xlevels) || length(xlevels) == 0L) {
    return(coefs)
  }
  codings <- .spicy_codings(fit, xlevels, coefs$term[!coefs$is_ref])
  for (r in which(coefs$estimate_type == "B" & !coefs$is_ref)) {
    m <- match_coef_to_factor(coefs$term[r], xlevels, codings)
    if (!is.null(m$factor_term)) {
      coefs$parent_var[r] <- m$factor_term
      coefs$label[r] <- m$factor_level
      coefs$factor_level_pos[r] <- as.integer(m$factor_level_pos)
    }
  }
  ref <- .MASS_reference_rows(fit)
  # detect_factor_terms() reads the coefficients of the fit: a factor all
  # of whose levels were dropped has none, and its reference is the one
  # level without a row.
  trms <- attr(.spicy_get_terms(fit), "term.labels")
  for (v in setdiff(intersect(names(xlevels), trms), ref$parent_var)) {
    rows <- coefs$parent_var == v & !coefs$is_ref
    if (!any(rows) || any(!is.na(coefs$estimate[rows]))) {
      next
    }
    lv <- xlevels[[v]]
    miss <- setdiff(lv, coefs$label[rows])
    if (length(miss) != 1L) {
      next # nocov -- a treatment-coded factor leaves one level out
    }
    one <- coefs[which(rows)[1L], , drop = FALSE]
    one$term <- paste0(v, miss)
    one$label <- miss
    one$factor_level_pos <- match(miss, lv)
    one$is_ref <- TRUE
    one$test_type <- NA_character_
    ref <- rbind(ref, one)
  }
  if (nrow(ref) > 0L) {
    coefs <- rbind(coefs, ref)
  }
  coefs
}

# TRUE for a panel model whose every coefficient without an estimate is
# a regressor its transformation removed: the note names them
# (.plm_dropped_note()), and the sentence on a rank-deficient design
# would say less.
.plm_drops_explained <- function(frame) {
  if (!identical(frame$info$class, "plm")) {
    return(FALSE)
  }
  cf <- frame$coefs
  gone <- cf$term[is.na(cf$estimate) & !cf$is_ref & cf$estimate_type %in% "B"]
  length(gone) > 0L && all(gone %in% frame$info$extras$plm_invariant_terms)
}

# The warning and the sentence of the note on the regressors plm dropped
# because they do not vary within an individual or a period (D12), each in
# `dropped` with that index variable in `within`.
.plm_dropped_note <- function(dropped, within) {
  vapply(
    unique(within),
    function(d) {
      spicy_fmt(
        "note_plm_omitted",
        d,
        paste(dropped[within == d], collapse = ", ")
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

.plm_warn_dropped <- function(dropped) {
  inv <- dropped[!is.na(dropped)]
  if (length(inv) == 0L) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "%s dropped from the panel model: no variation within %s.",
        paste0("`", names(inv), "`", collapse = ", "),
        paste0("`", unique(inv), "`", collapse = " or ")
      ),
      "i" = paste0(
        "plm drops a regressor that its transformation removes, without a ",
        "message. The table shows its row with a dash and names it in the ",
        "note."
      )
    ),
    class = "spicy_caveat"
  )
}

# plm takes an offset, as an argument or as a term of the formula, and
# leaves it out of the fit without a word (plm 2.6-7).
.plm_warn_offset <- function(fit) {
  if (
    !is.null(fit$call[["offset"]]) ||
      !is.null(attr(stats::terms(fit), "offset"))
  ) {
    spicy_warn(
      c(
        "`plm()` left the offset out of the fit.",
        "i" = "Subtract it from the response, `I(y - offset)`, and refit."
      ),
      class = "spicy_caveat"
    )
  }
}

# TRUE for a first-difference fit on a panel with gaps in time: plm
# differences successive rows of an individual, across a missing period
# (D10).
.plm_fd_has_gaps <- function(fit) {
  if (!identical(.plm_model(fit), "fd")) {
    return(FALSE)
  }
  idx <- .plm_index(fit)
  t <- as.integer(idx[[2L]])
  same <- duplicated(idx[[1L]])
  any(same & c(NA, diff(t)) > 1L, na.rm = TRUE)
}

.plm_warn_fd_gaps <- function() {
  spicy_warn(
    c(
      paste0(
        "The panel has gaps in time: plm takes the first differences ",
        "between successive observed periods, across the gaps."
      ),
      "i" = paste0(
        "A difference by period (Stata's `D.` operator, `diff()` on a ",
        "`pdata.frame`) leaves a gap missing, and gives other estimates. ",
        "To difference by period, fit `plm(diff(y) ~ diff(x), data, ",
        "model = \"pooling\")`."
      )
    ),
    class = "spicy_caveat"
  )
}


# ---- Clusters -------------------------------------------------------------

# The cluster of a cluster-robust variance, as the frame needs it: a list
# with `rows`, one value per row of model.frame(fit) (the rows plm used,
# in its order); `kind`, "individual" or "time" when the clusters are
# those of an index variable, "outer" otherwise; `name`, the variable
# (NA for a vector); `full`, the vector on the rows of the data the fit
# was called on (NULL for an index variable), the form clubSandwich
# takes. `cluster` is NULL (the individual index, D4), a formula or a
# column name, a vector on the rows of the data, or what
# .plm_resolve_cluster() already resolved.
.plm_cluster_spec <- function(
  fit,
  cluster,
  arg_label = "cluster",
  call = rlang::caller_env()
) {
  spec <- attr(cluster, "spicy_plm_cluster")
  if (!is.null(spec)) {
    return(spec)
  }
  idx <- .plm_index(fit, group = TRUE)
  nm <- names(idx)
  index_spec <- function(k) {
    list(
      rows = idx[[k]],
      kind = c("individual", "time")[k],
      name = nm[k],
      full = NULL
    )
  }
  if (is.null(cluster)) {
    return(index_spec(1L))
  }
  var <- NULL
  if (inherits(cluster, "formula")) {
    var <- all.vars(cluster)
    if (length(var) > 1L) {
      spicy_abort(
        c(
          sprintf(
            "`%s` names more than one variable: a panel model (`plm`) takes one.",
            arg_label
          ),
          "i" = paste0(
            "Cluster on the individual index, the time index, or a ",
            "variable the individuals are nested in. Two-way clustering ",
            "is not computed here."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    if (length(var) == 0L) {
      spicy_abort(
        c(
          sprintf(
            "`%s` formula must reference at least one variable.",
            arg_label
          ),
          "i" = "Example: `cluster = ~region`."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  } else if (is.character(cluster) && length(cluster) == 1L) {
    var <- cluster
  }
  if (!is.null(var)) {
    if (var %in% nm[1:2]) {
      return(index_spec(match(var, nm)))
    }
    mf <- stats::model.frame(fit)
    dat <- .plm_data(fit)
    if (is.null(dat) || !var %in% names(dat)) {
      if (var %in% c(names(mf), nm)) {
        # A variable of the formula, or the group of the index: on the rows
        # of the fit, and on those of the data when they can be read.
        rows <- if (var %in% names(mf)) mf[[var]] else idx[[var]]
        return(.plm_classify_spec(
          fit,
          list(rows = rows, kind = "outer", name = var, full = NULL)
        ))
      }
      spicy_abort(
        c(
          sprintf("`%s = %s`: variable not found.", arg_label, .quote_val(var)),
          "i" = paste0(
            "Looked in: the index of the panel (",
            paste(.quote_val(nm), collapse = ", "),
            ")",
            if (is.null(dat)) {
              "; the data of the fit cannot be found"
            } else {
              ", the data of the fit"
            },
            "."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    pos <- .plm_data_rows(fit, dat, arg_label, call)
    return(.plm_classify_spec(
      fit,
      list(
        rows = dat[[var]][pos],
        kind = "outer",
        name = var,
        full = dat[[var]]
      )
    ))
  }
  if (!is.atomic(cluster)) {
    .abort_cluster_type(cluster, arg_label, call)
  }
  dat <- .plm_data(fit)
  if (is.null(dat) || length(cluster) != nrow(dat)) {
    spicy_abort(
      c(
        if (is.null(dat)) {
          sprintf(
            "`%s` is a vector, and the data of this `plm` fit cannot be found to align it.",
            arg_label
          )
        } else {
          sprintf(
            "`%s` has length %d but a panel model needs one value per row of its data (%d rows).",
            arg_label,
            length(cluster),
            nrow(dat)
          )
        },
        "i" = paste0(
          "plm reads its rows from the data, those with missing values ",
          "included: give the vector on those rows, or the column name ",
          "(`cluster = ~region`)."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  pos <- .plm_data_rows(fit, dat, arg_label, call)
  .plm_classify_spec(
    fit,
    list(
      rows = cluster[pos],
      kind = "outer",
      name = NA_character_,
      full = cluster
    )
  )
}

# The row of the data of each row the fit used, matched on the index
# variables, which plm requires to identify a row.
.plm_data_rows <- function(fit, dat, arg_label, call) {
  idx <- .plm_index(fit)
  nm <- names(idx)
  if (!all(nm %in% names(dat))) {
    spicy_abort(
      c(
        sprintf(
          "`%s` cannot be aligned with the rows of this `plm` fit: its data has no columns %s.",
          arg_label,
          paste(.quote_val(nm), collapse = " and ")
        ),
        "i" = paste0(
          "Fit the model with `index = c(\"<individual>\", \"<period>\")` ",
          "naming two columns of the data, or cluster on the index."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  .plm_row_positions(fit, dat)
}

# The position, in the data, of each row the fit used: matched on the two
# index variables. NULL when they are not both columns of the data (an
# index plm built itself, a `pdata.frame` made without its index columns).
.plm_row_positions <- function(fit, dat) {
  idx <- .plm_index(fit)
  nm <- names(idx)
  if (!all(nm %in% names(dat))) {
    return(NULL)
  }
  key_d <- paste(dat[[nm[1L]]], dat[[nm[2L]]], sep = "\r")
  key_m <- paste(idx[[1L]], idx[[2L]], sep = "\r")
  match(key_m, key_d)
}

# The variables of the index that are columns of the data `dat` of a plm fit:
# the individual, the period, and the group when there is one. The periods plm
# numbers itself are not, whatever the data hold under that name.
.plm_index_columns <- function(fit, dat) {
  nm <- names(.plm_index(fit, group = TRUE))
  period <- if (!anyNA(.plm_row_positions(fit, dat) %||% NA)) nm[2L]
  intersect(c(nm[1L], period, nm[-(1:2)]), names(dat))
}

# The data plm evaluates the formula of a fit on: sorted by the index (the
# group when there is one, the individual, the period), a predictor kept
# outside them included. The periods it numbers itself follow the order of the
# data. The names of the rows stay where they were before the sort, as in the
# model frame. NULL when the data cannot be found.
.plm_sorted_data <- function(fit) {
  dat <- .plm_data(fit)
  if (is.null(dat)) {
    return(NULL)
  }
  # plm names the columns as data.frame() does: "my.exp" for `my exp`.
  names(dat) <- make.names(names(dat), unique = TRUE)
  nm <- names(.plm_index(fit, group = TRUE))
  keys <- intersect(c(nm[-(1:2)], nm), .plm_index_columns(fit, dat))
  if (length(keys) > 0L) {
    keys <- lapply(dat[keys], as.factor)
    sorted <- dat[do.call(order, unname(keys)), , drop = FALSE]
    row.names(sorted) <- row.names(dat)
    dat <- sorted
  }
  .ame_add_outside(dat, fit, environment(stats::formula(fit)))
}

# The sorted data `dat` of a plm fit as its formula reads them, a
# `pdata.frame`: each column carries the index, which `lag()`, `diff()` and
# `Between()` of plm take from it, and the variables of the index are factors.
.plm_panel <- function(fit, dat) {
  index <- .plm_index_columns(fit, dat)
  if (length(index) > 0L && !names(.plm_index(fit))[2L] %in% index) {
    index <- index[1L]
  }
  panel <- tryCatch(
    suppressWarnings(plm::pdata.frame(
      dat,
      # Without a column for the individuals, their number, those the fit left
      # out included.
      index = if (length(index) > 0L) {
        index
      } else {
        eval(fit$call$index, environment(stats::formula(fit)))
      },
      row.names = FALSE
    )),
    error = function(e) dat
  )
  row.names(panel) <- row.names(dat)
  panel
}

# The rows of `panel` (.plm_panel()) that a plm fit used, in the order of the
# fit: those its index identifies; when it cannot (two rows of an individual in
# one period), the complete cases of the variables of the formula, if they
# number the rows of the fit. NULL when the rows cannot be told: the data
# changed after the fit.
.plm_used_rows <- function(fit, panel) {
  key <- function(index) paste(index[[1L]], index[[2L]], sep = "\r")
  index <- attr(panel, "index")
  rows <- if (!is.null(index)) match(key(.plm_index(fit)), key(index))
  if (is.null(rows) || anyNA(rows) || anyDuplicated(rows) > 0L) {
    dat <- as.data.frame(panel, keep.attributes = FALSE)
    vars <- intersect(all.vars(stats::formula(fit)), names(dat))
    rows <- which(stats::complete.cases(dat[, vars, drop = FALSE]))
  }
  if (length(rows) == nrow(stats::model.frame(fit))) rows
}

# Whether the data of a plm fit are no longer those it was fitted on: its
# formula does not give its model frame back on them. FALSE when they cannot be
# found.
.plm_data_changed <- function(fit) {
  dat <- .plm_sorted_data(fit)
  if (is.null(dat)) {
    return(FALSE)
  }
  panel <- .plm_panel(fit, dat)
  rows <- .plm_used_rows(fit, panel)
  mf <- stats::model.frame(fit)
  is.null(rows) ||
    !.freeze_agrees(
      .terms_variables(attr(mf, "terms")),
      as.data.frame(panel),
      environment(stats::formula(fit)),
      mf,
      rows
    )
}

# The data of the fit reduced to the rows it used, for its average marginal
# effects: plm drops the rows with a missing value, and an average over every
# row of the data would count them. They come in the order of the fit. NULL when
# the data cannot be found, or their rows be told.
.plm_used_data <- function(fit) {
  dat <- .plm_sorted_data(fit)
  if (is.null(dat)) {
    return(NULL)
  }
  panel <- .plm_panel(fit, dat)
  rows <- .plm_used_rows(fit, panel)
  if (!is.null(rows)) {
    .plm_index_as_read(dat, fit, panel, rows)[rows, , drop = FALSE]
  }
}

# The data of a plm fit read off its model frame, for one whose data are not
# found. insight names the column of `log(x)` after `x` in the frame of a plm
# fit and leaves its values as they are (1.8.0); in that of an lm, it reads
# `x` back. The columns lose what plm gives them, as in .plm_data(): a
# prediction drops the levels of a factor that keeps it.
.plm_frame_data <- function(fit) {
  mf <- as.data.frame(stats::model.frame(fit), keep.attributes = FALSE)
  mf[] <- lapply(mf, function(x) {
    attr(x, "index") <- NULL
    class(x) <- setdiff(class(x), "pseries")
    x
  })
  view <- structure(
    list(model = mf, terms = attr(mf, "terms"), call = quote(lm())),
    class = "lm"
  )
  data <- tryCatch(
    insight::get_data(view, source = "frame", verbose = FALSE),
    error = function(e) mf # nocov (insight reads the frame of an lm)
  )
  attr(data, "spicy_from_frame") <- attr(data, "spicy_model_frame") <- TRUE
  .ame_frame_own_columns(view, data) %||% data
}

# The sorted data `dat` of a plm fit, of which it used the rows `rows`, with
# the variables of its index as its formula reads them. plm makes factors of
# them (.plm_panel()): `year` has one coefficient per year, `as.numeric(year)`
# is its rank and `as.numeric(as.character(year))` its value. Each is a number
# when a number gives the columns of the model frame, its values or its ranks,
# else that factor.
.plm_index_as_read <- function(dat, fit, panel, rows) {
  mf <- stats::model.frame(fit)
  read <- .terms_variables(attr(mf, "terms"))
  env <- environment(stats::formula(fit))
  panel <- as.data.frame(panel, keep.attributes = FALSE)
  for (v in intersect(names(.plm_index(fit, group = TRUE)), names(panel))) {
    calls <- Filter(function(e) v %in% all.vars(e), read)
    own <- as.factor(panel[[v]])
    for (x in list(dat[[v]], as.integer(own), own)) {
      dat[[v]] <- x
      if (.freeze_agrees(calls, dat, env, mf, rows)) {
        break
      }
    }
  }
  dat
}

# A formula as a plm fit and its model frame keep it, made as
# Formula::as.Formula() makes it.
.as_plm_formula <- function(f) {
  parts <- list(lhs = list(f[[2L]]), rhs = list(f[[3L]]))
  class(f) <- c("Formula", "formula")
  attributes(f)[names(parts)] <- parts
  f
}

# A cluster that splits the rows exactly as an index variable does is
# that index: clubSandwich then takes its name, the most robust route.
.plm_classify_spec <- function(fit, spec) {
  idx <- .plm_index(fit)
  same <- function(a, b) {
    !anyNA(a) &&
      length(unique(paste(a, b, sep = "\r"))) == length(unique(a)) &&
      length(unique(a)) == length(unique(b))
  }
  for (k in 1:2) {
    if (same(spec$rows, idx[[k]])) {
      spec$kind <- c("individual", "time")[k]
      spec$full <- NULL
      break
    }
  }
  spec
}

# The `cluster` of a plm fit, resolved by resolve_cluster(): the vector on
# the rows of the fit, carrying its full description
# (.plm_cluster_spec()) for the frame.
.plm_resolve_cluster <- function(cluster, fit, arg_label, call) {
  spec <- .plm_cluster_spec(fit, cluster, arg_label = arg_label, call = call)
  structure(spec$rows, spicy_plm_cluster = spec)
}

# G, the clusters of a cluster-robust variance of a plm fit: those of
# `cluster`, the individuals without one (D4), among the rows of the
# sandwich (the rows that hold a difference, for a first-difference fit).
.plm_cluster_count <- function(fit, cluster) {
  spec <- .plm_cluster_spec(fit, cluster)
  length(unique(.plm_sandwich_rows(fit, spec$rows)))
}

# The cluster of each row of the transformed design: the rows of the fit,
# less the first row of each individual for a first-difference fit.
.plm_sandwich_rows <- function(fit, rows) {
  if (identical(.plm_model(fit), "fd")) {
    rows[duplicated(.plm_index(fit)[[1L]])]
  } else {
    rows
  }
}


# ---- Cluster-robust variances ---------------------------------------------

# Why a fit takes its classical variance alone, as the sentence of its
# refusals; NULL for a fit that takes a cluster-robust variance. Read by
# .plm_refuse_vcov() and by the registry cell
# (.REG_VCOV_CLASSICAL_ONLY), so that the values the registry gives a
# fit are those the fit computes.
.plm_classical_only_reason <- function(fit) {
  model <- .plm_model(fit)
  if (identical(model, "between")) {
    return(paste0(
      "A between model has one row per individual: its classical ",
      "variance is the only one the table reports."
    ))
  }
  if (identical(model, "random") && identical(.plm_effect(fit), "twoways")) {
    return(paste0(
      "With random individual and time effects, the time effect ",
      "correlates the observations of a period across individuals: no ",
      "cluster holds them all, and a one-way cluster-robust variance ",
      "would not be valid."
    ))
  }
  NULL
}

# The refusals of a `vcov` value for a plm fit, before any computation.
# Shared by the public gate (validate_vcov_cluster_lists()) and the
# computation, so both say the same. A remedy names the cluster-robust
# variances the registry gives the fit, and none it refuses: a model with
# instruments has no CR2 or CR3, a weighted within model has CR1S alone,
# a fit with its classical variance alone is told why.
.plm_refuse_vcov <- function(fit, type, call = rlang::caller_env()) {
  model <- .plm_model(fit)
  only <- .plm_classical_only_reason(fit)
  cr <- setdiff(.reg_vcov_values("plm", fit), "classical")
  refuse <- function(...) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` is not available for this panel model (`plm`).",
          type
        ),
        ...
      ),
      class = "spicy_unsupported_vcov",
      call = call
    )
  }
  if (startsWith(type, "HC")) {
    refuse(
      "i" = paste0(
        "For panel data the heteroskedasticity-robust variance is the ",
        "cluster-robust variance by individual, which is also robust to ",
        "serial correlation within an individual (Stata's ",
        "`xtreg, vce(robust)` is `vce(cluster panelvar)`)."
      ),
      "i" = only %||%
        sprintf(
          paste0(
            "Use `vcov = \"CR1S\"` (Stata's small-sample factor)%s, ",
            "without `cluster` or with `cluster = ~<individual index>`."
          ),
          if ("CR1" %in% cr) " or `\"CR1\"`" else ""
        )
    )
  }
  if (type %in% c("bootstrap", "jackknife")) {
    refuse(
      "i" = "The resamplers refit an `lm()`, not the panel model.",
      "i" = only %||%
        sprintf(
          "Use a cluster-robust variance: %s.",
          .fmt_and(.quote_val(cr), conj = "or")
        )
    )
  }
  if (!startsWith(type, "CR")) {
    refuse("i" = .vcov_supports_sentence(fit))
  }
  if (!is.null(only)) {
    refuse("i" = only)
  }
  if (.plm_is_iv(fit) && type %in% c("CR2", "CR3")) {
    refuse(
      "i" = paste0(
        "The bias-reduced CR2 and CR3 are not computed for a panel model ",
        "with instruments: the computation available for them ",
        "(clubSandwich) misses the first stage."
      ),
      "i" = "Use \"CR0\", \"CR1\" or \"CR1S\"."
    )
  }
  # A weighted within fit: CR1S (t on G - 1) is the weighted Arellano
  # sandwich, equal to fixest's; the others take their df or their
  # adjustment from clubSandwich, which reads a plm fit without its
  # weights (dev/decisions/2026-12-18-plm-pondere.md).
  if (
    !is.null(.plm_weights(fit)) &&
      identical(model, "within") &&
      type %in% c("CR0", "CR1", "CR2", "CR3")
  ) {
    refuse(
      "i" = paste0(
        "For a weighted within model, the Satterthwaite df of CR0 and CR1 ",
        "and the adjustment of CR2 and CR3 would come from clubSandwich, ",
        "which reads a panel model without its weights; on the model with ",
        "the effects as dummies, CR2 is another number and CR3 cannot be ",
        "computed."
      ),
      "i" = "Use `vcov = \"CR1S\"`, tested on t(G - 1)."
    )
  }
  invisible(NULL)
}

# The cluster-robust variance of a plm fit, as a list: `V`, the matrix;
# `df`, the df of each coefficient's t (Inf for a z test); `G`, the
# clusters; `name`, the cluster variable; `test`, "t" or "z"; `satt`,
# whether the df are Satterthwaite's; `club`, with these df,
# clubSandwich's matrix and the fit it was computed on, from which the
# df of an AME contrast are computed (.ame_contrast_df_of()).
#
# CR0 is the Arellano sandwich (X'X)^-1 (sum_g X_g' u_g u_g' X_g)
# (X'X)^-1 on the transformed design and residuals of the fit, computed
# here so that any cluster aligns with the rows plm used; it equals
# plm::vcovHC(type = "HC0") and clubSandwich's CR0 for an index cluster.
# An instrumented fit takes plm::vcovHC(), which uses the fitted values of
# the first stage. CR1 scales CR0 by G/(G-1); CR1S by
# G/(G-1) (N-1)/(N-K), K counting the parameters as Stata's
# `xtreg, fe vce(cluster)` and fixest's default count them (D3); CR2 and
# CR3 come from clubSandwich. The least-squares models (pooling, within,
# first differences) test on t: G - 1 df under CR1S, Satterthwaite's df
# (clubSandwich::coef_test()) under the others, as for an lm. A random-
# effects and an instrumented model test on z, as their summary() does.
.plm_robust_vcov <- function(fit, type, cluster = NULL) {
  .plm_refuse_vcov(fit, type)
  model <- .plm_model(fit)
  iv <- .plm_is_iv(fit)
  spec <- .plm_cluster_spec(fit, cluster)
  .check_cluster_no_na(fit, spec$rows)
  .plm_check_cluster_kind(fit, spec, type)
  sw <- .plm_sandwich_rows(fit, spec$rows)
  G <- length(unique(sw))
  if (G < 2L) {
    .abort_single_cluster(type)
  }
  N <- stats::nobs(fit)
  V0 <- if (iv) {
    plm::vcovHC(
      fit,
      method = "arellano",
      type = "HC0",
      cluster = if (identical(spec$kind, "time")) "time" else "group"
    )
  } else {
    .plm_arellano(fit, sw)
  }
  V0 <- unclass(as.matrix(V0))
  attr(V0, "cluster") <- NULL
  is_t <- model %in% c("pooling", "within", "fd") && !iv
  club <- NULL
  club_fit <- .plm_club_fit(fit)
  if (
    !iv &&
      (type %in%
        c("CR2", "CR3") ||
        (is_t && !identical(type, "CR1S") && !.df_in_force()))
  ) {
    club <- .plm_club_vcov(club_fit, type, spec, V0)
  }
  V <- switch(
    type,
    CR0 = V0,
    CR1 = V0 * G / (G - 1),
    CR1S = V0 * G / (G - 1) * (N - 1) / (N - .plm_cr1s_k(fit, spec)),
    unclass(as.matrix(club))
  )
  attr(V, "cluster") <- NULL
  attr(V, "type") <- NULL
  nm <- names(stats::coef(fit))
  dimnames(V) <- list(nm, nm)
  df <- stats::setNames(rep(Inf, length(nm)), nm)
  satt <- FALSE
  if (is_t && identical(type, "CR1S")) {
    df[] <- G - 1
  } else if (is_t && !.df_in_force()) {
    ct <- tryCatch(
      clubSandwich::coef_test(club_fit, vcov = club, test = "Satterthwaite"),
      error = function(e) {
        .abort_vcov_failed(type, e, "clubSandwich::coef_test()") # nocov
      }
    )
    keys <- as.character(ct$Coef)
    if (!identical(club_fit, fit)) {
      # The coefficients of the weighted lm, in the order of the fit's.
      keys <- nm[match(keys, names(stats::coef(club_fit)))]
    }
    df[keys[keys %in% nm]] <- ct$df_Satt[keys %in% nm]
    satt <- TRUE
  } else if (is_t) {
    # Under `df`, the rows are tested again on the df asked for
    # (.apply_df_to_frame()); a t on G - 1 until then.
    df[] <- G - 1
  }
  list(
    V = V,
    df = df,
    G = G,
    name = spec$name,
    test = if (is_t) "t" else "z",
    satt = satt,
    type = type,
    club = if (satt) list(fit = club_fit, vcov = club)
  )
}

# The Arellano CR0 sandwich on the transformed design of the fit, the
# clusters `sw` aligned with its rows (.plm_sandwich_rows()).
.plm_arellano <- function(fit, sw) {
  X <- stats::model.matrix(fit)
  X <- X[, names(stats::coef(fit)), drop = FALSE]
  # A weighted fit: plm's residuals are sqrt(w) e, its model matrix is
  # unweighted. sqrt(w) X gives the weighted sandwich, equal to
  # sandwich::vcovCL() of the weighted lm and to fixest's.
  w <- .plm_weights(fit)
  if (!is.null(w)) {
    X <- X * sqrt(w)
  }
  u <- as.numeric(stats::residuals(fit))
  bread <- .inverse_information(crossprod(X))
  meat <- crossprod(rowsum(X * u, as.character(sw), reorder = FALSE))
  bread %*% meat %*% bread
}

# K of the CR1S factor (N-1)/(N-K), as Stata and fixest count it: every
# coefficient of a pooling, first-difference or random-effects model; the
# slopes of a within model, plus the constant `xtreg, fe` reports, plus
# the levels less one of each fixed effect whose groups are not nested in
# the clusters (fixest's default `K.fixef = "nonnested"`): the time
# effects of a two-way model clustered by individual, the individual
# effects clustered by period.
.plm_cr1s_k <- function(fit, spec) {
  k <- length(stats::coef(fit))
  if (!identical(.plm_model(fit), "within")) {
    return(k)
  }
  idx <- .plm_index(fit)
  nm <- names(idx)
  fe <- switch(.plm_effect(fit), time = nm[2L], twoways = nm, nm[1L])
  nested <- function(g) {
    all(tapply(as.character(spec$rows), g, function(z) length(unique(z)) == 1L))
  }
  extra <- sum(vapply(
    fe,
    function(d) if (nested(idx[[d]])) 0 else nlevels(droplevels(idx[[d]])) - 1,
    numeric(1)
  ))
  k + 1 + extra
}

# The clusters each model takes: an instrumented fit clusters on an index
# variable only (plm::vcovHC()); a random-effects fit on a variable its
# random effect is nested in, so that the clusters are independent.
.plm_check_cluster_kind <- function(
  fit,
  spec,
  type,
  call = rlang::caller_env()
) {
  idx <- .plm_index(fit)
  nm <- names(idx)
  if (.plm_is_iv(fit) && identical(spec$kind, "outer")) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` with this `cluster` is not available for a panel model with instruments.",
          type
        ),
        "i" = sprintf(
          "Its cluster-robust variance clusters on the index of the panel: %s.",
          paste(.quote_val(nm), collapse = " or ")
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (identical(.plm_model(fit), "random")) {
    re <- if (identical(.plm_effect(fit), "time")) 2L else 1L
    ok <- all(tapply(
      as.character(spec$rows),
      idx[[re]],
      function(z) length(unique(z)) == 1L
    ))
    if (!ok) {
      spicy_abort(
        c(
          sprintf(
            "`vcov = \"%s\"` with this `cluster` is not available for this random-effects model.",
            type
          ),
          "i" = sprintf(
            paste0(
              "Its random effect correlates the observations of a `%s`: ",
              "the clusters must hold each `%s` whole, as `%s` does or a ",
              "variable the `%s` units are nested in."
            ),
            nm[re],
            nm[re],
            nm[re],
            nm[re]
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  invisible(NULL)
}

# The object clubSandwich computes on: the fit, or for a weighted pooling
# fit the lm of its rows with its weights, which it equals
# (dev/decisions/2026-12-18-plm-pondere.md). clubSandwich reads a plm fit
# without its weights (CR0 off by 37 % on Grunfeld, clubSandwich 0.7.1).
# A weighted within fit takes CR1S alone (.plm_refuse_vcov()).
.plm_club_fit <- function(fit) {
  w <- .plm_weights(fit)
  if (is.null(w)) {
    return(fit)
  }
  X <- stats::model.matrix(fit)[, names(stats::coef(fit)), drop = FALSE]
  y <- as.numeric(plm::pmodel.response(fit))
  stats::lm(y ~ 0 + X, weights = w)
}

# clubSandwich's matrix of `type` (its object, which coef_test() reads for
# Satterthwaite's df). An index cluster is passed by name. Another one is
# passed as the vector on the rows of the data, which clubSandwich aligns
# itself: its CR0 must then equal spicy's, or the alignment failed (a
# pdata.frame with missing rows, measured with clubSandwich 0.7.1) and
# the computation is refused rather than reported.
.plm_club_vcov <- function(fit, type, spec, V0) {
  .spicy_require(
    "clubSandwich",
    sprintf("`vcov = \"%s\"`", type),
    class = "spicy_invalid_input"
  )
  cl_arg <- if (inherits(fit, "plm")) {
    switch(spec$kind, individual = "individual", time = "time", spec$full)
  } else {
    # The weighted lm of a pooling fit (.plm_club_fit()): on its rows.
    spec$rows
  }
  if (is.null(cl_arg)) {
    .plm_abort_club_alignment(type)
  }
  run <- function(ty) {
    tryCatch(
      clubSandwich::vcovCR(fit, type = ty, cluster = cl_arg),
      error = function(e) .abort_vcov_failed(type, e, "clubSandwich::vcovCR()")
    )
  }
  if (identical(spec$kind, "outer")) {
    c0 <- unclass(as.matrix(run("CR0")))
    attributes(c0) <- attributes(c0)["dim"]
    v0 <- V0
    attributes(v0) <- attributes(v0)["dim"]
    if (!isTRUE(all.equal(c0, v0, tolerance = 1e-8))) {
      .plm_abort_club_alignment(type)
    }
  }
  run(type)
}

.plm_abort_club_alignment <- function(type) {
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` could not be computed for this cluster.", type),
      "x" = paste0(
        "clubSandwich, which computes it, could not align the clusters with ",
        "the rows of the panel model (data with missing rows, a ",
        "`pdata.frame`, or data the fit no longer finds)."
      ),
      "i" = paste0(
        "Use `vcov = \"CR1S\"`, tested on t(G - 1), or give `df` ",
        "(`df = \"clusters\"`): spicy computes those itself. Or cluster on ",
        "the index of the panel."
      )
    ),
    class = "spicy_unsupported_vcov"
  )
}


# ---- Note -----------------------------------------------------------------

# The sentences of the note on the rows of a panel model
# (extras$panel_note, or extras$panel_vars for the variables they name):
# the regressors its transformation dropped (D12), the first differences
# of a panel with gaps in time (D10). One shared
# line when one model has them or every model has the same, else one
# line per model.
build_panel_footer_block_from_frames <- function(frames) {
  notes <- lapply(frames, function(f) {
    v <- f$info$extras$panel_vars
    c(
      f$info$extras$panel_note,
      .plm_dropped_note(v$dropped, v$within),
      if (length(v$gaps)) spicy_fmt("note_plm_fd_gaps", v$gaps)
    )
  })
  has <- which(lengths(notes) > 0L)
  if (length(has) == 0L) {
    return(NULL)
  }
  text <- vapply(notes[has], paste, character(1), collapse = " ")
  if (
    length(frames) == 1L ||
      (length(has) == length(frames) && length(unique(text)) == 1L)
  ) {
    return(text[[1L]])
  }
  vapply(
    seq_along(has),
    function(j) .model_line(frames, has[[j]], text[[j]]),
    character(1)
  )
}


# ---- Info -----------------------------------------------------------------

.plm_title_prefix <- function(fit) {
  model <- .plm_model(fit)
  if (!.plm_is_iv(fit)) {
    return(switch(
      model,
      pooling = "Linear regression",
      within = "Linear regression (fixed effects)",
      random = "Linear regression (random effects)",
      fd = "Linear regression (first differences)",
      "Linear regression (between effects)"
    ))
  }
  switch(
    model,
    pooling = "IV regression (2SLS)",
    within = "IV regression (2SLS, fixed effects)",
    random = if (identical(fit$args$inst.method, "baltagi")) {
      "IV regression (EC2SLS, random effects)"
    } else {
      "IV regression (G2SLS, random effects)"
    },
    fd = "IV regression (2SLS, first differences)",
    "IV regression (2SLS, between effects)"
  )
}

# The key of the classical variance, named by its estimator.
.plm_classical_key <- function(fit) {
  random <- identical(.plm_model(fit), "random")
  if (.plm_is_iv(fit)) {
    if (!random) {
      return("note_vcov_classical_2sls")
    }
    return(
      if (identical(fit$args$inst.method, "baltagi")) {
        "note_vcov_classical_ec2sls"
      } else {
        "note_vcov_classical_g2sls"
      }
    )
  }
  if (random) {
    return("note_vcov_classical_fgls")
  }
  # A weighted pooling or within fit is weighted least squares, as a
  # weighted lm (constant weights leave it OLS).
  if (identical(.weights_kind_from_fit(fit), "none")) {
    "note_vcov_classical_lm"
  } else {
    "note_vcov_classical_wls"
  }
}

# The index variables whose groups the table counts (D7): those of the
# effects, the individuals for a model without effects.
.plm_group_vars <- function(fit) {
  nm <- names(.plm_index(fit))
  model <- .plm_model(fit)
  if (model %in% c("pooling", "fd")) {
    return(nm[1L])
  }
  switch(.plm_effect(fit), time = nm[2L], twoways = nm, nm[1L])
}

.plm_info <- function(
  fit,
  vcov_kind,
  vcov_label,
  ci_level,
  ci_method,
  rob,
  cluster_name,
  dropped
) {
  model <- .plm_model(fit)
  iv <- .plm_is_iv(fit)
  idx <- .plm_index(fit)
  nm <- names(idx)
  pd <- plm::pdim(fit)
  counts <- stats::setNames(
    c(as.integer(pd$nT$n), as.integer(pd$nT$T)),
    nm
  )
  n_groups <- counts[.plm_group_vars(fit)]
  # The observations, also for a between model, whose nobs() counts its
  # groups (D8). A first-difference model counts its differences.
  n_obs <- if (identical(model, "between")) {
    as.integer(pd$nT$N)
  } else {
    as.integer(stats::nobs(fit))
  }
  label <- if (is.null(rob)) {
    vcov_label %||% spicy_str(.plm_classical_key(fit))
  } else {
    cn <- if (length(cluster_name) == 1L && !is.na(cluster_name)) {
      cluster_name
    } else {
      rob$name
    }
    if (identical(rob$type, "CR1S") && identical(rob$test, "t")) {
      .robust_vcov_label("CR1S", cn)
    } else {
      .robust_vcov_label("CR1", cn, estimator = rob$type)
    }
  }
  .plm_warn_dropped(dropped)
  if (.plm_fd_has_gaps(fit)) {
    .plm_warn_fd_gaps()
  }
  random <- identical(model, "random")
  if (!is.null(rob)) {
    # The variable the clusters are those of: the one the call names, or
    # the index variable (D4), so the note says what the default is.
    if (length(cluster_name) != 1L || is.na(cluster_name)) {
      cluster_name <- rob$name
    }
  }
  list(
    class = "plm",
    family = list(family = "gaussian", link = "identity"),
    dv = .fit_dv(fit),
    dv_label = .extract_dv_label(fit, .fit_dv(fit)),
    n_obs = n_obs,
    n_groups = n_groups,
    weights_kind = .weights_kind_from_fit(fit),
    random_effects = if (random) {
      .plm_random_effects(fit)
    } else {
      empty_random_effects()
    },
    fit_stats = .plm_fit_stats(fit, n_obs),
    vcov_kind = vcov_kind,
    vcov_label = label,
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = list(
      ame = !iv,
      partial_effect_size = FALSE,
      classical_r2 = FALSE,
      nested_lrt = FALSE,
      exponentiate = FALSE,
      standardise_refit = FALSE
    ),
    extras = list(
      cluster_name = if (!is.null(rob)) cluster_name,
      use_ame_satterthwaite = FALSE,
      has_singular = FALSE,
      singular_terms = character(0),
      weighted_n = NA_real_,
      title_prefix = .plm_title_prefix(fit),
      exp_applied = FALSE,
      exp_header = NA_character_,
      # The Fixed effects block: the index variables a within model
      # absorbs, NULL for the other estimators, whose cells stay blank
      # (a first-difference model removes the effect by differencing, a
      # random-effects model estimates it: "No" would mislead).
      fixef_intercept = if (identical(model, "within")) {
        switch(.plm_effect(fit), time = nm[2L], twoways = nm, nm[1L])
      },
      panel_vars = list(
        dropped = names(dropped)[!is.na(dropped)],
        within = unname(dropped[!is.na(dropped)]),
        gaps = if (.plm_fd_has_gaps(fit)) nm[1L]
      ),
      plm_invariant_terms = names(dropped)[!is.na(dropped)],
      cr_satterthwaite = isTRUE(rob$satt),
      re_se_unavailable = if (random) "moments" else NA_character_
    )
  )
}

# The variance components of a random-effects model, in the shape of the
# mixed models' Random effects block: the standard deviation of each
# random effect and of the idiosyncratic error. They are method-of-moments
# estimates, without a standard error. The ICC of a one-way model is
# Stata's rho, sigma_u^2 / (sigma_u^2 + sigma_e^2).
.plm_random_effects <- function(fit) {
  s2 <- plm::ercomp(fit)$sigma2
  nm <- names(.plm_index(fit))
  effect <- .plm_effect(fit)
  groups <- switch(
    effect,
    time = c(time = nm[2L]),
    twoways = c(id = nm[1L], time = nm[2L]),
    c(id = nm[1L])
  )
  rows <- lapply(names(groups), function(k) {
    data.frame(
      group = groups[[k]],
      term = "(Intercept)",
      variance = unname(s2[[k]]),
      sd = sqrt(unname(s2[[k]])),
      corr = NA_real_,
      stringsAsFactors = FALSE
    )
  })
  rows[[length(rows) + 1L]] <- data.frame(
    group = "Residual",
    term = "",
    variance = unname(s2[["idios"]]),
    sd = sqrt(unname(s2[["idios"]])),
    corr = NA_real_,
    stringsAsFactors = FALSE
  )
  icc <- if (length(groups) == 1L) {
    s_u <- unname(s2[[names(groups)]])
    s_u / (s_u + unname(s2[["idios"]]))
  } else {
    NA_real_
  }
  list(
    variance_components = do.call(rbind, rows),
    icc = icc,
    icc_omitted = NA_character_,
    method = unname(.PLM_RE_METHODS[[.plm_random_method(fit)]]),
    null_lrt = NULL
  )
}

# The fit statistics (D9). r2 and adj_r2 are plm's own for a pooling,
# first-difference or between model (the R-squared of the regression it
# fits); a within model takes the R-squared of the least-squares dummy-
# variable fit as r2 (fixest's `r2`) and plm's own as within_r2 (fixest's
# `wr2`), and has no adj_r2 (plm's adjustment counts the fixed effects).
# A random-effects model has no r2 (plm's is that of the quasi-demeaned
# regression): its R-squared are Stata's three, within, between and
# overall ([XT] xtreg, Methods and formulas), also for a within or
# between model. An instrumented model has no r2, adj_r2 nor within_r2
# (Stata prints none for `xtivreg`).
.plm_fit_stats <- function(fit, n_obs) {
  model <- .plm_model(fit)
  iv <- .plm_is_iv(fit)
  rs <- tryCatch(summary(fit)$r.squared, error = function(e) NULL)
  rsq <- as.numeric(rs[["rsq"]] %||% NA_real_)
  adjrsq <- as.numeric(rs[["adjrsq"]] %||% NA_real_)
  triple <- if (model %in% c("within", "random", "between")) {
    .plm_stata_r2(fit)
  } else {
    list(within = NA_real_, between = NA_real_, overall = NA_real_)
  }
  u <- as.numeric(stats::residuals(fit))
  sigma <- if (identical(model, "random")) {
    sqrt(unname(plm::ercomp(fit)$sigma2[["idios"]]))
  } else {
    sqrt(sum(u^2) / stats::df.residual(fit))
  }
  r2 <- NA_real_
  adj <- NA_real_
  within <- triple$within
  w <- .plm_weights(fit)
  if (!is.null(w)) {
    # A weighted fit, pooling or within (.plm_weights_refusal()): plm's
    # R-squared ignore the weights. r2 and adj_r2 are those of
    # summary(lm(weights = )), within_r2 the within R-squared of the
    # weighted dummy-variable fit (fixest's `wr2`); u is sqrt(w) e. Stata's
    # between and overall R-squared have no reference under weights.
    y <- as.numeric(plm::pmodel.response(fit, model = "pooling"))
    rss <- sum(u^2)
    const <- identical(model, "within") ||
      "(Intercept)" %in% names(stats::coef(fit))
    tss <- if (const) {
      sum(w * (y - stats::weighted.mean(y, w))^2)
    } else {
      sum(w * y^2)
    }
    r2 <- 1 - rss / tss
    if (identical(model, "pooling")) {
      adj <- 1 - (1 - r2) * (length(y) - const) / stats::df.residual(fit)
      within <- NA_real_
    } else {
      # The weights do not vary within a group of the effect: the
      # unweighted means plm removes are the weighted ones.
      yw <- as.numeric(plm::pmodel.response(fit))
      within <- 1 - rss / sum(w * yw^2)
    }
    triple$between <- NA_real_
    triple$overall <- NA_real_
  } else if (!iv) {
    if (model %in% c("pooling", "fd", "between")) {
      r2 <- rsq
      adj <- adjrsq
    } else if (identical(model, "within")) {
      y <- as.numeric(plm::pmodel.response(fit, model = "pooling"))
      r2 <- 1 - sum(u^2) / sum((y - mean(y))^2)
      within <- rsq
    }
  } else {
    within <- NA_real_
  }
  list(
    r_squared = r2,
    adj_r_squared = adj,
    within_r2 = within,
    between_r2 = triple$between,
    overall_r2 = triple$overall,
    sigma = sigma,
    aic = NA_real_,
    bic = NA_real_,
    log_lik = NA_real_,
    deviance = NA_real_,
    nobs = n_obs
  )
}

# The panel R-squared tokens every plm model of a table shows, as the
# "Use" sentence of a refusal of "r2" or "adj_r2" (empty when none is
# shown by all of them, e.g. an instrumented pooled fit).
.plm_r2_remedy <- function(models) {
  fits <- Filter(function(m) inherits(m, "plm"), models)
  shown <- Reduce(
    intersect,
    lapply(fits, function(m) {
      model <- .plm_model(m)
      if (!model %in% c("within", "random", "between")) {
        return(character())
      }
      # Under weights, Stata's between and overall R-squared stay empty
      # (.plm_fit_stats()).
      w <- !is.null(.plm_weights(m))
      c(
        if (!w) "overall_r2",
        if (!.plm_is_iv(m)) "within_r2",
        if (!w) "between_r2"
      )
    })
  )
  if (length(shown) == 0L) {
    return("")
  }
  toks <- sprintf("`\"%s\"`", shown)
  if (length(toks) == 1L) {
    return(paste0(" Use ", toks, "."))
  }
  paste0(
    " Use ",
    paste(toks[-length(toks)], collapse = ", "),
    " or ",
    toks[length(toks)],
    "."
  )
}

# Stata's within, between and overall R-squared of a panel model: the
# squared correlations of the linear prediction x b (slopes only) with
# the outcome, deviated from the group means, on the group means, and as
# they are. The groups are the individuals (the periods for time
# effects).
.plm_stata_r2 <- function(fit) {
  b <- stats::coef(fit)
  b <- b[names(b) != "(Intercept)"]
  X <- stats::model.matrix(fit, model = "pooling")
  y <- as.numeric(plm::pmodel.response(fit, model = "pooling"))
  xb <- as.numeric(X[, names(b), drop = FALSE] %*% b)
  idx <- .plm_index(fit)
  g <- if (identical(.plm_effect(fit), "time")) idx[[2L]] else idx[[1L]]
  r2 <- function(a, b) {
    out <- suppressWarnings(stats::cor(a, b)^2)
    if (is.finite(out)) out else NA_real_
  }
  list(
    within = r2(xb - stats::ave(xb, g), y - stats::ave(y, g)),
    between = r2(tapply(xb, g, mean), tapply(y, g, mean)),
    overall = r2(xb, y)
  )
}
