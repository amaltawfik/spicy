# ---------------------------------------------------------------------------
# The `df` argument of table_regression(): the reference distribution of the
# Wald tests of the table, chosen by the user to reproduce a table published
# with another software or another convention.
#
# `df = NULL` changes nothing. Otherwise the coefficient rows (B, beta, the
# rows of the blocks) and the AME rows of a frame are tested again on the
# distribution asked for: the statistic and the standard error stay, the
# p-value and the interval are recomputed (`.df_rows()`). One place does
# it, the dispatch boundary as_regression_frame_validated(), through which
# the table and the two screens pass. The rows that keep their own test
# never reach it as B, beta or AME rows: the tests on several df (partial
# chi-squared, the classical partial F, the change tests of `nested =
# TRUE`; the Wald F of a robust variance follows the coefficients,
# .align_wald_f_rows()), the variance
# components, the edf rows of a smooth, the survival estimands, the terms
# of the error model of a selection fit, the reference rows and the
# coefficients without an estimate. When the table shows some of them, the
# note says the sentence of `df` covers the coefficients (and the AME).
#
# Which classes take which values is a column of the registry (.REG_DF,
# R/table_regression_models.R). Decision of 2026-12-05 (step 3 of the plan
# on cluster-robust inference for glm).
# ---------------------------------------------------------------------------

# TRUE while the frame of a fit whose `df` is set is built: set once by
# as_regression_frame_validated() with on.exit(), as `.ame_state` carries
# `ame_type` (R/regression_ame.R). Its B, beta and AME rows will be tested
# again by .apply_df_to_frame(), so their Satterthwaite df are not computed.
.df_state <- new.env(parent = emptyenv())
.df_in_force <- function() isTRUE(.df_state$set)

# The two values of `df` that are words.
.DF_WORDS <- c("clusters", "residual")

# TRUE for one value of `df`: Inf, a number of at least 1, or a word.
.df_value_ok <- function(x) {
  if (is.character(x)) {
    return(length(x) == 1L && !is.na(x) && x %in% .DF_WORDS)
  }
  is.numeric(x) &&
    length(x) == 1L &&
    !is.na(x) &&
    (identical(as.numeric(x), Inf) || (is.finite(x) && x >= 1))
}

# The value as a message writes it: `df = Inf`, `df = 30`, `df = "clusters"`.
.df_shown <- function(x) {
  sprintf("`df = %s`", if (is.character(x)) .quote_val(x) else format(x))
}

# The form of `df`: one value, or a list with one value (or NULL) per model.
validate_df_form <- function(df, n_models, call = rlang::caller_env()) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  values <- c(
    "`df` must be NULL, `Inf`, a number of at least 1, \"clusters\" or \"residual\", or a list of these with one element per model.",
    "i" = paste0(
      "`Inf` gives the normal distribution, a number the t distribution ",
      "with that many degrees of freedom, \"clusters\" the t distribution ",
      "with G - 1 df (G the clusters of a cluster-robust variance), ",
      "\"residual\" the t distribution with the residual df of the model."
    )
  )
  if (is.list(df) && !is.object(df)) {
    if (length(df) != n_models) {
      spicy_abort(
        c(
          sprintf(
            "`df` is a list of length %d but `models` has length %d.",
            length(df),
            n_models
          ),
          "i" = paste0(
            "Pass one value (recycled to all models) or a list of ",
            "length(models), with NULL for a model left at its default."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    ok <- vapply(df, function(v) is.null(v) || .df_value_ok(v), logical(1))
  } else {
    ok <- .df_value_ok(df)
  }
  if (!all(ok)) {
    spicy_abort(values, class = "spicy_invalid_input", call = call)
  }
  invisible(NULL)
}

# Each model's `df`, before any frame is built: the form, then what the
# model and the call allow. `vcov`, `cluster` (resolved) and `ci_method` are
# those of the table; `panel` is the request of a stacked panel.
validate_df_arg <- function(
  df,
  models,
  vcov,
  cluster,
  ci_method,
  fallback = NULL,
  panel = NULL,
  call = rlang::caller_env()
) {
  if (is.null(df)) {
    return(invisible(NULL))
  }
  n <- length(models)
  validate_df_form(df, n, call = call)
  df_list <- if (is.list(df)) df else rep(list(df), n)
  vcov_list <- if (is.list(vcov)) vcov else rep(list(vcov), n)
  cl_list <- if (is.list(cluster) && !is.atomic(cluster)) {
    cluster
  } else {
    rep(list(cluster), n)
  }
  keep <- "Leave `df` at NULL for this model (in a list, NULL in its place)."
  for (i in seq_len(n)) {
    v <- df_list[[i]]
    if (is.null(v)) {
      next
    }
    m <- models[[i]]
    tag <- .reg_model_tag(models, i, panel)
    shown <- .df_shown(v)
    if (inherits(m, c("stanreg", "brmsfit"))) {
      spicy_abort(
        c(
          sprintf("%s is not defined for %s.", shown, tag),
          "i" = paste0(
            "A posterior has no Wald test: the credible interval comes ",
            "from the posterior draws."
          ),
          "i" = keep
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    if (!is.null(fallback) && .needs_fallback(m)) {
      spicy_abort(
        c(
          sprintf(
            "%s is not available for %s, read by `fallback`.",
            shown,
            tag
          ),
          "i" = paste0(
            "Its rows come from a tidier, which does not say how their ",
            "intervals were computed."
          ),
          "i" = keep
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    # A profile interval replaced by a Wald one under a robust variance
    # takes `df`, as the other Wald intervals do.
    not_wald <- identical(ci_method, "boot_percentile") ||
      (identical(ci_method, "profile") && .is_model_vcov(vcov_list[[i]]))
    if (not_wald) {
      spicy_abort(
        c(
          sprintf(
            "%s does not apply to the %s intervals of %s.",
            shown,
            if (identical(ci_method, "profile")) {
              "profile-likelihood"
            } else {
              "bootstrap percentile"
            },
            tag
          ),
          "i" = paste0(
            "`df` sets the distribution of a Wald test and of its interval, ",
            "the estimate plus or minus a quantile times the standard ",
            "error. These intervals are not of that form."
          ),
          "i" = "Use `ci_method = \"wald\"` with `df`."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    # The value as a token of the cells, checked on each fit of a bundle:
    # the class must list it, under the condition of its parenthesis. A
    # class outside the registry was read by `fallback` (refused above);
    # a posterior was refused above too, so every class here lists some.
    token <- if (is.character(v)) {
      v
    } else if (is.finite(v)) {
      "number"
    } else {
      "Inf"
    }
    fits <- if (inherits(m, "spicy_screen")) m$fits else list(m)
    lacking <- Find(
      function(f) !token %in% .reg_df_values(.reg_vcov_class(f)),
      fits
    )
    if (!is.null(lacking)) {
      cls <- .reg_vcov_class(lacking)
      spicy_abort(
        c(
          sprintf(
            "%s is not available for %s.",
            shown,
            .reg_model_tag(models, i, panel, cls = .fit_class(lacking))
          ),
          "i" = .reg_df_why(cls, token),
          "i" = "`table_regression_models()` lists the values of `df` each class takes.",
          "i" = keep
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    # The condition each fit fails, with the registry class of that fit:
    # the reason of "fit by clusters" names the argument of its class.
    failing <- Filter(
      Negate(is.null),
      lapply(fits, function(f) {
        cls_f <- .reg_vcov_class(f)
        cond <- .reg_df_condition(cls_f, token)
        holds <- is.null(cond) ||
          .REG_DF_CONDITIONS[[cond]](vcov_list[[i]], cl_list[[i]], f)
        if (!holds) list(cond = cond, cls = cls_f)
      })
    )
    failed <- vapply(failing, `[[`, character(1), "cond")
    if (length(failed) && failed[[1L]] != "vcov by clusters") {
      why <- .REG_DF_CONDITION_WHY[[failed[[1L]]]]
      if (is.list(why)) {
        why <- why[[failing[[1L]]$cls]]
      }
      spicy_abort(
        c(
          sprintf("%s is not available for %s.", shown, tag),
          "i" = why[[1L]],
          "i" = why[[2L]]
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    # A glmmTMB fit under CR0 or CR1 without `cluster` and with several
    # grouping factors (crossed, nested, or in the zero-inflation or
    # dispersion part): G is that of one variable, which the user names.
    tmb_cr <- length(failed) &&
      is.null(cl_list[[i]]) &&
      inherits(m, "glmmTMB") &&
      is.character(vcov_list[[i]]) &&
      startsWith(vcov_list[[i]], "CR")
    groups <- if (tmb_cr) .glmmTMB_df_cluster_groups(m)
    if (tmb_cr && length(groups) == 0L) {
      spicy_abort(
        c(
          sprintf(
            "`df = \"clusters\"` needs `cluster` for %s: without random effects, `vcov = \"%s\"` has no grouping factor to count.",
            tag,
            vcov_list[[i]]
          ),
          "i" = "Pass `cluster`, or give the df as a number."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    if (length(groups) > 1L) {
      spicy_abort(
        c(
          sprintf(
            "`df = \"clusters\"` needs `cluster` for %s, which has several grouping factors: %s.",
            tag,
            .fmt_and(paste0("`", groups, "`"))
          ),
          "i" = "G, the number of clusters, is counted on one variable. Without `cluster` it is the grouping factor of a fit that has only one.",
          "i" = "Pass `cluster` with a variable within which every random-effect group sits, or give the df as a number."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    if (length(failed)) {
      # A fit with its own robust variance (coxph or survreg with
      # `cluster`, rms robcov()): the note calls it cluster-robust, so
      # the message must not call it classical.
      own <- is.null(cl_list[[i]]) &&
        any(vapply(fits, .fit_own_robust_vcov, logical(1)))
      # The variances by clusters this fit takes, read from the registry:
      # the CR* values, and a bootstrap or jackknife by `cluster`. Whether
      # `cluster` is needed is the condition of "clusters" itself, asked
      # without one (a panel model clusters on its individuals).
      by_cl <- .vcov_cited(m)$values
      by_cl <- by_cl[
        startsWith(by_cl, "CR") | by_cl %in% c("bootstrap", "jackknife")
      ]
      listed <- .fmt_and(.quote_val(by_cl), conj = "or")
      hint <- if (length(by_cl) == 0L) {
        c(
          "i" = "This fit takes no variance computed by clusters: give the df as a number."
        )
      } else if (
        all(vapply(
          fits,
          function(f) {
            .REG_DF_CONDITIONS[["vcov by clusters"]](by_cl[[1L]], NULL, f)
          },
          logical(1)
        ))
      ) {
        c(
          "i" = sprintf(
            paste0(
              "G, the number of clusters, is known for a variance computed ",
              "by clusters: %s. Without `cluster`, the clusters are the ",
              "groups the model is defined on."
            ),
            listed
          ),
          "i" = "Set `vcov` to one of these, or give the df as a number."
        )
      } else {
        c(
          "i" = sprintf(
            paste0(
              "G, the number of clusters, is known for a variance computed ",
              "by clusters, with `cluster`: %s."
            ),
            listed
          ),
          "i" = "Pass `cluster` with one of these `vcov`, or give the df as a number."
        )
      }
      spicy_abort(
        c(
          if (own) {
            sprintf(
              "`df = \"clusters\"` cannot count the clusters of the robust variance %s computes itself.",
              tag
            )
          } else {
            sprintf(
              "`df = \"clusters\"` needs a variance computed by clusters, and %s has `vcov = \"%s\"`%s.",
              tag,
              vcov_list[[i]],
              if (is.null(cl_list[[i]])) " without `cluster`" else ""
            )
          },
          hint
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
  }
  invisible(NULL)
}

# Whether a fit carries a robust variance it computed itself: survival's
# `naive.var` (coxph, survreg with `cluster` or `robust = TRUE`), which a
# cph() with a cluster() term also has, and rms's `clusterInfo` (robcov()).
.fit_own_robust_vcov <- function(f) {
  !isS4(f) &&
    is.list(f) &&
    (!is.null(f[["naive.var"]]) || !is.null(f[["clusterInfo"]]))
}

# The df of one model for a value of `df`: the number (Inf included), the
# clusters less one (those of `cluster`, else those the fit was computed
# by), or the residual df of the fit.
.resolve_df_value <- function(value, fit, cluster) {
  if (identical(value, "clusters")) {
    # A panel model: the individuals without `cluster` (D4), among the
    # rows of its sandwich.
    if (inherits(fit, "plm")) {
      return(.plm_cluster_count(fit, cluster) - 1)
    }
    # A glmmTMB fit with one grouping factor, without `cluster`: its
    # groups, the default cluster of its CR0 and CR1 (validate_df_arg()
    # asks for `cluster` when there are several).
    if (is.null(cluster) && inherits(fit, "glmmTMB")) {
      return(.glmmTMB_cluster_count(fit, .glmmTMB_cluster(fit)$cluster) - 1)
    }
    g <- if (is.null(cluster)) {
      .fit_cluster_count(fit)
    } else {
      length(unique(cluster[!is.na(cluster)]))
    }
    return(g - 1)
  }
  if (identical(value, "residual")) {
    return(.df_residual(fit))
  }
  as.numeric(value)
}

# The residual df of the mean model. A mixed model takes n - rank(X) of its
# fixed part, the `dfmethod(residual)` of Stata's `mixed` and the
# DDFM=RESIDUAL of SAS: their df.residual() also takes away the variance
# parameters. rq, fixest and selection take the df their own summary uses;
# the other classes their df.residual(). An mmrm fit has no nobs(): its
# rows used are its own count, and n - rank(X) is its `method =
# "Residual"`.
.DF_MIXED <- c("lmerMod", "glmerMod", "glmmTMB", "lme", "gls", "mmrm")
.df_residual <- function(fit) {
  cls <- .reg_vcov_class(fit)
  d <- switch(
    if (cls %in% .DF_MIXED) "mixed" else cls,
    mixed = (if (inherits(fit, "mmrm")) {
      .mmrm_n_obs(fit)
    } else {
      stats::nobs(fit)
    }) -
      length(.df_fixed_coefs(fit)),
    rq = length(fit$residuals) - length(stats::coef(fit)),
    fixest = fixest::degrees_freedom(fit, "resid"),
    selection = .selection_df(fit),
    # nnet has no df.residual() method.
    multinom = .spicy_nobs(fit) - .multinom_on_held_rows(fit)$edf,
    stats::df.residual(fit)
  )
  as.numeric(d)
}

# The estimated coefficients of the fixed part of a mixed model (of its
# conditional part for glmmTMB), and of a gls.
.df_fixed_coefs <- function(fit) {
  b <- if (inherits(fit, "glmmTMB")) {
    glmmTMB::fixef(fit)$cond
  } else if (inherits(fit, "lme")) {
    nlme::fixef(fit)
  } else if (inherits(fit, c("gls", "mmrm"))) {
    stats::coef(fit)
  } else {
    lme4::fixef(fit)
  }
  b[!is.na(b)]
}

# G, the clusters a fit computed its own variance by, for the classes whose
# "clusters" holds "fit by clusters": the clusters of a GEE, the `clusters`
# of an estimatr fit, the subjects of an mmrm fit, and for fixest the G of
# its own t test (the smallest G of a multiway clustering). The clusters of
# a GEE are the runs of ids geepack computed its sandwich over, without
# those whose rows all weigh 0: the count of the table's cluster row.
.fit_cluster_count <- function(fit) {
  if (inherits(fit, "geeglm")) {
    return(length(.geeglm_cluster_sizes(fit)))
  }
  if (inherits(fit, "mmrm")) {
    return(.mmrm_n_subjects(fit))
  }
  if (inherits(fit, c("lm_robust", "iv_robust"))) {
    return(as.numeric(fit$nclusters))
  }
  fixest::degrees_freedom(fit, "t") + 1
}

# Test the rows of `rows` again on `d` df (Inf: the normal distribution).
# `types` keeps the rows of those estimate types (NULL: every row, for the
# blocks stashed in `info$extras`). A row exponentiated by its frame
# (`exp_rows = TRUE`: the B and beta rows) is brought back to the link scale,
# b = log(est) and se = se / est, where its interval is symmetric; its
# statistic is the same on both scales.
.df_rows <- function(rows, d, ci_level, exp_rows = FALSE, types = NULL) {
  if (!is.data.frame(rows) || nrow(rows) == 0L) {
    return(rows)
  }
  # The rows of a block may carry no is_ref column.
  on <- !((rows$is_ref %||% logical(nrow(rows))) %in% TRUE) &
    is.finite(rows$estimate) &
    is.finite(rows$std_error) &
    rows$std_error > 0
  if (!is.null(types)) {
    on <- on & rows$estimate_type %in% types
  }
  if (!any(on)) {
    return(rows)
  }
  # The rows of a block may carry no df nor test type of their own.
  if (is.null(rows$df)) {
    rows$df <- NA_real_
  }
  if (is.null(rows$test_type)) {
    rows$test_type <- NA_character_
  }
  q <- if (is.finite(d)) {
    stats::qt(1 - (1 - ci_level) / 2, df = d)
  } else {
    stats::qnorm(1 - (1 - ci_level) / 2)
  }
  est <- rows$estimate[on]
  se <- rows$std_error[on]
  ex <- exp_rows &
    rows$estimate_type[on] %in% c("B", "beta") &
    !((rows$exponentiated %||% logical(0))[on] %in% FALSE)
  b <- est
  b[ex] <- log(est[ex])
  se_link <- se
  se_link[ex] <- se[ex] / est[ex]
  stat <- b / se_link
  lo <- est - q * se
  hi <- est + q * se
  lo[ex] <- est[ex] * exp(-q * se_link[ex])
  hi[ex] <- est[ex] * exp(q * se_link[ex])
  rows$ci_lower[on] <- lo
  rows$ci_upper[on] <- hi
  rows$p_value[on] <- if (is.finite(d)) {
    2 * stats::pt(-abs(stat), df = d)
  } else {
    2 * stats::pnorm(-abs(stat))
  }
  rows$df[on] <- d
  rows$test_type[on] <- if (is.finite(d)) "t" else "z"
  rows
}

# The frame of one fit, its rows tested on the `df` asked for. `vcov`,
# `cluster`, `cluster_name` and `ci_level` are those the frame was built
# with. `info$extras$df_set` tells the note that the user set the
# distribution; the sentences of the default tests (Satterthwaite AME, the
# t(G - 1) of the CR1S label) no longer apply.
.apply_df_to_frame <- function(
  frame,
  value,
  fit,
  vcov,
  cluster,
  cluster_name,
  ci_level
) {
  d <- .resolve_df_value(value, fit, cluster)
  if (!isTRUE(d >= 1)) {
    spicy_abort(
      c(
        sprintf(
          "%s gives no degrees of freedom for this `%s` fit.",
          .df_shown(value),
          class(fit)[1L]
        ),
        "i" = "The residual df, or the clusters less one, must be at least 1.",
        "i" = "Give the df as a number, or `df = Inf` for the normal distribution."
      ),
      class = "spicy_unsupported"
    )
  }
  ex <- frame$info$extras
  frame$coefs <- .df_rows(
    frame$coefs,
    d,
    ci_level,
    exp_rows = isTRUE(ex$exp_applied),
    types = c("B", "beta", "ame")
  )
  for (k in c("thresholds", "scale_effects")) {
    if (is.data.frame(ex[[k]])) {
      frame$info$extras[[k]] <- .df_rows(ex[[k]], d, ci_level)
    }
  }
  if (length(ex$component_blocks) > 0L) {
    frame$info$extras$component_blocks <- lapply(
      ex$component_blocks,
      function(b) {
        b$coefs <- .df_rows(b$coefs, d, ci_level)
        b$df_set <- TRUE
        b
      }
    )
  }
  frame$info$extras$use_ame_satterthwaite <- FALSE
  # The Wald F of a robust variance follows the coefficients
  # (R/regression_partial.R); the Wald chi-square keeps its chi^2(q).
  frame <- .align_wald_f_rows(frame)
  co <- frame$coefs
  frame$info$extras$df_set <- list(
    value = value,
    df = d,
    kept = .df_kept_tests(frame),
    ame = any(co$estimate_type == "ame" & !(co$is_ref %in% TRUE))
  )
  # The lm / glm label is derived at render time from `df_set`; the other
  # classes carry theirs.
  if (identical(vcov, "CR1S") && !frame$info$class %in% c("lm", "glm")) {
    # A panel model names the variable its clusters are those of, the
    # individual index by default.
    if (identical(frame$info$class, "plm")) {
      cluster_name <- frame$info$extras$cluster_name
    }
    frame$info$vcov_label <- .robust_vcov_label(
      "CR1S",
      cluster_name %||% NA_character_,
      df_set = TRUE
    )
  }
  validate_regression_frame(frame)
  frame
}

# TRUE when the frame shows a p-value or an interval that `df` left at its
# own test: a coefficient row of another estimate type (partial
# chi-squared, a partial F but the Wald F of a robust variance, survival
# estimand), a smooth term, a term of the error model of a
# selection fit, a variance component the table draws (not under
# `show_re = FALSE`, .re_rows_hidden()). The change tests of `nested = TRUE`
# are computed after the frames and keep their own sentence.
.df_kept_tests <- function(frame) {
  tested <- function(x) {
    is.data.frame(x) &&
      nrow(x) > 0L &&
      any(is.finite(x$p_value %||% NA) | is.finite(x$ci_lower %||% NA))
  }
  co <- frame$coefs
  # The Wald F of a robust variance is tested on `df` too.
  set <- c(
    "B",
    "beta",
    "ame",
    if (identical(frame$info$extras$partial_f_test, "wald")) "partial_f"
  )
  own <- co[
    !co$estimate_type %in% set & !(co$is_ref %in% TRUE),
    ,
    drop = FALSE
  ]
  tested(own) ||
    tested(frame$info$extras$smooth_terms) ||
    tested(frame$info$extras$error_terms) ||
    (!.re_rows_hidden() &&
      tested(frame$info$random_effects$variance_components))
}

# The distribution and the scope of the inference sentence for a frame
# whose `df` the user set (the sentence is composed by
# build_mixed_inference_footer_block_from_frames()). `df_set$df` holds one
# df, or those of the fits of a bundle. When the table also shows tests
# that `df` did not set (`df_set$kept`), the scope says which ones the
# sentence covers: the coefficients, and the AME if there are some.
.df_note <- function(df_set, decimal_mark = ".") {
  d <- df_set$df
  num <- function(x) {
    chartr(".", decimal_mark %||% ".", format(x, scientific = FALSE))
  }
  scope <- if (!isTRUE(df_set$kept)) {
    ""
  } else if (isTRUE(df_set$ame)) {
    spicy_str("note_df_scope_coefs_ame")
  } else {
    spicy_str("note_df_scope_coefs")
  }
  dist <- switch(
    if (is.character(df_set$value)) df_set$value else "number",
    clusters = if (length(d) > 1L) {
      spicy_str("note_dist_df_t_clusters_each")
    } else {
      spicy_fmt("note_dist_df_t_clusters", num(d))
    },
    residual = if (length(d) > 1L) {
      spicy_str("note_dist_df_t_residual_each")
    } else {
      spicy_fmt("note_dist_df_t_residual", num(d))
    },
    number = if (is.finite(d)) {
      spicy_fmt("note_dist_df_t", num(d))
    } else {
      spicy_str("note_dist_df_normal")
    }
  )
  list(dist = dist, scope = scope)
}
