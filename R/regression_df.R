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
# F and chi-squared, the change tests of `nested = TRUE`), the variance
# components, the edf rows of a smooth, the survival estimands, the
# reference rows and the coefficients without an estimate.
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

# The `df` values a fit takes, from its cell of .REG_DF: none for a class
# outside the registry; for a bundle of fits, those all its fits take.
.df_support <- function(fit) {
  if (inherits(fit, "spicy_screen")) {
    return(Reduce(intersect, lapply(fit$fits, .df_support)))
  }
  cls <- .reg_vcov_class(fit)
  if (is.na(cls)) character(0) else .reg_df_values(cls)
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
    if (length(.df_support(m)) == 0L) {
      # The fit of a bundle that refuses, named by its class.
      bad <- if (inherits(m, "spicy_screen")) {
        class(Find(function(f) length(.df_support(f)) == 0L, m$fits))[1L]
      }
      spicy_abort(
        c(
          sprintf(
            "`df` is not yet available for %s.",
            .reg_model_tag(models, i, panel, cls = bad)
          ),
          "i" = sprintf(
            "It is available for %s models.",
            .fmt_and(paste0("`", .reg_df_classes(), "`"))
          ),
          "i" = keep
        ),
        class = "spicy_not_implemented",
        call = call
      )
    }
    if (
      identical(v, "clusters") &&
        !.REG_DF_CONDITIONS[["vcov by clusters"]](vcov_list[[i]], cl_list[[i]])
    ) {
      spicy_abort(
        c(
          sprintf(
            "`df = \"clusters\"` needs a variance computed by clusters, and %s has `vcov = \"%s\"`%s.",
            tag,
            vcov_list[[i]],
            if (is.null(cl_list[[i]])) " without `cluster`" else ""
          ),
          "i" = paste0(
            "G, the number of clusters, is known for a cluster-robust ",
            "variance (\"CR0\" to \"CR3\", \"CR1S\") or a bootstrap or ",
            "jackknife by clusters, with `cluster`."
          ),
          "i" = "Pass `cluster` with such a `vcov`, or give the df as a number."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
  }
  invisible(NULL)
}

# The df of one model for a value of `df`: the number (Inf included), the
# clusters less one, or the residual df of the fit.
.resolve_df_value <- function(value, fit, cluster) {
  if (identical(value, "clusters")) {
    return(length(unique(cluster[!is.na(cluster)])) - 1)
  }
  if (identical(value, "residual")) {
    return(as.numeric(stats::df.residual(fit)))
  }
  as.numeric(value)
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
  on <- !(rows$is_ref %in% TRUE) &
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
  ex <- exp_rows & rows$estimate_type[on] %in% c("B", "beta")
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
  frame$info$extras$df_set <- list(value = value, df = d)
  # The lm / glm label is derived at render time from `df_set`; the other
  # classes carry theirs.
  if (identical(vcov, "CR1S") && !frame$info$class %in% c("lm", "glm")) {
    frame$info$vcov_label <- .robust_vcov_label(
      "CR1S",
      cluster_name %||% NA_character_,
      df_set = TRUE
    )
  }
  validate_regression_frame(frame)
  frame
}

# The sentence of the note for a frame whose `df` the user set.
# `df_set$df` holds one df, or those of the fits of a bundle.
.df_note <- function(df_set, decimal_mark = ".") {
  d <- df_set$df
  num <- function(x) {
    chartr(".", decimal_mark %||% ".", format(x, scientific = FALSE))
  }
  switch(
    if (is.character(df_set$value)) df_set$value else "number",
    clusters = if (length(d) > 1L) {
      spicy_str("note_pvalues_df_t_clusters_each")
    } else {
      spicy_fmt("note_pvalues_df_t_clusters", num(d))
    },
    residual = if (length(d) > 1L) {
      spicy_str("note_pvalues_df_t_residual_each")
    } else {
      spicy_fmt("note_pvalues_df_t_residual", num(d))
    },
    number = if (is.finite(d)) {
      spicy_fmt("note_pvalues_df_t", num(d))
    } else {
      spicy_str("note_pvalues_df_normal")
    }
  )
}
