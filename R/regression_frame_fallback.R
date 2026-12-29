# ---------------------------------------------------------------------------
# The generic fallback of table_regression(): `fallback = "broom"` or
# `fallback = "parameters"`.
#
# A class without an as_regression_frame() method is refused by default
# (classify_unsupported_lm_class()). Under `fallback` its rows are what a
# tidier returns: one coefficient per row under the tidier's term name, no
# factor structure, the numbers as the tidier gives them. spicy does not
# know how they were computed, so the note names the tidier in place of
# the estimator, and every request that needs to know the model (a robust
# variance, AME, standardization, nested tests, exponentiate, a fit
# statistic other than n, AIC, BIC and the log-likelihood) is refused.
# ---------------------------------------------------------------------------

.FALLBACK_TIDIERS <- c(
  broom = "broom::tidy()",
  parameters = "parameters::model_parameters()"
)

# The columns of parameters::model_parameters() under the names broom
# gives them; the frame is built from the broom names.
.FALLBACK_BROOM_NAMES <- c(
  Parameter = "term",
  Coefficient = "estimate",
  SE = "std.error",
  CI_low = "conf.low",
  CI_high = "conf.high",
  p = "p.value",
  df_error = "df",
  Effects = "effect",
  Component = "component",
  Response = "response",
  Group = "group"
)

# The fit statistics a fallback frame reads.
.FALLBACK_FIT_STATS <- c("nobs", "aic", "bic", "log_lik")

.check_fallback_arg <- function(fallback, call = rlang::caller_env()) {
  # isTRUE(): one value, a name of a tidier (not NA, not TRUE).
  if (!is.null(fallback) && !isTRUE(fallback %in% names(.FALLBACK_TIDIERS))) {
    spicy_abort(
      "`fallback` must be NULL, \"broom\" or \"parameters\".",
      class = "spicy_invalid_input",
      call = call
    )
  }
}

# TRUE for a fit no frame method reads: the model `fallback` builds.
.needs_fallback <- function(fit) {
  # No tidier pools the fits of imputed data (R/regression_pool.R).
  !is.null(fit) &&
    !is.data.frame(fit) &&
    !.is_mi_object(fit) &&
    !.has_as_regression_frame_method(fit)
}

# The line of the refusal of an unknown class that names the way out.
.fallback_hint <- function(tidiers = names(.FALLBACK_TIDIERS)) {
  sprintf(
    "%s builds the rows from what %s returns.",
    paste0("`fallback = \"", tidiers, "\"`", collapse = " or "),
    paste0("`", .FALLBACK_TIDIERS[tidiers], "`", collapse = " or ")
  )
}

# The subclasses refused by name (.inherited_subclass_reason()) that
# `fallback` can build, and the tidiers that give the estimates, standard
# errors and p-values of their `summary()` and the interval of that test
# (for gnm, that of the profile likelihood). Compared on 2026-12-23
# (dev/decisions/2026-12-23-sous-classes-fallback.md). Not in the list, and
# refused under `fallback` too: a class that has a supported way to fit the
# same model, and one that no tidier reads right (lm.beta and lmp: wrong
# p-values; bayesglm: intervals of the likelihood without the prior;
# segmented: a breakpoint of 0; a multi-state coxph: standard errors or
# p-values of another test; a survreg pspline(): its basis; a tobit-5
# selection: the row of the other equation).
.FALLBACK_SUBCLASSES <- list(
  # broom has no tidy() for a mixed model.
  blmerMod = "parameters",
  bglmerMod = "parameters",
  bracl = c("broom", "parameters"),
  brmultinom = "parameters",
  clogit = c("broom", "parameters"),
  # pspline() and non-sparse frailty() terms: parameters tests the
  # nonlinear part on 1 df.
  coxph.penal = "broom",
  # Its rows are prefixed by their parameter (conditional, sigma).
  gamlss = "parameters",
  gnls = "parameters",
  gnm = c("broom", "parameters"),
  # The intervals of broom are not those of the test, here and for
  # svyivreg: t for the z of summary(), and the reverse. An mblogit() fit
  # with random effects gets t intervals from both.
  mclogit = "parameters",
  mmclogit = "parameters",
  nlme = "parameters",
  nlrob = "parameters",
  scam = "parameters",
  svyivreg = "parameters",
  svysurvreg = c("broom", "parameters")
)

# The tidiers that can build a fit refused as a subclass: those of the list
# above for a class refused by name, both for one spicy does not know.
# NULL for a fit that is not refused as a subclass.
.subclass_tidiers <- function(fit) {
  named <- .inherited_subclass_reason(fit)
  if (!is.null(named)) {
    return(.FALLBACK_SUBCLASSES[[named[["class"]]]])
  }
  if (!is.null(.unverified_subclass(fit))) names(.FALLBACK_TIDIERS)
}

# Under `fallback`, a subclass its tidier can build, in an object of a class
# of its own: table_regression() then treats it as any class without a
# table, and no step reads it as the parent it inherits from.
# .fallback_frame() takes the fit out.
.as_tidied_fit <- function(fit, fallback) {
  if (is.null(fallback) || !isTRUE(fallback %in% .subclass_tidiers(fit))) {
    return(fit)
  }
  structure(list(fit = fit), class = "spicy_tidied_fit")
}

# The fit itself, whether or not .as_tidied_fit() wrapped it, and the class
# the messages name it by: Glm for an rms::Glm() demoted to its glm.
.untidied_fit <- function(fit) {
  if (inherits(fit, "spicy_tidied_fit")) fit$fit else fit
}

.fit_class <- function(fit) {
  if (identical(class(fit), c("glm", "lm")) && !is.null(fit[["Design"]])) {
    return("Glm")
  }
  # One equation of a selection fit (.selection_ame_view()).
  if (inherits(fit, "spicy_selection_equation")) {
    return("selection")
  }
  setdiff(class(.untidied_fit(fit)), "spicy_vglm")[1L]
}

# The requests a fallback model refuses, before any frame is built: each
# needs to know how the model was fitted. A `vcov` other than "classical"
# is refused by the variance gate already, `standardized` by the gate of
# the frames loop. Called twice by table_regression(): `nested` and
# `cluster` before they are resolved, the others once the tokens are.
.fallback_refusals <- function(
  models,
  fallback,
  panel = NULL,
  nested = FALSE,
  cluster = NULL,
  exponentiate = FALSE,
  show_columns = character(0),
  fit_stats = NULL
) {
  fb <- vapply(models, .needs_fallback, logical(1))
  if (is.null(fallback) || !any(fb)) {
    return(invisible(NULL))
  }
  call <- rlang::caller_env()
  refuse <- function(what) {
    spicy_abort(
      c(
        sprintf(
          "%s is not available for %s.",
          what,
          .reg_model_tag(models, which(fb)[1L], panel)
        ),
        "i" = sprintf(
          "Its rows come from `%s`, and spicy does not know how the model was fitted.",
          .FALLBACK_TIDIERS[[fallback]]
        )
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  ame <- intersect(show_columns, .AME_COLUMN_TOKENS)
  if (length(ame) > 0L) {
    refuse(sprintf("The AME column `\"%s\"`", ame[1L]))
  }
  if (isTRUE(nested)) {
    refuse("`nested = TRUE`")
  }
  cl <- if (is.list(cluster)) cluster[fb] else list(cluster)
  if (!all(vapply(cl, is.null, logical(1)))) {
    refuse("`cluster`")
  }
  # One value, or one per model (`exponentiate[fb]`, the models read by
  # their tidier).
  if (any(rep_len(exponentiate, length(models))[fb] %in% TRUE)) {
    refuse("`exponentiate = TRUE`")
  }
  other <- setdiff(fit_stats, .FALLBACK_FIT_STATS)
  if (length(other) > 0L && all(fb)) {
    refuse(sprintf("The fit statistic `\"%s\"`", other[1L]))
  }
}

# The number of observations of a fit read by its tidier. nobs() counts the
# events of a Cox model, and one row per category of a brglm2 categorical
# fit, whose logLik() holds the sum of the weights.
.fallback_nobs <- function(fit) {
  if (inherits(fit, "coxph")) {
    fit$n
  } else if (inherits(fit, "brmultinom")) {
    nrow(stats::model.frame(fit))
  } else {
    stats::nobs(fit)
  }
}

# What asks for insight in the frame of a fit read by its tidier: the
# number of observations or the name of the outcome, when the fit gives
# neither by itself.
.fallback_insight_what <- "Reading the observations and the outcome of this fit"

# The frame of a fit read by its tidier.
.fallback_frame <- function(fit, fallback, ci_level = 0.95, ...) {
  fit <- .untidied_fit(fit)
  label <- .FALLBACK_TIDIERS[[fallback]]
  fail <- function(msg) {
    spicy_abort(
      c(
        sprintf("`%s` could not read this `%s` fit.", label, class(fit)[1L]),
        "x" = msg
      ),
      class = "spicy_unsupported"
    )
  }
  .spicy_require(fallback, sprintf("`fallback = \"%s\"`", fallback))
  td <- tryCatch(
    as.data.frame(
      if (identical(fallback, "broom")) {
        broom::tidy(fit, conf.int = TRUE, conf.level = ci_level)
      } else {
        parameters::model_parameters(fit, ci = ci_level)
      }
    ),
    error = function(e) fail(conditionMessage(e))
  )
  # parameters names its statistic by its test: "t" or "z".
  test <- intersect(c("t", "z"), names(td))[1L]
  if (!is.na(test)) {
    names(td)[names(td) == test] <- "statistic"
  }
  # broom keeps the model standard errors of a coxph() fit with cluster()
  # beside the robust ones, which its p-values and intervals use.
  if ("robust.se" %in% names(td)) {
    td$std.error <- td$robust.se
  }
  hit <- names(td) %in% names(.FALLBACK_BROOM_NAMES)
  names(td)[hit] <- .FALLBACK_BROOM_NAMES[names(td)[hit]]
  if (!all(c("term", "estimate") %in% names(td))) {
    fail("Its output has no `term` and `estimate` columns.")
  }
  # Random-effect rows are not shown; the note says so.
  eff <- td[["effect"]] %||% "fixed"
  re <- !is.na(eff) & eff != "fixed"
  td <- td[!re, , drop = FALSE]
  term <- as.character(td[["term"]])
  for (s in rev(intersect(
    c("component", "response", "y.level", "group"),
    names(td)
  ))) {
    v <- as.character(td[[s]])
    # The term of a brglm2 fit already starts with its category.
    if (length(unique(v)) > 1L && !all(startsWith(term, paste0(v, ":")))) {
      term <- ifelse(is.na(v), term, paste0(v, ": ", term))
    }
  }
  if (anyDuplicated(term)) {
    fail(sprintf(
      "It returns the term `%s` more than once.",
      term[duplicated(term)][1L]
    ))
  }
  n <- length(term)
  num <- function(col) as.numeric(td[[col]] %||% rep(NA_real_, n))
  coefs <- data.frame(
    term = term,
    parent_var = term,
    label = term,
    factor_level_pos = rep(NA_integer_, n),
    is_ref = rep(FALSE, n),
    estimate_type = rep("B", n),
    estimate = num("estimate"),
    std_error = num("std.error"),
    ci_lower = num("conf.low"),
    ci_upper = num("conf.high"),
    statistic = num("statistic"),
    df = num("df"),
    p_value = num("p.value"),
    test_type = rep(test, n),
    stringsAsFactors = FALSE
  )
  num_or_na <- function(f) {
    x <- tryCatch(suppressWarnings(as.numeric(f(fit))), error = function(e) {
      NA_real_
    })
    if (length(x) == 1L && is.finite(x)) x else NA_real_
  }
  n_obs <- num_or_na(.fallback_nobs)
  if (is.na(n_obs) && .spicy_optional("insight", .fallback_insight_what)) {
    n_obs <- num_or_na(insight::n_obs)
  }
  if (is.na(n_obs)) {
    n_obs <- num_or_na(function(f) nrow(stats::model.frame(f)))
  }
  if (is.na(n_obs) || n_obs <= 0) {
    fail("Its number of observations could not be read.")
  }
  dv <- if (inherits(fit, "clogit")) {
    # clogit() fits Surv(rep(1, n), case) ~ .: the outcome is `case`.
    deparse1(rlang::f_lhs(stats::formula(fit))[[3L]])
  } else {
    tryCatch(.fit_dv(fit), error = function(e) NULL)
  }
  if (is.null(dv) && .spicy_optional("insight", .fallback_insight_what)) {
    dv <- tryCatch(insight::find_response(fit), error = function(e) NULL)
  }
  if (!(is.character(dv) && length(dv) == 1L && nzchar(dv))) {
    dv <- NA_character_
  }
  # An M-estimator has no likelihood: nlrob inherits the Gaussian one of nls.
  lik <- function(f) if (inherits(fit, "nlrob")) NA_real_ else num_or_na(f)
  info <- list(
    class = class(fit)[1L],
    family = list(family = "unknown", link = "unknown"),
    dv = dv,
    dv_label = dv,
    n_obs = n_obs,
    n_groups = NULL,
    weights_kind = "none",
    random_effects = empty_random_effects(),
    fit_stats = list(
      nobs = n_obs,
      aic = lik(stats::AIC),
      bic = lik(stats::BIC),
      log_lik = lik(stats::logLik)
    ),
    vcov_kind = "model",
    vcov_label = spicy_fmt("note_fallback_source", label),
    ci_level = as.numeric(ci_level),
    # The bounds are those of the tidier, whatever the method behind them.
    ci_method = "tidier",
    supports = list(),
    extras = list(fallback = label, fallback_dropped_re = any(re))
  )
  new_regression_frame(coefs, info, fit)
}

# The sentence of the note of the fallback models, in place of their
# standard errors: where the numbers come from, and that the random-effect
# rows are not shown.
.fallback_note <- function(frames) {
  fb <- which(vapply(
    frames,
    function(f) !is.null(f$info$extras$fallback),
    logical(1)
  ))
  if (length(fb) == 0L) {
    return(NULL)
  }
  texts <- vapply(
    frames[fb],
    function(f) {
      paste(
        c(
          f$info$vcov_label,
          if (f$info$extras$fallback_dropped_re) {
            spicy_str("note_fallback_re_dropped")
          }
        ),
        collapse = " "
      )
    },
    character(1)
  )
  .note_lines_by_model(frames, fb, texts)
}
