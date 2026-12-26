# Univariable screening tables -- the gtsummary::tbl_uvregression
# equivalent (spec: dev/uvregression_spec.md, fully validated
# 2026-07-09). One model per candidate predictor, all rendered as one
# table (one row block per predictor), optionally merged side by side
# with the full multivariable model under "Univariable" /
# "Multivariable" spanners -- the signature layout of applied
# epidemiology (EpiRHandbook, regression chapter).
#
# Architecture: table_regression_uv() is a thin wrapper. It fits the
# models, wraps the univariable fits in a `spicy_uv_screen` bundle, and
# hands `list(Univariable = bundle, Multivariable = fit)` to
# table_regression() -- the bundle's as_regression_frame() method
# builds ONE composite frame whose coefs are the per-predictor blocks
# of the individual univariable frames. Everything else (title, footers,
# central exponentiation, p_adjust across the screen as ONE family,
# robust vcov per underlying fit, every output engine, tidy()) is the
# ordinary multi-model machinery.

#' Univariable screening table (with optional multivariable merge)
#'
#' Fits one model per candidate predictor (the *univariable screen*)
#' and renders them as a single table with one row block per
#' predictor. With `multivariable = TRUE` (default), the full model
#' containing all predictors is merged side by side under
#' `"Univariable"` / `"Multivariable"` column groups, the standard
#' presentation of applied epidemiology (Batra et al. 2021; the
#' `gtsummary::tbl_uvregression()` + `tbl_merge()` workflow of Sjoberg et
#' al. 2021).
#'
#' @details
#' # Sample sizes
#' By default each univariable model is fit on its **own complete
#' cases**, so n varies across predictors. That is what the `n`
#' column discloses (shown on the predictor's row, or once on the header
#' row of a factor), and a
#' table note states it whenever the sample sizes differ. The multivariable
#' model is fit on the complete cases of **all** its variables (its
#' `n` appears in the fit-statistics rows). Pass
#' `complete_cases = TRUE` to restrict every model (univariable and
#' multivariable) to the common complete-case sample.
#'
#' # Weights
#' `r spicy:::.sec_anchor("Weights")`
#' `weights` names a numeric column of `data`, given to every model as
#' its `weights` argument, and the note names it ("Weights: w."). Each
#' fitting function reads the weights its own way:
#' * `lm()` fits weighted least squares and reads them as precision
#'   weights: a row of weight 2 has half the residual variance.
#' * `glm()` reads them as prior weights: the number of trials of a
#'   binomial outcome given as a proportion, otherwise frequency weights
#'   in the likelihood.
#' * `coxph()` reads integer weights as frequencies, and gives a robust
#'   (sandwich) variance as soon as one weight is not an integer.
#'
#' None of these standard errors accounts for a sampling design. For
#' survey data, fit each model on the design (`survey::svyglm()`,
#' `survey::svycoxph()`) and pass the models to [table_regression()]; the
#' `_svy` tables, such as [table_continuous_svy()], describe a design.
#'
#' `n`, and the events and totals of `"n_events"`, count the rows a model
#' uses, never the sum of the weights. A missing weight takes its row out
#' of the models, and out of the common sample under
#' `complete_cases = TRUE`. A row of zero weight stays in the fit of
#' `lm()` and `glm()` but is not counted in `n`, as [stats::nobs()] does,
#' nor in the common N of the note. Under `method = "coxph"` a weight of 0
#' is an error before any model is fitted, since `coxph()` refuses it:
#' drop those rows from `data` or give them a positive weight. A negative
#' or infinite weight is an error.
#'
#' # Variance explained
#' `r spicy:::.sec_anchor("Variance explained")`
#' `show_columns = c("n", "b", "ci", "p", "r2")` adds an
#' \eqn{R^2}{R^2} column to the screen (`method = "lm"`): each
#' predictor block reports its **own** model's \eqn{R^2}{R^2}, on the
#' row that carries `n`. It answers what a coefficient and
#' its interval cannot (how much of the outcome the predictor
#' accounts for) and often shows that a firmly established
#' association still explains a small share of the variance. Add
#' `"adj_r2"` for the adjusted form. On the multivariable side the
#' \eqn{R^2}{R^2} is one number for the whole model, so it stays in
#' the fit-statistics rows (where it is shown by default) instead of
#' being repeated down a column. Not available for `method = "glm"`
#' or `"coxph"`: outside least squares only competing
#' pseudo-\eqn{R^2}{R^2} measures exist, and spicy asks you to name
#' the one you want (`show_fit_stats = "pseudo_r2_mcfadden"`).
#'
#' # Multiplicity
#' `p_adjust` (passed through to [table_regression()]) treats the
#' whole univariable screen as ONE family (all screened coefficients
#' together); the multivariable model is its own family, as in any
#' multi-model table.
#'
#' # Why the default screen is linear
#' The default `method = "lm"` fits the linear screen: R's canonical
#' model and, when the outcome is continuous, the estimand with
#' the most direct reading. If the outcome looks binary under this
#' default, the screen proceeds as a linear probability model and
#' says so in a classed warning: LPM coefficients are probability
#' differences, comparable across models and samples in a way that
#' odds ratios are not (Mood, 2010), but the model's built-in
#' heteroskedasticity calls for `vcov = "HC3"`. A two-level factor
#' (or logical) outcome is coded 0/1 on its second level (the glm
#' convention) and the warning names the modeled probability; an
#' outcome with more observed levels is refused (a multinomial
#' outcome has no linear screen). The classical
#' epidemiological screen is one argument away: `method = "glm"`
#' (with the default `family = binomial()`) gives the logistic
#' screen, and supplying any `family` selects the glm screen
#' directly.
#'
#' # Intercepts
#' `r spicy:::.sec_anchor("Intercepts")`
#' Hidden by default on both sides (each univariable fit has its own
#' nuisance intercept), matching `gtsummary::tbl_regression()`'s
#' `intercept = FALSE` default. Pass `show_intercept = TRUE` to
#' display them: each univariable block then opens with its own fit's
#' `(Intercept)` row, and the multivariable model shows its intercept
#' as in any [table_regression()] table.
#'
#' @param data A data frame. A survey design is refused with a pointer to
#'   the design-based route (class `spicy_wrong_regime`).
#' @param outcome The outcome column (unquoted name, tidyselect). For
#'   `method = "coxph"`, a `Surv(time, status)` expression evaluated
#'   in `data` (the `tbl_uvregression` convention).
#' @param predictors Candidate predictor columns (tidyselect, e.g.
#'   `c(age, sex, education)` or `where(is.numeric)`). The outcome
#'   column(s) are not part of the selection: `everything()` and the
#'   other helpers skip them, and naming one in `predictors`, or giving
#'   its position, is an error.
#'   A name that is not a column of `data` is an error (class
#'   `spicy_missing_column`).
#' @param method `"lm"` (default), `"glm"`, or `"coxph"` (requires
#'   the `survival` package; estimates render as HRs with
#'   `exponentiate = TRUE`).
#' @param family A [stats::family] for `method = "glm"`, in any of
#'   the three forms [stats::glm()] accepts: a family object
#'   (`binomial()`), its name (`"binomial"`), or the bare constructor
#'   (`binomial`).
#'   Default `binomial()`, so `method = "glm"` alone is the logistic
#'   screen; supplying `family` without `method` selects the glm
#'   screen directly (a family can only mean that). Refused for
#'   `method = "coxph"`, and
#'   `gaussian()` with the identity link is refused too: use
#'   `method = "lm"` for the linear screen. With `method = "lm"`,
#'   any non-gaussian `family` is refused the same way (use
#'   `method = "glm"`), and a supplied `gaussian()` is ignored with
#'   a classed warning: the linear screen already fits it.
#' @param multivariable Logical, default `TRUE`: merge the full model
#'   (all predictors together) as a second column group.
#' @param complete_cases Logical, default `FALSE`. `TRUE` restricts
#'   ALL models to the rows complete on outcome + every predictor
#'   (common-sample comparison); the reduction is disclosed in the
#'   table note.
#' @param weights Optional weights: one numeric column of `data`,
#'   unquoted, as a string, or as a string held in an object
#'   (`weights = w`, `weights = "w"`, `weights = all_of(wcol)`), given to
#'   every
#'   model. The column is not part of the `predictors` selection. A
#'   vector that is no column of `data` is an error: add it to `data`
#'   first, since each model's call names the column. See
#'   `r spicy:::.sec_link("Weights")`.
#' @param show_columns Passed to [table_regression()]. Default
#'   `c("n", "b", "ci", "p")`, the `tbl_uvregression` column set;
#'   `"n"` is the per-predictor sample size. The multivariable group
#'   carries no `n` column (its single `n` is a fit-statistics row,
#'   as in the reference layouts). For binary outcomes, add
#'   `"n_events"` for outcome event counts as `events/total` per factor
#'   level (each column group counts on its own estimation sample).
#'   For `method = "lm"`, add `"r2"` (and/or `"adj_r2"`) for the
#'   share of outcome variance each predictor explains **on its
#'   own**. See `r spicy:::.sec_link("Variance explained")`
#'   below. For `method = "coxph"`, the
#'   RMST / risk-difference families (`"rmst"`, `"risk_diff"`, ...) work
#'   with an explicit numeric `tau` / `at_time` shared by every column:
#'   each univariable fit runs its own `boot_n`-replicate bootstrap, and
#'   the multivariable group reports the covariate-adjusted estimand
#'   from the full fit. `tau = "minmax"` is refused (per-fit horizons
#'   would make the column incomparable across predictors).
#' @param show_intercept Display the `(Intercept)` rows? Default
#'   `FALSE`, the opposite of [table_regression()]'s default,
#'   because each univariable fit carries its own nuisance intercept.
#'   See `r spicy:::.sec_link("Intercepts")`.
#' @param labels How the variables are named: the outcome in the title,
#'   a numeric predictor in its row, and a factor in its header. The
#'   four forms of [table_regression()]:
#'   * `labels = FALSE` shows the column names.
#'   * `labels = TRUE` shows each column's `label` attribute (as set by
#'     `haven`, `labelled`, or [label_from_names()]) when it is present,
#'     not `NA`, and not empty, and the column name otherwise. Factor
#'     levels keep their names.
#'   * `labels = c(age = "Age (years)", sexMale = "Men")`, a named
#'     character vector, gives the variables and rows it names these
#'     labels. Every other variable follows `options(spicy.var_labels)`:
#'     its name when the option is unset or `FALSE`, its `label`
#'     attribute when it is `TRUE`.
#'   * `labels = var_labels(age = "Age in years")` gives the variables
#'     and rows it names these labels, and every other variable its
#'     `label` attribute, whatever the option says. `var_labels()` alone
#'     is `labels = TRUE`.
#'
#'   The names are the outcome and predictor columns and the coefficient
#'   names (`"sexMale"` names the row of one level), as in
#'   [table_regression()]. A name that matches nothing warns and is left
#'   out. The
#'   default reads `options(spicy.var_labels)`, and a `TRUE` or `FALSE`
#'   typed in the call wins over it. Any other value, `NULL` included, is
#'   an error. A variable label documents the data file; a published
#'   table carries the wording you set here. `note_labels` gives the
#'   outcome a shorter label in the title, and the weights column one in
#'   the note.
#' @param title Table title; `NULL` (default) builds
#'   `"Univariable and multivariable <type> regression: <outcome>"`.
#' @param ... Passed to [table_regression()] (`exponentiate`, `vcov`,
#'   `cluster`, `p_adjust`, `digits`, `output`, ...), each by its full
#'   name: an unknown or abbreviated name is an error. `df` sets the
#'   distribution of the tests of every model; `df = "residual"` takes the
#'   residual df of each fit.
#'   `nested` and `layout` are not
#'   meaningful for a screen and are refused. `cluster` must be a
#'   single vector with one value per row of `data`; it is aligned to
#'   each fit's own estimation sample automatically.
#' @inheritParams table_categorical
#'
#' @return See [table_regression()] (same output contract).
#'
#' @references
#' Batra, N. et al. (Eds.) (2021). *The Epidemiologist R Handbook*,
#' Univariate and multivariable regression.
#' <https://epirhandbook.com/en/new_pages/regression.html>
#'
#' Mood, C. (2010). Logistic regression: Why we cannot do what we
#' think we can do, and what we can do about it. *European
#' Sociological Review*, 26(1), 67-82. \doi{10.1093/esr/jcp006}
#'
#' Sjoberg, D.D., Whiting, K., Curry, M., Lavery, J.A., &
#' Larmarange, J. (2021). Reproducible summary tables with the
#' gtsummary package. *The R Journal*, 13(1), 570-580.
#'
#' @examples
#' \donttest{
#' table_regression_uv(
#'   sochealth,
#'   outcome    = smoking,
#'   predictors = c(age, sex, education),
#'   family     = binomial(),
#'   exponentiate = TRUE
#' )
#'
#' # Linear screen with the share of variance each predictor
#' # explains on its own (the multivariable model reports its own
#' # R-squared in the fit-statistics rows).
#' table_regression_uv(
#'   sochealth,
#'   outcome      = wellbeing_score,
#'   predictors   = c(age, sex, bmi),
#'   show_columns = c("n", "b", "ci", "p", "r2")
#' )
#' }
#' @export
table_regression_uv <- function(
  data,
  outcome,
  predictors,
  method = c("lm", "glm", "coxph"),
  family = stats::binomial(),
  multivariable = TRUE,
  complete_cases = FALSE,
  show_columns = c("n", "b", "ci", "p"),
  show_intercept = FALSE,
  labels = getOption("spicy.var_labels", FALSE),
  title = NULL,
  ...,
  # After `...`, so a value typed by position still lands there, and a
  # name must be typed in full: `note =` would otherwise partially match
  # `note_labels`.
  weights = NULL,
  note_labels = NULL,
  note = NULL,
  note_add = NULL,
  note_source = NULL
) {
  .p_family_enter(parent.frame())
  # The frame and the call every error of the screen names, the errors
  # of the `table_regression()` it calls included.
  uv_env <- rlang::current_env()
  uv_call <- sys.call()
  # `...` goes to `table_regression()`, by name: an unknown or partial
  # name is refused here, naming it, rather than by base R's "unused
  # argument" (whose call deparses the whole body of `table_regression()`)
  # or by partial matching (`effect_size =` reaching `effect_size_digits`).
  .screen_check_dots(
    names(as.list(substitute(list(...)))[-1L]),
    ...length(),
    names(formals(table_regression_uv))
  )
  family_supplied <- !missing(family)
  method_supplied <- !missing(method)
  # A `family` without a `method` can only mean the glm screen (family
  # is meaningless for lm and coxph, both refused below), so the intent
  # is honored: every pre-0.13 call that passed `family = binomial()`
  # keeps its logistic screen unchanged.
  if (family_supplied && !method_supplied) {
    method <- "glm"
  }
  method <- spicy_match_arg(method)
  .check_data_frame(data, "table_regression_uv")
  .check_labels_arg(labels)
  .check_note_labels_arg(note_labels)
  validate_logical_scalar(multivariable, "multivariable")
  validate_logical_scalar(complete_cases, "complete_cases")
  # The table of fit statistics alone puts one model in each column; a
  # screen fits one model per predictor and reports its fit on the rows
  # of that predictor.
  if (is.character(show_columns) && "none" %in% show_columns) {
    spicy_abort(
      c(
        "`show_columns = \"none\"` is not available for `table_regression_uv()`.",
        "i" = paste0(
          "Each univariable model reports its sample size on the rows of its ",
          "predictor (`\"n\"`), and a linear one its R-squared (`\"r2\"`)."
        ),
        "i" = paste0(
          "To compare fitted models by their fit statistics alone, use ",
          "`table_regression(models, show_columns = \"none\")`."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (identical(method, "coxph") && family_supplied) {
    spicy_abort(
      c(
        "`family` is not meaningful for `method = \"coxph\"`.",
        "i" = "The Cox model has no family; drop the argument."
      ),
      class = "spicy_invalid_input"
    )
  }
  # The method routing above keys on whether `family` was SUPPLIED,
  # never on its form, so normalization cannot change the route.
  family <- .screen_normalize_family(family, parent.frame())
  # Mirror the coxph refusal for the linear screen: a non-gaussian
  # `family` with `method = "lm"` is a contradiction, not a no-op.
  # `gaussian()` with the identity link is exactly what lm fits -- and
  # the glm-branch error below redirects that case to `method = "lm"`
  # -- so it is ignored with a classed warning instead of trapping
  # users who follow the redirect.
  if (identical(method, "lm") && family_supplied) {
    is_gaussian_identity <- inherits(family, "family") &&
      identical(family$family, "gaussian") &&
      identical(family$link, "identity")
    if (is_gaussian_identity) {
      spicy_warn(
        paste0(
          "`family = gaussian()` is ignored for `method = \"lm\"`: ",
          "the linear screen already fits it."
        ),
        class = "spicy_ignored_arg"
      )
    } else {
      spicy_abort(
        c(
          "`family` is not meaningful for `method = \"lm\"`.",
          "i" = paste0(
            "Use `method = \"glm\"` to fit that family, or ",
            "drop the argument for the linear screen."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
  }
  .screen_refuse_gaussian_glm(method, family)

  if (identical(method, "coxph")) {
    .check_survival_available()
    # The outcome is a `Surv(time, status)` EXPRESSION evaluated in
    # `data` (the gtsummary tbl_uvregression convention), not a single
    # column selection.
    surv <- .screen_surv_outcome(
      rlang::quo_get_expr(rlang::enquo(outcome)),
      data
    )
    outcome_vars <- surv$vars
    outcome_name <- surv$response
  } else {
    outcome_name <- resolve_single_column_selection(
      rlang::enquo(outcome),
      data,
      "outcome"
    )
    outcome_vars <- outcome_name
  }
  weights_name <- .screen_weights_column(rlang::enquo(weights), data)
  .screen_refuse_weights_role(weights_name, outcome_vars, "outcome")
  # The outcome and the weights are outside the selection: `everything()`
  # and the other helpers skip them, and naming one in `predictors` is an
  # error.
  pred_names <- .resolve_selection_without(
    rlang::enquo(predictors),
    data,
    roles = c(
      stats::setNames(outcome_vars, rep("outcome", length(outcome_vars))),
      weights = weights_name
    ),
    arg = "predictors"
  )
  if (length(pred_names) == 0L) {
    .abort_empty_selection(
      "predictors",
      hint = "Pass at least one predictor, e.g. `predictors = c(age, sex)`."
    )
  }
  # The outcome as the title names it under `labels` (decision 54),
  # resolved on `data` as given: the 0/1 recode of a binary outcome below
  # would cost the column its `label` attribute. A `Surv()` outcome is
  # no column and keeps its expression unless `labels` names it. The
  # title names it by its label in `note_labels` when there is one, and a
  # note label another variable of the table shows is refused.
  # A name of `note_labels` that is no variable of the screen warns, and is
  # left out (`.warn_unknown_names()`); `labels` goes to table_regression(),
  # which checks it against the terms of every fit.
  cluster_name <- extract_arg_column_name(
    match.call(expand.dots = TRUE)$cluster
  )
  .warn_unknown_names(
    "note_labels",
    names(note_labels),
    c(outcome_name, pred_names, weights_name, cluster_name)
  )
  outcome_display <- resolve_variable_labels(data, outcome_name, labels)
  outcome_note <- .note_labels_of(outcome_name, outcome_display, note_labels)
  pred_shown <- resolve_variable_labels(data, pred_names, labels)
  # Only the outcome takes a note label; one given to a predictor is
  # ignored.
  .check_note_label_collisions(
    c(outcome_name, pred_names),
    c(outcome_display, pred_shown),
    c(outcome_note, pred_shown),
    note_labels[names(note_labels) %in% outcome_name]
  )

  dots <- list(...)
  dots$note_labels <- .screen_note_labels(
    c(weights_name, cluster_name),
    data,
    labels,
    note_labels
  )
  # Cluster contract for the screen: ONE value per row of `data`
  # (.screen_check_cluster()). The screen aligns the vector itself: per
  # fit via na.action inside the bundle's frame method, and below for
  # the multivariable fit.
  # The user-facing column name, `cluster_name`, is captured in this
  # function (the expression is evaluated before table_regression() sees
  # it) and stamped as an attribute after every subset, so the footer can
  # say "clusters by region" instead of "cluster vector supplied".
  .screen_check_cluster(dots$cluster, nrow(data))
  want_estimands <- any(
    c(
      "rmst",
      "rmst_se",
      "rmst_ci",
      "rmst_p",
      "risk_diff",
      "risk_diff_se",
      "risk_diff_ci",
      "risk_diff_p"
    ) %in%
      show_columns
  )
  if (want_estimands && !identical(method, "coxph")) {
    spicy_abort(
      c(
        paste0(
          "RMST / risk-difference columns need a survival screen: ",
          "`method = \"coxph\"`."
        ),
        "i" = paste0("For lm / glm screens, use the AME family ", "instead.")
      ),
      class = "spicy_invalid_input"
    )
  }
  if (want_estimands && identical(dots$tau, "minmax")) {
    spicy_abort(
      c(
        paste0(
          "`tau = \"minmax\"` is not available in the univariable ",
          "screen."
        ),
        "i" = paste0(
          "Each univariable fit would resolve its own ",
          "horizon, making the dRMST column incomparable ",
          "across predictors. Give one shared numeric ",
          "`tau`."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (isTRUE(dots$nested)) {
    spicy_abort(
      c(
        "`nested = TRUE` is not meaningful for a univariable screen.",
        "i" = paste0(
          "The univariable models are not nested in one ",
          "another; compare the multivariable model to a ",
          "reduced fit with `table_regression(list(m1, m2), ",
          "nested = TRUE)` instead."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  # The univariable and multivariable columns of a screen are read on one
  # scale: one value of `exponentiate` for both.
  if ("exponentiate" %in% names(dots) && length(dots$exponentiate) != 1L) {
    spicy_abort(
      c(
        "`exponentiate` must be a single `TRUE` or `FALSE` in a univariable screen.",
        "i" = "Its univariable and multivariable columns are read on one scale."
      ),
      class = "spicy_invalid_input"
    )
  }
  validate_logical_scalar(show_intercept, "show_intercept")
  # Explicit formal (default FALSE, the gtsummary tbl_regression
  # convention) rather than inherited through `...`: the flipped
  # default relative to table_regression() must be visible in the
  # signature.
  dots$show_intercept <- show_intercept

  if (isTRUE(complete_cases)) {
    cc <- .screen_complete_cases(
      data,
      c(outcome_vars, pred_names, weights_name),
      dots$cluster
    )
    data <- cc$data
    dots$cluster <- cc$cluster
  }
  .screen_refuse_zero_weights(
    data,
    weights_name,
    identical(method, "coxph"),
    call = uv_env
  )

  # Linear screen on a categorical outcome: a two-level one is fitted as
  # a linear probability model, more than two observed levels are
  # refused (a multinomial outcome has no linear screen).
  if (identical(method, "lm")) {
    data <- .screen_lpm_recode(data, outcome_name, method_supplied)
  }

  # The formula LHS: a backticked column name (lm/glm) or the verbatim
  # Surv() expression (coxph).
  response_str <- if (identical(method, "coxph")) {
    outcome_name
  } else {
    paste0("`", outcome_name, "`")
  }
  fits <- vector("list", length(pred_names))
  fit_log <- .screen_warning_log()
  for (k in seq_along(pred_names)) {
    fits[[k]] <- .screen_fit_or_abort(
      pred_names[k],
      response_str,
      method,
      data,
      family,
      failed = sprintf(
        "The univariable model for `%s` failed to fit.",
        pred_names[k]
      ),
      weights = weights_name,
      log = fit_log,
      who = pred_names[k],
      call = uv_env
    )
  }
  names(fits) <- pred_names

  bundle <- structure(
    list(
      fits = fits,
      outcome = outcome_name,
      predictors = pred_names,
      complete_cases = isTRUE(complete_cases),
      n_data = .screen_n_used(data, weights_name),
      weights = weights_name
    ),
    # `spicy_screen` is the parent of every bundle of fits a function
    # builds itself: the branches that hold for any bundle test it.
    class = c("spicy_uv_screen", "spicy_screen")
  )

  models <- list(Univariable = bundle)
  if (isTRUE(multivariable)) {
    fit_multi <- .screen_fit_or_abort(
      pred_names,
      response_str,
      method,
      data,
      family,
      failed = "The multivariable model failed to fit.",
      weights = weights_name,
      log = fit_log,
      call = uv_env
    )
    # The note names the weights column of the multivariable model as it
    # names the bundle's, whatever its values.
    attr(fit_multi, "spicy_weights") <- weights_name
    models$Multivariable <- fit_multi
    # The multivariable fit goes through the ordinary single-model path,
    # whose contract wants one cluster value per row of ITS estimation
    # sample: subset the row-per-`data` vector by the fit's na.action.
    if (!is.null(dots$cluster)) {
      cl_multi <- dots$cluster
      om <- stats::na.action(fit_multi)
      if (!is.null(om)) {
        cl_multi <- cl_multi[-om]
      }
      dots$cluster <- list(dots$cluster, cl_multi)
    }
  }
  .screen_emit_fit_warnings(fit_log, .uv_warning_models)
  # Stamp the captured column name (subsetting stripped attributes).
  dots$cluster <- .screen_stamp_cluster(dots$cluster, cluster_name)

  # The title the screen builds reaches table_regression() as a typed
  # one: whether the caller typed it is stamped on the table afterwards,
  # for `table_stack()`, which labels a panel by its title only then.
  title_typed <- is.character(title) && nzchar(title)
  if (is.null(title)) {
    if (identical(method, "coxph")) {
      # The Cox title carries a qualifier of its own ("proportional
      # hazards"), which a language may place after "univariable": one
      # whole template per form, the outcome its only hole.
      title <- spicy_fmt(
        if (isTRUE(multivariable)) {
          "title_uv_multivariable_cox"
        } else {
          "title_uv_screen_cox"
        },
        outcome_note
      )
    } else {
      prefix <- .uv_title_prefix(method, family)
      # Decision 42: the family goes through the title-prefix bridge. A
      # family no entry carries (one the glm title does not know, named
      # by its R name) takes the language's generic prefix, as
      # table_regression() titles the same glm: a translated table keeps
      # a translated title. English has no bridge and keeps the R name.
      disp <- .title_prefix_display(capitalize_first(prefix)) %||%
        .title_prefix_display("Regression")
      key <- if (isTRUE(multivariable)) {
        "title_uv_multivariable"
      } else {
        "title_uv_screen"
      }
      title <- if (is.null(disp)) {
        .spicy_fmt_en(key, prefix, outcome_note)
      } else {
        spicy_fmt(key, disp, outcome_note)
      }
    }
  }

  .screen_call_table_regression(
    models,
    c(
      list(
        show_columns = show_columns,
        labels = labels,
        title = title,
        note = note,
        note_add = note_add,
        note_source = note_source
      ),
      dots
    ),
    call = uv_call,
    title_typed = title_typed,
    log = fit_log
  )
}


# The model the screen's title names, in running text ("Univariable %s
# screen"). The glm family is titled by the glm frame's own source,
# spicy_glm_title_prefix(), so the two read alike, its first letter
# lowercased unless it is a proper name (Poisson, Gaussian). A family the
# glm source does not know keeps its R name, without the parameters a
# name may carry ("Tweedie(1.5)" reads "Tweedie"). The Cox model has
# templates of its own (`title_uv_multivariable_cox`).
.uv_title_prefix <- function(method, family) {
  if (identical(method, "lm")) {
    return("linear regression")
  }
  # The table of outcomes titles a Cox model by this prefix.
  if (identical(method, "coxph")) {
    return("Cox proportional hazards regression")
  }
  glm_prefix <- spicy_glm_title_prefix(family$family, family$link)
  if (identical(glm_prefix, "Regression")) {
    return(paste(sub("[(].*$", "", family$family), "regression"))
  }
  lowercase_first(glm_prefix)
}

# The models that raised a fitting warning, for .screen_emit_fit_warnings():
# the predictors of the univariable models, NA for the multivariable one.
.uv_warning_models <- function(who) {
  uni <- who[!is.na(who)]
  parts <- c(
    if (length(uni) > 0L) {
      sprintf(
        "the univariable model%s of %s",
        if (length(uni) > 1L) "s" else "",
        .screen_join_names(uni)
      )
    },
    if (anyNA(who)) "the multivariable model"
  )
  sprintf("Raised by %s.", paste(parts, collapse = ", and by "))
}


# Per-fit sample size for the screen's N column. stats::nobs() equals
# the estimation-sample size for lm/glm, but for coxph it returns the
# EVENT count under censoring (the same quirk .expected_cluster_length
# documents); fit$n is the subject count there.
.uv_fit_n <- function(fit) {
  if (inherits(fit, "coxph") && !is.null(fit$n)) {
    return(as.integer(fit$n[length(fit$n)]))
  }
  as.integer(stats::nobs(fit))
}


# Classical R^2 / adjusted R^2 of one screened fit, read off the frame
# the fit already produced (`summary(fit)$r.squared` /
# `$adj.r.squared`, via extract_fit_stats()). Both NA for classes
# without a least-squares variance partition -- `supports$classical_r2`
# is the frame's own answer to that question.
.uv_fit_r2 <- function(info) {
  fs <- info$fit_stats
  if (!isTRUE(info$supports$classical_r2) || is.null(fs)) {
    return(c(r2 = NA_real_, adj_r2 = NA_real_))
  }
  c(
    r2 = .scalar_or_na(fs$r2 %||% fs$r_squared),
    adj_r2 = .scalar_or_na(fs$adj_r2 %||% fs$adj_r_squared)
  )
}


# The keys a `labels` entry can take (.reg_label_keys()) are read off
# every model via stats::terms(); the screen's terms are simply
# outcome ~ all screened predictors.

#' Terms method for univariable screen bundles
#'
#' @description
#' Returns the [stats::terms()] object of the formula
#' `outcome ~ predictor_1 + ... + predictor_k` spanning every
#' predictor screened by [table_regression_uv()]. Non-syntactic
#' column names are backtick-quoted, so the terms are valid whatever
#' the input names. Used internally to read the term labels a `labels`
#' entry can name, off every model in a table.
#'
#' @param x A `spicy_uv_screen` bundle (the internal object wrapping
#'   the univariable fits of [table_regression_uv()]).
#' @param ... Additional arguments (currently ignored).
#'
#' @return A `terms` object for `outcome ~ all screened predictors`.
#'
#' @seealso [table_regression_uv()]
#' @keywords internal
#' @export
terms.spicy_uv_screen <- function(x, ...) {
  bt <- function(v) paste0("`", v, "`")
  stats::terms(stats::reformulate(bt(x$predictors), response = bt(x$outcome)))
}


#' @export
as_regression_frame.spicy_uv_screen <- function(
  fit,
  model_id = "M1",
  vcov = "classical",
  cluster = NULL,
  boot_n = 1000L,
  ci_level = 0.95,
  ci_method = "wald",
  standardized = "none",
  exponentiate = FALSE,
  show_columns = c("b", "se", "ci", "p"),
  show_fit_stats = NULL,
  use_ame_satterthwaite = FALSE,
  cluster_name = NULL,
  re_ci = "wald",
  tau = NULL,
  at_time = NULL,
  df = NULL,
  ...
) {
  bundle <- fit
  blocks <- list()
  ns <- integer(0)
  # The frame of every fit (pooled into the composite's `info`), and the
  # positions of those whose block is kept.
  frames <- vector("list", length(bundle$fits))
  kept <- integer(0)

  for (k in seq_along(bundle$fits)) {
    pred <- bundle$predictors[k]
    fr <- .screen_block_frame(
      bundle$fits[[k]],
      model_id = model_id,
      vcov = vcov,
      cluster = .screen_cluster_for_fit(cluster, bundle$fits[[k]]),
      boot_n = boot_n,
      ci_level = ci_level,
      ci_method = ci_method,
      exponentiate = exponentiate,
      show_columns = show_columns,
      show_fit_stats = show_fit_stats,
      cluster_name = cluster_name,
      tau = tau,
      at_time = at_time,
      df = df
    )
    frames[[k]] <- fr
    cf <- fr$coefs
    # A non-syntactic predictor names its rows backticked.
    block <- cf[
      cf$parent_var %in% c(pred, .reg_tick_names(pred)),
      ,
      drop = FALSE
    ]
    # nocov start -- defensive: lm/glm keep rank-deficient terms as
    # en-dash rows (dropped coefficients stay in the frame), so no
    # known input yields an empty block today; guards future engines.
    if (nrow(block) == 0L) {
      spicy_warn(
        sprintf(
          paste0(
            "Univariable screen: predictor `%s` produced no ",
            "estimable coefficient and was dropped."
          ),
          pred
        ),
        class = "spicy_caveat"
      )
      next
    }
    # nocov end
    n_k <- .uv_fit_n(bundle$fits[[k]])
    block$n_obs <- NA_real_
    block$n_obs[1L] <- as.numeric(n_k)
    # Per-fit variance explained, on the same first-row-of-the-block
    # convention as N: the `r2` / `adj_r2` show_columns tokens report
    # each predictor's OWN univariable model. The value is the fit's
    # `summary()$r.squared`, already computed for the fit-statistics
    # rows -- in a one-predictor model it is also the partial eta^2 of
    # that predictor, which is what the column would otherwise be
    # relabeled from. NA (blank cell) for classes without a classical
    # variance partition; the token gate refuses those tables anyway.
    r2_k <- .uv_fit_r2(fr$info)
    block$r2 <- NA_real_
    block$r2[1L] <- r2_k[["r2"]]
    block$adj_r2 <- NA_real_
    block$adj_r2[1L] <- r2_k[["adj_r2"]]
    block$is_intercept <- block$term == "(Intercept)"
    # Each fit's own nuisance intercept opens its block, so
    # `show_intercept = TRUE` displays it as the Rd promises (hidden
    # by default: align_frames() drops is_intercept rows). The term /
    # parent_var get a per-block unique key -- k identical
    # "(Intercept)" terms in one composite frame would collapse into
    # a single body row at alignment -- while `label` stays
    # "(Intercept)": the display stub renders the standard intercept
    # label off `is_intercept`, and the p_adjust family mask excludes
    # the row by that label, exactly like the component-block
    # intercepts. The N cell stays on the first predictor row, which
    # survives the default show_intercept = FALSE.
    ic <- cf[cf$term == "(Intercept)", , drop = FALSE]
    if (nrow(ic) > 0L) {
      key <- sprintf("%s: (Intercept)", pred)
      ic$term <- key
      ic$parent_var <- key
      ic$n_obs <- NA_real_
      ic$r2 <- NA_real_
      ic$adj_r2 <- NA_real_
      ic$is_intercept <- TRUE
      block <- rbind(ic, block)
    }
    ns <- c(ns, n_k)
    blocks[[length(blocks) + 1L]] <- block
    kept <- c(kept, k)
  }
  if (length(blocks) == 0L) {
    # nocov start -- defensive: reachable only through the empty-block
    # path above, itself unreachable for lm/glm (see comment there).
    spicy_abort(
      "Univariable screen: no predictor produced an estimable coefficient.",
      class = "spicy_invalid_data"
    )
    # nocov end
  }
  coefs <- do.call(rbind, blocks)
  rownames(coefs) <- NULL

  # The per-predictor N column carries the sample information the
  # blanked fit statistics of the Univariable group leave out.
  info <- .screen_pool_info(frames, bundle$fits, ns, "uv_screen")
  # Pool the estimand disclosure across the per-predictor bootstraps:
  # one shared horizon, the most pessimistic replicate count.
  es_pool <- frames[[1L]]$info$extras$survival_estimands
  for (k in kept) {
    es_k <- frames[[k]]$info$extras$survival_estimands
    if (!is.null(es_k)) {
      es_pool <- es_pool %||% es_k
      es_pool$boot_valid <- min(es_pool$boot_valid, es_k$boot_valid)
      es_pool$stratified <- isTRUE(es_pool$stratified) ||
        isTRUE(es_k$stratified)
    }
  }
  info$extras$survival_estimands <- es_pool
  # Disclosure line (footer theme below). Silence when nothing needs
  # saying: equal Ns without complete_cases is self-evident.
  info$extras$uv_disclosure <- if (isTRUE(bundle$complete_cases)) {
    spicy_fmt("note_uv_common_complete_cases", bundle$n_data)
  } else if (length(unique(ns)) > 1L) {
    spicy_fmt("note_uv_varying_n", .fmt_range(min(ns), max(ns), count = TRUE))
  } else {
    NULL
  }

  new_regression_frame(coefs, info, bundle)
}


# Footer theme: the univariable-screen sample disclosure, read from
# extras$uv_disclosure. Same dedupe conventions as its siblings.
build_uv_disclosure_footer_block_from_frames <- function(frames) {
  if (!is.list(frames) || length(frames) == 0L) {
    return(NULL)
  }
  notes <- vapply(
    frames,
    function(f) {
      as.character(f$info$extras$uv_disclosure %||% NA_character_)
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
  # nocov start -- a table carries at most one uv_screen frame today;
  # kept for symmetry with the sibling reference-note builders.
  per <- vapply(
    affected,
    function(k) {
      .model_line(frames, k, notes[k])
    },
    character(1)
  )
  paste(per, collapse = "\n")
  # nocov end
}
