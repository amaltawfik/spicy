# Average Marginal Effect (AME) extraction for table_regression().
#
# Two computation paths per dev/table_regression_design.md Q14:
#
#   Path A (Q14b -- differentiation pro)  : lm under `vcov in CR*`, any
#                                          formula (the AME of an lm is
#                                          linear in the coefficients)
#                                          -> AME inference via
#                                          `clubSandwich::linear_contrast()`
#                                          with Satterthwaite-corrected df.
#                                          spicy is the **first R package**
#                                          to offer this for `lm`.
#
#   Path B (general)                     : non-CR* vcov, or an
#                                          unexpected Path A failure
#                                          -> AME via
#                                          `marginaleffects::avg_slopes()`
#                                          with our vcov matrix passed +
#                                          df-aware (`df = "residual"` for
#                                          classical/HC*, `df = Inf` for
#                                          bootstrap/jackknife).
#
# Both paths produce the same long-format rows with
# `estimate_type = "ame"`, ready to rbind() with B/beta rows in
# `extract_lm_phase1()`.

# ---- The quantity an AME row reports (`ame_type`) --------------------------

# `table_regression(ame_type = )`: for a continuous predictor, the average
# slope dY/dX ("slope"), or the average change in the prediction when the
# predictor rises by one unit ("unit") or by one standard deviation
# ("sd") from its observed value. Categorical and 0/1 predictors are
# contrasts with their reference level under all three. The value is set
# by table_regression() for the frames it builds, as `.reg_panel` carries
# the request of a stacked panel (R/regression_stacked.R), so every class
# that computes an AME reads it here without an argument of its own; the
# functions below take it as an argument whose default is this value.
.ame_state <- new.env(parent = emptyenv())
.ame_state$type <- NULL

.ame_type_in_force <- function() {
  .ame_state$type %||% "slope"
}

# Where the AME of a warning stand: " (Model 2, outcome equation)". The model
# in a table of several (`.ame_state$model`, its id, under its name of
# .estimand_model_suffix()), the equation of a model whose equations each have
# their AME (`.ame_state$equation`), then the `levels` of a predictor. "" when
# there is nothing to name.
.ame_where <- function(levels = NULL) {
  at <- c(
    unname(.estimand_state$names[.ame_state$model]),
    if (!is.null(.ame_state$equation)) paste(.ame_state$equation, "equation"),
    levels
  )
  at <- at[!is.na(at)]
  if (length(at) == 0L) "" else sprintf(" (%s)", paste(at, collapse = ", "))
}

# The step a continuous predictor takes under "unit" or "sd": from its
# observed value x to x + 1, or to x + SD(x), the standard deviation of
# the predictor in the data the AME is averaged over. A function of the
# column, so the direction never depends on the option
# `marginaleffects_contrast_direction` (a numeric gap follows it), and
# not marginaleffects' "sd" shortcut, which sets every unit to the mean
# minus and plus half an unweighted standard deviation. `w`, the weights
# the AME is averaged with, on the same rows: a row of zero weight is not
# an observation of the model, and its value stays out of the standard
# deviation; other weights give the weighted SD of the standardized
# coefficients (.reg_wmoments(): the weights brought to the number of
# rows, denominator n - 1, or under `trials`, the binomial trials of
# .reg_trials_weights(), denominator sum(w) - 1).
.ame_gap_size <- function(x, ame_type, w = NULL, trials = FALSE) {
  if (!identical(ame_type, "sd")) {
    return(1)
  }
  if (is.numeric(w) && length(w) == length(x)) {
    ok <- !is.na(x) & !is.na(w) & w > 0
    if (!all(w[ok] == 1)) {
      return(.reg_wmoments(x[ok], w[ok], trials)[["sd"]])
    }
    x <- x[w > 0]
  }
  stats::sd(x, na.rm = TRUE)
}

.ame_gap <- function(ame_type, w = NULL, trials = FALSE) {
  force(ame_type)
  force(w)
  force(trials)
  function(x) {
    data.frame(lo = x, hi = x + .ame_gap_size(x, ame_type, w, trials))
  }
}

# A model and its data, attached to it, without the columns of several values
# per row that its formulas do not read: a `Surv`, a matrix, a list (a data
# frame, a POSIXlt date-time). marginaleffects makes a data.table of the data,
# which fails on some of them whatever the model reads, and a matrix response
# as the first column gave its long predictions k rows per observation. No
# prediction reads the response. NULL without such a column, and before
# marginaleffects 1.0.0 (set_modeldata()).
.ame_without_wide <- function(model, data) {
  wide <- vapply(
    as.list(data),
    function(x) is.list(x) || length(unclass(x)) != nrow(data),
    NA
  )
  if (!any(wide) || utils::packageVersion("marginaleffects") < "1.0.0") {
    return(NULL)
  }
  # The fit in the envelope of a marginal AME (.ame_re_envelope()).
  fit <- if (inherits(model, .AME_RE_CLASS)) model$fit else model
  read <- unlist(.formula_vars(fit, .ame_formulas(fit)))
  out <- setdiff(names(data)[wide], read)
  if (length(out) == 0L) {
    return(NULL)
  }
  data[out] <- NULL
  list(model = marginaleffects::set_modeldata(model, data), data = data)
}

# The predictors marginaleffects takes the AME of, constants included.
.ame_predictors <- function(fit) {
  parts <- c("fixed", "conditional", "zero_inflated", "scale", "nonlinear")
  found <- insight::find_predictors(fit, component = "all", verbose = FALSE)
  unlist(found[parts])
}

# Those marginaleffects is told to take, for a fit it would not find them all
# in; NULL for any other.
.ame_named_predictors <- function(fit) {
  .vglm_ame_variables(fit) %||%
    .dot_ame_vars(fit) %||%
    .survreg_ame_variables(fit) %||%
    .clm_nominal_ame_vars(fit) %||%
    .fixest_ame_vars(fit)
}

# The predictors of a fixest fit, NULL for any other. insight leaves out the
# variables of the fixed effects, which the fit marginaleffects reads has no
# more (.fixest_for_ame()), and lists a regressor that an instrument reads
# too, `z` in `y ~ z | x ~ v + v:z`, with the instruments alone. The cohorts
# and the periods of `sunab()` have no AME.
.fixest_ame_vars <- function(fit) {
  if (!inherits(fit, "fixest")) {
    return(NULL)
  }
  found <- insight::find_predictors(fit, component = "all", verbose = FALSE)
  fo <- .ame_formulas(fit)
  fo <- fo[names(fo) != "cluster"]
  regressors <- .formula_vars(fit, fo)$rest
  calls <- unlist(lapply(fo, function(f) .terms_variables(stats::terms(f))))
  sunab <- vapply(calls, .call_is, NA, name = "sunab")
  read <- function(calls) unlist(lapply(calls, all.vars))
  setdiff(
    union(
      .ame_predictors(fit),
      setdiff(intersect(regressors, found$instruments), found$cluster)
    ),
    setdiff(read(calls[sunab]), read(calls[!sunab]))
  )
}

# Why a model without a predictor has no AME: `y ~ 1`, whatever stands in its
# offset, its strata, its dispersion or its random effects. NULL for any other.
.ame_no_predictor <- function(fit) {
  labels <- attr(.spicy_get_terms(fit), "term.labels")
  vars <- tryCatch(
    .ame_named_predictors(fit) %||% .ame_predictors(fit),
    error = function(e) NA_character_
  )
  if (inherits(fit, "fixest") && length(labels) > 0L && length(vars) == 0L) {
    return(structure(
      sprintf(
        "the model has no predictor outside its fixed effects%s.",
        if (isTRUE(fit[["is_sunab"]])) " and `sunab()`" else ""
      ),
      hint = character(0)
    ))
  }
  if (
    any(!.is_survival_special(labels)) ||
      length(setdiff(vars, .offset_only_vars(fit))) > 0L
  ) {
    return(NULL)
  }
  if (.ame_re_has_re(fit) && !is.null(insight::find_random_slopes(fit))) {
    .AME_NO_FIXED_EFFECT
  } else {
    .AME_NO_PREDICTOR
  }
}

.AME_NO_PREDICTOR <- structure(
  "the model has no predictor of its outcome.",
  hint = character(0)
)
.AME_NO_FIXED_EFFECT <- structure(
  "the model has no predictor with a fixed effect on its outcome.",
  hint = character(0)
)

# The predictors of an AME, `variables` or those marginaleffects takes, but
# for the constants of the formula (`m` of `I(x - m)`), which it warns are
# not in the data: they stand around the formula, of another length. So are
# the coding of `C(g, contr.sum)`, a function, and what a term held as a
# column reads (.ame_held_in_data()), the fit of `resid(first)`. They are
# named when .ame_renamed() gives one of them another name.
.ame_without_constants <- function(model, variables, data) {
  fit <- if (inherits(model, .AME_RE_CLASS)) model$fit else model
  vars <- variables %||% .ame_predictors(fit)
  env <- .ame_formula_env(fit) %||% emptyenv()
  modes <- c("numeric", "character", "logical")
  is_constant <- function(v) {
    found <- lapply(modes, function(mode) get0(v, envir = env, mode = mode))
    size <- max(vapply(found, NROW, 1L))
    is.data.frame(data) && size > 0L && size != nrow(data)
  }
  own <- setdiff(names(data), attr(data, "spicy_constants"))
  gone <- setdiff(vars, own)
  held <- str2expression(as.character(attr(fit, "spicy_held")))
  coding <- .ame_coding_names(tryCatch(
    stats::formula(fit),
    error = function(e) NULL
  ))
  gone <- c(
    Filter(is_constant, gone),
    intersect(gone, c(all.vars(held), coding))
  )
  name <- length(gone) > 0L || any(.ame_misread(vars, vars))
  if (name) setdiff(vars, gone) else variables
}

# The names given as the coding of a `C()` term in the expression `e`.
.ame_coding_names <- function(e) {
  if (!is.call(e)) {
    return(NULL)
  }
  if (deparse1(e[[1L]]) %in% c("C", "stats::C")) {
    return(all.vars(match.call(stats::C, e)$contr))
  }
  unlist(lapply(.call_args(e), .ame_coding_names))
}

# A glmmTMB fit whose model frame holds the constants of its formula by
# value (`k` of `cut(x, breaks = k)`): predict() without the random effects
# sets every name of the formula the data lack to NA, a constant included,
# and the coding of `C(g, contr.sum)`. It also loses the contrasts of such a
# term, unless the fit was given them as its `contrasts`.
.glmmTMB_constants_by_value <- function(fit) {
  if (!inherits(fit, "glmmTMB")) {
    return(fit)
  }
  tt <- attr(fit$frame, "terms")
  vars <- setdiff(all.vars(attr(tt, "predvars")), names(.ame_model_data(fit)))
  env <- .ame_formula_env(fit) %||% emptyenv()
  # `C(g, sum)` reads the name, not the function.
  vars <- setdiff(vars, c("poly", "helmert", "sum", "treatment", "SAS"))
  values <- lapply(stats::setNames(vars, vars), get0, envir = env)
  values <- Filter(
    function(x) {
      is.function(x) ||
        is.atomic(x) && !length(x) %in% c(0L, nrow(fit$frame))
    },
    values
  )
  pv <- do.call(substitute, list(attr(tt, "predvars"), values))
  # predict() finds the column of an offset by its text: it stays as written.
  off <- attr(tt, "offset") + 1L
  pv[off] <- attr(tt, "predvars")[off]
  attr(tt, "predvars") <- pv
  attr(fit$frame, "terms") <- tt
  coded <- lapply(fit$frame, attr, "contrasts")
  coded <- Filter(length, coded[grepl("^(stats::)?C\\(", names(coded))])
  for (term in setdiff(names(coded), names(fit$modelInfo$contrasts))) {
    fit$modelInfo$contrasts[[term]] <- coded[[term]]
  }
  fit
}

# The AME table of `model`, in marginaleffects' shape: avg_slopes() under
# "slope". Otherwise avg_comparisons() over the same variables, the
# continuous ones (those avg_slopes() differentiates, "dY/dX") moved by
# their gap and every other one at its default contrast, the one
# avg_slopes() reports for it. One table, so its Jacobian and its draws
# serve the robust, ordinal and Bayesian steps that read them. `gap_wts`,
# the weights of the standard deviation under "sd" when they are not `wts`.
.spicy_avg_ame <- function(model, ame_type = "slope", ..., gap_wts = NULL) {
  # marginaleffects reads the random effects of a glmmTMB fit at the last
  # point TMB evaluated (`parList()` defaults to `last.par`), which
  # sdreport() leaves off the optimum: the AME of a negative binomial
  # fit departed from the derivative of predict() by 4e-6 to 1e-5
  # (relative), and moved with the object's history. They are held at
  # the optimum for the call, and the fit is left as it came.
  if (inherits(model, "glmmTMB")) {
    env <- model$obj$env
    if (is.environment(env) && !is.null(env$last.par.best)) {
      old <- env$last.par
      env$last.par <- env$last.par.best
      on.exit(env$last.par <- old, add = TRUE)
    }
  }
  args <- list(...)
  .ame_forget()
  scale <- .ame_scale(model)
  own <- .ame_coef_class(model)
  if (!is.null(own)) {
    class(model) <- c(own, class(model))
    args$type <- args$type %||% scale
  }
  old_classes <- options(
    marginaleffects_model_classes = unique(c(
      getOption("marginaleffects_model_classes"),
      own,
      "spicy_s4_fit"
    ))
  )
  on.exit(options(old_classes), add = TRUE)
  if (isTRUE(args$vcov)) {
    args$vcov <- .ame_fit_vcov(model)
  }
  data <- args$newdata %||% .ame_model_data(model)
  read <- .ame_without_wide(model, data)
  if (!is.null(read)) {
    model <- read$model
    data <- read$data
    args["newdata"] <- list(if (!is.null(args$newdata)) data)
  }
  vars <- .ame_without_constants(model, args$variables, data)
  args["variables"] <- list(vars)
  # The fit itself, out of the envelope of a marginal AME of a mixed fit
  # (.ame_re_envelope()).
  fit <- if (inherits(model, .AME_RE_CLASS)) model$fit else model
  # Each level is compared with the reference of the term that holds the
  # variable, `relevel(g, "b")`, not with the first level of the data.
  own <- .on_own_levels(model, data, fit)
  if (own$moved) {
    model <- own$fit
    args$newdata <- data <- own$data
    if (utils::packageVersion("marginaleffects") >= "1.0.0") {
      model <- marginaleffects::set_modeldata(model, data)
    }
  }
  named <- .ame_naming_na(model, data)
  if (!is.null(named)) {
    model <- named$model
    data <- named$data
    args["newdata"] <- list(if (!is.null(args$newdata)) data)
  }
  by_level <- if (utils::packageVersion("marginaleffects") >= "1.0.0") {
    .ame_by_class(data, fit)
  }
  if (length(by_level) > 0L) {
    # .ame_renamed() gives them another name: they are asked for by it.
    vars <- intersect(vars %||% .ame_predictors(fit), names(data))
    args["variables"] <- list(vars)
  }
  # Before marginaleffects 1.0.0 (set_modeldata()), those alone it refuses.
  before <- utils::packageVersion("marginaleffects") < "1.0.0"
  classed <- Filter(
    function(v) {
      .ame_is_classed(data[[v]]) && !(before && is.numeric(data[[v]]))
    },
    unique(vars %||% .ame_predictors(fit))
  )
  if (length(classed) > 0L) {
    numbers <- .ame_on_numbers(
      model,
      data,
      classed,
      args[names(args) == "type"]
    )
    if (is.null(numbers)) {
      stop(
        sprintf(
          paste0(
            "marginaleffects computes no slope for `%s`, of class `%s`. ",
            "Put it in the data as a number (`as.numeric()`) or as a ",
            "factor, and refit the model."
          ),
          classed[1L],
          class(data[[classed[1L]]])[1L]
        ),
        call. = FALSE
      )
    }
    model <- numbers[[1L]]
    args$newdata <- numbers[[2L]]
  }
  if (inherits(model, "spicy_glmmTMB_free") && is.data.frame(data)) {
    .check_glmmTMB_free(model, args$newdata %||% data)
  }
  data <- args$newdata %||% data
  # A matrix of the data goes by its columns (R/regression_ame_matrix.R).
  matrices <- .ame_on_columns(model, data, fit)
  if (!is.null(matrices)) {
    vars <- .ame_matrix_vars(vars %||% .ame_predictors(fit), matrices)
    if (length(vars) == 0L) {
      return(NULL)
    }
    model <- matrices$model
    data <- matrices$data
    args["variables"] <- list(vars)
    args["newdata"] <- list(if (!is.null(args$newdata)) data)
  }
  # marginaleffects rebuilds its call from the expressions it is given
  # and evaluates them in its caller, so each argument is bound to its
  # own name where the call runs.
  ask <- function(fun, model, a) {
    cl <- as.call(c(
      list(fun, quote(model)),
      stats::setNames(lapply(names(a), as.name), names(a))
    ))
    # The Jacobian and what marginaleffects read in the model stay in the
    # table.
    old <- options(marginaleffects_lean = FALSE)
    on.exit(options(old), add = TRUE)
    # data.table warns about a matrix column of the data, such as a
    # cbind() response stored in one: marginaleffects reads no such column.
    # Its notice, once per session, that the data come from the model
    # frame is said for every table by .warn_ame_on_frame(), and the note
    # of the table says that coefficients were dropped. That a number is
    # compared by level, `factor(k)`, is what its rows show. The data are
    # those of the fit, whatever the number of their columns.
    withCallingHandlers(
      .without_contrasts_dropped(eval(cl, list2env(c(list(model = model), a)))),
      warning = function(w) {
        if (
          any(grepl("setDT", deparse(conditionCall(w)), fixed = TRUE)) ||
            grepl(
              paste0(
                "^(The training data could not be|",
                "The `newdata` data frame has [0-9]+ columns|",
                "The `.*` variable is treated as a categorical|",
                "Some coefficients are `NA`|",
                "Looks like you are using syntactically invalid)"
              ),
              conditionMessage(w)
            )
        ) {
          invokeRestart("muffleWarning")
        }
      }
    )
  }
  # `reduced`: the slope is taken over a reduced step.
  run <- function(fun, more = list(), reduced = FALSE) {
    a <- c(args[setdiff(names(args), names(more))], more)
    asked <- .ame_renamed(model, a, names(data), scale, by_level) %||%
      list(model = model, args = a)
    ask_own <- function(...) .saying_own_names(ask(...), asked$own)
    tab <- ask_own(fun, asked$model, asked$args)
    axes <- .ame_axes(tab, model, reduced)
    tab <- if (is.null(axes)) {
      .ame_zero_se(tab, asked$args)
    } else {
      .ame_on_axes(tab, asked$model, axes, ask_own, fun, asked$args)
    }
    if (!is.null(asked$own)) {
      tab$term <- .renamed(tab$term, asked$own)
    }
    .ame_hold_no_se(tab$term, attr(tab, "spicy_no_se"))
    tab
  }
  slope <- identical(ame_type, "slope")
  w <- if (!slope) gap_wts %||% args$wts
  # The same number of trials in every row weights nothing in the average,
  # and counts in the standard deviation.
  if (!slope && !is.numeric(w) && !.is_design_fit(fit)) {
    w <- .ame_row_wts(fit)
    if (!is.null(w) && !.reg_trials_weights(fit, w)) w <- NULL
  }
  trials <- is.numeric(w) && .reg_trials_weights(fit, w)
  # The predictors read through a transform, or whose values make the default
  # step unsafe: is it good for their slope, or does their comparison exist
  # (.ame_step_for())? One that fails is left out of the call, and has a
  # table of its own (`parts`): its slope over another step, or rows
  # .ame_guard_step() empties.
  all_vars <- unique(vars %||% .ame_predictors(fit))
  checked <- .ame_step_vars(fit, all_vars, data, slope, matrices$plain)
  found <- .ame_find_steps(
    checked,
    model,
    data,
    args,
    gap = if (!slope) function(x) .ame_gap_size(x, ame_type, w, trials)
  )
  apart <- names(found)
  parts <- .ame_parts_of_steps(
    # A variable of an offset alone has no row.
    if (length(found) > 0L) {
      found[setdiff(apart, .offset_only_vars(fit))]
    },
    model,
    data,
    run
  )
  # avg_slopes() of the variables but `out`, called as it is without them.
  slopes_without <- function(out) {
    if (length(out) == 0L) {
      return(run(quote(marginaleffects::avg_slopes)))
    }
    left <- setdiff(intersect(all_vars, names(data)), out)
    if (length(left) > 0L) {
      run(quote(marginaleffects::avg_slopes), list(variables = left))
    }
  }
  if (slope) {
    return(.ame_stack(slopes_without(apart), parts))
  }
  # The slopes say which variables are continuous. Those checked are known
  # to be, and their slope may not exist where their comparison does.
  slopes <- slopes_without(checked)
  cont <- c(
    unique(as.character(slopes$term[slopes$contrast %in% "dY/dX"])),
    setdiff(checked, apart)
  )
  if (length(cont) == 0L) {
    return(.ame_stack(slopes, parts))
  }
  terms <- unique(c(as.character(slopes$term), cont))
  variables <- stats::setNames(rep(list(NULL), length(terms)), terms)
  variables[cont] <- list(.ame_gap(ame_type, w, trials))
  .ame_stack(
    run(
      quote(marginaleffects::avg_comparisons),
      list(variables = variables)
    ),
    parts
  )
}

# A model and its data, attached to it, with the level NA of a factor called
# "NA", as the table names it (.level_names()). marginaleffects gives a
# missing value to the rows it puts at that level. Most classes find the
# level again in the `xlevels` of the fit. The predict() of those below drops
# or refuses these rows, as `i()` of fixest does. NULL when no factor has
# such a level.
.ame_naming_na <- function(model, data) {
  lost_by <- c("gam", "gls", "lme", "mblogit", "mmrm", "multinom", "nls", "rms")
  held <- names(Filter(function(x) anyNA(levels(x)), as.list(data)))
  if (inherits(model, "fixest")) {
    held <- intersect(held, .fixest_i_vars(model))
  } else if (!inherits(model, lost_by) && !.codes_as_data(model)) {
    return(NULL)
  }
  if (
    length(held) == 0L || utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(NULL)
  }
  # A factor, the levels a fit keeps, or the rows of a contrast matrix.
  name <- function(x) {
    if (is.factor(x)) {
      levels(x) <- .level_names(levels(x))
    } else if (is.character(x)) {
      x <- .level_names(x)
    } else if (!is.null(rownames(x))) {
      rownames(x) <- .level_names(rownames(x))
    }
    x
  }
  # Those of the terms that read such a factor. `addNA(raw)` makes the level
  # of missing values, which are none in the data.
  in_terms <- function(x) {
    for (term in names(x)) {
      if (any(c(term, .ame_row_vars(term)) %in% held)) {
        x[[term]] <- name(x[[term]])
      }
    }
    x
  }
  parts <- Filter(length, unclass(model)[c("xlevels", "xlev", "contrasts")])
  model[names(parts)] <- lapply(parts, in_terms)
  if (is.data.frame(model[["model"]])) {
    model[["model"]] <- in_terms(model[["model"]])
  }
  if (inherits(model, "mmrm")) {
    model$tmb_data$full_frame <- in_terms(model$tmb_data$full_frame)
  }
  if (inherits(model, "rms")) {
    model$Design$parms <- in_terms(model$Design$parms)
  }
  data <- in_terms(data)
  list(model = marginaleffects::set_modeldata(model, data), data = data)
}

# A model and its data, attached to it, with the character variables of its
# terms as factors, for a class whose predict() codes a variable by its values
# on the rows it is given (.codes_as_data()): a contrast puts them all at one
# level. NULL without such a variable, and before marginaleffects 1.0.0
# (set_modeldata()).
.ame_text_as_factors <- function(model, data) {
  if (
    !.codes_as_data(model) || utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(NULL)
  }
  read <- Filter(is.name, .terms_variables(.spicy_get_terms(model)))
  read <- vapply(read, as.character, "")
  text <- Filter(function(v) is.character(data[[v]]), read)
  if (length(text) == 0L) {
    return(NULL)
  }
  data[text] <- lapply(data[text], factor)
  list(model = marginaleffects::set_modeldata(model, data), data = data)
}

# A clm fit with the outcome its formula computes, `cut(y, 3)`, read under
# that name. predict() puts the categories in a column so named, then evaluated
# the call again, on a `y` marginaleffects takes out of the data. The name of
# its class is another one: marginaleffects refuses an outcome `factor(y)` by
# that name.
.ame_clm_outcome <- function(fit) {
  tt <- if (inherits(fit, "clm")) fit$terms
  at <- attr(tt, "response")
  if (is.null(tt) || !is.call(attr(tt, "variables")[[at + 1L]])) {
    return(fit)
  }
  named <- as.character(attr(tt, "variables"))[at + 1L]
  read <- attr(tt, "predvars") %||% attr(tt, "variables")
  read[[at + 1L]] <- as.name(named)
  attr(tt, "predvars") <- read
  names(attr(tt, "dataClasses"))[at] <- .reg_tick_names(named)
  fit$terms <- tt
  fit
}

# The predictions of a polr, svyolr or clm fit, one group of rows per category,
# under the names of the model. marginaleffects (1.0.0) looks them up among the
# levels of the outcome in the data, where a category the formula renames,
# `factor(k, labels = c("L", "M", "H"))`, has no name.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_ordinal <- function(model, type, ...) {
  # marginaleffects takes `type` from the first class, unknown to it: this one,
  # or one put before it (.ame_coef_class()).
  own <- class(model)
  class(model) <- own[-seq_len(match("spicy_ordinal", own))]
  p <- marginaleffects::get_predict(model, type = .ame_scale(model), ...)
  lev <- .outcome_levels(model)
  p$group <- factor(rep(lev, each = nrow(p) / length(lev)), levels = lev)
  p
}

# Does the call `term` make classes of the variable `v` of `data`? Each of them
# holds one value, or none holds a number just beside the values: `factor(k,
# labels = c("lo", "lo", "hi"))` joins them one by one, `cut(k, 3)` by their
# size. A comparison, `k > 2`, is a threshold (.ame_step_check()).
.reads_classes <- function(term, v, data, fit) {
  classes <- function(d) {
    x <- .term_values(term, d, fit)
    if (is.factor(x) || is.character(x)) as.character(x)
  }
  x <- classes(data)
  value <- data[[v]]
  if (.ame_is_number(value)) {
    value <- .ame_number(value)
  }
  value <- match(value, value)
  if (length(x) != nrow(data)) {
    return(FALSE)
  }
  if (all((value == value[match(x, x)])[!is.na(x)])) {
    return(TRUE)
  }
  # The rows twice, their number moved the second time. A term that reads a
  # vector kept out of the data has no value there.
  first <- seq_along(x)
  read <- intersect(all.vars(str2lang(term)), names(data))
  d <- data[c(first, first), read, drop = FALSE]
  if (!is.numeric(d[[v]]) || length(classes(d)) != nrow(d)) {
    return(FALSE)
  }
  moved <- as.numeric(d[[v]])
  moved[-first] <- moved[-first] + .ame_default_step(moved)
  attributes(moved) <- attributes(d[[v]])
  d[[v]] <- moved
  x <- classes(d)
  beside <- x[-first][!is.na(data[[v]])]
  !any(stats::na.omit(beside) %in% x[first])
}

# The numbers of `data` that a term of `fit` reads as classes, `a` and `b` of
# `interaction(a, b)`, `k` of `relevel(factor(k), "2")`: by name, the values
# their AME compares. marginaleffects moves a number by a fraction, which is no
# class: .ame_renamed() gives it a factor, and the fit its number. The
# reference of the term that names the values comes first. Not a number that
# marginaleffects compares by value itself: 0 and 1, which it gives without
# their labels, or the `k` of `factor(k)`, whose smallest value is then the
# reference.
.ame_by_class <- function(data, fit, vars = names(data)) {
  held <- .ame_held(fit)
  # The terms that read the number `v`, and whether each makes classes of it.
  # `strata()` has no coefficient.
  reads <- function(e, v) {
    if (!v %in% all.vars(e)) {
      return(NULL)
    }
    if (is.call(e) && .call_name(e) %in% .FORMULA_SIGNS) {
      return(unlist(lapply(.call_args(e), reads, v = v)))
    }
    term <- deparse1(e)
    classes <- is.call(e) &&
      !.call_is(e, "strata") &&
      .reads_classes(term, v, data, fit)
    stats::setNames(classes, term)
  }
  # Does the term read the same classes in the number without its labels?
  plain <- function(term, v) {
    d <- data[intersect(all.vars(str2lang(term)), names(data))]
    now <- replace(d, v, list(as.numeric(d[[v]])))
    identical(.term_values(term, d, fit), .term_values(term, now, fit))
  }
  out <- list()
  for (v in intersect(vars, unlist(lapply(held, all.vars)))) {
    x <- data[[v]]
    if (!is.numeric(x) || NCOL(x) > 1L) {
      next
    }
    # A matrix of one column, or an array of one dimension, is the vector it
    # holds. haven refuses `dim<-` on a labelled number.
    attr(x, "dim") <- NULL
    classes <- unlist(lapply(held, reads, v = v))
    terms <- unique(names(classes)[classes])
    if (
      length(terms) == 0L ||
        all(x[!is.na(x)] %in% 0:1) && all(vapply(terms, plain, NA, v = v))
    ) {
      next
    }
    named <- Filter(function(r) r$variable == v, .term_references(fit, data))
    values <- if (length(named) > 0L) {
      own <- as.character(.term_values(names(named)[1L], data, fit))
      at <- match(c(named[[1L]]$reference, named[[1L]]$levels), own)
      unique(x[stats::na.omit(at)])
    } else {
      sort(unique(x))
    }
    found <- paste0(c("factor(", "as.factor("), v, ")")
    if (!any(terms %in% found) || !values[1L] %in% min(x, na.rm = TRUE)) {
      out[[v]] <- values
    }
  }
  out
}

# A number under a class: a date, a difftime, a quarter, the counts of
# `table(g)[g]`. Labels and `I()` make no other class of it.
.ame_is_classed <- function(x) {
  plain <- c(
    c("AsIs", "labelled", "haven_labelled", "haven_labelled_spss"),
    c("vctrs_vctr", "double", "integer", "numeric")
  )
  is.object(x) &&
    typeof(x) %in% c("double", "integer") &&
    !is.factor(x) &&
    !is.matrix(x) &&
    length(setdiff(class(x), plain)) > 0L
}

.ame_is_number <- function(x) is.numeric(x) || .ame_is_classed(x)

# The number under the class of `x`, for the class that has no as.numeric().
.ame_number <- function(x) {
  tryCatch(as.numeric(x), error = function(e) as.numeric(unclass(x)))
}

# `x` moved by `by` under its class, whose own arithmetic may round, as that
# of a month does.
.ame_shifted <- function(x, by) {
  moved <- .ame_number(x) + by
  attributes(moved) <- attributes(x)
  moved
}

# marginaleffects fails on many of these classes: the model on the numbers of
# the columns `classed`, when it predicts as the fit does. NULL otherwise.
.ame_on_numbers <- function(model, data, classed, dots = list()) {
  # set_modeldata() came with marginaleffects 1.0.0.
  if (utils::packageVersion("marginaleffects") < "1.0.0") {
    return(NULL) # nocov
  }
  at <- function(m, d) .ame_predicted(m, d, dots)
  nd <- replace(data, classed, lapply(data[classed], .ame_number))
  tryCatch(
    {
      m <- marginaleffects::set_modeldata(model, nd)
      # predict() compares the variables with the classes of the terms.
      m <- .map_terms(m, function(tt) {
        classes <- attr(tt, "dataClasses")
        classes[names(classes) %in% classed] <- "numeric"
        attr(tt, "dataClasses") <- classes
        tt
      })
      if (isTRUE(all.equal(at(model, data), at(m, nd)))) list(m, nd)
    },
    error = function(e) NULL
  )
}

# The classes of a fit whose coefficients marginaleffects reads wrong, for
# the methods below; NULL for any other fit.
#   * marginaleffects takes the coefficients of a glmmTMB fit from fixef(),
#     and writes them by position at the head of `fit$fit$par`, which holds
#     the estimated parameters: beta, betazi, betadisp, then the others.
#     With an aliased coefficient (NA in fixef()), or one that `map` holds
#     or makes equal to another, there are too many, and the last ones fell
#     on other parameters or beyond them. Under a `map` whose labels are not
#     sorted, each fell on the parameter of another. One coefficient per
#     parameter is kept, in the order of these (.glmmTMB_free_coefs()). The
#     variance follows: that of the fit has a row for each parameter, one
#     that `map` holds included, as the degrees of freedom of a t family.
#     The penalized coefficients of a smooth are random effects for glmmTMB:
#     marginaleffects holds them, although their sum with the others is what
#     the data estimate, and the standard error of the AME was up to seven
#     times too large. They come after the others, with their variance
#     (.glmmTMB_smooth_vcov()).
#     Under `re.form = NA`, predict() sets the random effects of the
#     conditional part to zero and those of the zero-inflation, or of the
#     dispersion of a truncated family, to their estimates.
#   * insight takes the backticks off a coefficient (`` `my sex`m ``). The
#     variance no longer matched it by name, and a moved coefficient was
#     lost or added to the fit beside its own: no AME, or one without its
#     standard error. They keep the names of the fit.
.ame_coef_class <- function(model) {
  if (isS4(model) || inherits(model, "clm")) {
    return(NULL)
  }
  tmb <- inherits(model, "glmmTMB")
  b <- if (tmb) unlist(glmmTMB::fixef(model)) else .ame_own_coefs(model)
  c(
    if (tmb && .glmmTMB_needs_free(model)) "spicy_glmmTMB_free",
    if (any(grepl("`", names(b), fixed = TRUE))) "spicy_ticked_coefs"
  )
}

.glmmTMB_needs_free <- function(fit) {
  at <- unname(.glmmTMB_ranks(fit))
  !identical(at, seq_along(at)) ||
    length(.glmmTMB_smooth_coefs(fit)) > 0L ||
    any(c("bzi", "bdisp") %in% names(fit$obj$env$last.par.best))
}

# The coefficients as the fit names them, those of the two parts of a
# zero-inflated or hurdle model in one vector.
.ame_own_coefs <- function(model) {
  if (inherits(model, c("zeroinfl", "hurdle"))) {
    stats::coef(model)
  } else if (inherits(model, "multinom")) {
    .multinom_coef_vector(model)
  } else {
    model[["coefficients"]]
  }
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_ticked_coefs <- function(model, ...) {
  b <- NextMethod()
  own <- names(.ame_own_coefs(model))
  at <- match(names(b), gsub("`", "", own, fixed = TRUE))
  names(b)[!is.na(at)] <- own[at[!is.na(at)]]
  b
}

#' @exportS3Method marginaleffects::get_vcov
#' @noRd
get_vcov.spicy_ticked_coefs <- function(model, ...) {
  V <- NextMethod()
  own <- names(marginaleffects::get_coef(model))
  # As insight writes them, a component of glmmTMB ahead or not.
  bare <- function(x) {
    x <- sub("^disp~", "d~", sub("^cond~", "", x))
    gsub("`", "", x, fixed = TRUE)
  }
  at <- match(bare(own), bare(rownames(V)))
  if (!anyNA(at)) {
    V <- V[at, at, drop = FALSE]
    dimnames(V) <- list(own, own)
  }
  V
}

# The positions in unlist(fixef()) of one coefficient per estimated
# parameter, in the order of `fit$fit$par`.
.glmmTMB_free_coefs <- function(fit) {
  at <- .glmmTMB_ranks(fit)[seq_along(unlist(glmmTMB::fixef(fit)))]
  match(seq_len(max(0L, at, na.rm = TRUE)), at)
}

# The variables of `vars` whose AME no estimated parameter of a glmmTMB fit
# enters: a constant, without a standard error, as the coefficients `map`
# holds. In a linear mean, only the coefficients of the terms of a variable
# enter its AME. In another, all those of the model do, and the variances of
# the random effects in a marginal AME, unless `map` holds the variable at 0
# and it has no random slope. The penalized coefficients of a smooth are
# estimated whatever `map` holds, and enter the AME of its variables.
.glmmTMB_held_ame <- function(fit, vars, ame_re) {
  fam <- stats::family(fit)
  marginal <- identical(ame_re, "marginal")
  truncated <- startsWith(fam$family, "truncated")
  b <- glmmTMB::fixef(fit)[c("cond", "zi", if (truncated) "disp")]
  ranks <- .glmmTMB_ranks(fit)
  at <- ranks[seq_len(sum(lengths(b)))]
  random <- if (marginal) ranks[startsWith(names(ranks), "theta_")]
  curves <- lapply(names(b), function(part) {
    lapply(.glmmTMB_smooth_names(fit, part), .ame_row_vars)
  })
  curves <- unlist(curves)
  if (all(is.na(c(at, random))) && is.null(curves)) {
    return(vars)
  }
  value <- unlist(b)
  held <- is.na(at) & !is.na(value)
  if (!any(held)) {
    return(NULL)
  }
  linear <- fam$link == "identity" && !truncated && length(b$zi) == 0L
  enters <- !is.na(at) | (held & !linear & value != 0)
  # The variables of each coefficient, and those of the random slopes.
  own <- lapply(names(b), function(part) {
    X <- glmmTMB::getME(fit, c(cond = "X", zi = "Xzi", disp = "Xdisp")[[part]])
    f <- stats::formula(fit, fixed.only = TRUE, component = part)
    tt <- stats::terms(f)
    labels <- attr(tt, "term.labels")
    assign <- attr(X, "assign")
    if (is.null(assign)) {
      # The design with a smooth: its columns come after those of the others.
      labels <- labels[!startsWith(labels, "s(")]
      f <- stats::reformulate(c(attr(tt, "intercept"), labels))
      assign <- attr(
        stats::model.matrix(f, stats::model.frame(fit)),
        "assign"
      )
    }
    term <- c("1", labels)[assign + 1L]
    lapply(term[seq_along(b[[part]])], .ame_row_vars)
  })
  own <- unlist(own, recursive = FALSE)
  slopes <- if (!linear) {
    bars <- lapply(names(b), function(part) {
      .re_findbars(stats::formula(fit, component = part))
    })
    lapply(unlist(bars), function(bar) all.vars(bar[[2L]]))
  }
  setdiff(
    intersect(vars, unlist(own[held])),
    unlist(c(own[enters], slopes, curves))
  )
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_glmmTMB_free <- function(model, ...) {
  b <- NextMethod()[.glmmTMB_free_coefs(model)]
  own <- .glmmTMB_smooth_coefs(model)
  smooth <- unname(model$obj$env$last.par.best[own])
  smooth <- smooth / .glmmTMB_smooth_unit(model, own)
  c(b, stats::setNames(smooth, sprintf("smooth_%d", seq_along(own))))
}

#' @exportS3Method marginaleffects::get_vcov
#' @noRd
get_vcov.spicy_glmmTMB_free <- function(model, vcov = NULL, ...) {
  # No variance asked for, as get_vcov.default() answers it: a matrix, even
  # an empty one, has marginaleffects differentiate the predictions.
  if (isFALSE(vcov)) {
    return(NULL)
  }
  at <- .glmmTMB_free_coefs(model)
  own <- .glmmTMB_smooth_coefs(model)
  V <- if (length(own) > 0L) {
    unit <- .glmmTMB_smooth_unit(model, own)
    by <- rep(c(1, 1 / unit), c(length(at), length(own)))
    .glmmTMB_smooth_vcov(model, own) * outer(by, by)
  } else {
    .fit_vcov(model)[at, at, drop = FALSE]
  }
  nm <- names(marginaleffects::get_coef(model))
  structure(V, dimnames = list(nm, nm))
}

# predict() takes the random effects held by `map` from the last point TMB
# evaluated: the coefficients of the smooths are moved there. marginaleffects
# holds those of the conditional part; those of a smooth of another part are
# held here, and those of its groups at zero under `re.form = NA`.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_glmmTMB_free <- function(
  model,
  ...,
  re.form = NULL,
  newparams = NULL
) {
  env <- model$obj$env
  kept <- env$last.par
  on.exit(env$last.par <- kept)
  own <- .glmmTMB_smooth_coefs(model)
  if (length(own) > 0L && !is.null(newparams)) {
    at <- length(newparams) - length(own) + seq_along(own)
    env$last.par[own] <- newparams[at] * .glmmTMB_smooth_unit(model, own)
    newparams <- newparams[-at]
  }
  for (part in c("zi", "disp")) {
    b <- paste0("b", part)
    at <- which(names(env$last.par) == b)
    # Without a smooth, the part has no column of one.
    held <- seq_along(at) %in% which(.glmmTMB_smooth_columns(model, part))
    if (!is.null(re.form)) {
      env$last.par[at[!held]] <- 0
      held[] <- TRUE
    }
    if (any(held)) {
      model$modelInfo$map[[b]] <- factor(replace(at, held, NA))
    }
  }
  class(model) <- setdiff(class(model), "spicy_glmmTMB_free")
  marginaleffects::get_predict(
    model,
    ...,
    re.form = re.form,
    newparams = newparams
  )
}

# The parts of a glmmTMB fit that enter its mean, which depends on the
# dispersion in a truncated family alone.
.glmmTMB_mean_parts <- function(fit) {
  truncated <- startsWith(stats::family(fit)$family, "truncated")
  c("cond", "zi", if (truncated) "disp")
}

# The penalized coefficients of the smooths that enter the mean of a glmmTMB
# fit: their places among all the parameters TMB evaluates, the random
# effects included.
.glmmTMB_smooth_coefs <- function(fit) {
  all <- names(fit$obj$env$last.par.best)
  places <- lapply(.glmmTMB_mean_parts(fit), function(part) {
    b <- sub("theta", "b", .GLMMTMB_RE_PARS[[part]], fixed = TRUE)
    which(all == b)[.glmmTMB_smooth_columns(fit, part)]
  })
  as.integer(unlist(places))
}

# The unit of the coefficients of the smooths, at `own`, for marginaleffects:
# it moves a coefficient near 0 by 1e-10, which the rounding of the predictions
# hides. In this unit, that is 1e-6 of their mean size.
.glmmTMB_smooth_unit <- function(fit, own) {
  1e4 * max(sqrt(mean(fit$obj$env$last.par.best[own]^2)), 1e-10)
}

# The variance of the free coefficients of a glmmTMB fit and, after them, of
# the coefficients of its smooths, at `own`: their block of the inverse of the
# joint precision of all the parameters, random effects included. glmmTMB keeps
# that of a REML fit. TMB::sdreport() computes that of a fit by maximum
# likelihood, from the variance of the parameters in the fit.
.glmmTMB_smooth_vcov <- function(fit, own) {
  env <- fit$obj$env
  P <- fit$sdr$jointPrecision
  # glmmTMB imports TMB and Matrix: they are installed.
  if (is.null(P)) {
    state <- .glmmTMB_state(env)
    on.exit(list2env(state, env))
    V <- fit$sdr$cov.fixed
    P <- TMB::sdreport(
      fit$obj,
      hessian.fixed = if (!is.null(V)) .inverse_information(V),
      getJointPrecision = TRUE,
      skip.delta.method = TRUE
    )$jointPrecision
  }
  par <- names(env$last.par.best)
  at <- c(which(par %in% c("beta", "betazi", "betadisp")), own)
  one <- outer(seq_along(par), at, "==") + 0
  as.matrix(Matrix::solve(P, one))[at, , drop = FALSE]
}

# The variance of the fit itself for marginaleffects: TRUE, which has it read
# by insight, or that matrix when insight would give another one
# (.altered_by_insight()) and the class of the fit takes a matrix. That of a
# glmmTMB fit, which takes none, goes through .glmmTMB_ame_robust().
.ame_fit_vcov <- function(model) {
  own <- if (!inherits(model, "glmmTMB")) {
    .altered_by_insight(
      insight::get_varcov(model, component = "all", pd_tolerance = NULL)
    )
  }
  if (is.null(own)) {
    return(TRUE)
  }
  # insight names the coefficients without their backticks.
  b <- names(marginaleffects::get_coef(model))
  at <- match(gsub("`", "", b, fixed = TRUE), rownames(own))
  if (!anyNA(at)) {
    own <- structure(own[at, at], dimnames = list(b, b))
  }
  taken <- tryCatch(
    marginaleffects::get_vcov(model, vcov = own),
    error = function(e) NULL
  )
  if (is.null(taken)) TRUE else own
}

# The variance `V` when insight would give the nearest positive definite
# matrix in its place, for an eigenvalue below -1e-8. NULL otherwise, and for
# one that cannot be computed: `V` is evaluated here, without its warnings,
# those of the coefficients. Beside a predictor in very small units, whose
# variance is 1e18, such an eigenvalue is a rounding of the largest, and the
# other variances were lost: standard errors up to 2,000 times too large. In a
# fit that did not converge, the AME had a standard error and a p-value beside
# a coefficient without any.
.altered_by_insight <- function(V) {
  least <- tryCatch(
    suppressWarnings(min(eigen(V, only.values = TRUE)$values)),
    error = function(e) 0
  )
  if (least < -1e-8) V
}

# The error when such a fit, its coefficients written back in its parameters
# as marginaleffects does it, no longer predicts what it predicts: they
# would stand for other parameters.
.check_glmmTMB_free <- function(model, data) {
  p <- marginaleffects::get_predict(
    model,
    newdata = data,
    newparams = marginaleffects::get_coef(model),
    type = "response"
  )
  own <- stats::predict(model, newdata = data, type = "response")
  if (!isTRUE(all.equal(p$estimate, as.numeric(own), tolerance = 1e-8))) {
    stop(
      "the coefficients of the model do not match its estimated parameters.",
      call. = FALSE
    )
  }
}

# The scale marginaleffects takes the AME on, by the first class of the fit,
# when it is not the response: a class put before that one hides it.
.ame_scale <- function(model) {
  switch(
    class(model)[1L],
    clm = "prob",
    spicy_multinom = ,
    polr = ,
    svyolr = "probs",
    lrm = ,
    orm = "fitted",
    Gls = ,
    ols = "lp"
  )
}

# The names `x`, those `to` names replaced by its values.
.renamed <- function(x, to) {
  at <- match(x, names(to))
  x[!is.na(at)] <- to[at[!is.na(at)]]
  x
}

# The names marginaleffects keeps for the columns of its tables, and refuses
# in the data, read by the model or not (its sanity_reserved(), 1.0.0).
.AME_TABLE_COLUMNS <- c(
  "group",
  "term",
  "contrast",
  "by",
  "estimate",
  "std.error",
  "statistic",
  "conf.low",
  "conf.high",
  "p.value",
  "p.value.nonsup",
  "p.value.noninf"
)

# Which of the columns `names` of the data marginaleffects reads as something
# else: those above, any `contrast...`, by whose values it splits the AME, and
# one of the `predictors` whose name holds ":" (`Age: years`), which it takes
# for an interaction and leaves out.
.ame_misread <- function(names, predictors) {
  names %in%
    .AME_TABLE_COLUMNS |
    grepl("^contrast", names) |
    (names %in% predictors & grepl(":", names, fixed = TRUE))
}

# A call of marginaleffects on `model`, its arguments `args`, with other names
# for the `columns` of the data it would misread, and for the numbers
# `by_level` (.ame_by_class()), given as factors. The fit reads the data as
# they are, under their names, `own`, by the method below. NULL without such a
# column.
.ame_renamed <- function(
  model,
  args,
  columns,
  scale = NULL,
  by_level = NULL
) {
  vars <- args$variables
  predictors <- if (is.list(vars)) names(vars) else vars
  own <- columns[.ame_misread(columns, predictors)]
  own <- unique(c(own, intersect(names(by_level), columns)))
  if (length(own) == 0L) {
    return(NULL)
  }
  # nocov start -- set_modeldata() came with marginaleffects 1.0.0
  if (utils::packageVersion("marginaleffects") < "1.0.0") {
    stop(
      sprintf(
        "the AME beside a column named `%s` need marginaleffects 1.0.0 or later.",
        own[1L]
      ),
      call. = FALSE
    )
  }
  # nocov end
  new <- paste0(".spicy_name", seq_along(own))
  to <- stats::setNames(new, own)
  data <- marginaleffects::get_modeldata(model)
  # A number the model reads as classes too, `term + factor(term):x`, was
  # compared by value because `factor()` holds its name.
  fit <- if (inherits(model, .AME_RE_CLASS)) model$fit else model
  classes <- Filter(
    function(v) is.numeric(data[[v]]),
    intersect(own, c(names(by_level), .ame_by_level(fit)))
  )
  values <- lapply(stats::setNames(nm = classes), function(v) {
    x <- by_level[[v]] %||% sort(unique(data[[v]]))
    # 0.3 and 0.1 * 3 are one level, as for factor().
    x[!duplicated(.level_names(x))]
  })
  rename <- function(d) {
    for (v in Filter(function(v) is.numeric(d[[v]]), classes)) {
      # A missing value may be a level, that of `addNA(k)`.
      d[[v]] <- factor(.level_names(d[[v]]), .level_names(values[[v]]))
    }
    names(d) <- .renamed(names(d), to)
    d
  }
  if (is.list(vars)) {
    names(args$variables) <- .renamed(names(vars), to)
  } else if (!is.null(vars)) {
    args$variables <- .renamed(vars, to)
  }
  if (is.data.frame(args$newdata)) {
    args$newdata <- rename(args$newdata)
  }
  args$type <- args$type %||% scale
  if (isS4(model)) {
    model <- structure(list(fit = model), class = "spicy_s4_fit")
  }
  class(model) <- c("spicy_renamed", class(model))
  own <- stats::setNames(own, new)
  attr(model, "spicy_names") <- own
  attr(model, "spicy_values") <- values
  model <- marginaleffects::set_modeldata(model, rename(data))
  list(model = model, args = args, own = own)
}

#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_renamed <- function(model, newdata, ...) {
  own <- attr(model, "spicy_names")
  # marginaleffects puts its own `term` and `contrast` beside the data.
  newdata <- as.data.frame(newdata)
  newdata[intersect(names(newdata), own)] <- NULL
  names(newdata) <- .renamed(names(newdata), own)
  values <- attr(model, "spicy_values")
  for (v in names(values)) {
    newdata[[v]] <- values[[v]][
      match(newdata[[v]], .level_names(values[[v]]))
    ]
  }
  class(model) <- setdiff(class(model), "spicy_renamed")
  marginaleffects::get_predict(model, newdata = newdata, ...)
}

# `expr`, a call of marginaleffects, whose warnings and errors name the
# columns of the data by their own names, `own` (.ame_renamed()).
.saying_own_names <- function(expr, own) {
  said <- function(cnd) {
    text <- conditionMessage(cnd)
    for (new in rev(names(own))) {
      text <- gsub(new, own[[new]], text, fixed = TRUE)
    }
    if (text != conditionMessage(cnd)) text
  }
  withCallingHandlers(
    expr,
    warning = function(w) {
      text <- said(w)
      if (!is.null(text)) {
        warning(text, call. = FALSE)
        invokeRestart("muffleWarning")
      }
    },
    error = function(e) {
      text <- said(e)
      if (!is.null(text)) stop(text, call. = FALSE)
    }
  )
}

# An S4 fit (lme4) in a list, which takes the class above: marginaleffects
# reads the fit.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_s4_fit <- function(model, ...) {
  marginaleffects::get_predict(model$fit, ...)
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_s4_fit <- function(model, ...) {
  marginaleffects::get_coef(model$fit, ...)
}

#' @exportS3Method marginaleffects::set_coef
#' @noRd
set_coef.spicy_s4_fit <- function(model, coefs, ...) {
  model$fit <- marginaleffects::set_coef(model$fit, coefs, ...)
  model
}

#' @exportS3Method marginaleffects::get_vcov
#' @noRd
get_vcov.spicy_s4_fit <- function(model, ...) {
  marginaleffects::get_vcov(model$fit, ...)
}

# The title of the warning of an AME that marginaleffects failed to compute.
.ame_failed <- function(ame_type) {
  sprintf(
    "AME computation via `marginaleffects::%s()` failed%s.",
    if (identical(ame_type, "slope")) "avg_slopes" else "avg_comparisons",
    .ame_where()
  )
}


# ---- Public-internal entry point ------------------------------------------

extract_ame_rows <- function(
  fit,
  vc,
  vcov_type,
  cluster,
  ci_level,
  use_ame_satterthwaite,
  model_id,
  outcome,
  ame_type = .ame_type_in_force()
) {
  why <- .ame_no_predictor(fit)
  if (!is.null(why)) {
    .warn_ame_data_check(fit, why)
    return(empty_coefs_long())
  }
  # Class-aware dispatch (Phase 3 Step 5).
  #
  # For `glm`, AME is on the response scale (E[Y|X] = link^-1(eta)) and
  # therefore nonlinear in beta -- the closed-form `clubSandwich::linear_-
  # contrast()` (Path A) does NOT apply, since its contrast would
  # represent the link-scale AME (= beta for numeric, no link-derivative
  # weighting), not the response-scale AME users expect.
  #
  # We always use marginaleffects for glm. Under CR*, each AME row takes
  # the Satterthwaite df of its delta-method contrast (the Jacobian
  # marginaleffects computed for the SE, passed to
  # `clubSandwich::linear_contrast()`), the rule of Path A.
  #
  # Both paths read the data again from the environment of the fit
  # (marginaleffects, or expand.model.frame() for a transformed
  # predictor of Path A): they must still be those of the fit.
  frozen <- .freeze_terms(fit)
  fit <- frozen$fit
  md <- .ame_model_data(fit)
  # Held before the check, which predicts on the rows of the fit alone.
  held <- .ame_held_in_data(frozen, fit, md)
  fit <- held$fit %||% fit
  md <- held$data %||% md
  rescue <- .ame_formula_env_rescue(fit, md, .ame_data_check(fit, md))
  fit <- rescue$fit
  md <- rescue$data
  held <- .ame_held_in_data(frozen, fit, md)
  if (!is.null(held)) {
    fit <- held$fit
    md <- held$data
    frozen <- held$frozen
  }
  read <- .ame_without_wide(fit, md)
  fit <- read$model %||% fit
  md <- read$data %||% md
  why <- .ame_formula_extracts(fit) %||%
    rescue$why %||%
    .ame_frame_lacks(fit, md) %||%
    .ame_wts_unaligned(fit, if (is.data.frame(md)) nrow(md)) %||%
    .ame_matrix_homonym(fit, md) %||%
    .freeze_refusal(frozen, fit, md)
  if (!is.null(why)) {
    .warn_ame_data_check(fit, why)
    return(empty_coefs_long())
  }
  .ame_refuse_matrices(fit, md)
  # vcov() of an lm is NA for an aliased coefficient, which gave NA to the
  # SE of every AME, and for all of them without a residual df: no SE. A
  # matrix without NA is left whole: `[` takes the class of a clubSandwich
  # one, which the Satterthwaite df of the AME read.
  known <- !is.na(diag(vc))
  if (!all(known)) {
    vc <- if (any(known)) vc[known, known, drop = FALSE] else FALSE
  }
  newdata <- .ame_drop_empty_levels(fit, md) %||% if (!is.null(held)) md
  offset_in <- .ame_offset_in_data(fit, newdata %||% md)
  fit <- offset_in$fit %||% fit
  newdata <- offset_in$data %||% newdata
  # The rows of zero weight are not observations of the model
  # (.ame_positive_data()).
  newdata <- .ame_positive_data(fit, newdata %||% md) %||% newdata
  if (
    !is.null(attr(newdata, "spicy_positive")) &&
      utils::packageVersion("marginaleffects") >= "1.0.0"
  ) {
    fit <- marginaleffects::set_modeldata(fit, newdata)
  }
  # A predictor whose prediction jumps has no slope (.ame_guard_step()).
  step_data <- newdata %||% md
  done <- function(rows) {
    .warn_ame_on_frame(md, rows$estimate, fit)
    rows <- .ame_drop_held(.ame_in_formula_order(rows, fit), frozen)
    .ame_guard_step(rows, fit, step_data, ame_type)
  }
  if (inherits(fit, "glm")) {
    return(done(
      extract_ame_glm(
        fit,
        vc,
        vcov_type,
        cluster,
        ci_level,
        model_id,
        outcome,
        ame_type = ame_type,
        newdata = newdata
      )
    ))
  }

  # Path A: try Satterthwaite when AME is requested and THIS model has a
  # CR* matrix (`use_ame_satterthwaite` is set for the whole table when
  # any model has one). The rows carry the attribute
  # "ame_satterthwaite", which the note reads. Under "CR1S" the contrast
  # takes the t(G - 1) of the coefficients (Stata's `regress,
  # vce(cluster)`), and the note has no AME sentence.
  if (
    isTRUE(use_ame_satterthwaite) &&
      !.df_in_force() &&
      is.character(vcov_type) &&
      startsWith(vcov_type, "CR") &&
      !is.null(cluster)
  ) {
    cr1s <- identical(vcov_type, "CR1S")
    rows <- tryCatch(
      extract_ame_satterthwaite(
        fit,
        vcov_type,
        cluster,
        ci_level,
        model_id,
        outcome,
        ame_type = ame_type,
        test = if (cr1s) "naive-t" else "Satterthwaite"
      ),
      error = function(e) e
    )
    if (!inherits(rows, "error")) {
      if (nrow(rows) > 0L && !cr1s) {
        attr(rows, "ame_satterthwaite") <- TRUE
      }
      return(done(rows))
    }
    # Every lm formula has its contrast, so a failure here is
    # unexpected: Path B takes over, with a t-test on the residual
    # degrees of freedom, and the note no longer names Satterthwaite.
    spicy_warn(
      c(
        paste0(
          "AME-Satterthwaite computation failed unexpectedly",
          .ame_where(),
          "; falling back to a t-test on the residual degrees of freedom ",
          "for the AME."
        ),
        "x" = paste0("Reason: ", conditionMessage(rows)),
        "i" = paste0(
          "If this is reproducible, please open an issue at ",
          "https://github.com/amaltawfik/spicy/issues -- ",
          "spicy is the only R package offering AME-Satterthwaite ",
          "for `lm`, so unexpected failures are worth reporting."
        )
      ),
      class = "spicy_fallback"
    )
  }
  # Path B: marginaleffects with our vcov matrix + df-aware
  done(
    extract_ame_marginaleffects(
      fit,
      vc,
      vcov_type,
      ci_level,
      model_id,
      outcome,
      ame_type = ame_type,
      newdata = newdata
    )
  )
}


# ---- Path A -- AME-Satterthwaite via clubSandwich (Q14b) -------------------

# For each user-facing predictor (formula term, excluding pure
# interactions), build the closed-form linear contrast that
# represents the AME, pass it to `clubSandwich::linear_contrast()`,
# and format the result as a long-format row.
extract_ame_satterthwaite <- function(
  fit,
  vcov_type,
  cluster,
  ci_level,
  model_id,
  outcome,
  ame_type = "slope",
  test = "Satterthwaite"
) {
  .spicy_require("clubSandwich", "AME-Satterthwaite under CR*")

  # The predictors: the variables of the terms, those of an interaction
  # alone (`x:g`) and of a transform included (`I(x^2)`, `log(x)`,
  # `poly(x, 2)`, `ns(x, 3)` name the variable x). The AME of an lm is
  # linear in the coefficients whatever the formula, so every one of
  # them has its contrast (`build_ame_contrasts_for_predictor()`).
  .ame_forget()
  attr(fit, "spicy_matrices") <- .ame_matrices(fit, .ame_lm_raw_data(fit))
  preds <- .ame_lm_predictor_vars(fit)
  if (length(preds) == 0L) {
    return(empty_coefs_long())
  }

  # Build contrast vectors for each predictor
  contrast_set <- list()
  for (v in preds) {
    contrast_set <- c(
      contrast_set,
      build_ame_contrasts_for_predictor(fit, v, ame_type)
    )
  }
  if (length(contrast_set) == 0L) {
    return(empty_coefs_long())
  }

  # Stack contrasts into a matrix and pass once to linear_contrast()
  contrast_mat <- do.call(rbind, lapply(contrast_set, `[[`, "vector"))
  rownames(contrast_mat) <- vapply(contrast_set, `[[`, character(1), "term_id")
  # What an offset adds to the effect of a predictor it reads: a number,
  # without variance (.ame_lm_coefs()).
  of_fit <- seq_along(stats::coef(fit))
  added <- rowSums(contrast_mat[, -of_fit, drop = FALSE])
  contrast_mat <- contrast_mat[, of_fit, drop = FALSE]
  # A predictor that moves an aliased coefficient alone has no AME. One
  # that moves no coefficient keeps its AME of 0 (a level that a
  # comparison such as `I(g == "b")` does not tell from the reference).
  aliased <- is.na(stats::coef(fit))
  known <- contrast_mat[, !aliased, drop = FALSE]
  lost <- rowSums(known != 0) == 0 &
    rowSums(contrast_mat[, aliased, drop = FALSE] != 0) > 0

  # `clubSandwich::linear_contrast()` returns one row of inference
  # per contrast row. Output columns: Coef, Est, SE, df, CI_L, CI_U
  # (Satterthwaite df). t-stat and p-value are not exported
  # directly -- we compute them from (Est, SE, df) since the
  # transformation is closed-form: t = Est/SE, p = 2 * P(|t| > t_obs)
  # under the t distribution with df_Satt.
  # The matrix is formed again here, from the type: the cluster goes on
  # the rows of clubSandwich's design (.cluster_on_positive_rows()).
  test_result <- clubSandwich::linear_contrast(
    fit,
    vcov = vcov_type,
    cluster = .cluster_on_positive_rows(cluster, fit),
    contrasts = known,
    test = test,
    level = ci_level
  )

  moved <- c("Est", "CI_L", "CI_U")
  test_result[moved] <- test_result[moved] + added
  test_result[lost, c("Est", "SE", "df", "CI_L", "CI_U")] <- NA_real_

  # Build long-format rows. We compute t and p from Est/SE/df.
  factor_meta <- detect_factor_term_meta(fit)
  rows <- lapply(seq_along(contrast_set), function(i) {
    spec <- contrast_set[[i]]
    fmeta <- if (is.null(spec$factor_level)) factor_meta[[spec$term_id]]
    est_i <- test_result$Est[i]
    se_i <- test_result$SE[i]
    df_i <- test_result$df[i]
    t_i <- if (is.na(se_i) || se_i == 0) NA_real_ else est_i / se_i
    p_i <- if (is.na(t_i) || !is.finite(df_i) || df_i <= 0) {
      NA_real_
    } else {
      2 * stats::pt(abs(t_i), df = df_i, lower.tail = FALSE)
    }
    build_one_b_row(
      nm = spec$term_id,
      model_id = model_id,
      outcome = outcome,
      estimate_type = "ame",
      estimate = est_i,
      se = se_i,
      ci_low = test_result$CI_L[i],
      ci_high = test_result$CI_U[i],
      statistic = t_i,
      df = df_i,
      p_value = p_i,
      test_type = "t",
      is_singular = FALSE,
      is_intercept = FALSE,
      is_reference = FALSE,
      # A contrast of levels carries its own metadata: a coefficient of the
      # same name may measure another level, or none
      # (.spicy_factor_codings()).
      factor_term = fmeta$factor_term %||%
        spec$factor_term %||%
        NA_character_,
      factor_level = fmeta$factor_level %||%
        spec$factor_level %||%
        NA_character_,
      factor_level_pos = fmeta$factor_level_pos %||%
        spec$factor_level_pos %||%
        NA_integer_
    )
  })
  do.call(rbind, rows)
}


# ---- Closed-form AME contrast builders (lm linear) ------------------------

# The AME of an lm is c'b for every formula: the design row x(v) is a
# fixed function of the data, so the average change of x(v)'b when v
# moves is the average change of the design row, times b. The design is
# rebuilt on moved data with the terms of the fit, whose `predvars`
# keep the basis of `poly()` / `ns()` / `scale()` as fitted (a formula
# re-evaluated on the moved data would compute another basis).

# The variables of the terms, interactions included, that the data hold
# (a global constant inside `I(x - m)` is not a predictor), offsets apart.
.ame_lm_predictor_vars <- function(fit) {
  trms <- attr(stats::terms(fit), "term.labels")
  vars <- unique(unlist(lapply(trms, function(t) {
    all.vars(str2lang(t))
  })))
  vars <- setdiff(vars, .offset_only_vars(fit))
  matrices <- attr(fit, "spicy_matrices")
  if (!is.null(matrices)) {
    vars <- .ame_matrix_vars(vars, matrices)
  }
  vars[vars %in% names(.ame_lm_raw_data(fit))]
}

# The data the design is rebuilt from, the rows of the model frame but
# those of zero weight (.ame_positive_data()): the model frame itself when
# every variable of the formula is one of its columns, the fit's data with
# the raw variables otherwise (the model frame of `I(x^2)` holds x^2, not x).
# A matrix goes by its columns (.ame_matrices()).
.ame_lm_raw_data <- function(fit) {
  data <- .ame_lm_raw_rows(fit)
  held <- .held_columns(stats::model.frame(fit), attr(fit, "spicy_held"))$data
  data[names(held)] <- held
  data <- .ame_positive_data(fit, data) %||% data
  .split_matrices(data, attr(fit, "spicy_matrices")$columns)
}

.ame_lm_raw_rows <- function(fit) {
  mf <- stats::model.frame(fit)
  tt <- stats::delete.response(stats::terms(fit))
  vars <- unique(c(all.vars(tt), unlist(lapply(.ame_lm_offset(fit), all.vars))))
  if (all(vars %in% names(mf))) {
    return(mf)
  }
  # Without the constants of the formula, found again where it was written.
  extra <- setdiff(vars, names(mf))
  extra <- .ame_without_constants(fit, extra, .ame_model_data(fit))
  if (length(extra) == 0L) {
    return(mf)
  }
  raw <- stats::expand.model.frame(
    fit,
    .reg_tick_names(extra),
    na.expand = FALSE
  )
  rn <- rownames(mf)
  if (all(rn %in% rownames(raw))) {
    return(raw[rn, , drop = FALSE])
  }
  # Rows renamed since the fit: extract_ame_rows() has checked that the
  # data still hold the rows of the fit, in its order
  # (.ame_data_check()).
  if (nrow(raw) == nrow(mf)) {
    return(raw)
  }
  # nocov start: the data check refuses the AME first
  spicy_abort(
    paste0(
      "the data of the fit are no longer those it was fitted on ",
      "(",
      nrow(raw),
      " rows now, ",
      nrow(mf),
      " when fitted)."
    ),
    class = "spicy_internal"
  ) # nocov end
}

# The `offset` argument of an lm, in a list, when it reads a variable of the
# terms: it counts in the effect of that variable, as offset() terms do.
.ame_lm_offset <- function(fit) {
  terms <- stats::delete.response(stats::terms(fit))
  Filter(
    function(e) any(all.vars(e) %in% all.vars(terms)),
    .ame_call_offset(fit)
  )
}

# The model frame of the predictors on `nd`, with the levels and the
# transforms of the fit.
.ame_lm_frame <- function(fit, nd) {
  nd <- .bind_matrices(nd, attr(fit, "spicy_matrices")$columns)
  args <- list(
    stats::delete.response(stats::terms(fit)),
    nd,
    xlev = fit$xlevels,
    na.action = stats::na.pass
  )
  .without_beyond_knots(.without_contrasts_dropped(
    do.call(stats::model.frame, c(args, offset = .ame_lm_offset(fit)))
  ))
}

# The design matrix of a model frame built by `.ame_lm_frame()`, with the
# offset as last column when there is one.
.ame_lm_design <- function(fit, mf) {
  X <- stats::model.matrix(
    stats::delete.response(stats::terms(fit)),
    mf,
    contrasts.arg = fit$contrasts
  )
  cbind(X, "(offset)" = stats::model.offset(mf))
}

# The coefficients of the columns of `.ame_lm_design()`: those of the fit,
# and 1 for its offset.
.ame_lm_coefs <- function(fit) {
  offset <- length(attr(stats::terms(fit), "offset")) > 0L ||
    length(.ame_lm_offset(fit)) > 0L
  c(stats::coef(fit), if (offset) c("(offset)" = 1))
}

# `expr` without the warning bs() gives for values beyond its boundary
# knots, where the smallest and the largest ones are moved: its basis goes on
# as a polynomial there.
.without_beyond_knots <- function(expr) {
  said <- gettext(
    "some 'x' values beyond boundary knots may cause ill-conditioned bases",
    domain = "R-splines"
  )
  withCallingHandlers(expr, warning = function(w) {
    if (conditionMessage(w) == said) {
      invokeRestart("muffleWarning")
    }
  })
}

# The column of the model frame `mf` the effect of the variable `v` is named
# on: `v` itself, or the column that wraps it (`factor(cyl)`, `log(x)`),
# which marginaleffects strips. Not a basis of several columns, `bs(x)` or
# `sm.os(x)`: no coefficient is that of the term, and the effect keeps the
# name of its variable. Nor `I(log(x) - log(z))`, whose coefficient is that of
# neither variable, nor `strata(sex)`, which has none. The survival estimands
# are named by it too.
# `held`, the terms that hold the levels of a variable: those on levels of
# their own (.terms_on_own_levels()), or those .ame_row_columns() gives.
.ame_lm_column <- function(v, mf, held = attr(mf, "held", exact = TRUE)) {
  if (v %in% names(mf)) {
    return(v)
  }
  for (term in names(held)) {
    if (held[[term]]$variable == v) {
      return(term)
    }
  }
  # A name that is not syntactic stands in backticks inside a call.
  at <- lapply(unique(c(v, .reg_tick_names(v))), function(w) {
    grep(paste0("(^|\\()\\Q", w, "\\E(\\)|$)"), names(mf), perl = TRUE)
  })
  at <- Filter(
    function(i) {
      !isTRUE(ncol(mf[[i]]) > 1L) &&
        (.spicy_is_categorical(mf[[i]]) ||
          length(.ame_row_vars(names(mf)[i])) == 1L)
    },
    sort(unlist(at))
  )
  named <- names(mf)[at]
  c(named[!.is_survival_special(named)], v)[[1L]]
}

# The column of the frame `mf` with the levels of `v` that the AME compares:
# a term of `own` or of the `held` of `mf`, or `v` itself, in the data, for a
# variable that its term recodes (`fct_collapse(g)`, `cut(v, quantile(v))`).
# The levels of a number may have other names, one for each value.
.ame_level_column <- function(v, mf, data, own) {
  col <- .ame_lm_column(v, mf, c(own, attr(mf, "held", exact = TRUE)))
  held <- mf[[col]]
  x <- data[[v]]
  kept <- if (col %in% names(own)) {
    TRUE
  } else if (.is_coded(x) && .spicy_is_categorical(held)) {
    .one_to_one(as.character(held), as.character(x))
  } else {
    !.spicy_is_categorical(x) || identical(as.character(held), as.character(x))
  }
  if (kept) col else v
}

# The contrasts of a number whose values a term names, `factor(k, labels =
# c("a", "b"))`, which marginaleffects calls by these values ("2 - 1"), under
# the names of the term. `mf`: the columns of .ame_row_columns(). A term on
# levels of its own has them already.
.ame_label_contrasts <- function(ame_table, fit, mf, data) {
  held <- attr(mf, "held", exact = TRUE)
  data <- data %||% .ame_model_data(fit)
  for (term in names(held)) {
    v <- held[[term]]$variable
    one <- data[!duplicated(data[[v]]), , drop = FALSE]
    values <- .level_names(as.character(one[[v]]))
    named <- .level_names(as.character(.term_values(term, one, fit)))
    i <- which(ame_table$term == v & grepl(" - ", ame_table$contrast))
    if (length(i) == 0L || identical(values, named)) {
      next
    }
    ame_table$contrast[i] <- vapply(
      ame_table$contrast[i],
      function(contrast) {
        level <- .contrast_level(contrast, values)
        against <- substring(contrast, nchar(level) + 4L)
        paste(named[match(c(level, against), values)], collapse = " - ")
      },
      ""
    )
  }
  ame_table
}

# The column an AME row is named after: `col`, unless its contrast moves the
# variable `v` by a number (no "level - reference") and the column holds
# classes of it, `I(v > median(v))`, or compares its 0 and 1 as numbers and
# the column holds TRUE and FALSE, `I(as.logical(v))`: the row is then that
# of `v`.
.ame_moved_column <- function(col, v, contrast, mf, fit) {
  if (grepl(" - ", contrast)) {
    col <- .ame_factor_column(col, v, mf, fit)
    other <- contrast == "1 - 0" && is.logical(mf[[col]])
  } else {
    other <- .spicy_is_categorical(mf[[col]])
  }
  if (other) v else col
}

# The column with the levels of a number `v` that the model reads as it is
# too, `factor(k)` for `factor(k) + k:x`; `col`, that of `v`, for any other
# variable, and beside other levels than its values, `interaction(v, g)`. The
# one contrast of a 0/1 number stays on its own coefficient, that of
# `k + factor(k):x`.
.ame_factor_column <- function(col, v, mf, fit) {
  held <- .ame_lm_column(v, mf[names(mf) != v], attr(mf, "held", exact = TRUE))
  if (
    !is.numeric(mf[[col]]) ||
      !.spicy_is_categorical(mf[[held]]) ||
      !.one_to_one(as.character(mf[[held]]), as.character(mf[[col]]))
  ) {
    return(col)
  }
  binary <- all(mf[[col]] %in% c(0, 1, NA))
  own <- held %in% attr(.spicy_get_terms(fit), "term.labels")
  if (binary && !own) col else held
}

# What the columns of `.ame_lm_frame()` hold, one expression for each.
.ame_lm_expressions <- function(fit) {
  tt <- stats::delete.response(stats::terms(fit))
  c(as.list(attr(tt, "variables"))[-1L], .ame_lm_offset(fit))
}

# Does `v`, or the matrix it is a column of, enter the design only as it
# stands, and no offset? Then the design is linear in v, and one step of any
# size gives the exact slope.
.ame_lm_enters_linearly <- function(fit, v) {
  if (v %in% attr(fit, "spicy_matrices")$plain) {
    return(TRUE)
  }
  expr <- .ame_lm_expressions(fit)
  uses <- vapply(expr, function(e) v %in% all.vars(e), logical(1))
  bare <- vapply(expr, function(e) identical(e, as.name(v)), logical(1))
  any(uses) && !any(uses & !bare)
}

# For one predictor `v`, return a list of contrast specs:
#   list(term_id = "<coef_name>", vector = numeric of length p)
# - numeric v (no interactions or with interactions): one contrast
#   for "AME of v" averaged over the observed data.
# - factor v: k-1 contrasts, one per non-reference level.
build_ame_contrasts_for_predictor <- function(fit, v, ame_type = "slope") {
  data <- .ame_lm_raw_data(fit)
  if (!v %in% names(data)) {
    return(list())
  }
  own <- .terms_on_own_levels(fit, data)
  mf <- .ame_lm_frame(fit, data)
  attr(mf, "held") <- .terms_of_codes(fit, data, own)
  col <- .ame_level_column(v, mf, data, own)
  col <- .ame_factor_column(col, v, mf, fit)
  named <- .reg_tick_as_terms(col, fit)
  # A number read as classes is compared by level, as on the other route.
  by_level <- .ame_by_class(data, fit, v)[[v]]
  if (!is.null(by_level) && !all(by_level %in% 0:1)) {
    data[[v]] <- factor(data[[v]], by_level, exclude = NULL)
  }
  levels_of <- mf[[col]]
  if (is.character(levels_of) || is.logical(levels_of)) {
    levels_of <- factor(levels_of)
  }

  if (.ame_is_number(data[[v]]) && !is.factor(levels_of)) {
    x <- .ame_number(data[[v]])
    # A 0/1 predictor is a contrast of its two values under every
    # `ame_type`, as marginaleffects reports it.
    binary <- all(x %in% c(0, 1))
    w <- .ame_wts_on(fit, data)
    trials <- is.numeric(w) && .reg_trials_weights(fit, w)
    gap <- if (binary) 1 else .ame_gap_size(x, ame_type, w, trials)
    return(list(list(
      term_id = named,
      vector = build_numeric_ame_contrast(
        fit,
        v,
        gap,
        slope = identical(ame_type, "slope"),
        binary = binary
      )
    )))
  }
  # A logical, or a categorical variable held only in a term
  # (`I(g == "b")`), has its levels in the data.
  if (!is.factor(levels_of) && .spicy_is_categorical(data[[v]])) {
    levels_of <- as.factor(data[[v]])
  }
  if (is.factor(levels_of)) {
    lvls <- levels(droplevels(levels_of))
    # Defensive: a factor predictor that survived as a model term always
    # has >= 2 used levels (lm/glm reject single-level factor terms with
    # "contrasts can be applied only to factors with 2 or more levels"),
    # so this guard is not reachable from a fitted model.
    if (length(lvls) < 2L) {
      return(list()) # nocov
    }
    ref <- levels(own[[col]]$values)[1L] %||% lvls[1L]
    out <- list()
    for (lvl in setdiff(lvls, ref)) {
      out[[length(out) + 1L]] <- list(
        term_id = paste0(named, lvl), # match the lm coef naming convention
        vector = build_factor_ame_contrast(fit, v, lvl, ref),
        # Carry factor metadata so extract_ame_satterthwaite() can
        # populate the row's factor_term / factor_level /
        # factor_level_pos columns without depending on a
        # `factor_meta` lookup. The lookup misses for ordered
        # factors (where coef names are .L / .Q and the AME term_id
        # is `paste0(v, lvl)`), causing the renderer to drop the
        # AME row out of its factor group header.
        factor_term = named,
        factor_level = .level_names(lvl),
        factor_level_pos = match(lvl, lvls)
      )
    }
    return(out)
  }
  list() # nocov -- no other class enters the design of an lm
}

# Numeric predictor: c = average over the observations of the change of
# the design row when v moves, so that c'b is the AME (b: the coefficients
# and the 1 of the offset, .ame_lm_coefs()).
# * v that enters the design linearly, or `binary`, the change from 0 to 1
#   marginaleffects reports for a 0/1 predictor: `gap` times the difference
#   of the design between v = 1 and v = 0, exact in any unit.
# * `slope = TRUE` and v inside a transform or an offset: the derivative, by
#   the centered difference with the step of marginaleffects' avg_slopes()
#   (1e-4 times the range of v), exact for a polynomial of degree 2, or
#   the step .ame_step_for() chooses, as the other route does. A
#   contrast of zeros when there is none: .ame_guard_step() empties it.
# * `slope = FALSE`: the change from v to v + gap, the "unit" and "sd"
#   quantities.
build_numeric_ame_contrast <- function(
  fit,
  v,
  gap = 1,
  slope = FALSE,
  binary = FALSE
) {
  data <- .ame_lm_raw_data(fit)
  x <- data[[v]]
  design_at <- function(val, rows = seq_len(nrow(data))) {
    # The labels of a labelled number are read by `haven::as_factor()`.
    mostattributes(val) <- attributes(x)
    nd <- data[rows, , drop = FALSE]
    nd[[v]] <- val
    .ame_lm_design(fit, .ame_lm_frame(fit, nd))
  }
  if (binary || .ame_lm_enters_linearly(fit, v)) {
    all_at <- function(val) replace(unclass(x), TRUE, val)
    d <- gap * (design_at(all_at(1)) - design_at(all_at(0)))
    return(.ame_contrast_row_average(d, fit))
  }
  found <- NULL
  number <- .ame_number(x)
  unsafe <- slope && .ame_unsafe_step(number)
  if (unsafe || length(.ame_irregular(fit, v)) > 0L) {
    b <- .ame_lm_coefs(fit)
    known <- !is.na(b)
    predicted <- function(nd) {
      X <- suppressWarnings(.ame_lm_design(fit, .ame_lm_frame(fit, nd)))
      X[, known, drop = FALSE] %*% b[known]
    }
    found <- .ame_step_for(
      .ame_at_moved(predicted, fit, data, v),
      number,
      .ame_wts_on(fit, data),
      gap = if (!slope) gap
    )
    if (!is.null(found$reason)) {
      .ame_refuse(v, found)
      return(replace(b, TRUE, 0))
    }
  }
  if (slope) {
    h <- found$step %||% .ame_default_step(number)
    d <- (design_at(number + h / 2) - design_at(number - h / 2)) / h
  } else {
    d <- design_at(number + gap) - design_at(number)
  }
  .ame_contrast_row_average(d, fit)
}

# Factor predictor at level `lvl` (vs reference): contrast =
# average over observations of (design row at v = lvl) - (design row
# at v = ref). Captures average effect of switching v from ref to
# lvl while keeping other variables at their observed values. The
# factor is set in the model frame, where `factor(cyl)` is the column, and
# its variable in the data, for the other columns that read it.
build_factor_ame_contrast <- function(fit, v, lvl, ref) {
  data <- .ame_lm_raw_data(fit)
  own <- .terms_on_own_levels(fit, data)
  mf <- .ame_lm_frame(fit, data)
  attr(mf, "held") <- .terms_of_codes(fit, data, own)
  col <- .ame_level_column(v, mf, data, own)
  # The variable of the data at the value that has this level.
  held <- mf[[.ame_factor_column(col, v, mf, fit)]] %||% data[[v]]
  reads <- vapply(.ame_lm_expressions(fit), function(e) v %in% all.vars(e), NA)
  others <- reads & !(names(mf) == col & is.factor(mf[[col]]))
  rows <- seq_len(nrow(data))
  design_at <- function(level) {
    nd <- mf
    if (is.factor(mf[[col]])) {
      nd[[col]] <- factor(
        rep(level, nrow(mf)),
        levels = levels(mf[[col]]),
        exclude = NULL
      )
    }
    if (any(others)) {
      # Above the rows of the data: `factor(v, labels = )` needs every value
      # of `v`.
      both <- data[c(rows, rows), , drop = FALSE]
      both[[v]][rows] <- data[[v]][match(level, as.character(held))]
      nd[others] <- .ame_lm_frame(fit, both)[rows, others, drop = FALSE]
    }
    .ame_lm_design(fit, nd)
  }
  .ame_contrast_row_average(design_at(lvl) - design_at(ref), fit)
}

# Row-averaging step of the closed-form contrasts: weighted by the
# fit's prior weights when present, so Path A matches the wts-weighted
# avg_slopes() average of Path B on weighted fits; plain colMeans()
# otherwise.
.ame_contrast_row_average <- function(m, fit) {
  w <- .spicy_ame_fit_wts(fit)
  if (is.null(w)) {
    return(colMeans(m))
  }
  # Those of the rows of `.ame_lm_raw_data()`.
  w <- w[w > 0]
  # Defensive: the entry of the AME checks that the weights of the fit
  # cover the rows it is averaged over (.ame_wts_unaligned()). Never an
  # unweighted average in their place.
  if (length(w) != nrow(m)) {
    stop("the weights do not match the rows of the model.") # nocov
  }
  colSums(m * w) / sum(w)
}


# ---- Fit weights for the AME averaging step -------------------------------

# man/table_regression.Rd (Weights section): the fit's prior weights
# are extracted automatically for all downstream computations, AME
# included. marginaleffects only weights the avg_slopes() averaging
# step when `wts` is supplied (its default is equal weights), so every
# extractor routes the fit's weights through this helper.
#
# Returns the prior-weights vector (aligned on the estimation rows)
# or NULL when:
#   * the fit carries no weights, or non-numeric ones (nlme's varFunc
#     "weights" are a structure, not case weights);
#   * the weights are constant (a constant-weight average equals the
#     unweighted average).
# Weights that vary but cannot be aligned on the estimation rows signal
# the condition `spicy_ame_wts_unaligned` (.ame_wts_unaligned()): never
# an average with equal weights in their place.
#
# Two alignment quirks are handled here so the vector always matches
# the estimation rows:
#   * under `na.action = na.exclude`, and for any rms fit with a missing
#     value, stats::weights() returns a PADDED vector (NA at each
#     dropped row); the padding is stripped via the fit's na.action so
#     na.omit and na.exclude give the same weighted AME;
#   * MASS::polr stores no weights component (stats::weights() is
#     empty), so the frequency/case weights are recovered from the
#     model frame's "(weights)" column, which is already
#     estimation-row aligned.
.spicy_ame_fit_wts <- function(fit) {
  w <- .ame_row_wts(fit)
  ok <- w[is.finite(w)]
  if (length(ok) == 0L || all(ok == ok[1L])) {
    return(NULL)
  }
  # Weights that vary but cannot be brought back to the rows of the
  # model: no AME, rather than an average with equal weights
  # (.ame_wts_unaligned()).
  if (length(ok) != length(w)) {
    .stop_wts_unaligned()
  }
  as.numeric(w)
}

.stop_wts_unaligned <- function() {
  stop(structure(
    class = c("spicy_ame_wts_unaligned", "error", "condition"),
    list(
      message = "weights not aligned with the rows of the model",
      call = NULL
    )
  ))
}

# The weights of the rows of a fit, equal or not; NULL without weights.
.ame_row_wts <- function(fit) {
  # Survey-design fits average over the POPULATION, not over the
  # sample: the AME under a design is the Horvitz-Thompson estimator of
  # the mean unit-level effect, so the averaging step carries the
  # sampling weights of the analytic sample. marginaleffects does not
  # read them from the design -- its own default is equal weights, and
  # it says so in a warning -- so they are supplied here. Measured on
  # apistrat (weights 15.10 / 20.36 / 44.21), the two averages differ by
  # 3.45% on a continuous predictor. The variance is unaffected: it
  # comes from the delta method on the design vcov either way, which
  # reproduces the replicate variance of the whole AME to under 1%.
  # One per row of .design_ame_data(), 0 outside the domain of a calibrated
  # design.
  if (.is_design_fit(fit)) {
    return(.design_rows(fit)$weights)
  }
  # fixest: weights() pads the rows dropped for NA with NA, while
  # .fixest_weights() has one per row of the estimation sample (the rows
  # of fixest::obs(), those the AME is averaged over: .fixest_ame_rows()).
  # Those of a `lean = TRUE` fit may no longer be found.
  # Otherwise weights(), which for a binomial glm with a cbind()
  # response holds the trials too, without the rows the na.action of
  # the fit lists, whatever its class: `"exclude"` pads weights() with
  # NA at those rows, and so does rms, whose `"delete"` list keeps them
  # in `$omit`.
  w <- if (inherits(fit, "fixest")) {
    tryCatch(.fixest_weights(fit), error = function(e) .stop_wts_unaligned())
  } else if (inherits(fit, c("stanreg", "brmsfit"))) {
    .bayes_fit_weights(fit)$w
  } else if (inherits(fit, "spicy_vglm")) {
    # Times the trials of a binomial fit, or the number of answers of a row
    # of category counts, as weights() of the same glm or multinom.
    as.numeric(fit$s4@prior.weights)
  } else if (inherits(fit, "mblogit")) {
    # The number of answers too, which weights() does not give.
    rowSums(.mblogit_counts(fit))
  } else if (inherits(fit, "glmrob")) {
    .glmrob_weights(fit)
  } else {
    .glmmTMB_binomial_trials(fit) %||%
      tryCatch(stats::weights(fit), error = function(e) NULL)
  }
  if (is.numeric(w) && anyNA(w)) {
    na_act <- tryCatch(stats::na.action(fit), error = function(e) NULL)
    if (is.list(na_act)) {
      na_act <- na_act$omit
    }
    if (length(na_act) > 0L && all(na_act >= 1L & na_act <= length(w))) {
      w <- w[-na_act]
    }
  }
  # MASS::polr stores no weights (weights() is empty), and weights()
  # still padded: the "(weights)" column of the model frame, one value
  # per row of the model by construction.
  if (!is.numeric(w) || length(w) == 0L || anyNA(w)) {
    w_mf <- tryCatch(
      suppressWarnings(stats::model.frame(fit))[["(weights)"]],
      error = function(e) NULL
    )
    if (is.numeric(w_mf) && length(w_mf) > 0L) {
      w <- w_mf
    }
  }
  # No weights, or not case weights (nlme's varFunc is a variance
  # structure).
  if (is.numeric(w) && length(w) > 0L) w
}

# The reason the weights of a fit cannot weight its AME
# (.spicy_ame_fit_wts()), for .warn_ame_data_check(); NULL when they can,
# or when the fit has none. `n`, the rows of the data the AME is
# averaged over, when they are known: a weight for each.
.ame_wts_unaligned <- function(fit, n = NULL) {
  why <- "its weights could not be aligned with the rows of the model."
  w <- tryCatch(
    .spicy_ame_fit_wts(fit),
    spicy_ame_wts_unaligned = function(e) e
  )
  if (
    !inherits(w, "spicy_ame_wts_unaligned") &&
      (is.null(w) || is.null(n) || length(w) == n)
  ) {
    return(NULL)
  }
  structure(
    why,
    hint = paste0(
      "Fit the model on the rows it uses, with a weight for each, ",
      "to obtain its AME."
    )
  )
}


# The trials of a glmmTMB binomial (or beta-binomial) fit whose response
# is cbind(successes, failures): the row sums of the response, times the
# prior weights. glm and glmer weight the AME of such a fit by its
# trials; glmmTMB's weights() returns them since 1.1.15 and NULL before,
# which left the AME unweighted. Read from the response, the number no
# longer depends on the glmmTMB version. NULL for any other fit.
.glmmTMB_binomial_trials <- function(fit) {
  if (
    !inherits(fit, "glmmTMB") ||
      !stats::family(fit)$family %in% c("binomial", "betabinomial")
  ) {
    return(NULL)
  }
  mf <- stats::model.frame(fit)
  resp <- stats::model.response(mf)
  if (!is.matrix(resp) || ncol(resp) != 2L) {
    return(NULL)
  }
  rowSums(resp) * (mf[["(weights)"]] %||% 1)
}


# levels() analog for the AME term-id reconstruction: a logical
# predictor enters the design matrix as a two-level FALSE/TRUE factor
# (single dummy `<var>TRUE`), but levels() on a logical returns NULL.
# A character predictor is coded by model.matrix() as factor(x) --
# default sorted-unique levels -- but model.frame() keeps the column
# as character, where levels() also returns NULL.
.spicy_cat_levels <- function(x) {
  if (is.logical(x)) {
    c("FALSE", "TRUE")
  } else if (is.character(x)) {
    levels(factor(x))
  } else {
    levels(x)
  }
}

# The level a contrast "level - reference" is about, one of `levels`, which
# may hold " - " themselves ("25 - 34").
.contrast_level <- function(contrast, levels) {
  first <- function(level) {
    startsWith(contrast, paste0(level, " - ")) &&
      substring(contrast, nchar(level) + 4L) %in% levels
  }
  Find(first, levels) %||% sub(" - .*$", "", contrast)
}

# Model-frame classes whose AME rows must be grouped like factor
# levels: factor / ordered, logical (single `<var>TRUE` dummy), and
# character (coded as factor by model.matrix(), kept as character by
# model.frame()). Binary NUMERICS stay excluded: marginaleffects also
# reports their contrast as "1 - 0", but the B coefficient row is the
# bare variable name.
.spicy_is_categorical <- function(x) {
  is.factor(x) || is.logical(x) || is.character(x)
}


# The columns the rows of `ame_table` are named on: those of the model frame
# `mf` and, for a predictor it holds only in a term, its categorical column
# of the data the AME were taken on (`I(g %in% lv)`), or its values on the
# levels of that term (`relevel(g, "b")`). Without it, every level of `g` had
# its AME on one row `g`, and the pooling over imputed data sets read the
# first one for all. Their attribute `held`, the terms that take the rows of a
# number (.terms_of_codes()).
.ame_row_columns <- function(mf, fit, data, ame_table) {
  if (is.null(mf)) {
    return(NULL)
  }
  mf <- as.list(mf)
  data <- data %||% .ame_model_data(fit)
  own <- .terms_on_own_levels(fit, data)
  held <- .terms_of_codes(fit, data, own)
  for (term in names(own)) {
    v <- own[[term]]$variable
    if (.ame_lm_column(v, mf) != term) {
      mf[[v]] <- own[[term]]$values
    }
  }
  # The data of a fit without a model frame lack `factor(k)`, whose rows are
  # those of a number `k` that another term reads as it is.
  for (term in setdiff(names(held), names(mf))) {
    if (is.numeric(mf[[held[[term]]$variable]])) {
      mf[[term]] <- .term_values(term, data, fit)
    }
  }
  held <- held[names(held) %in% names(mf)]
  for (term in names(own)) {
    data[[own[[term]]$variable]] <- own[[term]]$values
  }
  # A number compared by value, whose values no term names, has them as
  # levels, `a` of `interaction(a, b)`, or a row of its own when it is 0/1.
  # That of `as.logical(v)` is compared as TRUE and FALSE, on that term.
  coded <- vapply(held, `[[`, "", "variable")
  contrast <- ame_table$contrast
  by_value <- grepl(" - ", contrast) & !contrast %in% "TRUE - FALSE"
  by_value <- setdiff(
    ame_table$term[by_value],
    c(coded, .fixest_i_vars(fit))
  )
  for (v in intersect(by_value, names(data))) {
    x <- data[[v]]
    if (is.numeric(x) && !all(x %in% c(0, 1, NA))) {
      mf[[v]] <- factor(x)
    } else if (
      is.numeric(x) && .spicy_is_categorical(mf[[.ame_lm_column(v, mf)]])
    ) {
      mf[[v]] <- x
    }
  }
  # A term on other levels than its variable does not take its rows, but for
  # one that names the values of a number (.ame_label_contrasts()).
  lone <- Filter(
    function(v) {
      on <- .ame_lm_column(v, mf)
      !v %in% c(names(mf), coded) &&
        (on == v ||
          !identical(.spicy_cat_levels(mf[[on]]), .spicy_cat_levels(data[[v]])))
    },
    unique(as.character(ame_table$term))
  )
  mf <- c(mf, Filter(.spicy_is_categorical, as.list(data)[lone]))
  structure(mf, held = held)
}


# ---- Path B -- AME via marginaleffects (general) ---------------------------

extract_ame_marginaleffects <- function(
  fit,
  vc,
  vcov_type,
  ci_level,
  model_id,
  outcome,
  ame_type = "slope",
  newdata = NULL
) {
  .spicy_require("marginaleffects", "AME extraction")
  .spicy_require("insight", "AME extraction")

  # df argument -- keeps B/AME inference regimes coherent (Q14b)
  df_arg <- if (vcov_type %in% c("bootstrap", "jackknife")) {
    Inf
  } else {
    "residual"
  }

  ame_table <- tryCatch(
    .spicy_avg_ame(
      fit,
      ame_type,
      vcov = vc,
      conf_level = ci_level,
      df = df_arg,
      # Weighted fit: the AME is the weighted average of the unit-level
      # slopes (Rd Weights section); equal weights otherwise.
      wts = .ame_wts_on(fit, newdata) %||% FALSE,
      newdata = newdata
    ),
    error = function(e) {
      spicy_warn(
        c(
          .ame_failed(ame_type),
          "x" = paste0("Reason: ", conditionMessage(e)),
          .ame_empty_level_hint(newdata),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      NULL
    }
  )
  if (is.null(ame_table)) {
    return(empty_coefs_long())
  }
  ame_table <- .ame_with_inference(.drop_offset_ame_rows(ame_table, fit))
  if (nrow(ame_table) == 0L) {
    return(empty_coefs_long())
  }

  # Format marginaleffects rows as our long format. The column
  # `term` in ame_table is the variable name; for factors the
  # contrast level is in `contrast`. We need to reconstruct the
  # coef-style term name for consistency with B rows
  # (e.g., "sex" + "M" -> "sexM").
  factor_meta <- detect_factor_term_meta(fit)
  mf <- .ame_row_columns(stats::model.frame(fit), fit, newdata, ame_table)
  ame_table <- .ame_label_contrasts(ame_table, fit, mf, newdata)

  rows <- lapply(seq_len(nrow(ame_table)), function(i) {
    var_name <- ame_table$term[i]
    contrast_str <- ame_table$contrast[i] %||% NA_character_

    # Resolve `var_name` (as returned by marginaleffects) to the
    # actual column name in `model.frame(fit)`. When the formula
    # uses an inline transform like `factor(cyl)`, marginaleffects
    # strips the wrapper and reports the bare variable ("cyl"),
    # but the model-frame column is "factor(cyl)" and the lm
    # coefficient names follow that wrapper too ("factor(cyl)6").
    # Without this normalization the AME row term_id would be
    # "cyl6" and de-align with the B coefficient row named
    # "factor(cyl)6".
    col_name <- .ame_lm_column(var_name, mf)
    col_name <- .ame_moved_column(col_name, var_name, contrast_str, mf, fit)
    named <- .reg_tick_as_terms(col_name, fit)

    # Reconstruct coef-style term_id ONLY for true categorical
    # (factor / ordered / character / logical) variables.
    # marginaleffects' `contrast` is "lvl - ref" for factors AND
    # for binary numerics like am in {0, 1} (it returns "1 - 0"),
    # which would produce `am1` and de-align with the B coef row
    # named `am`. Anchor on the model-frame class to disambiguate.
    is_factor_var <- .spicy_is_categorical(mf[[col_name]])
    lvls <- .level_names(.spicy_cat_levels(mf[[col_name]]))
    term_id <- if (
      is_factor_var &&
        !is.na(contrast_str) &&
        grepl(" - ", contrast_str)
    ) {
      paste0(named, .contrast_level(contrast_str, lvls))
    } else {
      named
    }
    # The level of a contrast is known: a coefficient of the same name may
    # measure another one, or none (.spicy_factor_codings()).
    fmeta <- if (term_id == named) factor_meta[[term_id]]
    # For ordered factors fit with the default `contr.poly`, the lm
    # coef names are `<var>.L` / `<var>.Q` / ... while marginaleffects
    # emits one AME row per contrast LEVEL (named `<var><level>`).
    # The `factor_meta` lookup keyed on the poly-coef name therefore
    # misses, so we reconstruct factor metadata locally from
    # `col_name` + the level string extracted from `contrast_str`.
    # This serves two purposes:
    #   (1) `lvl_pos` lets us sort AME rows by the factor's actual
    #       `levels()` instead of marginaleffects' alphabetical order.
    #   (2) `factor_term` / `factor_level` populated via the fallback
    #       below let the renderer nest the AME row under the factor
    #       group header (`education:`) with the bare level label,
    #       matching how B rows are nested.
    lvl_str <- NA_character_
    lvl_pos <- NA_integer_
    if (is_factor_var) {
      if (!is.na(contrast_str) && grepl(" - ", contrast_str)) {
        lvl_str <- .contrast_level(contrast_str, lvls)
        lvl_pos <- match(lvl_str, lvls)
      }
    }
    ft_fallback <- if (is_factor_var) named else NA_character_
    fl_fallback <- if (is_factor_var && !is.na(lvl_str)) {
      lvl_str
    } else {
      NA_character_
    }

    row <- build_one_b_row(
      nm = term_id,
      model_id = model_id,
      outcome = outcome,
      estimate_type = "ame",
      estimate = ame_table$estimate[i],
      se = ame_table$std.error[i],
      ci_low = ame_table$conf.low[i],
      ci_high = ame_table$conf.high[i],
      statistic = ame_table$statistic[i],
      df = ame_table$df[i] %||% NA_real_,
      p_value = ame_table$p.value[i],
      test_type = if (identical(df_arg, Inf)) "z" else "t",
      is_singular = FALSE,
      is_intercept = FALSE,
      is_reference = FALSE,
      factor_term = fmeta$factor_term %||% ft_fallback,
      factor_level = fmeta$factor_level %||% fl_fallback,
      factor_level_pos = fmeta$factor_level_pos %||% lvl_pos
    )
    row$`.spicy_var` <- col_name
    row$`.spicy_lvl_pos` <- lvl_pos
    row
  })
  out <- do.call(rbind, rows)
  # Sort within each variable: factor rows by their level position
  # in `levels(mf[[var]])`; non-factor rows keep their input order.
  # Then drop the helper columns.
  if (nrow(out) > 1L) {
    out <- out[
      order(
        match(out$`.spicy_var`, unique(out$`.spicy_var`)),
        out$`.spicy_lvl_pos`,
        na.last = FALSE
      ),
      ,
      drop = FALSE
    ]
    rownames(out) <- NULL
  }
  out$`.spicy_var` <- NULL
  out$`.spicy_lvl_pos` <- NULL
  out
}


# ---- glm path: marginaleffects + optional Satterthwaite-df under CR* -----

# AME extraction for glm. Always uses marginaleffects::avg_slopes()
# (response-scale AME = E[link^-1(eta)] is nonlinear in beta). Inference
# regime by vcov:
#
#   * classical / HC*
#       -> the test summary.glm() reports: t on df.residual when the
#         dispersion is estimated, z (df = Inf) otherwise.
#   * bootstrap / jackknife
#       -> z-asymptotic (df = Inf), as the coefficient rows.
#
#   * CR0-CR3 with cluster
#       -> SE from our `vc` (the CR* type requested); df the
#         Satterthwaite df of the delta-method contrast: the Jacobian of
#         the AME in the coefficients, which marginaleffects computed for
#         the SE, tested by clubSandwich::linear_contrast(), as the
#         contrast of an lm (Path A). t-statistic, p-value and CI rebuilt
#         from (AME, SE_CR, df). Df that are not finite, or a contrast
#         that cannot be tested, put the row on z with a spicy_fallback
#         warning.
extract_ame_glm <- function(
  fit,
  vc,
  vcov_type,
  cluster,
  ci_level,
  model_id,
  outcome,
  ame_type = "slope",
  newdata = NULL
) {
  .spicy_require("marginaleffects", "AME extraction")
  .spicy_require("insight", "AME extraction")

  # Compute AME on the response scale with our vcov, on the reference
  # distribution of the coefficient rows: t on df.residual when summary()
  # reports t (estimated dispersion) under a model-based or HC* matrix, z
  # otherwise and under resampling. For CR* we override below.
  ame_df <- .glm_wald_df(fit, vcov_type)
  ame_table <- tryCatch(
    .spicy_avg_ame(
      fit,
      ame_type,
      vcov = vc,
      conf_level = ci_level,
      df = ame_df,
      # Weighted fit: the AME is the weighted average of the unit-level
      # slopes (Rd Weights section); equal weights otherwise.
      wts = .ame_wts_on(fit, newdata) %||% FALSE,
      newdata = newdata
    ),
    error = function(e) {
      spicy_warn(
        c(
          .ame_failed(ame_type),
          "x" = paste0("Reason: ", conditionMessage(e)),
          .ame_empty_level_hint(newdata),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      NULL
    }
  )
  if (is.null(ame_table)) {
    return(empty_coefs_long())
  }
  use_satt <- startsWith(vcov_type, "CR") &&
    !is.null(cluster) &&
    !.df_in_force() &&
    spicy_pkg_available("clubSandwich")
  # The Jacobian is read before the offset rows go, row for row.
  jac <- if (use_satt) {
    tryCatch(
      .ame_jacobian(ame_table),
      error = function(e) e
    )
  }
  keep <- !as.character(ame_table$term) %in% .offset_only_vars(fit)
  ame_table <- .ame_with_inference(.drop_offset_ame_rows(ame_table, fit))
  if (nrow(ame_table) == 0L) {
    return(empty_coefs_long())
  }
  satt_df <- if (use_satt) {
    .glm_ame_contrast_df(fit, vc, cluster, jac, keep, ame_table)
  }

  factor_meta <- detect_factor_term_meta(fit)
  mf <- .ame_row_columns(stats::model.frame(fit), fit, newdata, ame_table)
  ame_table <- .ame_label_contrasts(ame_table, fit, mf, newdata)

  rows <- lapply(seq_len(nrow(ame_table)), function(i) {
    var_name <- ame_table$term[i]
    contrast_str <- ame_table$contrast[i] %||% NA_character_

    # Resolve `var_name` (as returned by marginaleffects) to the
    # actual model.frame column. Same logic as the lm helper --
    # marginaleffects strips inline transforms like `factor(cyl)`
    # and reports the bare variable.
    col_name <- .ame_lm_column(var_name, mf)
    col_name <- .ame_moved_column(col_name, var_name, contrast_str, mf, fit)
    named <- .reg_tick_as_terms(col_name, fit)

    # Reconstruct coef-style term_id only for true categorical
    # (factor / ordered / character / logical) variables.
    is_factor_var <- .spicy_is_categorical(mf[[col_name]])
    lvls <- .level_names(.spicy_cat_levels(mf[[col_name]]))
    term_id <- if (
      is_factor_var &&
        !is.na(contrast_str) &&
        grepl(" - ", contrast_str)
    ) {
      paste0(named, .contrast_level(contrast_str, lvls))
    } else {
      named
    }
    # The level of a contrast is known: a coefficient of the same name may
    # measure another one, or none (.spicy_factor_codings()).
    fmeta <- if (term_id == named) factor_meta[[term_id]]

    est_i <- ame_table$estimate[i]
    se_i <- ame_table$std.error[i]
    ci_lo_i <- ame_table$conf.low[i]
    ci_hi_i <- ame_table$conf.high[i]
    stat_i <- ame_table$statistic[i]
    p_i <- ame_table$p.value[i]
    df_i <- ame_df
    test_type_i <- if (is.finite(ame_df)) "t" else "z"

    if (!is.null(satt_df) && !is.na(se_i) && se_i > 0) {
      stat_i <- est_i / se_i
      if (is.finite(satt_df[i]) && satt_df[i] > 0) {
        df_i <- satt_df[i]
        p_i <- 2 * stats::pt(abs(stat_i), df = df_i, lower.tail = FALSE)
        crit <- stats::qt(1 - (1 - ci_level) / 2, df = df_i)
        test_type_i <- "t"
      } else {
        df_i <- Inf
        p_i <- 2 * stats::pnorm(abs(stat_i), lower.tail = FALSE)
        crit <- stats::qnorm(1 - (1 - ci_level) / 2)
        test_type_i <- "z"
      }
      ci_lo_i <- est_i - crit * se_i
      ci_hi_i <- est_i + crit * se_i
    }

    # Reconstruct factor metadata locally (same rationale as
    # extract_ame_marginaleffects, see comment there). For ordered
    # factors the coef-based `factor_meta` lookup misses on the
    # level-named AME term_id, and without the fallback below the
    # AME row would (a) sort alphabetically rather than by
    # `levels()`, and (b) lose its factor group header so it
    # renders as a bare `educationUpper secondary` row instead of
    # the nested `  Upper secondary` under `education:`.
    lvl_str <- NA_character_
    lvl_pos <- NA_integer_
    if (is_factor_var) {
      if (!is.na(contrast_str) && grepl(" - ", contrast_str)) {
        lvl_str <- .contrast_level(contrast_str, lvls)
        lvl_pos <- match(lvl_str, lvls)
      }
    }
    ft_fallback <- if (is_factor_var) named else NA_character_
    fl_fallback <- if (is_factor_var && !is.na(lvl_str)) {
      lvl_str
    } else {
      NA_character_
    }

    row <- build_one_b_row(
      nm = term_id,
      model_id = model_id,
      outcome = outcome,
      estimate_type = "ame",
      estimate = est_i,
      se = se_i,
      ci_low = ci_lo_i,
      ci_high = ci_hi_i,
      statistic = stat_i,
      df = df_i,
      p_value = p_i,
      test_type = test_type_i,
      is_singular = FALSE,
      is_intercept = FALSE,
      is_reference = FALSE,
      factor_term = fmeta$factor_term %||% ft_fallback,
      factor_level = fmeta$factor_level %||% fl_fallback,
      factor_level_pos = fmeta$factor_level_pos %||% lvl_pos
    )
    row$`.spicy_var` <- col_name
    row$`.spicy_lvl_pos` <- lvl_pos
    row
  })
  out <- do.call(rbind, rows)
  # Sort within each variable: factor rows by their level position
  # in `levels(mf[[var]])`; non-factor rows keep their input order.
  if (nrow(out) > 1L) {
    out <- out[
      order(
        match(out$`.spicy_var`, unique(out$`.spicy_var`)),
        out$`.spicy_lvl_pos`,
        na.last = FALSE
      ),
      ,
      drop = FALSE
    ]
    rownames(out) <- NULL
  }
  out$`.spicy_var` <- NULL
  out$`.spicy_lvl_pos` <- NULL
  # The note names Satterthwaite only when a row took its df.
  if (any(is.finite(satt_df) & satt_df > 0)) {
    attr(out, "ame_satterthwaite") <- TRUE
  }
  out
}

# The Satterthwaite df of the AME rows of a glm under a CR* matrix `vc`:
# the delta-method contrast `jac` (the Jacobian of the AME in the
# coefficients, its rows those of the AME table before the offset rows
# left, `keep`) tested by clubSandwich::linear_contrast(). Only the df
# are read: the estimate of the contrast is J'b, not the AME. A row whose
# df are not finite, or every row when the contrast cannot be tested,
# takes the normal distribution, with a spicy_fallback warning that
# names them. A row without SE (an aliased coefficient, or no derivative:
# .ame_along_axes()) is left as it is.
.glm_ame_contrast_df <- function(fit, vc, cluster, jac, keep, ame_table) {
  df <- tryCatch(
    {
      if (inherits(jac, "error")) {
        stop(jac)
      }
      J <- jac[keep, , drop = FALSE]
      known <- !is.na(rowSums(J))
      lc <- clubSandwich::linear_contrast(
        fit,
        vcov = vc,
        cluster = cluster,
        contrasts = J[known, , drop = FALSE],
        test = "Satterthwaite"
      )
      replace(rep(NA_real_, nrow(J)), known, as.numeric(lc$df))
    },
    error = function(e) e
  )
  reason <- NULL
  if (inherits(df, "error")) {
    reason <- conditionMessage(df)
    df <- rep(NA_real_, nrow(ame_table))
  }
  se <- ame_table$std.error
  bad <- !(is.finite(df) & df > 0) & !is.na(se) & se > 0
  if (any(bad)) {
    lab <- unique(as.character(ame_table$term[bad]))
    spicy_warn(
      c(
        paste0(
          "The Satterthwaite df of the AME could not be computed",
          .ame_where(),
          "; falling back to a z-test for ",
          paste0("`", lab, "`", collapse = ", "),
          "."
        ),
        "x" = if (!is.null(reason)) paste0("Reason: ", reason)
      ),
      class = "spicy_fallback"
    )
  }
  df
}


# The variables of a fit that appear only inside offset() or strata()
# terms, or in no term, in any of its formulas (conditional,
# zero-inflation, dispersion, ...). Neither has a fitted effect: strata() sets one scale (survreg) or
# one baseline (coxph) per stratum.
.offset_only_vars <- function(fit) {
  v <- .formula_vars(fit, .ame_formulas(fit))
  setdiff(v$off, v$rest)
}

# The variables with an effect in a fit that keeps the `.` of its formula
# ("y ~ . - z", as clm, betareg and zeroinfl do), NULL for any other: insight
# reads no predictor in it but `z`, so avg_slopes() is given their names.
.dot_ame_vars <- function(fit) {
  fo <- .ame_formulas(fit)
  fo <- fo[!startsWith(as.character(names(fo)), "random")]
  if (any(vapply(fo, function(f) "." %in% all.vars(f), NA))) {
    .formula_vars(fit, fo)$rest
  }
}

.ame_formulas <- function(fit) {
  fo <- tryCatch(
    insight::find_formula(fit, verbose = FALSE),
    error = function(e) NULL
  )
  # insight reads that of a tobit in its call, where it is no formula yet.
  if (inherits(fit, "tobit")) {
    fo <- list(conditional = stats::formula(fit))
  }
  # The clusters of a GEE are no term of it.
  if (inherits(fit, "geeglm")) {
    fo$random <- NULL
  }
  # A prediction of fixest reads the regressors, the endogenous ones of a
  # second stage with them, and the fixed effects. insight leaves the
  # endogenous ones out, and takes the instruments for the fixed effects of a
  # fit without any.
  if (inherits(fit, "fixest")) {
    fo <- list(
      conditional = stats::formula(fit, type = "linear"),
      endogenous = if (.fixest_is_iv_second_stage(fit)) fit$iv_endo_fml,
      cluster = if (.fixest_has_fe(fit)) fit$fml_all$fixef
    )
  }
  # terms() takes combined fixed effects, `~ id^year`, for a power: their
  # variables stand for them.
  if ("^" %in% all.names(fo$cluster)) {
    fo$cluster <- stats::reformulate(.reg_tick_names(all.vars(fo$cluster)))
  }
  Filter(function(x) inherits(x, "formula"), unlist(fo))
}

# The variables the formulas `fo` of a fit give an effect (`rest`), and those
# in a term without one, or in no term (`off`).
.formula_vars <- function(fit, fo) {
  off <- rest <- character(0)
  # A `.` some fits keep in their formula ("y ~ . - z") stands for the
  # variables of the model frame, which that of an lme or a gls is not.
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  mf <- if (is.data.frame(mf)) mf
  for (f in fo) {
    if (is.data.frame(mf)) {
      mf[setdiff(all.vars(f), c(".", names(mf)))] <- 0
    }
    tt <- tryCatch(stats::terms(f, data = mf), error = function(e) NULL)
    if (is.null(tt)) {
      next # nocov
    }
    v <- as.list(attr(tt, "variables"))[-1L]
    is_strata <- vapply(
      v,
      function(e) {
        is.call(e) &&
          (identical(e[[1L]], as.name("strata")) ||
            identical(e[[1L]], quote(survival::strata)))
      },
      logical(1)
    )
    # Nor has a variable whose term was taken out (`x + z - z`).
    used <- if (length(labels(tt))) which(rowSums(attr(tt, "factors")) > 0)
    i <- setdiff(
      seq_along(v),
      c(setdiff(used, which(is_strata)), attr(tt, "response"))
    )
    keep <- setdiff(used, which(is_strata))
    off <- c(off, all.vars(as.call(c(quote(list), v[i]))))
    rest <- c(rest, all.vars(as.call(c(quote(list), v[keep]))))
  }
  list(off = off, rest = unique(rest))
}

# The predictors of a clm fit with nominal effects, NULL for any other
# fit. avg_slopes() takes the location and scale predictors on its own
# but a nominal one only when it is named (marginaleffects 1.0.0); its
# AME per category then meets the hand oracle of the tests.
.clm_nominal_ame_vars <- function(fit) {
  if (!inherits(fit, "clm") || is.null(fit$call$nominal)) {
    return(NULL)
  }
  fv <- insight::find_variables(fit)
  unique(unlist(fv[setdiff(names(fv), "response")], use.names = FALSE))
}

# A variable that enters the model only through offset() or strata() has
# no fitted effect, but avg_slopes() reports a slope or a contrast (0,
# without SE) for it: that row goes.
.drop_offset_ame_rows <- function(ame_table, fit) {
  off_only <- .offset_only_vars(fit)
  if (length(off_only) == 0L) {
    return(ame_table)
  }
  ame_table <- as.data.frame(ame_table)
  ame_table[!ame_table$term %in% off_only, , drop = FALSE]
}

.AME_INFERENCE <- c(
  "std.error",
  "statistic",
  "p.value",
  "conf.low",
  "conf.high"
)

# The AME table of marginaleffects with its columns of inference. It leaves
# them out when the variance of the fit is not a number: the AME stand
# without a standard error, as the coefficients do.
.ame_with_inference <- function(ame_table) {
  out <- setdiff(.AME_INFERENCE, names(ame_table))
  if (length(out) > 0L) {
    ame_table <- as.data.frame(ame_table)
    ame_table[out] <- NA_real_
  }
  ame_table
}


# ---- Guard: no average slope across a jump of the prediction ---------------

# A numeric predictor that enters the model through a step (`I(x <= c)`,
# `x > c`, cut(), findInterval(), ifelse()) makes the prediction jump at
# the threshold. The slope dY/dX is not defined there, and the finite
# difference of avg_slopes() gives a number that depends only on the rows
# that fall on the threshold. Under `ame_type = "slope"`, the AME cells of
# such a predictor are left empty, with a warning and a sentence of the
# note (`note_ame_step`, read from `.ame_state$step`). The comparison of
# "unit" and "sd" is defined and stays.

# The calls through which a variable leaves the prediction continuous:
# arithmetic, the smooth transforms and the splines of splines, rms and
# mgcv. Any other call holding the variable sends it to the numerical test.
.AME_SMOOTH_CALLS <- strsplit(
  paste(
    "+ - * / ^ ( I log log1p log2 log10 exp sqrt poly ns bs scale abs",
    "pmin pmax offset rcs lsp pol s te ti t2"
  ),
  " ",
  fixed = TRUE
)[[1L]]

# TRUE when every occurrence of `v` in the expression `e` sits bare or
# inside calls of .AME_SMOOTH_CALLS (`splines::ns()` included).
.ame_smooth_in <- function(e, v) {
  if (!v %in% all.vars(e) || is.name(e)) {
    return(TRUE)
  }
  fn <- e[[1L]]
  if (is.call(fn) && identical(fn[[1L]], as.name("::"))) {
    fn <- fn[[3L]]
  }
  is.name(fn) &&
    as.character(fn) %in% .AME_SMOOTH_CALLS &&
    all(vapply(.call_args(e), .ame_smooth_in, logical(1), v = v))
}

# The calls whose value is piecewise constant in their arguments: a
# variable held only by them moves the prediction by jumps alone, with no
# numerical test needed (cut(x, 3), whose breaks follow the data it is
# evaluated on, defeats that test).
.AME_STEP_CALLS <- c(
  "cut",
  "findInterval",
  "<",
  ">",
  "<=",
  ">=",
  "==",
  "!=",
  "!",
  "&",
  "|",
  "floor",
  "ceiling",
  "round",
  "trunc",
  "sign"
)

# TRUE when every occurrence of `v` in the expression `e` sits inside a
# call of .AME_STEP_CALLS (`base::cut()` included).
.ame_step_in <- function(e, v) {
  if (!v %in% all.vars(e)) {
    return(TRUE)
  }
  if (is.name(e)) {
    return(FALSE)
  }
  fn <- e[[1L]]
  if (is.call(fn) && identical(fn[[1L]], as.name("::"))) {
    fn <- fn[[3L]]
  }
  (is.name(fn) && as.character(fn) %in% .AME_STEP_CALLS) ||
    all(vapply(.call_args(e), .ame_step_in, logical(1), v = v))
}

# Whether the prediction of `fit` (.ame_predicted(), on the scale
# avg_slopes() differentiates) jumps as `v` runs over its observed
# range, the other variables at the values of five rows of `data`
# (regularly spaced, no draw). The prediction is taken at the observed
# values of `v` (at most 100, by quantiles); then each interval between
# two neighbours is cut 6 times into 32 parts, keeping the part whose
# change departs most from the mean change of the 32: the width falls
# to 2^-30 (1e-9) of the first. Under a smooth prediction the change over
# the last part tends to zero with its width (1/32 of the change before
# it); across a jump it stays. A jump is a last change above 1e-6 of the
# total variation of the prediction over the grid (and above 1e-9 of the
# prediction, the rounding) that is more than half of the change before.
.ame_prediction_jumps <- function(fit, data, v) {
  x <- data[[v]]
  xs <- sort(unique(x[is.finite(x)]))
  if (length(xs) > 100L) {
    xs <- unique(stats::quantile(xs, seq(0, 1, length.out = 100L), type = 1))
  }
  rows <- unique(round(seq(1, nrow(data), length.out = min(5L, nrow(data)))))
  nr <- length(rows)
  # The predictions at `X` (a column of values of `v` per point, a row per
  # row of `rows`): a row per row of `rows` and outcome category, category
  # after category.
  pred <- function(X) {
    nd <- data[rep(rows, times = ncol(X)), , drop = FALSE]
    nd[[v]] <- as.vector(X)
    p <- .ame_predicted(fit, nd)
    do.call(rbind, lapply(seq_len(ncol(p)), function(j) matrix(p[, j], nr)))
  }
  k <- length(xs) - 1L
  P <- pred(matrix(xs, nr, k + 1L, byrow = TRUE))
  ng <- nrow(P) / nr
  tv <- rowSums(abs(P[, -1L, drop = FALSE] - P[, -(k + 1L), drop = FALSE]))
  floor <- 1e-9 * apply(abs(P), 1L, max)
  lo <- matrix(xs[-(k + 1L)], nr, k, byrow = TRUE)
  w <- matrix(diff(xs), nr, k, byrow = TRUE)
  ends <- list(P[, -(k + 1L), drop = FALSE], P[, -1L, drop = FALSE])
  for (it in 1:6) {
    w <- w / 32
    Q <- pred(do.call(cbind, lapply(1:31, function(m) lo + m * w)))
    pts <- c(
      ends[1L],
      lapply(1:31, function(m) Q[, (m - 1L) * k + seq_len(k), drop = FALSE]),
      ends[2L]
    )
    d <- simplify2array(lapply(1:32, function(m) pts[[m + 1L]] - pts[[m]]))
    # The part whose change departs most from the mean change, relative
    # to the variation of the prediction, in the category where it does.
    dev <- abs(d - c(rowMeans(d, dims = 2L))) / tv
    dev[!is.finite(dev)] <- 0
    dev <- Reduce(
      pmax,
      lapply(seq_len(ng) - 1L, function(g) {
        dev[g * nr + seq_len(nr), , , drop = FALSE]
      })
    )
    q <- matrix(max.col(matrix(dev, ncol = 32L), "first"), nr, k)
    lo <- lo + w * (q - 1)
    qs <- q[rep_len(seq_len(nr), nr * ng), , drop = FALSE]
    prev <- abs(ends[[2L]] - ends[[1L]])
    for (m in 1:32) {
      ends[[1L]][qs == m] <- pts[[m]][qs == m]
      ends[[2L]][qs == m] <- pts[[m + 1L]][qs == m]
    }
  }
  gap <- abs(ends[[2L]] - ends[[1L]])
  any(gap > 1e-6 * tv & gap > floor & gap > 0.5 * prev, na.rm = TRUE)
}

# The numeric predictors of `fit` whose prediction jumps on `data`, under
# `ame_type = "slope"`: only those that enter a term through a call
# outside .AME_SMOOTH_CALLS are tested (.ame_prediction_jumps()), so a
# model without such a call costs nothing. `data` NULL: the data of the
# fit (.ame_model_data()). A test that fails leaves the
# AME as it is. Each predictor found is named in a warning and recorded
# for the note of the table being built (`.ame_state$step`). A 0/1
# predictor has no slope: its AME is the contrast of its two values.
.ame_step_check <- function(
  fit,
  data,
  ame_type = .ame_type_in_force(),
  among = NULL
) {
  if (!identical(ame_type, "slope")) {
    return(character())
  }
  tt <- stats::delete.response(.spicy_get_terms(fit))
  calls <- as.list(attr(tt, "variables"))[-1L]
  vars <- Filter(
    function(v) !all(vapply(calls, .ame_smooth_in, logical(1), v = v)),
    all.vars(tt)
  )
  # `among`: the predictors that have a slope row. A variable inside
  # factor(), strata() or cluster() has none, and is not tested.
  if (!is.null(among)) {
    vars <- intersect(vars, among)
  }
  if (length(vars) == 0L) {
    return(character())
  }
  # The data, read here only for a model with such a call (a Bayesian fit).
  data <- data %||% .ame_model_data(fit)
  if (!is.data.frame(data)) {
    return(character()) # nocov: the AME has been computed on these data
  }
  # The calls that hold `v`. A term piecewise constant in `v` (a call of
  # .AME_STEP_CALLS around every occurrence) makes the prediction jump
  # unless the test finds no jump: a test that fails then counts as a
  # jump (cut(x, 3) recomputes its breaks on the data it is evaluated on,
  # and predictions() on new data fails on its levels).
  holds <- function(v) Filter(function(e) v %in% all.vars(e), calls)
  step <- Filter(
    function(v) {
      x <- data[[v]]
      if (!.ame_is_number(x) || all(.ame_number(x) %in% c(0, 1, NA))) {
        return(FALSE)
      }
      by_formula <- any(vapply(holds(v), .ame_step_in, logical(1), v = v))
      jumps <- tryCatch(
        suppressWarnings(suppressMessages(
          .ame_prediction_jumps(fit, data, v)
        )),
        error = function(e) if (by_formula) TRUE else FALSE
      )
      isTRUE(jumps)
    },
    intersect(vars, names(data))
  )
  if (length(step) == 0L) {
    return(character())
  }
  # A predictor whose every term holds it through a step (`cut(x, 3)`,
  # `ifelse(x > 3, x, 0)`) has no row of its own: its AME row, which
  # would carry nothing, is dropped, and the warning and the note give the
  # reason of the empty cells of its terms. One that also enters bare or
  # smoothly keeps its row, empty.
  out <- structure(step, drop = .ame_only_in_steps(step, calls))
  if (!is.null(.ame_state$step)) {
    .ame_state$step <- union(.ame_state$step, step)
  }
  spicy_warn(
    c(
      sprintf(
        paste0(
          "No AME for %s%s: the prediction of the model jumps at ",
          "a threshold of %s, where the slope dY/dX is not defined."
        ),
        paste0("`", step, "`", collapse = ", "),
        .ame_where(),
        if (length(step) == 1L) "this predictor" else "each of them"
      ),
      "i" = paste0(
        "Use `ame_type = \"unit\"` for the average effect of a one-unit ",
        "increase, which is defined, or cut the predictor into classes ",
        "before fitting the model."
      ),
      "i" = "The AME cells are left empty."
    ),
    class = "spicy_undefined_stat"
  )
  out
}

# The guard, on AME rows of either shape: the cells of the numbers whose AME
# is not defined are emptied (.ame_undefined()), and the rows that measure
# nothing removed.
.ame_guard_step <- function(rows, fit, data, ame_type) {
  among <- unique(unlist(.ame_rows_vars(rows)[.ame_number_rows(rows)]))
  none <- .ame_undefined(fit, data, ame_type, as.character(among))
  rows <- .ame_drop_unmoved(.ame_blank_step(rows, none), fit)
  .warn_ame_no_se(rows)
  rows
}

# The predictors of `among` whose AME is not defined, named in a warning:
# those whose prediction jumps (.ame_step_check()), then those without a good
# step (.ame_refused_steps()), a jump said once. The attribute `drop`: those
# without a row of their own.
.ame_undefined <- function(fit, data, ame_type, among) {
  jump <- .ame_step_check(fit, data, ame_type, among)
  lost <- .ame_refused_steps(fit, among, jump, ame_type)
  structure(
    c(jump, lost),
    drop = c(attr(jump, "drop"), attr(lost, "drop"))
  )
}

# The AME rows about a number, not about the levels of a factor.
.ame_number_rows <- function(rows) {
  if (is.null(rows$contrast)) {
    is.na(rows$factor_term %||% NA)
  } else {
    !grepl(" - ", rows$contrast)
  }
}

# The variables of `vars` that no term of `calls` holds bare or smoothly:
# they have no row of their own.
.ame_only_in_steps <- function(vars, calls) {
  Filter(
    function(v) {
      of_v <- Filter(function(e) v %in% all.vars(e), calls)
      !any(vapply(of_v, .ame_smooth_in, logical(1), v = v))
    },
    vars
  )
}

# The AME rows without those that measure nothing: a variable whose values
# order the levels of a factor (`reorder(g, age)`), which moves no
# prediction. It has no term and no coefficient of its name, as an aliased
# variable has.
.ame_drop_unmoved <- function(rows, fit) {
  unmoved <- .ame_number_rows(rows) &
    rows$estimate %in% 0 &
    (rows$std.error %||% rows$se) %in% c(0, NA) &
    !rows$term %in%
      gsub(
        "`",
        "",
        c(
          attr(.spicy_get_terms(fit), "term.labels"),
          .spicy_fixed_coef_names(fit)
        )
      )
  if (any(unmoved)) .ame_rows_at(rows, !unmoved) else rows
}

.call_is <- function(e, name) is.call(e) && .call_name(e) == name

# The rows `keep` of an AME table with its attributes (`ame_satterthwaite`).
.ame_rows_at <- function(rows, keep) {
  held <- attributes(rows)[setdiff(
    names(attributes(rows)),
    c("names", "row.names")
  )]
  rows <- rows[keep, , drop = FALSE]
  attributes(rows)[names(held)] <- held
  rows
}

# The variables an AME row is about: its term, or the variable of a
# transformed term that the lm route names as the formula does
# (`log(x)`).
.ame_row_vars <- function(term) {
  term <- as.character(term)
  tryCatch(all.vars(str2lang(term)), error = function(e) term)
}

# The same for each of the AME rows `rows`: for the level of a factor, those of
# the factor. A table of marginaleffects names the variable as the data do:
# `Weight (kg)` is no call.
.ame_rows_vars <- function(rows) {
  if (!is.null(rows$contrast)) {
    return(lapply(rows$term, as.character))
  }
  of <- rows$factor_term %||% rows$term
  lapply(ifelse(is.na(of), rows$term, of), .ame_row_vars)
}

# The AME rows of the predictors `step` emptied: the numeric rows of an
# avg_slopes() table, or the numeric rows of the lm and glm route. The
# rows of the predictors of attr(step, "drop") are removed instead.
.ame_blank_step <- function(rows, step) {
  if (length(step) == 0L) {
    return(rows)
  }
  # A marginaleffects table as a plain data frame; the long rows of the
  # lm and glm route keep their attributes.
  if (!identical(class(rows), "data.frame")) {
    rows <- as.data.frame(rows)
  }
  vars <- .ame_rows_vars(rows)
  on <- function(set) vapply(vars, function(v) any(v %in% set), NA)
  hit <- on(step) & .ame_number_rows(rows)
  rows <- .ame_empty(rows, hit)
  gone <- hit & on(attr(step, "drop"))
  if (any(gone)) .ame_rows_at(rows, !gone) else rows
}

# An AME table with the cells of the rows `hit` empty.
.ame_empty <- function(rows, hit) {
  cols <- intersect(
    names(rows),
    c(
      "estimate",
      "std.error",
      "se",
      "statistic",
      "p.value",
      "p_value",
      "conf.low",
      "conf.high",
      "ci_low",
      "ci_high"
    )
  )
  rows[hit, cols] <- NA_real_
  rows
}


# The AME of an lrm, a polr or a svyolr fit with an offset, whose predict()
# leaves the offset out of a prediction on new data. Each row of the
# avg_slopes() table `ame_table` (a predictor, its contrast, an outcome
# category) is computed again as avg_slopes() computes it, on
# probabilities whose linear predictor keeps the offset: the slope of a
# numeric predictor is the centered difference over 1e-4 times its
# range (or the step .ame_step_for() chooses on these probabilities), the
# effect of a categorical one the difference between two of its levels,
# each averaged over the fit's data with its weights. The probabilities
# are those of each outcome category (an ordinal lrm's tails P(Y >= j)
# differenced, as in .lrm_category_ame()), or P(Y = 1) for a binary lrm.
# The SE are the delta method sqrt(diag(J V J')), J
# the Jacobian of the AME in the coefficients (centered differences) and
# V their variance, `vc` or the model's. Errors when a row cannot be
# rebuilt (a contrast not found, a design that does not match the
# coefficients): the caller then leaves the AME out with a warning.
# Under `ame_type = "unit"` or `"sd"`, a continuous predictor moves from
# its observed value by its gap (`.ame_gap_size()`), as avg_comparisons()
# moves it in `.spicy_avg_ame()`.
.ordinal_offset_ame <- function(
  ame_table,
  fit,
  vc,
  ci_level,
  df = Inf,
  ame_type = "slope",
  data = NULL
) {
  # The data avg_slopes() was given: those of the fit, checked against
  # it (.ame_data_check()), without the rows of zero weight
  # (.ame_positive_data()).
  if (!is.data.frame(data)) {
    stop("the data of the fit are not found.") # nocov
  }
  own <- .on_own_levels(fit, data)
  fit <- own$fit
  tt <- stats::terms(fit)
  matrices <- .ame_matrices(fit, own$data)
  dat <- .split_matrices(own$data, matrices$columns)
  off_terms <- as.character(attr(tt, "variables"))[-1L][attr(tt, "offset")]
  is_polr <- inherits(fit, c("polr", "svyolr"))
  if (is_polr) {
    theta <- c(fit$coefficients, fit$zeta)
    n_cut <- length(fit$zeta)
    lev <- fit$lev
    link <- if (inherits(fit, "svyolr")) {
      .svyolr_fitted_link(fit)
    } else {
      .polr_link_short(fit$method)
    }
    pfun <- .CUMULATIVE_LINKS[[link]]$p
  } else {
    theta <- stats::coef(fit)
    n_cut <- fit$non.slopes
    lev <- .lrm_levels(fit)
  }
  n_slope <- length(theta) - n_cut
  # The design matrix (no intercept) and the offset of the data `nd`.
  design <- function(nd) {
    nd <- .bind_matrices(nd, matrices$columns)
    X <- if (is_polr) {
      Terms <- stats::delete.response(tt)
      m <- .without_contrasts_dropped(stats::model.frame(
        Terms,
        nd,
        na.action = stats::na.pass,
        xlev = fit$xlevels
      ))
      X <- stats::model.matrix(Terms, m, contrasts.arg = fit$contrasts)
      X[, colnames(X) != "(Intercept)", drop = FALSE]
    } else {
      stats::predict(fit, nd, type = "x")
    }
    # Defensive: lrm refuses a singular design, and a polr has a coefficient
    # for each of its columns (.whole_fit()).
    if (NCOL(X) != n_slope) {
      stop("the design of the data does not match the coefficients.") # nocov
    }
    off <- lapply(off_terms, function(o) {
      eval(str2lang(o), nd, environment(tt))
    })
    list(X = as.matrix(X), off = Reduce(`+`, off))
  }
  # The probability of each outcome category at the coefficients `b`
  # (one column for a binary lrm, P(Y = 1)).
  probs <- function(b, d) {
    slope <- if (is_polr) seq_len(n_slope) else n_cut + seq_len(n_slope)
    eta <- drop(d$X %*% b[slope]) + d$off
    if (is_polr) {
      cum <- pfun(outer(-eta, b[n_slope + seq_len(n_cut)], "+"))
      return(cbind(cum, 1) - cbind(0, cum))
    }
    up <- stats::plogis(outer(eta, b[seq_len(n_cut)], "+"))
    if (n_cut == 1L) up else cbind(1, up) - cbind(up, 0)
  }
  w <- .ame_wts_on(fit, dat) %||% rep(1, nrow(dat))
  # Defensive: the data are the rows the fit used, those its weights
  # carry (.ame_wts_unaligned() refused the AME otherwise).
  if (length(w) != nrow(dat)) {
    stop("the weights do not match the data.") # nocov
  }
  block <- unique(as.data.frame(ame_table)[c("term", "contrast")])
  # The columns avg_slopes() had as numbers (.ame_on_numbers()).
  classed <- Filter(function(v) .ame_is_classed(dat[[v]]), unique(block$term))
  dat[classed] <- lapply(dat[classed], .ame_number)
  .ame_forget()
  checked <- .ame_step_vars(
    fit,
    unique(block$term),
    dat,
    identical(ame_type, "slope"),
    matrices$plain
  )
  setups <- lapply(seq_len(nrow(block)), function(i) {
    v <- block$term[i]
    x <- dat[[v]]
    lo <- hi <- dat
    found <- NULL
    if (is.numeric(x) && !grepl(" - ", block$contrast[i], fixed = TRUE)) {
      slope <- identical(ame_type, "slope")
      gap <- if (!slope) .ame_gap_size(x, ame_type, w)
      found <- if (v %in% checked) {
        .ame_step_for(
          function(delta, rows) {
            nd <- dat[rows, , drop = FALSE]
            nd[[v]] <- nd[[v]] + delta
            as.matrix(suppressWarnings(probs(theta, design(nd))))
          },
          x,
          w,
          gap = gap
        )
      }
      if (!is.null(found$reason)) {
        .ame_refuse(v, found)
        # The rows without an effect, emptied by .ame_guard_step().
        slope <- FALSE
        gap <- 0
      }
      if (slope) {
        h <- found$step %||% .ame_default_step(x)
        lo[[v]] <- x - h / 2
        hi[[v]] <- x + h / 2
      } else {
        h <- 1
        hi[[v]] <- x + gap
      }
    } else {
      lv <- if (is.factor(x)) {
        levels(x)
      } else if (is.logical(x)) {
        c("FALSE", "TRUE")
      } else {
        as.character(sort(unique(x)))
      }
      pair <- expand.grid(a = lv, b = lv, stringsAsFactors = FALSE)
      hit <- which(paste(pair$a, "-", pair$b) == block$contrast[i])
      if (length(hit) != 1L) {
        stop(sprintf("no contrast \"%s\" of `%s`.", block$contrast[i], v))
      }
      at <- function(val) {
        # In place: `haven::as_factor()` reads the labels of a number.
        x[seq_along(x)] <- if (is.logical(x)) {
          as.logical(val)
        } else if (is.numeric(x)) {
          as.numeric(val)
        } else {
          val
        }
        x
      }
      hi[[v]] <- at(pair$a[hit])
      lo[[v]] <- at(pair$b[hit])
      h <- 1
    }
    list(lo = design(lo), hi = design(hi), h = h)
  })
  ame_at <- function(b) {
    unlist(lapply(setups, function(s) {
      colSums(w * (probs(b, s$hi) - probs(b, s$lo))) / (s$h * sum(w))
    }))
  }
  est <- ame_at(theta)
  V <- as.matrix(vc %||% .fit_vcov(fit))
  if (!all(names(theta) %in% rownames(V)) && nrow(V) != length(theta)) {
    stop("the variance matrix does not match the coefficients.")
  }
  # The AME is differentiated along the axes of the variance of the fit,
  # whatever `vc` (.ame_axes()).
  own <- if (is.null(vc)) V else tryCatch(.fit_vcov(fit), error = function(e) V)
  way <- function(moves, by) {
    J <- apply(moves, 2L, function(m) (ame_at(theta + by * m) - est) / by)
    matrix(J, nrow = length(est))
  }
  k <- length(est) / nrow(block)
  steps <- vapply(setups, `[[`, 0, "h")
  found <- .ame_along_axes(
    .ame_axes_of(theta, .ame_on_coefs(own, theta)),
    est,
    .ame_on_coefs(V, theta),
    ways = function(moves) {
      list(
        up = way(moves, .AME_AXIS_MOVE),
        down = way(moves, -.AME_AXIS_BACK * .AME_AXIS_MOVE)
      )
    },
    # That of a probability, over the step of a slope.
    grain = .Machine$double.eps / rep(steps, each = k)
  )
  out <- data.frame(
    term = rep(block$term, each = k),
    contrast = rep(block$contrast, each = k),
    estimate = est,
    .ame_tests(est, found$se, ci_level, df),
    stringsAsFactors = FALSE
  )
  .ame_hold_no_se(out$term, found$no_se)
  if (k > 1L) {
    out$group <- rep(lev, times = nrow(block))
  }
  out
}


# ---- AME of a design fit, on predictions spicy controls --------------------

# What avg_slopes() is given for a svyglm or a svyolr: the model, the
# data and the variance, or NULL for any other class.
#
# * survey's predict.svyglm() rebuilds the terms from the formula, which
#   drops the predvars (the knots of ns(), the centre of scale()) and the
#   offset. A svyglm is a glm, and stats::predict.glm() reads both from
#   the terms of the fit: the AME is taken on that glm twin, with the
#   design's variance passed as a matrix, since vcov() of the twin would
#   be summary.glm()'s.
# * marginaleffects reads the model data of a design fit off its model
#   frame, where a ns(z) column stands for z: the data are the design's
#   own variables, the rows the fit used, in the order of its fitted
#   values.
# * get_coef() of a svyolr puts the cut-points first ("Intercept: a|b")
#   and vcov() puts them last ("a|b"), and marginaleffects pairs them by
#   position when the names differ: the matrix is aligned by name on the
#   order of get_coef().
# * predict() of a svyolr takes the link of the call, which can be another
#   than that of the fit (.svyolr_fitted_link()).
.design_ame_inputs <- function(fit) {
  if (!inherits(fit, c("svyglm", "svyolr"))) {
    return(NULL)
  }
  V <- as.matrix(.fit_vcov(fit))
  model <- fit
  if (inherits(fit, "svyolr")) {
    model <- .whole_fit(fit)
    V <- .whole_vcov(V, fit)
    # The names .spicy_avg_ame() reads, the backticks of the fit among them.
    named <- model
    class(named) <- c(.ame_coef_class(model), class(model))
    b <- names(marginaleffects::get_coef(named))
    key <- ifelse(b %in% colnames(V), b, sub("^Intercept: ", "", b))
    if (anyNA(match(key, colnames(V)))) {
      stop(
        "the variance of the cut-points cannot be matched to the coefficients by name.",
        call. = FALSE
      )
    }
    V <- V[key, key, drop = FALSE]
    dimnames(V) <- list(b, b)
    if (.svyolr_fitted_link(fit) == "loglog") {
      model$method <- "loglog"
    }
  } else {
    class(model) <- setdiff(class(fit), c("svrepglm", "svyglm"))
  }
  data <- .design_ame_data(fit)
  if (!is.null(data) && utils::packageVersion("marginaleffects") >= "1.0.0") {
    model <- marginaleffects::set_modeldata(model, data)
  }
  list(model = model, newdata = data, vcov = V)
}

# The design variables of the rows a svyglm or svyolr used, in the order
# of its fitted values, those of zero weight among them (the rows outside
# the domain of a calibrated design); NULL without the design.
.design_ame_data <- function(fit) {
  .design_rows(fit)$data
}

# The `data` of the rows a fit used and their `weights`, read in its design.
# survey leaves in it the rows the fit used, in their order, but in a
# calibrated design, whose rows without a value of the model stay with a weight
# of 0: matched by name. The replicates of a tibble number their rows again. A
# svyglm keeps the same data and weights itself, the weights among the data or,
# on replicate weights, in its model frame: they serve once the design is off
# the fit. A svyolr does not, and then has neither: NULL.
.design_rows <- function(fit) {
  p <- fit$fitted.values
  rn <- if (is.matrix(p)) rownames(p) else names(p)
  design <- fit[["survey.design"]]
  data <- tryCatch(stats::model.frame(design), error = function(e) NULL)
  w <- tryCatch(.design_weights(design), error = function(e) NULL)
  if (!is.data.frame(data) || length(w) != nrow(data)) {
    data <- fit[["data"]]
    w <- data[[".survey.prob.weights"]]
  }
  if (!is.data.frame(data)) {
    return(NULL)
  }
  at <- if (nrow(data) == length(rn)) {
    seq_along(rn)
  } else {
    match(rn, rownames(data))
  }
  w <- w[at] %||% stats::model.weights(fit[["model"]])
  if (length(w) == length(rn)) {
    list(data = data[at, , drop = FALSE], weights = as.numeric(w))
  }
}


# ---- Guard: the model must predict its own fitted values --------------------

# Before an AME, the model avg_slopes() will predict from is asked for
# its predictions on a subset of its own data, and they must give back
# its fitted values on those rows. The subset keeps one row in two and
# leaves out the extremes of the numeric predictors, so a basis
# rebuilt from the data it is evaluated on (the boundary knots of ns(),
# the coefficients of poly(), the centre of scale(), the knots rcs()
# places) comes out different, and so does a prediction that leaves the
# offset out. Returns NULL when the predictions agree, or when the class
# has no fitted values to compare with or the rows cannot be aligned
# (nothing is known to be wrong); otherwise the reason of the refusal.
# Wired for the survey and rms classes, the two families whose predict()
# on new data was found to leave part of the fit out.
.ame_prediction_check <- function(model, data) {
  if (!is.data.frame(data) || nrow(data) == 0L) {
    return(NULL)
  }
  # predict() of an rms fit fails on the factors of a tibble
  # (.ame_data_predict()).
  data <- as.data.frame(data)
  pf <- .ame_fitted_and_predict(model, data)
  if (is.null(pf)) {
    return(NULL)
  }
  fitted <- as.matrix(pf$fitted)
  keys <- if (is.matrix(pf$fitted)) rownames(pf$fitted) else names(pf$fitted)
  pos <- if (!is.null(keys) && all(keys %in% rownames(data))) {
    match(keys, rownames(data))
  } else if (nrow(fitted) == nrow(data)) {
    seq_len(nrow(data))
  }
  if (is.null(pos)) {
    return(NULL) # nocov
  }
  rhs <- tryCatch(
    all.vars(stats::delete.response(stats::terms(model))),
    error = function(e) names(data) # nocov: every guarded class has terms
  )
  # One row in two, so the quantiles, the mean and the SD always move,
  # and without the rows of the minimum and the maximum of a numeric
  # predictor with more than two values (a 0/1 indicator holds one or
  # the other on every row). A correct prediction gives back its fitted
  # values on any subset, so a smaller one never refuses a sound fit.
  half <- seq_along(pos) %% 2L == 1L
  keep <- half
  for (v in intersect(rhs, names(data))) {
    x <- data[[v]][pos]
    if (is.numeric(x) && length(unique(x[is.finite(x)])) > 2L) {
      keep <- keep & !(x %in% range(x, na.rm = TRUE))
    }
  }
  if (sum(keep) < 2L) {
    keep <- half
  }
  if (sum(keep) < 2L) {
    keep <- seq_along(pos) > 1L
  }
  if (!any(keep)) {
    return(NULL)
  }
  p <- tryCatch(
    # The rows outside the domain of a design may hold a level it lacks.
    as.matrix(suppressWarnings(pf$predict(data[pos[keep], , drop = FALSE]))),
    error = function(e) NULL
  )
  f <- fitted[keep, , drop = FALSE]
  ok <- !is.null(p) &&
    identical(dim(unname(p)), dim(unname(f))) &&
    isTRUE(
      max(abs(p - f), na.rm = TRUE) <= 1e-7 * (1 + max(abs(f), na.rm = TRUE))
    )
  if (ok) {
    return(NULL)
  }
  paste0(
    "predicted on a subset of its own data, the model does not give back ",
    "its fitted values: a term of the formula is rebuilt from the data it ",
    "is evaluated on (as `ns()`, `poly()` or `scale()` are), or the ",
    "prediction leaves part of the model out."
  )
}

# The prediction function of a guarded model on new data and the fitted
# values it must reproduce, on the same scale; NULL for any other class.
# The glm branch serves the glm twins of a svyglm and of an rms::Glm
# (whose linear predictor includes the offset, as predict.glm() does).
# predict() of an ols or lrm leaves the offset out, and so does the
# linear.predictors of an lrm, but an ols stores it with the offset
# counted twice (rms 8.2-1), and an ols of a factor stores NA: the values
# to reproduce are then predicted on the whole model data, the offset being
# handled elsewhere (.ordinal_offset_ame(); an ols is linear). So are those of
# a svyolr with an offset, which predict() leaves out too, and its fitted
# values on a linearized design (survey 4.5).
.ame_fitted_and_predict <- function(model, data) {
  if (inherits(model, "svyolr")) {
    predicted <- function(nd) stats::predict(model, nd, type = "probs")
    return(list(
      fitted = if (is.null(attr(stats::terms(model), "offset"))) {
        model$fitted.values
      } else {
        predicted(data)
      },
      predict = predicted
    ))
  }
  if (inherits(model, c("ols", "lrm"))) {
    if (is.null(model$linear.predictors)) {
      return(NULL)
    }
    fitted <- model$linear.predictors
    offset <- attr(stats::terms(model), "offset")
    if (!is.null(offset) || all(is.na(fitted))) {
      fitted <- stats::predict(model, data)
    }
    return(list(
      fitted = fitted,
      predict = function(nd) stats::predict(model, nd)
    ))
  }
  if (inherits(model, "glm") && !is.null(model$linear.predictors)) {
    return(list(
      fitted = model$linear.predictors,
      predict = function(nd) stats::predict(model, nd)
    ))
  }
  NULL
}

# Which fits the guard is wired for: the design fits and the rms fits,
# an rms::Glm reaching here as its glm twin, which keeps its `Design`.
.ame_guarded <- function(fit) {
  inherits(fit, c("svyglm", "svyolr", "ols", "lrm")) ||
    (inherits(fit, "glm") && !is.null(fit$Design))
}

.warn_ame_prediction_check <- function(fit, reason) {
  hint <- if (inherits(fit, c("svyglm", "svyolr"))) {
    paste0(
      "Build the column in the design with `update()` and use it in the ",
      "formula."
    )
  } else {
    paste0(
      "Use the transformations of rms, `rcs()` or `pol()`, in place of ",
      "those of stats or splines."
    )
  }
  spicy_warn(
    c(
      sprintf("The AME of this model%s cannot be computed.", .ame_where()),
      "x" = paste0("Reason: ", reason),
      "i" = hint,
      "i" = "AME column will be en-dashed in the displayed table."
    ),
    class = "spicy_fallback"
  )
}


# ---- Guard: the AME is taken on the data of the fit ------------------------

# marginaleffects keeps no copy of the data of a fit: it reads them
# again when the AME is computed, from the environment the fit was made
# in (insight::get_data()). A data frame changed between the fit and the
# table (rows dropped, a column recoded) gave an AME taken on other data
# than the coefficients beside it, without a word. Before the AME, the
# data it will be averaged over must have as many rows as the fit has
# fitted values, and the model must predict on them, row by row, what it
# predicts on its own stored data. The rows are compared by position:
# marginaleffects renumbers them. Returns NULL when the data agree, or
# when the comparison cannot be made (nothing is known to be wrong);
# otherwise the reason of the refusal.
#
# Left out, with the behaviour they had before:
# * the Bayesian fits (stanreg, brmsfit): their AME is averaged over the
#   posterior draws of predictions (.compute_bayes_ame_table());
# * the design fits (svyglm, svyolr): their data are the design's own,
#   stored in the fit (.design_ame_inputs());
# * mlogit, whose data hold one row per alternative of each choice
#   situation and its predictions one row per situation;
# * plm, whose predict() without data returns one value per individual
#   for a within model: its data are compared with its model frame
#   (.ame_data_refused());
# * any fit whose predict() fails on its data or returns no numeric
#   prediction per row (.ame_data_predict()): iv_robust, clmm,
#   flexsurvreg among the fits of the registry.
# A selection fit has its rows checked before (.selection_rows_are_own()).
# A polr or rms fit with an offset has its rows counted but its
# predictions left uncompared: predict() leaves the offset out of a
# prediction on data and not of its fitted values (the offset of their
# AME is handled by .ordinal_offset_ame()). A fixest fit has a check of
# its own (.ame_fixest_check()).
# A dynlm fit whose lags or differences lose rows is refused at once:
# dynlm() drops the rows they leave incomplete, not the data.
# So is one with trend(), season() or harmon(), whose value is the place of
# the row in the series.
.ame_data_check <- function(model, data) {
  named <- .ame_naming_na(model, data)
  model <- named$model %||% model
  data <- named$data %||% data
  if (
    inherits(model, "dynlm") &&
      any(grepl(
        "(^|[^[:alnum:]._])(trend|season|harmon)\\(",
        deparse(stats::formula(model))
      ))
  ) {
    return(structure(
      paste0(
        "its `trend()`, `season()` or `harmon()` terms depend on the place ",
        "of each row in the series, which a prediction on data does not keep."
      ),
      hint = paste0(
        "Compute these terms as columns of the data and refit with `lm()`."
      )
    ))
  }
  if (
    inherits(model, "dynlm") &&
      any(grepl(
        "(^|[^[:alnum:]._])[Ld]\\(",
        deparse(stats::formula(model))
      )) &&
      !.dynlm_keeps_rows(model)
  ) {
    return(structure(
      paste0(
        "its lags or differences (`L()`, `d()`) drop rows of the series, ",
        "so the data no longer match the rows of the fit."
      ),
      hint = paste0(
        "Compute the lags and differences as columns of the data and ",
        "refit with `lm()`."
      )
    ))
  }
  # predict() of a logistf or flac fit reads its model frame, on data too
  # (logistf 1.26.1).
  if (inherits(model, c("logistf", "flac")) && is.null(model$model)) {
    return(structure(
      "its predictions need its model frame, which `model = FALSE` leaves out.",
      hint = "Refit with `model = TRUE` (the default)."
    ))
  }
  # plm: predict() without `newdata` returns one value per individual
  # for a within model (plm 2.6-7), not one per row of its data.
  if (!is.data.frame(data) || inherits(model, c("mlogit", "plm"))) {
    return(NULL)
  }
  if (inherits(model, "fixest")) {
    return(.ame_fixest_check(model, data))
  }
  p0 <- .ame_data_predict(model)
  if (is.null(p0)) {
    return(NULL)
  }
  # A fit that keeps no prediction for its rows of zero weight (ordinal
  # clm): those rows are not observations of the model, and they weigh
  # nothing in the AME. The predictions are compared on the others.
  pos <- if (nrow(data) != nrow(p0)) .ame_positive_rows(model, nrow(data))
  if (nrow(data) != nrow(p0) && sum(pos) != nrow(p0)) {
    return(.ame_rows_changed(nrow(data), nrow(p0)))
  }
  # rms::Glm() evaluates its `offset` argument and leaves it out of the fit
  # (rms 8.3-0): without it, the predictions are the fitted values.
  if (
    inherits(model, "glm") &&
      !is.null(model[["Design"]]) &&
      !is.null(model$call$offset)
  ) {
    bare <- model
    bare$call$offset <- NULL
    p1 <- .ame_data_predict(bare, data)
    if (isTRUE(all.equal(unname(p1), unname(p0), tolerance = 1e-7))) {
      return(structure(
        "`Glm()` left its `offset` argument out of the fit.",
        hint = "Write the offset in the formula, `+ offset(...)`, and refit."
      ))
    }
  }
  if (.ame_offset_left_out(model)) {
    return(NULL)
  }
  # predict() of lme4 and of mgcv leaves an `offset =` argument out of a
  # prediction on data, not an offset() term of the formula. Under the
  # identity link of a gam, the offset does not count in a slope.
  if (
    (inherits(model, "merMod") && !is.null(model@call$offset)) ||
      (inherits(model, "gam") &&
        !is.null(model$call$offset) &&
        !identical(stats::family(model)$link, "identity"))
  ) {
    return(structure(
      paste0(
        "its offset, given as the `offset` argument, is left out of ",
        "its predictions on data."
      ),
      hint = "Write the offset in the formula, `+ offset(...)`, and refit."
    ))
  }
  # predict() of a logistf or flac fit codes its factors by the option in
  # force (.logistf_design()).
  if (
    inherits(model, c("logistf", "flac")) &&
      isTRUE(.logistf_design(model)$coding_lost)
  ) {
    return(structure(
      paste0(.LOGISTF_CODING_LOST, "."),
      hint = .HINT_LOGISTF_CODING
    ))
  }
  # predict() of a logistf, flic or flac fit leaves the offset out of a
  # prediction on data (logistf 1.26.1), and an AME taken on those
  # predictions would be wrong, unless the fit leaves it out too. predict() of
  # a multinom fit reads past the end of its design in its place (nnet
  # 7.3-20), which can stop R.
  if (
    (inherits(model, c("logistf", "flic", "flac")) &&
      .logistf_has_offset(model) &&
      !.flac_offset_left_out(model)) ||
      (inherits(model, "multinom") && !is.null(attr(model$terms, "offset")))
  ) {
    return(structure(
      "its predictions on data leave the offset out, which the AME needs.",
      hint = "Fit the model without an offset to obtain its AME."
    ))
  }
  outside <- .ame_offset_outside(model, data)
  if (!is.null(outside)) {
    return(outside)
  }
  p1 <- .ame_data_predict(model, data)
  if (!is.null(pos) && identical(nrow(p1), nrow(data))) {
    p1 <- p1[pos, , drop = FALSE]
  }
  if (!identical(dim(p1), dim(p0)) || .ame_same_values(p1, p0)) {
    return(NULL)
  }
  # predict() of an rms fit codes every factor by `contr.treatment`.
  coded <- if (inherits(model, "rms")) {
    .rms_contrast_factors(.rms_codings(model))
  }
  if (length(coded) > 0L) {
    return(structure(
      sprintf(
        "its `predict()` codes %s by `contr.treatment`, and the model was fitted with other contrasts.",
        paste0("`", coded, "`", collapse = ", ")
      ),
      hint = "Fit the model again under `options(contrasts = c(\"contr.treatment\", \"contr.poly\"))`."
    ))
  }
  if (isTRUE(attr(data, "spicy_from_frame"))) {
    return(structure(
      paste0(
        "the data of the fit are no longer found, and its model frame ",
        "does not give its fitted values back."
      ),
      from_frame = TRUE
    ))
  }
  .AME_NO_MATCH
}

.AME_NO_MATCH <-
  "the predictions on the data of the fit no longer match its fitted values."

# Are the predictions `p1` those of the fit, `p0`, row by row?
.ame_same_values <- function(p1, p0) {
  gap <- max(abs(p1 - p0), na.rm = TRUE)
  isTRUE(gap <= 1e-7 * (1 + max(abs(p0), na.rm = TRUE)))
}

# .ame_data_check() for a fixest fit: other rows, other values
# (.fixest_data_changed()), or predictions on the data that are not those of
# the model, the fixed effects left out of both (.fixest_for_ame()). predict()
# codes the factors of its data without the contrasts set on them (fixest
# 0.14.2), those of .fixest_predictions() take them. They stand for the fitted
# values a `lean = TRUE` fit does not keep, and for those of a second stage,
# which take the fitted endogenous regressors.
.ame_fixest_check <- function(model, data) {
  if (nrow(data) != model$nobs) {
    return(.ame_rows_changed(nrow(data), model$nobs))
  }
  if (
    .fixest_data_changed(model) ||
      !all(all.vars(model$fml_all$fixef) %in% names(data))
  ) {
    return("the data of the fit are no longer those it was fitted on.")
  }
  outside <- .ame_offset_outside(model, data)
  if (!is.null(outside)) {
    return(outside)
  }
  p0 <- if (isTRUE(model$lean) || .fixest_is_iv_second_stage(model)) {
    .fixest_predictions(model)
  } else {
    .ame_data_predict(model)
  }
  if (is.null(p0) && .fixest_i_lost(model)) {
    return(structure(
      "fixest finds the `i()` of its formula only when it is attached.",
      hint = "Run `library(fixest)`, then build the table."
    ))
  }
  p1 <- .ame_data_predict(.fixest_for_ame(model), data)
  if (
    is.null(p0) ||
      !identical(dim(p1), dim(p0)) ||
      .ame_same_values(p1, p0 - (model$sumFE %||% 0))
  ) {
    return(NULL)
  }
  coded <- names(.fixest_term_contrasts(model, data))
  if (length(coded) == 0L) {
    return(.AME_NO_MATCH)
  }
  structure(
    sprintf(
      "its predictions on data leave out the contrasts set on `%s`.",
      all.vars(str2lang(coded[1L]))[1L]
    ),
    hint = "Fit the model on the factor without its contrasts."
  )
}

.ame_rows_changed <- function(now, fitted) {
  sprintf(
    paste0(
      "the data of the fit are no longer those it was fitted on ",
      "(%d rows now, %d when fitted)."
    ),
    now,
    fitted
  )
}

# Why no AME is taken for a glmmTMB or fixest fit whose offset reads a vector
# that is not in the data: predict() stops on other rows than those of the
# fit. A constant of the formula is no such vector. NULL otherwise.
.ame_offset_outside <- function(model, data) {
  fixest <- inherits(model, "fixest")
  offset <- if (fixest) {
    model$call$offset
  } else if (inherits(model, "glmmTMB")) {
    .glmmTMB_offsets(model)
  }
  env <- .ame_formula_env(model) %||% globalenv()
  out <- setdiff(all.vars(offset), names(data))
  if (any(vapply(out, function(v) NROW(get0(v, envir = env)) != 1L, NA))) {
    structure(
      paste0(
        "its offset is not a column of its data, so the model cannot ",
        "predict on them."
      ),
      hint = paste0(
        "Add the offset to the data and refit with ",
        if (fixest) {
          "`offset = ~ column`."
        } else {
          "`+ offset(column)` in the formula."
        }
      )
    )
  }
}

# The offsets of a glmmTMB fit, those of its formula and its argument.
.glmmTMB_offsets <- function(fit) {
  str2expression(grep("^offset\\(", names(fit$frame), value = TRUE))
}

# The data of a glmmTMB fit with the constants of its offsets (`k` of
# `offset(k * lo)`) as columns: predict() without the random effects sets
# to NA every name of the formula the data lack. NULL without a constant.
.glmmTMB_offset_constants <- function(fit, data) {
  if (!inherits(fit, "glmmTMB") || !is.data.frame(data)) {
    return(NULL)
  }
  out <- setdiff(all.vars(.glmmTMB_offsets(fit)), names(data))
  if (length(out) == 0L) {
    return(NULL)
  }
  env <- .ame_formula_env(fit) %||% globalenv()
  data[out] <- lapply(out, get0, envir = env)
  attr(data, "spicy_constants") <- out
  data
}

# A factor predictor with a level no row holds (an empty level kept
# from the data, `factor(x, levels = c(..., "z"))`) gives the fit an
# aliased coefficient, and marginaleffects, which contrasts every level
# of the factor, failed to predict at that level ("Unable to compute
# predicted values"). The AME is taken on the data with those levels
# dropped, the same rows and values. The data carry the levels dropped
# in the attribute "spicy_empty_levels", for the warning of a fit that
# still fails. NULL when no factor predictor has an empty level, and for a
# multinom, which has a coefficient for that level: its AME are emptied with
# the coefficient (.attach_ame_to_frame_coefs()).
.ame_drop_empty_levels <- function(model, data) {
  if (!is.data.frame(data) || inherits(model, "multinom")) {
    return(NULL)
  }
  rhs <- tryCatch(
    all.vars(stats::delete.response(stats::terms(model))),
    error = function(e) character() # nocov: the AME classes have terms
  )
  vars <- intersect(rhs, names(data))
  empty <- lapply(data[vars], function(x) {
    if (is.factor(x)) setdiff(levels(x), unique(as.character(x)))
  })
  empty <- empty[lengths(empty) > 0L]
  if (length(empty) == 0L) {
    return(NULL)
  }
  data[names(empty)] <- lapply(data[names(empty)], droplevels)
  attr(data, "spicy_empty_levels") <- empty
  data
}

# The bullet of an AME failure on data whose factors had empty levels
# (.ame_drop_empty_levels()); NULL otherwise.
.ame_empty_level_hint <- function(newdata) {
  empty <- attr(newdata, "spicy_empty_levels")
  if (is.null(empty)) {
    return(NULL)
  }
  lv <- vapply(
    empty,
    function(l) paste0("\"", l, "\"", collapse = ", "),
    character(1)
  )
  c(
    "i" = paste0(
      "A factor has levels without observations (",
      paste0("`", names(empty), "`: ", lv, collapse = "; "),
      "). Drop them with `droplevels()` before fitting the model."
    )
  )
}

# The rows of positive weight of a fit whose weights cover the `n` rows
# of its data and give some of them zero weight; NULL otherwise.
.ame_positive_rows <- function(model, n) {
  w <- tryCatch(.spicy_ame_fit_wts(model), error = function(e) NULL)
  if (is.numeric(w) && length(w) == n && any(w == 0)) w > 0
}

# The data the AME is averaged over without their rows of zero weight,
# which are not observations of the model: the AME is that of the model
# fitted without them, its standard deviation under `ame_type = "sd"`
# too, and marginaleffects takes its numerical derivative on the same
# rows. The rows kept are in the attribute "spicy_positive", which
# .ame_wts_on() reads. NULL when no row has zero weight.
.ame_positive_data <- function(fit, data) {
  pos <- if (is.data.frame(data)) .ame_positive_rows(fit, nrow(data))
  if (is.null(pos)) {
    return(NULL)
  }
  out <- data[pos, , drop = FALSE]
  attr(out, "spicy_positive") <- pos
  out
}

# The weights of the fit (.spicy_ame_fit_wts()) on the rows of `newdata`:
# without the rows of zero weight when .ame_positive_data() took them out.
.ame_wts_on <- function(fit, newdata) {
  w <- .spicy_ame_fit_wts(fit)
  pos <- attr(newdata, "spicy_positive")
  if (!is.null(w) && !is.null(pos)) w[pos] else w
}

# TRUE for a polr or rms fit (an rms::Glm reaches the AME as its glm
# twin, which keeps its `Design`) with an offset.
.ame_offset_left_out <- function(model) {
  is.list(model) &&
    (inherits(model, c("polr", "rms")) || !is.null(model[["Design"]])) &&
    (!is.null(model[["call"]][["offset"]]) ||
      !is.null(tryCatch(
        attr(stats::terms(model), "offset"),
        error = function(e) NULL # nocov: polr and rms fits have terms
      )))
}

# The predictions of `model` as a numeric matrix, one row per row it
# was fitted on: on its stored data without `newdata` (the rows a
# na.exclude fit pads with NA are dropped), on `newdata` otherwise.
# NULL when predict() fails or returns no numeric prediction.
.ame_data_predict <- function(model, newdata = NULL) {
  # predict() of an rms fit reads a column as `newdata[, i]`, which on a
  # tibble is not a vector, and stops on a factor (rms 8.3-0).
  if (inherits(model, "rms") && !is.null(newdata)) {
    newdata <- as.data.frame(newdata)
  }
  if (inherits(model, "spicy_vglm_ame")) {
    return(tryCatch(
      suppressWarnings(.vglm_ame_predict(model, newdata)),
      error = function(e) NULL
    ))
  }
  type <- if (inherits(model, c("polr", "multinom"))) "probs"
  p <- tryCatch(
    suppressWarnings(suppressMessages(
      if (is.null(newdata)) {
        # predict() of an mmrm fit without data gives a conditional
        # prediction for every row of its data, those without a
        # response included; its fitted values are X b on the rows used.
        # predict() of a weighted lmrob without data returns the fitted
        # values times sqrt(weights), read off its weighted QR
        # (robustbase 0.99-7); fitted() holds the predictions.
        # The fitted values of an ivreg::ivreg() fit, which AER's
        # predict() returns without data, hold its `offset`; predict() on
        # data never does.
        if (inherits(model, "ivreg") && .is_ivreg_pkg_fit(model)) {
          model$fitted.values - (model$offset %||% 0)
        } else if (inherits(model, c("mmrm", "lmrob"))) {
          stats::fitted(model)
        } else if (is.null(type)) {
          stats::predict(model)
        } else {
          stats::predict(model, type = type)
        }
      } else if (is.null(type)) {
        stats::predict(model, newdata = newdata)
      } else {
        stats::predict(model, newdata = newdata, type = type)
      }
    )),
    error = function(e) NULL
  )
  # ordinal::clm returns its predictions in `$fit`.
  if (is.list(p) && !is.data.frame(p)) {
    p <- p$fit
  }
  if (is.data.frame(p) || !is.numeric(p) || length(p) == 0L) {
    return(NULL)
  }
  p <- as.matrix(p)
  p[rowSums(!is.na(p)) > 0L, , drop = FALSE]
}

# The data marginaleffects will average the AME over: those attached to
# the model by set_modeldata(), or those insight finds again, as
# marginaleffects::get_modeldata() reads them. When the data frame is
# gone, insight falls back on the model frame and warns: the data then
# carry the attribute "spicy_from_frame". So do data found in a call that
# warns, `data = transform(d, l = log(x))`: "spicy_model_frame" is set
# only when the warning names the model frame. insight is called directly so
# that its warning is seen every time, where marginaleffects relays it
# once per session.
.ame_model_data <- function(model) {
  if (!is.null(attr(model, "marginaleffects_modeldata"))) {
    return(as.data.frame(attr(model, "marginaleffects_modeldata")))
  }
  # insight reads the S4 fit, not its view.
  if (inherits(model, "spicy_vglm_ame")) {
    model <- model$fit$s4
  }
  warned <- FALSE
  in_frame <- FALSE
  data <- tryCatch(
    withCallingHandlers(
      suppressMessages(insight::get_data(
        model,
        verbose = TRUE,
        additional_variables = TRUE
      )),
      warning = function(w) {
        warned <<- TRUE
        in_frame <<- in_frame ||
          grepl("model\\s+frame", conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) NULL
  )
  if (warned && is.data.frame(data)) {
    attr(data, "spicy_from_frame") <- TRUE
    attr(data, "spicy_model_frame") <- in_frame
  }
  data
}

# The rows of its data a fixest fit used, `fixest::obs(fit)`: fixest
# applies `subset` and drops the rows with a missing value and those of
# zero weight, which insight::get_data() keeps. NULL when no row was
# dropped from data that insight finds whole (not those of a fit with fixed
# effects made inside a function, nor the rows whose missing values are a
# level of `addNA(g)`), or when the data no longer have the rows of the fit
# (then .ame_data_check() refuses the AME, the data having changed).
.fixest_ame_rows <- function(fit) {
  d <- .fixest_call_data(fit)
  # obs() refuses a `lean = TRUE` fit, which keeps its selections of rows.
  rows <- if (isTRUE(fit$lean)) {
    Reduce(`[`, fit$obs_selection, seq_len(fit$nobs_origin))
  } else {
    tryCatch(fixest::obs(fit), error = function(e) NULL)
  }
  if (
    !is.data.frame(d) ||
      length(rows) == 0L ||
      !identical(nrow(d), as.integer(fit$nobs_origin)) ||
      (length(rows) == nrow(d) && NROW(.ame_model_data(fit)) == nrow(d))
  ) {
    return(NULL)
  }
  d[rows, , drop = FALSE]
}

# A fixest fit as marginaleffects predicts with it, on stacked copies of the
# rows. The fixed effects are left out: they add up with the regressors in a
# feols() fit, the only one with some that has an AME (.fixest_ame_ok()), so
# that no AME depends on them, and `cut(z, 4)` or `ave(z, id)` would be another
# value on these copies. Nor is their panel laid out. predict() does it when
# any formula of the fit reads another period, that of the response or of the
# instruments too, and stops on two rows of one period. A fit whose regressors
# read one has no AME (.freeze_terms()). It compares the levels of i() with
# those of the fit, the instruments' among them, and stops on an i() of these.
.fixest_for_ame <- function(fit) {
  fit$fixef_vars <- NULL
  fit$panel.info <- NULL
  fit$panel.time.step <- "consecutive"
  fit$panel.duplicate.method <- "first"
  if (.fixest_is_iv_second_stage(fit)) {
    fit$model_matrix_info <- NULL
  }
  fit
}

# `V`, a variance of a fixest fit, on the names of coef(). Those shown for
# sunab() are averages of the coefficients `V` is for, and no AME reads them.
.fixest_ame_vcov <- function(V, fit) {
  if (is.null(V) || !isTRUE(fit[["is_sunab"]])) {
    return(V)
  }
  b <- names(stats::coef(fit))
  own <- intersect(b, rownames(V))
  out <- matrix(0, length(b), length(b), dimnames = list(b, b))
  out[own, own] <- V[own, own]
  out
}

# The rows a logistf, flic or flac fit used, read off its model frame by
# their names in the data of its call. logistf() takes no `subset`: one
# given goes into `...`, the fit uses every row, and insight applies it.
# NULL when the fit keeps no model frame, or when the data of its call
# no longer hold its rows.
.logistf_ame_rows <- function(fit) {
  rn <- rownames(fit$model)
  d <- tryCatch(
    eval(fit$call$data, environment(fit$formula)),
    error = function(e) NULL
  )
  if (!is.data.frame(d) || is.null(rn)) {
    return(NULL)
  }
  d <- .ame_add_outside(d, fit, environment(fit$formula))
  i <- match(rn, rownames(d))
  if (anyNA(i)) {
    return(NULL)
  }
  d[i, , drop = FALSE]
}

# The environment of the formula of a fit, where the `data` of a call
# made with a formula written in it were evaluated (R evaluates them in
# the frame that called the model function). The formula the fit stores
# comes first: the terms of a zeroinfl or hurdle fit take the frame of
# the fitting function. NULL when the fit has neither. mgcv gives the
# formula of a gam the workspace for environment: that where its data are
# found stands for it (.gam_data_env()).
.ame_formula_env <- function(fit) {
  # formula() of a fit with fixed effects gives the global environment.
  if (inherits(fit, "fixest") && is.environment(fit$call_env)) {
    return(fit$call_env)
  }
  if (inherits(fit, "gam")) {
    env <- .gam_data_env(fit)
    if (!is.null(env)) {
      return(env)
    }
  }
  f <- if (is.list(fit) && inherits(fit[["formula"]], "formula")) {
    fit[["formula"]]
  } else {
    tryCatch(stats::terms(fit), error = function(e) NULL)
  }
  environment(f)
}

# Where the `data` of the call of a gam are those of the fit: the workspace,
# or the innermost of the calls that led to spicy. They are when they hold
# the rows of its model frame and every variable of that frame, the
# functions of its formula (`I(x^2)`) as a prediction reads them, its weights
# and its offset included, has its values on them; an object of the same name
# does not. Failing that, when the variables that stand there as they are have
# theirs: a function can read an object that is gone. NULL when none does.
.gam_data_env <- function(fit) {
  envs <- c(list(globalenv()), .calling_envs())
  mf <- fit$model
  vars <- .terms_variables(attr(mf, "terms"), "predvars")
  vars[c("(weights)", "(offset)")] <- list(fit$call$weights, fit$call$offset)
  # A column can be a matrix.
  values <- function(x, rows) {
    x <- if (is.matrix(x)) x[rows, ] else x[rows]
    if (is.factor(x)) as.character(x) else as.vector(x)
  }
  holds <- function(env, whole) {
    d <- tryCatch(eval(fit$call$data, env), error = function(e) NULL)
    rows <- if (is.data.frame(d)) match(rownames(mf), rownames(d))
    if (is.null(rows) || anyNA(rows)) {
      return(FALSE)
    }
    read <- names(vars)
    if (!whole) {
      read <- intersect(read, names(d))
    }
    # A function is evaluated on every row of the data, as in the fit.
    all(vapply(
      read,
      function(v) {
        x <- tryCatch(eval(vars[[v]], d, env), error = function(e) NULL)
        isTRUE(all.equal(values(x, rows), values(mf[[v]], seq_along(rows))))
      },
      NA
    ))
  }
  for (whole in c(TRUE, FALSE)) {
    for (env in envs) {
      if (holds(env, whole)) {
        return(env)
      }
    }
  }
}

# The environments of the calls that led to spicy, the innermost first. What
# spicy itself calls is left out: its own `data` is no user's.
.calling_envs <- function() {
  inside <- vapply(
    seq_len(sys.nframe()),
    function(i) identical(environment(sys.function(i)), topenv()),
    NA
  )
  rev(sys.frames()[seq_len(which(inside)[1L] - 1L)])
}

# Whether a dynlm fit has as many rows as its series, `L(x, 0)` for one:
# the `data` of its call, or the first variable of its formula.
.dynlm_keeps_rows <- function(fit) {
  env <- .ame_formula_env(fit)
  series <- tryCatch(
    eval(fit$call$data, env) %||% get(all.vars(stats::formula(fit))[1L], env),
    error = function(e) NULL
  )
  NROW(series) == length(stats::fitted(fit))
}

# The data of a fit read where its formula was written, on the rows of
# the fit. insight looks for the `data` of the call in the environment
# of a formula it builds again (ivreg, iv_robust, zeroinfl), then in the
# workspace: a fit made inside a function on its local data met an
# object of the same name in the workspace, or none and the model frame,
# from which a variable that enters only through a transformation
# (`I(tax / cpi)`) cannot be read back. The rows are those of the model
# frame the fit stored (or of its fitted values), matched by name, so
# that a `subset` is never applied again. A call without `data`, as
# `with()` makes on imputed data sets, has for data the variables found
# from its formula, the workspace included (.cluster_data_with()). Those
# a formula reads beside its `data` are added to them
# (.ame_add_outside()). NULL when the data found do not hold the rows of
# the fit.
.ame_formula_env_data <- function(fit) {
  fit <- if (inherits(fit, .AME_RE_CLASS)) fit$fit else fit
  env <- .ame_formula_env(fit)
  cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
  if (!is.environment(env)) {
    return(NULL)
  }
  d <- tryCatch(
    if (is.null(cl$data)) {
      .cluster_data_with(fit, NULL, global = TRUE)
    } else {
      eval(cl$data, env)
    },
    error = function(e) NULL
  )
  frame <- if (is.list(fit)) fit[["model"]] %||% fit[["frame"]]
  rn <- if (is.data.frame(frame)) {
    rownames(frame)
  } else {
    # One column per outcome category for a multinom.
    # The fitted values of a lean fixest fit are predictions on its data.
    # Those of an rms fit have NA for the rows it dropped.
    tryCatch(
      {
        p <- as.matrix(.without_contrasts_dropped(stats::fitted(fit)))
        rownames(p)[!is.na(p[, 1L])]
      },
      error = function(e) NULL
    )
  }
  if (!is.data.frame(d) || is.null(rn)) {
    return(NULL)
  }
  d <- .ame_add_outside(d, fit, env)
  # dynlm() names the rows of its frame after the dates of the series.
  i <- if (inherits(fit, "dynlm") && nrow(d) == length(rn)) {
    seq_along(rn)
  } else {
    match(rn, rownames(d))
  }
  if (anyNA(i)) {
    return(NULL)
  }
  d[i, , drop = FALSE]
}

# `data`, all the rows of the call of `fit`, with the variables of its
# formulas they do not have, read where the fit found them, from `env` on:
# a value for each row. The others are constants (`m` of `I(x - m)`).
.ame_add_outside <- function(
  data,
  fit,
  env,
  vars = unlist(lapply(.ame_formulas(fit), all.vars))
) {
  for (v in setdiff(vars, names(data))) {
    x <- get0(v, envir = env)
    if (is.atomic(x) && NROW(x) == nrow(data)) {
      data[[v]] <- x
    }
  }
  data
}

# The functions that give back their first argument one for one.
.ONE_TO_ONE <- c(
  "I",
  "log",
  "log2",
  "log10",
  "log1p",
  "exp",
  "expm1",
  "sqrt",
  "scale",
  "factor",
  "as.factor",
  "ordered",
  "as.ordered",
  "relevel",
  "C",
  "as.numeric",
  "as.double"
)

# Whether the expression `e` of a formula gives the variable `v` back one
# for one: `v`, a function of .ONE_TO_ONE, a sign, parentheses, or an
# arithmetic operation with a constant, free of the variables `vars` of
# the model.
.ame_gives_back <- function(e, v, vars) {
  if (!is.call(e)) {
    return(identical(e, as.name(v)))
  }
  fun <- sub("^[[:alnum:].]+::", "", paste(deparse(e[[1L]]), collapse = ""))
  args <- as.list(e)[-1L]
  given <- function(i) {
    .ame_gives_back(args[[i]], v, vars) &&
      !any(unlist(lapply(args[-i], all.vars)) %in% vars)
  }
  (fun %in% c(.ONE_TO_ONE, "(", "+", "-", "*", "/") && given(1L)) ||
    (fun %in% c("+", "-", "*") && length(args) == 2L && given(2L))
}

# The fit and its data with the `offset =` argument as a column, read off
# the model frame. predict() evaluates the argument again, and recycled a
# vector kept outside the data over the rows of the fit (`subset`, missing
# values). NULL when the argument reads the data alone, or when the fit
# does not hold it.
.ame_offset_in_data <- function(fit, data) {
  arg <- if (is.list(fit)) fit$call$offset
  vars <- all.vars(arg)
  if (is.null(arg) || (length(vars) && all(vars %in% names(data)))) {
    return(NULL)
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (is.null(mf[["(offset)"]]) || !identical(nrow(mf), nrow(data))) {
    return(NULL)
  }
  data$.spicy_offset <- mf[["(offset)"]]
  fit$call$offset <- quote(.spicy_offset)
  fit$model <- fit$model %||% mf
  list(fit = fit, data = data)
}

# A gam with its data attached, any other fit as it is. mgcv gives the
# formula of a gam the workspace for environment, where marginaleffects
# evaluates the `data` of the call: a gam fitted on a local `d` met the `d`
# of the workspace, another data set, or none. The data are then read where
# the table is called (.ame_formula_env()), else in the model frame of the
# fit, which holds `I(x^2)` and not `x`.
.ame_gam_on_data <- function(fit) {
  out <- .ame_gam_offset(fit) %||% fit
  if (
    !inherits(fit, "gam") ||
      utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(out)
  }
  data <- .ame_model_data(out)
  why <- .ame_data_check(out, data)
  if (
    is.null(why) &&
      is.data.frame(data) &&
      !isTRUE(attr(data, "spicy_from_frame"))
  ) {
    return(out)
  }
  d_env <- .ame_formula_env_data(fit)
  if (is.data.frame(d_env)) {
    own <- marginaleffects::set_modeldata(fit, d_env)
    own <- .ame_gam_offset(own) %||% own
    if (is.null(.ame_data_check(own, .ame_model_data(own)))) {
      return(own)
    }
  }
  mf <- if (!is.null(why)) {
    tryCatch(
      insight::get_data(fit, source = "frame", verbose = FALSE),
      error = function(e) NULL
    )
  }
  if (!is.data.frame(mf)) {
    return(out)
  }
  mf$.spicy_offset <- out$model$.spicy_offset
  attr(mf, "spicy_from_frame") <- TRUE
  attr(mf, "spicy_model_frame") <- TRUE
  mf <- .ame_frame_own_columns(fit, mf) %||% mf
  marginaleffects::set_modeldata(out, mf)
}

# predict() of mgcv leaves an `offset =` argument out of a prediction on
# data, not an offset() term: the gam with its offset, read off the model
# frame, as a term of its formula and a column of its data. NULL for any
# other fit, a gam with several linear predictors, and under the identity
# link, where the offset does not count in a slope.
.ame_gam_offset <- function(fit) {
  if (
    !inherits(fit, "gam") ||
      is.null(fit$call$offset) ||
      is.list(fit$formula) ||
      !is.null(attr(fit$pterms, "offset")) ||
      identical(stats::family(fit)$link, "identity") ||
      utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(NULL)
  }
  data <- .ame_model_data(fit)
  off <- fit$model[["(offset)"]]
  if (is.null(off) || !identical(nrow(data), length(off))) {
    return(NULL)
  }
  plus <- function(f, term = quote(offset(.spicy_offset))) {
    f[[length(f)]] <- call("+", f[[length(f)]], term)
    f
  }
  for (part in c("terms", "pterms")) {
    old <- attributes(fit[[part]])
    tt <- stats::terms(plus(stats::formula(fit[[part]])))
    pv <- as.list(old$predvars)
    attr(tt, "predvars") <- as.call(c(pv, quote(offset(.spicy_offset))))
    # Without those of "(weights)" and "(offset)".
    attr(tt, "dataClasses") <- c(
      old$dataClasses[!startsWith(names(old$dataClasses), "(")],
      "offset(.spicy_offset)" = "numeric"
    )
    fit[[part]] <- tt
  }
  fit$formula <- plus(fit$formula)
  fit$pred.formula <- plus(fit$pred.formula, quote(.spicy_offset))
  fit$call$offset <- NULL
  # A bam(discrete = TRUE) reads its variables off this record.
  fit$dinfo <- NULL
  fit$model[["(offset)"]] <- NULL
  fit$model[c("offset(.spicy_offset)", ".spicy_offset")] <- list(off, off)
  # model.offset() finds the column by its place: "(weights)" goes last.
  fit$model <- fit$model[order(startsWith(names(fit$model), "("))]
  attr(fit$model, "terms") <- fit$terms
  data$.spicy_offset <- off
  marginaleffects::set_modeldata(fit, data)
}

# Why no AME is taken when a predictor or an offset of the formula is a
# column extracted from a data frame (`d$x`, `d[["x"]]`, `d[, "x"]`,
# `with(d, x)`): the prediction on moved data reads the same column again,
# whatever `x` is there, and an AME of 0 was shown. An extracted constant,
# `p$knots`, is shorter than the data, and is left alone.
.ame_formula_extracts <- function(fit) {
  trm <- tryCatch(stats::terms(fit), error = function(e) NULL)
  n <- if (inherits(fit, c("spicy_vglm", "fixest"))) {
    stats::nobs(fit)
  } else {
    NROW(tryCatch(stats::fitted(fit), error = function(e) NULL))
  }
  env <- .ame_formula_env(fit)
  read <- function(e) tryCatch(eval(e, env), error = function(e) NULL)
  look <- function(e) {
    if (as.character(e[[1L]])[1L] %in% c("$", "[[", "[", "with")) {
      if (is.list(read(e[[2L]])) && NROW(read(e)) >= n) {
        return(deparse1(e))
      }
    }
    unlist(lapply(Filter(is.call, as.list(e)), look))
  }
  exprs <- as.list(attr(trm, "variables"))[-1L]
  exprs <- exprs[setdiff(seq_along(exprs), attr(trm, "response"))]
  found <- if (n > 0L) unlist(lapply(Filter(is.call, exprs), look))
  if (!is.null(found)) {
    structure(
      sprintf(
        paste0(
          "its formula reads `%s`, a column taken out of a data frame, ",
          "which a prediction on other data cannot change."
        ),
        found[1L]
      ),
      hint = paste0(
        "Write the names of the variables in the formula, give the data ",
        "frame as `data =`, and refit."
      )
    )
  }
}

# Why no AME is taken when the `.` of the formula takes a column of the
# model frame that the data do not have (.dot_takes()).
.ame_dot_refused <- function(fit) {
  why <- .dot_no_data(fit)
  if (!is.null(why)) {
    structure(
      paste0(why, "."),
      hint = "Write the predictors in the formula and refit."
    )
  }
}

# Why the AME are not taken on data read in the model frame of `fit`: a
# predictor stands there only in terms that do not give it back
# (`I(abs(x))`, `I(x > 1)`). insight names such a column after the
# variable, and the predictions agree when the term leaves its own values
# unchanged: the check of the predictions proves nothing about it. Those of
# a plm fit are not checked: the term must have its values on `data`. NULL
# when the data are not those of the model frame, or hold the predictors.
.ame_frame_lacks <- function(fit, data) {
  trm <- tryCatch(stats::terms(fit), error = function(e) NULL)
  if (!isTRUE(attr(data, "spicy_model_frame")) || is.null(trm)) {
    return(NULL)
  }
  # Neither the response nor the offsets.
  out <- c(attr(trm, "response"), attr(trm, "offset"))
  exprs <- as.list(attr(trm, "variables"))[-1L]
  exprs <- exprs[setdiff(seq_along(exprs), out)]
  vars <- .ame_without_constants(fit, .ame_predictors(fit), data)
  names(exprs) <- vapply(exprs, deparse1, "")
  mf <- if (inherits(fit, "plm")) stats::model.frame(fit)
  same <- function(e) {
    .freeze_agrees(e, data, environment(trm), mf, seq_len(nrow(data)))
  }
  for (v in vars) {
    on <- Filter(function(e) v %in% all.vars(e), exprs)
    back <- on[vapply(on, .ame_gives_back, NA, v, vars)]
    if (length(on) && !(length(back) && same(back))) {
      why <- sprintf(
        paste0(
          "its data were not found, and its model frame keeps `%s`, ",
          "from which `%s` cannot be read back."
        ),
        deparse1(on[[1L]]),
        v
      )
      cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
      return(structure(why, from_frame = TRUE, hint = .hint_no_data(cl)))
    }
  }
  NULL
}

# `data`, read by insight in the model frame of `fit`, with the columns
# the frame holds under their own name. insight names the column of
# `I(w > m)` after `w`: written before the term `w`, it took its place,
# and the AME of `w` was the effect of the threshold. It cuts a matrix into
# its columns, and leaves no `M`. NULL when no column was replaced.
.ame_frame_own_columns <- function(fit, data) {
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (
    !isTRUE(attr(data, "spicy_model_frame")) ||
      !is.data.frame(mf) ||
      nrow(mf) != nrow(data)
  ) {
    return(NULL)
  }
  taken <- Filter(
    function(v) {
      !isTRUE(all.equal(data[[v]], mf[[v]], check.attributes = FALSE))
    },
    intersect(c(names(data), .ame_predictors(fit)), names(mf))
  )
  if (length(taken) == 0L) {
    return(NULL)
  }
  data[taken] <- mf[taken]
  data
}

# For a gam, which found its data neither in the workspace nor in the calls
# that led to the table (.gam_data_env()).
.HINT_GAM_DATA <- paste0(
  "mgcv does not keep the environment of the formula. Build the table in ",
  "the function that fits the model, keep the data in the workspace, or ",
  "attach them to the model: `marginaleffects::set_modeldata(model, data)`."
)

.HINT_REFIT_WITH_DATA <-
  "Refit the model with its variables in a data frame, `data =`."

# For a flic fit made from a logistf fit, whose call names no data
# (.flic_with_data()).
.HINT_FLIC_DATA <- paste0(
  "`flic()` keeps no data: the table reads those of the `logistf()` fit it ",
  "was given. Keep that fit and its data, or write ",
  "`flic(logistf(..., data = d))` and keep `d`."
)

# What to do about the data that the call `cl` of a fit does not name. NULL
# when it names some.
.hint_no_data <- function(cl) {
  if (is.null(cl$data)) {
    if (is.null(cl$lfobject)) .HINT_REFIT_WITH_DATA else .HINT_FLIC_DATA
  }
}

# Data that insight did not find, found only in the model frame, or that
# are not those of the fit (`why`, the reason of .ame_data_check()):
# those of the call where the formula was written, on the rows of the
# fit (.ame_formula_env_data()), attached with set_modeldata() when the
# model predicts on them what it fitted. A `subset` given as a vector
# local to a function, which insight cannot evaluate, is found again
# this way, and so is a predictor kept outside the data, which has no AME
# without its column. Returns the fit, the data and the reason, unchanged
# when the data of the call do not agree with the fit.
.ame_formula_env_rescue <- function(fit, data, why) {
  out <- list(fit = fit, data = data, why = why)
  if (
    !is.null(attr(fit, "marginaleffects_modeldata")) ||
      utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(out)
  }
  # insight finds no `g` for an mmrm of `C(g, contr.sum)`. A predictor kept
  # outside the data is longer than them when the fit dropped rows, as a
  # constant of the formula may be: the data of the call tell.
  vars <- .ame_predictors(fit)
  lacks <- setdiff(vars, names(data))
  d_env <- if (length(lacks) > 0L) .ame_formula_env_data(fit)
  whole <- is.data.frame(data) &&
    all(.ame_without_constants(fit, vars, data) %in% names(data)) &&
    !any(lacks %in% names(d_env))
  if (is.null(why) && whole && !isTRUE(attr(data, "spicy_from_frame"))) {
    return(out)
  }
  own <- .ame_frame_own_columns(fit, data)
  if (!is.null(own)) {
    fit <- marginaleffects::set_modeldata(fit, own)
    out <- list(fit = fit, data = own, why = .ame_data_check(fit, own))
    why <- out$why
  }
  cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
  d_env <- d_env %||% .ame_formula_env_data(fit)
  if (
    is.data.frame(d_env) &&
      is.null(.ame_data_check(fit, d_env)) &&
      !is.null(.ame_data_predict(fit, d_env))
  ) {
    out <- list(
      fit = marginaleffects::set_modeldata(fit, d_env),
      data = d_env,
      why = NULL
    )
  } else if (
    !is.null(cl) &&
      is.null(cl$data) &&
      is.null(attr(why, "hint")) &&
      (!is.null(why) ||
        (!is.null(.ame_data_predict(fit)) &&
          is.null(.ame_data_predict(fit, data))))
  ) {
    out$why <- structure(
      if (is.null(cl$lfobject)) {
        "it was fitted without `data`, and its variables have changed or are gone."
      } else {
        "its data were not found, and its model frame does not hold all its variables."
      },
      hint = .hint_no_data(cl)
    )
  }
  out
}

# Why no AME is taken on data that .ame_data_check() cannot compare with
# the fit: those of the call of an lme or gls, found and refused by
# .nlme_get_data(), and those of a plm fit, whose predictions are not its
# fitted values (.plm_data_changed()). NULL otherwise.
.ame_data_refused <- function(fit) {
  refused <- if (inherits(fit, c("lme", "gls"))) {
    is.null(.nlme_get_data(fit)) && length(.nlme_call_data(fit))
  } else if (inherits(fit, "plm")) {
    .plm_data_changed(fit)
  }
  if (isTRUE(refused)) {
    "the data of the fit are no longer those it was fitted on."
  }
}

# The name of the `data` of the call of a fit when that object is found
# neither where its formula was written nor in the workspace: the model
# was fitted inside a function, on data local to it, with a formula
# written outside it. NULL otherwise.
.ame_call_data_lost <- function(fit) {
  cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
  if (is.null(cl$data)) {
    return(NULL)
  }
  found <- function(env) {
    is.environment(env) &&
      is.data.frame(tryCatch(eval(cl$data, env), error = function(e) NULL))
  }
  if (found(.ame_formula_env(fit)) || found(globalenv())) {
    return(NULL)
  }
  paste(deparse(cl$data, width.cutoff = 500L), collapse = " ")
}

# The hint of a warning whose data were found but are not those of the
# fit. Two causes give that symptom: data changed after the fit, or a fit
# made inside a function with a formula written outside it, whose `data`
# is then looked up where the formula was written. The fit does not say
# which. The call did, for a formula passed as an object (`lm(fm, data =
# d)` kept the name `fm`), until R-devel (trunk of 2026-12) began to
# store the formula itself there: one hint names both causes, for every
# class and every version of R.
.hint_data_modified <- function() {
  paste(
    paste0(
      "The data frame was probably modified after the model was fitted. ",
      "Refit the model, or build the table before changing the data."
    ),
    .hint_formula_outside()
  )
}

# The second cause alone, for a refusal that words the first one itself:
# the rows of a cluster column (R/abort.R), the recovered data of a
# survival estimand (.estimand_abort_rows()).
.hint_formula_outside <- function() {
  paste0(
    "If the model was fitted inside a function with a formula written ",
    "outside it, another object of the same name was found: write the ",
    "formula in the call of the model function."
  )
}

# The AME `estimate` were computed on the model frame of the fit, whose
# data insight did not find (.ame_model_data()): the table says so once,
# at every call.
.warn_ame_on_frame <- function(data, estimate, fit) {
  if (isTRUE(attr(data, "spicy_model_frame")) && !all(is.na(estimate))) {
    cl <- tryCatch(stats::getCall(fit), error = function(e) NULL)
    from <- if (is.null(cl$lfobject)) "data" else "flic"
    spicy_warn(
      .once_message("ame_on_frame", details = from),
      class = "spicy_fallback",
      spicy_once = "ame_on_frame",
      spicy_detail = from
    )
  }
}

.warn_ame_data_check <- function(fit, reason, class = "spicy_fallback") {
  hint <- if (!is.null(attr(reason, "hint"))) {
    attr(reason, "hint")
  } else if (isTRUE(attr(reason, "from_frame")) && inherits(fit, "gam")) {
    .HINT_GAM_DATA
  } else if (isTRUE(attr(reason, "from_frame"))) {
    paste0(
      "The data frame was probably removed or renamed after the model ",
      "was fitted. Refit the model, or build the table before removing ",
      "the data."
    )
  } else {
    .hint_data_modified()
  }
  spicy_warn(
    c(
      sprintf(
        "AME of this `%s` fit%s not computed: %s",
        .fit_class(fit),
        .ame_where(),
        reason
      ),
      "i" = hint,
      "i" = "AME column will be en-dashed in the displayed table."
    ),
    class = class
  )
}


# ---- Phase 7c15: AME rows for mixed-effects fits -------------------------
#
# Mixed-effects fits (lmer / glmer / glmmTMB / lme) go through the new
# `as_regression_frame()` pipeline directly -- they don't reuse the
# legacy lm/glm extractor, so the existing `extract_ame_glm()` (which
# returns rows in the legacy long format) doesn't slot in. This helper
# computes AME rows in the **frame schema** so they can be rbind-ed
# straight onto `frame$coefs`.
#
# Mechanics:
#   * `marginaleffects::avg_slopes(fit, conf_level, df = df)` --
#     response-scale AME, on the reference distribution of the
#     coefficient rows that .attach_ame_to_frame_coefs() reads
#     (.ame_reference_df()): z for glmer / glmmTMB / plain lmerMod, t
#     for lmerTest and nlme::lme, whose df go by coefficient.
#   * For factor terms, we reconstruct a coef-style `term` id
#     (e.g. `Subjectmale`) so the renderer's factor-grouping logic
#     finds these rows alongside the B-rows.
#   * `parent_var` / `label` / `factor_level_pos` are populated from
#     `detect_factor_term_meta()` (B-row alignment), falling back to
#     the model-frame columns when the factor metadata is missing
#     (ordered factors / inline `factor()` calls).
#
# Returns a zero-row frame coefs subset on failure (missing
# marginaleffects, `avg_slopes()` errors, fit class out of scope).
.compute_ame_rows_for_frame <- function(
  fit,
  ci_level,
  vc = NULL,
  hdi = FALSE,
  df = Inf,
  ame_type = .ame_type_in_force(),
  jacobian = FALSE,
  robust = !is.null(vc)
) {
  # `robust` says whether `vc` is a variance the user asked for: a frame
  # also passes the fit's own, and so does a survreg fit below.
  force(robust)
  # `jacobian = TRUE` attaches to the rows the Jacobian of each AME in the
  # coefficients, row for row ("ame_jacobian"), for the df of its
  # contrast (.ame_rows_contrast_df()).
  # `df` is the reference distribution of the AME rows. Inf (the
  # default, and every asymptotic class) means z and leaves the table
  # exactly as it was; a finite value means t at that many degrees of
  # freedom, and the same number reaches avg_slopes() so its statistic,
  # p and interval all come from ONE distribution.
  test_type <- if (is.finite(df)) "t" else "z"
  if (!spicy_pkg_available("marginaleffects")) {
    return(NULL)
  }
  # Installed but older than the floor: refused here, before avg_slopes()
  # fails on an argument it does not know and the AME column is dropped
  # under a warning that does not name the version.
  .spicy_require("marginaleffects", "The AME column")
  # insight reads the data, the formula and the design of the fit for
  # the AME (marginaleffects imports it, so it is installed).
  .spicy_require("insight", "The AME column")
  why <- .ame_no_predictor(fit)
  if (!is.null(why)) {
    .warn_ame_data_check(fit, why)
    return(NULL)
  }
  if (.is_design_fit(fit) && is.null(.design_rows(fit))) {
    .warn_ame_data_check(
      fit,
      structure(
        "it no longer holds its survey design, whose weights the AME needs.",
        hint = "Refit the model on its design."
      ),
      class = "spicy_undefined_stat"
    )
    return(NULL)
  }
  # The terms that read the other rows (`age - mean(age)`) are held at what
  # the fit read (.freeze_terms()).
  frozen <- .freeze_terms(fit)
  fit <- .glmmTMB_constants_by_value(frozen$fit)
  # The quantity of a mixed model (`ame_re`, R/regression_ame_marginal.R),
  # resolved before the computation so that a refusal is an error.
  ame_re <- .ame_re_effective(fit, .ame_re_resolve(fit))
  design_in <- NULL
  md <- NULL
  if (inherits(fit, c("stanreg", "brmsfit"))) {
    # Bayesian fits: draws-native summaries under the table's own
    # conventions (median / MAD SD / ETI-or-HDI; no statistic, no p).
    # The shared row-mapping below consumes the same column shape.
    fit <- .bayes_on_own_data(fit)
    why <- .freeze_refusal(frozen, fit, .ame_model_data(fit))
    if (!is.null(why)) {
      # nocov start -- a Stan fit, which the coverage job does not run
      .warn_ame_data_check(fit, why)
      return(NULL)
      # nocov end
    }
    ame_table <- .compute_bayes_ame_table(
      fit,
      ci_level,
      hdi = hdi,
      ame_type = ame_type
    )
    step_fit <- fit
    step_data <- NULL
  } else {
    # `vc` is the robust coefficient vcov requested for this fit (HC* / CR*).
    # Passing it to avg_slopes() makes the AME standard errors / CIs / p-values
    # honor that estimator (via the delta method) -- the AME point estimates are
    # vcov-independent and unchanged. When `vc` is NULL we omit it, so avg_slopes
    # uses the fit's own vcov (the model-based one, or the design-based estimator
    # for svyglm).
    #
    fit_ame <- .ame_gam_on_data(fit)
    # A survreg fit predicts its median (.survreg_ame_fit()).
    if (inherits(fit, "survreg")) {
      fit_ame <- .survreg_ame_fit(fit)
      vc <- .survreg_ame_vcov(fit_ame, vc)
    }
    if (inherits(fit, .WHOLE_CLASSES)) {
      fit_ame <- .whole_fit(fit)
      vc <- .whole_vcov(vc, fit)
    }
    # The data of a panel model, read where its formula was written and
    # reduced to the rows the fit used (.plm_used_data()), or read off its
    # model frame (.plm_frame_data()): insight looks for them in the
    # workspace alone, then misreads that frame.
    if (inherits(fit, "plm")) {
      d_plm <- if (utils::packageVersion("marginaleffects") >= "1.0.0") {
        .plm_used_data(fit) %||% .plm_frame_data(fit)
      }
      if (is.data.frame(d_plm)) {
        fit_ame <- marginaleffects::set_modeldata(fit_ame, d_plm)
      }
    }
    # An lme or gls: insight evaluates the call's `data` from the
    # workspace, where an object of the same name may stand for the data of
    # a fit made inside a function, and it does not apply a `subset`
    # written as `~ expr`. The rows of the fit (.nlme_get_data()) are
    # attached instead.
    if (
      inherits(fit, c("lme", "gls")) &&
        utils::packageVersion("marginaleffects") >= "1.0.0"
    ) {
      d_nlme <- .nlme_get_data(fit)
      if (is.data.frame(d_nlme)) {
        fit_ame <- marginaleffects::set_modeldata(fit, d_nlme)
      }
    }
    # insight reads every row of the data of a fixest fit, `subset`, the
    # rows with a missing value and those of zero weight included; a
    # logistf, flic or flac fit ignores `subset`, which insight applies.
    # The rows the fit used are attached (.fixest_ame_rows(),
    # .logistf_ame_rows()).
    if (utils::packageVersion("marginaleffects") >= "1.0.0") {
      d_rows <- if (inherits(fit, "fixest")) {
        .fixest_ame_rows(fit)
      } else if (inherits(fit, c("logistf", "flic", "flac"))) {
        .logistf_ame_rows(fit)
      }
      if (is.data.frame(d_rows)) {
        fit_ame <- marginaleffects::set_modeldata(fit, d_rows)
      }
    }
    # marginaleffects reads no vglm fit: it differentiates an envelope that
    # carries spicy's prediction (.vglm_ame_envelope()).
    if (inherits(fit, "spicy_vglm")) {
      fit_ame <- .vglm_ame_envelope(fit)
    }
    if (inherits(fit_ame, c("spicy_vglm_ame", .SURVREG_AME_CLASS))) {
      old <- options(
        marginaleffects_model_classes = unique(c(
          getOption("marginaleffects_model_classes"),
          class(fit_ame)[1L]
        ))
      )
      on.exit(options(old), add = TRUE)
    }
    # NULL (marginaleffects' own data) but for a fixest fit whose i()
    # factors take another reference than their first level.
    newdata <- if (inherits(fit, "fixest")) .fixest_ame_newdata(fit)
    # A design fit: its glm twin or itself, the design's own data, its
    # variance aligned by name (.design_ame_inputs()). `vc_fit` stands
    # for the fit's own variance (`TRUE`) wherever it is not `vc`. That of a
    # fixest fit may read the fixed effects its predictions go without.
    own_vcov <- c("spicy_vglm", "fixest", .OWN_VCOV_CLASSES)
    vc_fit <- if (inherits(fit, own_vcov)) {
      .fit_vcov(fit)
    } else {
      TRUE
    }
    if (inherits(fit, .WHOLE_CLASSES)) {
      vc_fit <- .whole_vcov(vc_fit, fit)
    }
    if (inherits(fit, "fixest")) {
      vc <- .fixest_ame_vcov(vc, fit)
      vc_fit <- .fixest_ame_vcov(vc_fit, fit)
    }
    # `map` can hold every coefficient: there is no variance to carry over.
    if (
      inherits(fit, "glmmTMB") &&
        !identical(ame_re, "marginal") &&
        length(.glmmTMB_free_coefs(fit)) == 0L &&
        length(.glmmTMB_smooth_coefs(fit)) == 0L
    ) {
      vc_fit <- FALSE
      vc <- NULL
    }
    design_in <- tryCatch(.design_ame_inputs(fit), error = function(e) e)
    if (inherits(design_in, "error")) {
      spicy_warn(
        c(
          sprintf("The AME of this model%s cannot be computed.", .ame_where()),
          "x" = paste0("Reason: ", conditionMessage(design_in)),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      return(NULL)
    }
    if (!is.null(design_in)) {
      fit_ame <- design_in$model
      newdata <- design_in$newdata
      vc_fit <- design_in$vcov
    }
    # The data the AME is averaged over must be those of the fit
    # (.ame_data_check()); a design fit carries its own.
    if (is.null(design_in)) {
      md <- newdata %||% .ame_model_data(fit_ame)
      # Held before the check, which predicts on the rows of the fit alone.
      held <- .ame_held_in_data(frozen, fit_ame, md)
      fit_ame <- held$fit %||% fit_ame
      md <- held$data %||% md
      why <- .ame_data_check(fit_ame, md)
      if (is.null(newdata)) {
        rescue <- .ame_formula_env_rescue(fit_ame, md, why)
        fit_ame <- rescue$fit
        md <- rescue$data
        why <- rescue$why
      }
      # The AME is weighted by the weights of the fit, one per row of
      # these data, or not computed (.ame_wts_unaligned()). Data that were
      # found and refused come before what the model frame lacks: it is read
      # in their place.
      why <- .ame_dot_refused(fit) %||%
        .ame_formula_extracts(fit) %||%
        why %||%
        .ame_data_refused(fit) %||%
        .ame_frame_lacks(fit_ame, md) %||%
        .ame_wts_unaligned(fit, if (is.data.frame(md)) nrow(md))
      if (!is.null(why)) {
        .warn_ame_data_check(fit, why)
        return(NULL)
      }
      newdata <- .ame_drop_empty_levels(fit_ame, md) %||% newdata
    }
    offset_in <- .ame_offset_in_data(fit_ame, newdata %||% md)
    fit_ame <- offset_in$fit %||% fit_ame
    newdata <- offset_in$data %||% newdata
    held <- .ame_held_in_data(frozen, fit_ame, newdata %||% md)
    if (!is.null(held)) {
      fit_ame <- held$fit
      newdata <- held$data
      frozen <- held$frozen
    }
    fit_ame <- .ame_clm_outcome(fit_ame)
    if (inherits(fit, "fixest")) {
      fit_ame <- .fixest_for_ame(fit_ame)
    }
    if (inherits(fit, c("multinom", "mblogit"))) {
      # Predicted under the names of their categories (get_predict()).
      class(fit_ame) <- c("spicy_multinom", class(fit_ame))
    }
    if (inherits(fit, c("polr", "svyolr", "clm"))) {
      class(fit_ame) <- c("spicy_ordinal", class(fit_ame))
    }
    # marginaleffects would look for the data of a vglm from its envelope, and
    # take its model frame when a matrix response stands outside them.
    if (
      inherits(fit_ame, "spicy_vglm_ame") &&
        utils::packageVersion("marginaleffects") >= "1.0.0"
    ) {
      fit_ame <- marginaleffects::set_modeldata(fit_ame, newdata %||% md)
    }
    for (put in c(.ame_without_wide, .ame_naming_na, .ame_text_as_factors)) {
      own <- put(fit_ame, newdata %||% md)
      if (!is.null(own)) {
        fit_ame <- own$model
        newdata <- if (!is.null(newdata)) own$data
        md <- own$data
      }
    }
    # Two predictors of one name, or a term that reads the other rows and that
    # the class does not hold.
    why <- .ame_matrix_homonym(fit_ame, newdata %||% md) %||%
      .freeze_refusal(frozen, fit_ame, newdata %||% md)
    if (!is.null(why)) {
      .warn_ame_data_check(fit, why)
      return(NULL)
    }
    # The predictions the AME rests on must reproduce the fit
    # (.ame_prediction_check()).
    if (.ame_guarded(fit)) {
      why <- .ame_prediction_check(
        fit_ame,
        newdata %||%
          tryCatch(
            marginaleffects::get_modeldata(fit_ame),
            error = function(e) NULL
          )
      )
      if (!is.null(why)) {
        .warn_ame_prediction_check(fit, why)
        return(NULL)
      }
    }
    # The rows of zero weight are not observations of the model
    # (.ame_positive_data()); taken out after the prediction check,
    # which matches the fitted values to every row. They are attached
    # to the model too: marginaleffects sizes the step of its numerical
    # derivative on the data of the model, not on `newdata`, and the
    # standard error of a slope moved by up to 6e-4 (relative) with them.
    observed <- .ame_positive_data(fit, newdata %||% md)
    # The levels the domain of a design leaves out.
    observed <- .ame_drop_empty_levels(fit_ame, observed %||% newdata) %||%
      observed
    if (!is.null(observed)) {
      newdata <- observed
      if (utils::packageVersion("marginaleffects") >= "1.0.0") {
        fit_ame <- marginaleffects::set_modeldata(fit_ame, newdata)
      }
    }
    newdata <- .glmmTMB_offset_constants(fit, newdata %||% md) %||% newdata
    # The model and the data a jump of the prediction is sought on.
    step_fit <- fit_ame
    step_data <- newdata %||% if (is.null(design_in)) md
    # The parts of the marginal prediction, with the joint covariance of
    # the fixed effects and the variance parameters (`vc` when robust).
    do_slopes <- function(vcarg) {
      args <- list(
        newdata = newdata,
        conf_level = ci_level,
        df = df,
        vcov = vcarg,
        # Weighted fit: the AME is the weighted average of the
        # unit-level slopes (Rd Weights section) -- the fit's prior
        # weights, or the sampling weights of a design fit.
        wts = .ame_wts_on(fit, newdata) %||% FALSE,
        variables = .ame_named_predictors(fit)
      )
      suppressWarnings(suppressMessages(
        if (is.na(ame_re) || ame_re == "conditional") {
          do.call(.spicy_avg_ame, c(list(fit_ame, ame_type), args))
        } else {
          # The fallback to the fit's own variance takes the joint
          # covariance of the model, not the robust one of `re_parts`.
          p <- if (
            !is.null(vc) &&
              !identical(vcarg, vc) &&
              identical(ame_re, "marginal")
          ) {
            .ame_re_parts(fit)
          } else {
            re_parts
          }
          .ame_re_call(fit_ame, ame_re, ame_type, p, newdata %||% md, args)
        }
      ))
    }
    fail_warn <- function(e) {
      # Data found nowhere (.ame_call_data_lost()): marginaleffects fails
      # on the model frame, and its message asks for a `newdata` that
      # table_regression() does not take.
      lost <- if (is.null(design_in) && !is.data.frame(newdata)) {
        .ame_call_data_lost(fit)
      }
      reason <- if (is.null(lost)) {
        conditionMessage(e)
      } else {
        sprintf(
          paste0(
            "the data of the fit, `%s`, are found neither where its ",
            "formula was written nor in the workspace."
          ),
          lost
        )
      }
      spicy_warn(
        c(
          .ame_failed(ame_type),
          "x" = paste0("Reason: ", reason),
          "i" = if (!is.null(lost) && inherits(fit, "gam")) {
            .HINT_GAM_DATA
          } else if (!is.null(lost)) {
            paste0(
              "The data were removed after the fit, or the model was ",
              "fitted inside a function, on data local to it, with a ",
              "formula written outside it. Refit the model with its ",
              "formula written in the call of the model function, or on ",
              "data in the workspace."
            )
          },
          .ame_empty_level_hint(newdata),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      NULL
    }
    re_parts <- NULL
    # predict() fails on a glmmTMB fit whose `offset =` is outside the data.
    # A refusal of spicy goes through. Any other error empties the cells,
    # whatever its class: R 4.7 gives the error of a missing object a
    # class of its own, which is not a simpleError.
    if (identical(ame_re, "marginal")) {
      re_parts <- tryCatch(
        .ame_re_parts(fit, vc),
        error = function(e) {
          if (inherits(e, "spicy_error")) {
            rlang::cnd_signal(e)
          }
          fail_warn(e)
        }
      )
      if (is.null(re_parts)) {
        return(NULL)
      }
    }
    # avg_slopes() takes only TRUE / FALSE / "HC0" as the vcov of a glmmTMB
    # fit: a matrix goes through its Jacobian instead. Under `map` or with a
    # smooth, insight does not read the variance
    # (get_vcov.spicy_glmmTMB_free()).
    tmb_vc <- if (inherits(fit, "glmmTMB") && !ame_re %in% "marginal") {
      vc %||%
        if (!.glmmTMB_needs_free(fit)) .altered_by_insight(.fit_vcov(fit))
    }
    ame_table <- tryCatch(
      if (!is.null(tmb_vc)) {
        .glmmTMB_ame_robust(do_slopes(TRUE), tmb_vc, ci_level)
      } else {
        do_slopes(if (!is.null(vc)) vc else vc_fit)
      },
      error = function(e) {
        # Some model types reject a custom vcov matrix in avg_slopes(), and
        # the glmmTMB route needs marginaleffects::components(). Fall back to
        # the model-based AME so the estimates still appear -- they are
        # vcov-independent; only the SE / CI / p revert to model-based --
        # with a clear warning when a robust variance was asked for. When
        # that fails too, there is no AME, and its reason is the one given.
        if (is.null(vc)) {
          return(fail_warn(e))
        }
        own <- tryCatch(do_slopes(vc_fit), error = fail_warn)
        if (isTRUE(robust) && !is.null(own)) {
          spicy_warn(
            c(
              paste0(
                "Robust-vcov AME is not available for this model type",
                .ame_where(),
                "; AME uncertainty falls back to the model-based vcov."
              ),
              "x" = paste0("Reason: ", conditionMessage(e)),
              "i" = "The AME point estimates are unaffected (they are vcov-independent)."
            ),
            class = "spicy_fallback"
          )
        }
        own
      }
    )
  }
  .ame_refuse_matrices(fit, step_data %||% .ame_model_data(fit))
  if (is.null(ame_table) || nrow(ame_table) == 0L) {
    return(NULL)
  }
  .warn_ame_on_frame(md, ame_table$estimate, fit)
  # One key per row: the term, the contrast and, for a class with
  # categories, the group.
  if (isTRUE(jacobian)) {
    jac <- tryCatch(.ame_jacobian(ame_table), error = function(e) e)
    key0 <- .ame_row_key(ame_table)
    if (anyDuplicated(key0)) {
      # nocov start -- a guard: no class with a contrast has two rows of one key
      jac <- simpleError("the rows of the AME table have no unique key.")
      # nocov end
    }
  }
  # predict() of an lrm, a polr or a svyolr leaves the offset out of a
  # prediction on new data, so avg_slopes() took every AME at offset 0: each
  # row of its table is computed again with the offset.
  if (
    inherits(fit, c("lrm", "polr", "svyolr")) &&
      !is.null(attr(stats::terms(fit), "offset"))
  ) {
    reason <- NULL
    ame_table <- tryCatch(
      .ordinal_offset_ame(
        ame_table,
        fit_ame,
        vc %||% if (is.matrix(vc_fit)) vc_fit,
        ci_level,
        df,
        ame_type,
        data = step_data
      ),
      error = function(e) {
        reason <<- conditionMessage(e)
        NULL
      }
    )
    if (is.null(ame_table)) {
      spicy_warn(
        c(
          sprintf(
            "The AME of this model with an offset%s cannot be computed.",
            .ame_where()
          ),
          "x" = paste0("Reason: ", reason),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      return(NULL)
    }
  } else if (length(.lrm_cut_names(fit)) > 0L) {
    # An ordinal lrm: marginaleffects predicts rms's upper tails
    # P(Y >= j); the table reports the category probabilities of polr's
    # AME.
    reason <- paste0(
      "`marginaleffects::avg_slopes()` did not return the ",
      "probabilities P(Y >= j) the category probabilities are ",
      "derived from."
    )
    ame_table <- tryCatch(
      .lrm_category_ame(ame_table, fit, vc, ci_level),
      error = function(e) {
        reason <<- conditionMessage(e)
        NULL
      }
    )
    if (is.null(ame_table)) {
      spicy_warn(
        c(
          sprintf(
            "The AME of this ordinal `lrm` fit%s could not be computed.",
            .ame_where()
          ),
          "x" = paste0("Reason: ", reason),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      return(NULL)
    }
  }
  ame_table <- .drop_offset_ame_rows(
    ame_table,
    if (inherits(fit, "gam")) step_fit else fit
  )
  if (nrow(ame_table) == 0L) {
    return(NULL)
  }
  # A predictor whose prediction jumps has no slope (.ame_guard_step()).
  ame_table <- .ame_drop_held(ame_table, frozen)
  ame_table <- .ame_guard_step(ame_table, step_fit, step_data, ame_type)
  ame_table <- .survreg_ame_empty_strata(ame_table, step_fit, step_data)
  ame_table <- .ame_with_inference(ame_table)
  if (inherits(fit, "glmmTMB")) {
    held <- .glmmTMB_held_ame(fit, unique(ame_table$term), ame_re)
    ame_table[ame_table$term %in% held, .AME_INFERENCE] <- NA_real_
  }

  factor_meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) {
    list()
  })
  # Engine-aware data-frame retrieval: stats::model.frame() returns
  # the lmeStruct (not the data) for nlme::lme fits, so we use
  # .nlme_get_data() instead, and an empty list for fixest fits, whose
  # data .fixest_model_data() reads (the estimation sample, or the
  # original data for a `lean = TRUE` fit, which no longer records its
  # sample while avg_slopes() still succeeds on it). lme4 + glmmTMB +
  # lm / glm all return a plain data.frame via stats::model.frame().
  mf <- if (inherits(fit, c("lme", "gls"))) {
    .nlme_get_data(fit)
  } else if (inherits(fit, "fixest")) {
    .fixest_model_data(fit)
  } else {
    # model.frame() of a svyolr on a replicate design fails (survey
    # evaluates the `design` argument in its own environment): the
    # design's data, which avg_slopes() was given, stand in for it, or
    # every factor contrast collapsed onto one row named after the factor.
    tryCatch(stats::model.frame(fit), error = function(e) NULL) %||%
      design_in$newdata
  }
  mf <- .ame_row_columns(mf, step_fit, step_data, ame_table)

  # Per-category models (ordinal polr/clm, multinomial multinom) report one AME
  # row per (predictor, outcome category) via a `group` column; single-outcome
  # models have no such column.
  has_group <- "group" %in% names(ame_table)
  if (isTRUE(jacobian) && !inherits(jac, "error")) {
    jac <- jac[match(.ame_row_key(ame_table), key0), , drop = FALSE]
  }
  ame_table <- .ame_label_contrasts(ame_table, step_fit, mf, step_data)

  rows <- lapply(seq_len(nrow(ame_table)), function(i) {
    var_name <- ame_table$term[i]
    contrast_str <- ame_table$contrast[i] %||% NA_character_

    # marginaleffects strips inline transforms like `factor(cyl)` and
    # reports the bare variable; resolve back to the model-frame
    # column name so factor metadata maps correctly.
    col_name <- .ame_lm_column(var_name, mf)
    col_name <- .ame_moved_column(col_name, var_name, contrast_str, mf, fit)
    named <- .reg_tick_as_terms(col_name, fit)
    is_factor_var <- .spicy_is_categorical(mf[[col_name]])
    lvls <- .level_names(.spicy_cat_levels(mf[[col_name]]))

    # Reconstruct a coef-style term id for factor / character / logical
    # rows so the renderer groups them under the parent header (a
    # logical is a two-level FALSE/TRUE factor in the design matrix).
    # For numeric predictors the term IS the variable name.
    term_id <- if (
      is_factor_var && !is.na(contrast_str) && grepl(" - ", contrast_str)
    ) {
      paste0(named, .contrast_level(contrast_str, lvls))
    } else {
      named
    }

    # The level of a contrast is known: a coefficient of the same name may
    # measure another one, or none (.spicy_factor_codings()).
    fmeta <- if (term_id == named) factor_meta[[term_id]]
    # Fallbacks when the coef-name lookup misses (ordered factors,
    # inline factor() calls): rebuild from the model-frame column.
    lvl_str <- NA_character_
    lvl_pos <- NA_integer_
    # A fixest fit reads the raw data, where `factor(Month)` is still
    # the integer Month: its contrasts keep their level too, for
    # .fixest_align_ame_rows() to set each on its coefficient. Not for a
    # variable in i(), whose rows that function sets by their reference.
    is_contrast <- !is.na(contrast_str) && grepl(" - ", contrast_str)
    if (
      is_contrast &&
        !is_factor_var &&
        inherits(fit, "fixest") &&
        !any(grepl(
          paste0("(^|:)\\Q", col_name, "\\E::"),
          c(names(stats::coef(fit)), as.character(fit[["collin.var"]])),
          perl = TRUE
        ))
    ) {
      lvl_str <- sub(" - .*$", "", contrast_str)
    }
    if (is_factor_var && is_contrast) {
      lvl_str <- .contrast_level(contrast_str, lvls)
      lvl_pos <- match(lvl_str, lvls)
    }

    parent_var <- fmeta$factor_term %||%
      (if (is_factor_var) named else term_id)
    label <- fmeta$factor_level %||%
      (if (!is.na(lvl_str)) lvl_str else term_id)
    pos <- fmeta$factor_level_pos %||% lvl_pos

    # Per-category AME: `term` / `label` / `parent_var` stay BARE (the predictor
    # itself), so each AME row aligns to its B row by `term`; the outcome
    # category lives ONLY in the structured `outcome_level` column. The renderer
    # pivots `outcome_level` into one AME column per category (predictors as
    # rows, categories as columns) -- the field-standard matrix layout for
    # marginal effects (Long & Freese, Williams, modelsummary).
    grp <- if (has_group) as.character(ame_table$group[i]) else NA_character_

    data.frame(
      term = term_id,
      parent_var = parent_var,
      label = label,
      factor_level_pos = as.integer(pos),
      is_ref = FALSE,
      estimate_type = "ame",
      estimate = as.numeric(ame_table$estimate[i]),
      std_error = as.numeric(ame_table$std.error[i]),
      df = df,
      statistic = as.numeric(ame_table$statistic[i]),
      p_value = as.numeric(ame_table$p.value[i]),
      ci_lower = as.numeric(ame_table$conf.low[i]),
      ci_upper = as.numeric(ame_table$conf.high[i]),
      test_type = test_type,
      outcome_level = grp,
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  # Single-outcome models have no categories: drop the all-NA outcome_level so
  # their frames stay lean (only per-category AME carries this column).
  if (!is.null(out$outcome_level) && all(is.na(out$outcome_level))) {
    out$outcome_level <- NULL
  }
  if (isTRUE(jacobian)) {
    attr(out, "ame_jacobian") <- jac
  }
  out
}


# The weights of the AME of a Bayesian fit: its slopes are averaged with
# its prior weights times its trials, as in every frequentist path (Rd
# Weights section), equal weights otherwise. The expected response of a
# brms fit with trials() is a number of successes, n p: its slopes averaged
# with the likelihood weights, over the mean number of trials
# (`per_trial`), are those of p averaged over the trials. `gap_wts` weights
# the standard deviation of a predictor under "sd".
.bayes_ame_weights <- function(fit) {
  w <- .spicy_ame_fit_wts(fit)
  out <- list(wts = w, gap_wts = w, per_trial = 1)
  bw <- if (inherits(fit, "brmsfit")) .bayes_fit_weights(fit)
  if (!is.null(bw$trials)) {
    lik <- bw$lik %||% rep(1, length(bw$trials))
    out$wts <- lik
    out$per_trial <- 1 / .wtd_mean(bw$trials, lik)
  }
  out
}

# A stanreg or brmsfit with the data it stores, on the rows it used, for
# marginaleffects to read: insight looks the data up by the name in the
# call, which may hold another data set by then. Left as it is when a
# variable of the formula stands outside the stored data.
.bayes_on_own_data <- function(fit) {
  rn <- tryCatch(rownames(stats::model.frame(fit)), error = function(e) NULL)
  d <- fit$data
  i <- if (is.data.frame(d)) match(rn, rownames(d))
  if (
    length(i) == 0L ||
      anyNA(i) ||
      utils::packageVersion("marginaleffects") < "1.0.0"
  ) {
    return(fit)
  }
  outside <- lapply(
    setdiff(.ame_predictors(fit), names(d)),
    get0,
    envir = .ame_formula_env(fit) %||% emptyenv()
  )
  if (any(vapply(outside, NROW, 1L) >= length(i))) {
    return(fit)
  }
  marginaleffects::set_modeldata(fit, d[i, , drop = FALSE])
}

# Draws-native AME table for stanreg / brmsfit, in the marginaleffects
# column shape the shared row-builder consumes. avg_slopes() computes
# the slopes per posterior draw; the summaries then follow the table's
# Bayesian conventions exactly: estimate = posterior median of the AME
# draws (identical to marginaleffects' own point estimate),
# std.error = posterior MAD SD, interval = equal-tailed quantiles or
# the HDI under ci_method = "hdi" (recomputed on the AME draws -- the
# HDI is not transformation-invariant). statistic / p.value stay NA:
# a posterior has neither, and the renderer dashes those cells like
# the B-row p column.
.compute_bayes_ame_table <- function(
  fit,
  ci_level,
  hdi = FALSE,
  ame_type = "slope"
) {
  aw <- .bayes_ame_weights(fit)
  s <- tryCatch(
    suppressWarnings(suppressMessages(
      .spicy_avg_ame(
        fit,
        ame_type,
        conf_level = ci_level,
        wts = aw$wts %||% FALSE,
        gap_wts = aw$gap_wts
      )
    )),
    error = function(e) {
      # marginaleffects' Bayesian prediction path needs the collapse
      # package; a bare library fails deep inside insight with an
      # unactionable message -- name the actual fix when that is the
      # cause.
      hint <- if (!spicy_pkg_available("collapse")) {
        "Install collapse: `install.packages(\"collapse\")`."
      } else {
        "AME column will be en-dashed in the displayed table."
      }
      spicy_warn(
        c(
          .ame_failed(ame_type),
          "x" = paste0("Reason: ", conditionMessage(e)),
          "i" = hint
        ),
        class = "spicy_fallback"
      )
      NULL
    }
  )
  if (is.null(s) || nrow(s) == 0L) {
    return(NULL)
  }
  base <- as.data.frame(s)
  has_contrast <- "contrast" %in% names(base)
  has_group <- "group" %in% names(base)

  out <- data.frame(
    term = as.character(base$term),
    contrast = if (has_contrast) {
      as.character(base$contrast)
    } else {
      NA_character_
    },
    estimate = as.numeric(base$estimate) * aw$per_trial,
    std.error = NA_real_,
    statistic = NA_real_,
    p.value = NA_real_,
    conf.low = as.numeric(base$conf.low) * aw$per_trial,
    conf.high = as.numeric(base$conf.high) * aw$per_trial,
    stringsAsFactors = FALSE
  )
  if (has_group) {
    out$group <- as.character(base$group)
  }

  dr <- tryCatch(.ame_draws(s), error = function(e) NULL)
  if (!is.null(dr) && all(c("draw", "term") %in% names(dr))) {
    lo_pr <- (1 - ci_level) / 2
    hi_pr <- 1 - lo_pr
    key_out <- paste(
      out$term,
      if (has_contrast) out$contrast else "",
      if (has_group) out$group else ""
    )
    key_dr <- paste(
      as.character(dr$term),
      if (has_contrast) as.character(dr$contrast) else "",
      if (has_group) as.character(dr$group) else ""
    )
    for (k in seq_len(nrow(out))) {
      d <- dr$draw[key_dr == key_out[k]] * aw$per_trial
      if (length(d) < 2L) {
        next
      }
      out$estimate[k] <- stats::median(d)
      out$std.error[k] <- stats::mad(d)
      ci <- if (isTRUE(hdi)) {
        .hdi_interval(d, ci_level)
      } else {
        unname(stats::quantile(d, c(lo_pr, hi_pr)))
      }
      out$conf.low[k] <- ci[1L]
      out$conf.high[k] <- ci[2L]
    }
  } else {
    # nocov start
    # posterior_draws unavailable: keep avg_slopes' own draws-based
    # median + equal-tailed interval; the SE cell dashes.
    spicy_warn(
      paste0(
        "AME draws",
        .ame_where(),
        " could not be extracted via ",
        "marginaleffects::posterior_draws(); the AME SE column ",
        "is en-dashed and the interval is marginaleffects' ",
        "equal-tailed default."
      ),
      class = "spicy_fallback"
    )
  } # nocov end
  out
}


# Terms whose coefficient is perfectly collinear (aliased): the fit returns an
# NA estimate and the frame carries an en-dashed, NON-reference B row for them.
# Their AME (and standardized) estimate is equally undefined. Works on both the
# frame schema (`is_ref`) and the legacy long-format (`is_reference`). Without
# the outcome a multinomial term starts with.
.aliased_coef_terms <- function(coefs) {
  if (is.null(coefs) || nrow(coefs) == 0L) {
    return(character(0))
  }
  is_b <- coefs$estimate_type == "B"
  # [[ (not $): data.frame $ partial-matches, so `coefs$is_ref` would
  # silently resolve to a legacy `is_reference` column and the second
  # branch could never fire -- the two schemas must be told apart
  # exactly.
  ref <- if (!is.null(coefs[["is_ref"]])) {
    coefs[["is_ref"]] %in% TRUE
  } else if (!is.null(coefs[["is_reference"]])) {
    coefs[["is_reference"]] %in% TRUE
  } else {
    rep(FALSE, nrow(coefs))
  }
  term <- .row_levels(coefs$term, coefs$term, coefs[["outcome_level"]])
  unique(term[is_b & is.na(coefs$estimate) & !ref])
}


# The AME of a predictor whose own coefficient is aliased while another of
# its terms is estimated (`I(w * 2) + w`): its cells are empty like those of
# the coefficient, though the predictor has an effect. The warning says why.
.warn_ame_aliased <- function(coefs, fit) {
  gone <- .aliased_coef_terms(coefs)
  labels <- setdiff(
    tryCatch(attr(stats::terms(fit), "term.labels"), error = function(e) NULL),
    gone
  )
  held <- Filter(function(v) v %in% unlist(lapply(labels, .ame_row_vars)), gone)
  kept <- Filter(function(l) any(.ame_row_vars(l) %in% held), labels)
  if (length(held) == 0L) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "No AME for %s in %s: the coefficient is not estimated.",
        paste0("`", held, "`", collapse = ", "),
        .partial_model(coefs$model_id[1L])
      ),
      "x" = sprintf(
        "Its column is a linear combination of the other terms. The effect is in %s.",
        paste0("`", kept, "`", collapse = ", ")
      ),
      "i" = "Keep one term for the predictor and refit."
    ),
    class = "spicy_undefined_stat"
  )
}


# Append AME rows to a frame's coefs when AME tokens are requested.
# A no-op when (a) `show_columns` doesn't ask for AME, (b) the
# marginaleffects package is unavailable, (c) `avg_slopes()` errors.
# The returned coefs always has the same schema as the input.
.attach_ame_to_frame_coefs <- function(
  coefs,
  fit,
  ci_level,
  show_columns,
  vcov_type = "model",
  cluster = NULL,
  hdi = FALSE,
  vcov_matrix = NULL,
  df = NULL,
  ame_type = .ame_type_in_force(),
  contrast_vc = NULL
) {
  # `contrast_vc`: what the df of an AME contrast are computed on when it
  # is not the matrix itself (.ame_contrast_df_of()). A plm frame gives
  # clubSandwich's object and its fit, and the AME a plain matrix.
  ame_tokens <- .AME_COLUMN_TOKENS
  if (!any(ame_tokens %in% show_columns)) {
    return(coefs)
  }
  # The reference distribution of the AME rows: the one of the
  # coefficients it depends on (.ame_reference_df()), unless the caller
  # gives the df (the design df of a survey fit).
  df_coef <- df %||% .ame_reference_df(coefs)
  df <- if (length(unique(df_coef)) == 1L) unique(df_coef) else Inf
  # Robust AME uncertainty: when a robust vcov was requested for the
  # coefficients, recompute the same matrix and pass it to avg_slopes so the AME
  # SE / CI / p honor the requested estimator. A no-op for the model-based
  # defaults (the canon "model" and the design-based "survey-Taylor"),
  # where avg_slopes uses
  # the fit's own vcov (design-based for svyglm). The AME point estimates are
  # vcov-independent either way. A frame that already computed the matrix
  # passes it via `vcov_matrix` (rq: the coefficient rows and the AME must
  # share ONE computation -- for bootstrap, one replicate draw).
  vc <- vcov_matrix
  if (
    is.null(vc) &&
      !is.null(vcov_type) &&
      !.is_model_vcov(vcov_type) &&
      !identical(vcov_type, "survey-Taylor")
  ) {
    # A spicy condition raised here is a REFUSAL, not a computation that
    # happened to fail: the design-fit guard of compute_model_vcov()
    # says a model-derived estimator must not be used on this fit.
    # Swallowing it would leave `vc = NULL`, avg_slopes() would fall back
    # to the fit's own (design-based) variance, and the footer would
    # label design standard errors "HC3". Only genuinely unexpected
    # errors degrade to the model-based AME.
    #
    # `spicy_unsupported_vcov` only, not every spicy condition: a class
    # whose vcov vocabulary is its own reaches this line with a token
    # compute_model_vcov() does not know (estimatr passes "robust",
    # which is the fit's OWN estimator and already in its variance), and
    # that is a legitimate degradation to the fit's vcov, not a refusal.
    # A refusal says the matrix must not be built at all.
    #
    # One handler, testing the class inside it: a sibling
    # `spicy_unsupported_vcov =` handler that re-raised would be caught
    # by the `error =` handler of the same tryCatch, which still holds
    # when the first one runs.
    vc <- tryCatch(
      compute_model_vcov(fit, type = vcov_type, cluster = cluster),
      error = function(e) {
        if (inherits(e, "spicy_unsupported_vcov")) {
          stop(e)
        }
        NULL
      }
    )
  }
  contrast <- if (length(unique(df_coef)) > 1L) {
    .ame_contrast_method(fit, vcov_type)
  }
  ame_rows <- .compute_ame_rows_for_frame(
    fit,
    ci_level,
    vc = vc,
    hdi = hdi,
    df = df,
    ame_type = ame_type,
    jacobian = !is.null(contrast),
    robust = !is.null(vcov_type) && !.is_model_vcov(vcov_type)
  )
  # No row, or rows of another structure, which share no column with the
  # coefficients: nothing to attach. .compute_ame_rows_for_frame() returns
  # none of the second kind, and the guard keeps a mocked caller from binding
  # garbage rows to the frame.
  if (
    is.null(ame_rows) ||
      nrow(ame_rows) == 0L ||
      length(intersect(names(coefs), names(ame_rows))) == 0L
  ) {
    return(coefs)
  }
  if (length(unique(df_coef)) > 1L) {
    ame_rows <- if (is.null(contrast)) {
      .ame_rows_min_df(ame_rows, fit, df_coef, ci_level)
    } else {
      .ame_rows_contrast_df(
        ame_rows,
        fit,
        contrast,
        contrast_vc %||% vc,
        df_coef,
        ci_level
      )
    }
  }
  ame_rows <- .ame_in_formula_order(ame_rows, fit)
  own <- which(is.na(ame_rows$factor_level_pos))
  ame_rows <- .ame_on_coef_rows(ame_rows, own, fit, coefs)
  # Read before the rows are bound: the frame passes it to the note.
  contrast_df <- isTRUE(attr(ame_rows, "ame_contrast_df"))
  # A perfectly-collinear (aliased) predictor has an NA coefficient and an
  # en-dashed B row; its AME is equally undefined, but marginaleffects returns a
  # finite 0 (not NA), which would render a misleading "0.00". Mirror the B-row
  # NA on the matching AME rows so the cell en-dashes identically (the renderer
  # en-dashes on is.na()). Match on the BARE term, before any per-outcome prefix.
  aliased <- .aliased_coef_terms(coefs)
  if (length(aliased)) {
    hit <- ame_rows$term %in% aliased
    if (any(hit)) {
      for (col in c(
        "estimate",
        "std_error",
        "ci_lower",
        "ci_upper",
        "statistic",
        "p_value"
      )) {
        ame_rows[[col]][hit] <- NA_real_
      }
    }
  }
  # When the COEFFICIENTS are themselves per-outcome (multinomial: B rows carry
  # an outcome_level and an "<outcome>: <term>" term), align the AME rows to
  # those rows by prefixing their term/label the same way -- the AME then sits
  # on the same row as the matching per-outcome coefficient. For single-block
  # coefficients (ordinal proportional-odds: one shared B per predictor) the AME
  # terms stay BARE and the renderer pivots outcome_level into per-category
  # columns. Data-driven, not class-driven.
  b_per_outcome <- "outcome_level" %in%
    names(coefs) &&
    any(!is.na(coefs$outcome_level))
  if (b_per_outcome && "outcome_level" %in% names(ame_rows)) {
    has_cat <- !is.na(ame_rows$outcome_level)
    ame_rows$term[has_cat] <- paste0(
      ame_rows$outcome_level[has_cat],
      ": ",
      ame_rows$term[has_cat]
    )
    ame_rows$label[has_cat] <- paste0(
      ame_rows$outcome_level[has_cat],
      ": ",
      ame_rows$label[has_cat]
    )
  }
  # Reference-level placeholder AME rows: the legacy lm/glm extractor
  # emits one reference row PER estimate_type (build_reference_rows:
  # "the same level is the reference for B ... AND for AME"), so the
  # factor reference line en-dashes under the AME columns. The frame
  # path synthesizes the same here -- without them the AME cells of a
  # reference row render BLANK (value absent) instead of the semantic
  # en-dash every legacy-path table shows. Per-category AME (ordinal:
  # shared B rows, one AME per outcome) gets one placeholder per
  # outcome category so every pivoted column dashes. The reference
  # outcome of a multinomial fit has AME without B rows:
  # .ame_contrast_references() marks its reference.
  ref_i <- which(coefs$estimate_type == "B" & (coefs$is_ref %in% TRUE))
  if (length(ref_i) > 0L && nrow(ame_rows) > 0L) {
    ame_parents <- unique(ame_rows$parent_var)
    ame_outs <- if ("outcome_level" %in% names(ame_rows)) {
      unique(ame_rows$outcome_level[!is.na(ame_rows$outcome_level)])
    } else {
      character(0)
    }
    add <- lapply(ref_i, function(r) {
      if (!(coefs$parent_var[r] %in% ame_parents)) {
        return(NULL) # nocov
      }
      ref_out <- if ("outcome_level" %in% names(coefs)) {
        coefs$outcome_level[r]
      } else {
        NA_character_
      }
      outs <- if (length(ame_outs) > 0L) {
        if (!is.na(ref_out)) ref_out else ame_outs
      } else {
        NA_character_
      }
      do.call(
        rbind,
        lapply(outs, function(o) {
          row <- ame_rows[1L, , drop = FALSE]
          row[1L, ] <- NA
          row$term <- coefs$term[r]
          row$parent_var <- coefs$parent_var[r]
          row$label <- coefs$label[r]
          row$factor_level_pos <- coefs$factor_level_pos[r]
          row$is_ref <- TRUE
          row$estimate_type <- "ame"
          if ("outcome_level" %in% names(row)) {
            row$outcome_level <- o
          }
          row
        })
      )
    })
    add <- do.call(rbind, Filter(Negate(is.null), add))
    if (!is.null(add) && nrow(add) > 0L) {
      ame_rows <- rbind(ame_rows, add)
    }
  }
  ame_rows <- .ame_contrast_references(ame_rows, fit)
  # The AME of a level is on the row of its coefficient, which brms names its
  # own way.
  ame_rows$term <- .as_coef_names(ame_rows$term, fit)
  # Column-union rbind: per-category AME rows carry an `outcome_level` column
  # the proportional-odds B rows (polr / clm) lack, and the base coefs may carry
  # columns the AME rows lack. Pad both sides to the union so the structured
  # category dimension is PRESERVED (not dropped) -- the renderer / structured
  # accessor can then key off it instead of parsing the term prefix.
  out <- .rbind_union(coefs, ame_rows)
  # TRUE when every AME took the df of its own contrast
  # (.ame_rows_contrast_df()): the frame of the class reads it at once into
  # info$extras$ame_contrast_df, and the note then says no "smallest df".
  if (contrast_df) {
    attr(out, "ame_contrast_df") <- TRUE
  }
  out
}


# The variables among `blocks`, the blocks of the AME rows of a level, that
# the formula recodes, `fct_collapse(g)` or `interaction(g, h)`: no
# coefficient bears their levels, those of the data. As detect_factor_terms()
# gives a term coded by contrasts.
.ame_lone_blocks <- function(blocks, fit) {
  known <- vapply(detect_factor_terms(fit), `[[`, "", "factor_term")
  blocks <- setdiff(blocks, c(known, NA))
  data <- if (length(blocks) > 0L) .fit_data(fit) %||% .ame_model_data(fit)
  Filter(
    length,
    lapply(blocks, function(v) {
      x <- data[[gsub("`", "", v)]] %||% .term_values(v, data, fit)
      # A number read as classes. A matrix of several columns has no levels.
      if (is.numeric(x) && NCOL(x) == 1L) {
        x <- factor(x)
      }
      if (.spicy_is_categorical(x)) {
        list(
          factor_term = v,
          reference_dropped = FALSE,
          contrast_type = "contrast",
          levels = .level_names(intersect(.spicy_cat_levels(x), x))
        )
      }
    })
  )
}


# The AME rows, of a frame or of the lm and glm route, with the reference row
# of each factor that has none among them: the reference of the coefficients,
# and, for contrasts, polynomials included, a term that recodes the factor, or
# the other outcomes, the level none of the rows is for. One per outcome, as
# the rows of the levels.
.ame_contrast_references <- function(rows, fit) {
  col <- if (is.null(rows$parent_var)) {
    c(block = "factor_term", level = "factor_level", ref = "is_reference")
  } else {
    c(block = "parent_var", level = "label", ref = "is_ref")
  }
  blocks <- rows[[col[["block"]]]]
  is_ref <- rows[[col[["ref"]]]] %in% TRUE
  lone <- .ame_lone_blocks(blocks[!is.na(rows$factor_level_pos)], fit)
  terms <- Filter(
    function(ft) ft$reference_dropped || ft$contrast_type != "treatment",
    c(detect_factor_terms(fit), lone)
  )
  names(terms) <- vapply(terms, `[[`, "", "factor_term")
  outcome <- rows[["outcome_level"]] %||% rep(NA_character_, nrow(rows))
  pre <- .outcome_prefix(rows$term, outcome)
  label <- .row_levels(rows[[col[["level"]]]], rows$term, outcome)
  add <- lapply(unique(blocks), function(block) {
    of <- which(blocks %in% block)
    marked <- of[is_ref[of]]
    one <- of[!outcome[of] %in% outcome[marked]]
    one <- one[!duplicated(outcome[one])]
    # The reference of the other outcomes, for one without coefficients.
    levels <- terms[[block]]$levels %||% character()
    free <- setdiff(levels, label[of])
    if (length(free) > 1L) {
      free <- c(intersect(free, .held_levels(fit, block)), free)
    }
    ref <- c(
      label[marked],
      intersect(terms[[block]]$reference_level, free),
      free,
      NA
    )[1L]
    if (length(one) == 0L || is.na(ref)) {
      return(NULL)
    }
    out <- rows[one, , drop = FALSE]
    keep <- c(col[["block"]], "estimate_type", "outcome_level")
    keep <- c(keep, "model_id", "outcome", "is_singular", "is_intercept")
    out[setdiff(names(out), keep)] <- NA
    out$factor_level_pos <- c(
      rows$factor_level_pos[marked],
      match(ref, levels)
    )[1L]
    out$term <- paste0(pre[one], block, ref)
    out[[col[["level"]]]] <- paste0(pre[one], ref)
    out[[col[["ref"]]]] <- TRUE
    out
  })
  do.call(rbind, c(list(rows), add))
}


# A multinomial row starts with its outcome, "b: ", in its term and its label.
.outcome_prefix <- function(term, outcome) {
  pre <- paste0(outcome, ": ")
  pre[is.na(outcome) | !startsWith(term, pre)] <- ""
  pre
}

# The levels of the rows, without their outcome.
.row_levels <- function(label, term, outcome) {
  if (is.null(outcome)) {
    return(label)
  }
  substring(label, nchar(.outcome_prefix(term, outcome)) + 1L)
}

# The levels of the factor `term` among the rows of the fit, without those of
# zero weight. None when the data are not found.
.held_levels <- function(fit, term) {
  d <- tryCatch(
    if (.is_design_fit(fit)) {
      .design_ame_data(fit)
    } else if (inherits(fit, "fixest")) {
      .fixest_model_data(fit)
    } else if (inherits(fit, c("lm_robust", "iv_robust"))) {
      .ame_model_data(fit)
    } else {
      .fit_model_frame(fit)
    },
    error = function(e) NULL
  )
  x <- if (!is.null(d)) d[[gsub("`", "", term)]] %||% .term_values(term, d, fit)
  w <- .ame_row_wts(fit)
  .level_names(.level_values(if (length(w) == length(x)) x[w > 0] else x))
}


# The AME rows in the order the terms of the fit first name their variable,
# and those of a variable in the order of the categories of the outcome:
# marginaleffects sorts both by name. Rows of no term come last.
.ame_in_formula_order <- function(rows, fit) {
  labs <- tryCatch(
    attr(stats::terms(fit), "term.labels"),
    error = function(e) NULL
  )
  # The columns of a matrix, `Ma` of `M`, stand where it does.
  columns <- .matrix_columns(fit)
  vars <- unlist(lapply(labs, .ame_row_vars))
  vars <- unlist(lapply(vars, function(v) c(v, columns[[v]])))
  by <- rows$parent_var %||% rows$factor_term
  by <- ifelse(is.na(by) | rows$term %in% unlist(columns), rows$term, by)
  at <- vapply(by, function(t) min(1e6, match(.ame_row_vars(t), vars, 1e6L)), 1)
  outcome <- rows[["outcome_level"]]
  place <- if (is.null(outcome)) {
    order(at)
  } else {
    order(at, match(outcome, .outcome_levels(fit)))
  }
  # Column by column: the rows keep their attributes.
  rows[] <- lapply(rows, function(x) x[place])
  rows
}

# The AME rows moved to the coefficient rows of their term. The numeric ones,
# `own`, go where .ame_coef_terms() finds, and take the label and the block of
# the coefficient. So do the columns of a matrix, whose coefficients rms names
# its own way. The levels of a variable go to the term that reorders it
# (.terms_on_own_levels()), in its order.
.ame_on_coef_rows <- function(ame_rows, own, fit, coefs) {
  on_row <- .ame_coef_terms(ame_rows$term[own], fit, coefs)
  hit <- on_row != ame_rows$term[own] |
    on_row %in% intersect(unlist(.matrix_columns(fit)), coefs$term)
  # The rows of a multinom fit start with their outcome, "b: ".
  bare <- function(x) {
    if (is.null(coefs[["outcome_level"]])) {
      return(x)
    }
    ifelse(is.na(coefs$outcome_level), x, sub("^.*?: ", "", x))
  }
  at <- match(on_row[hit], bare(coefs$term))
  ame_rows$term[own[hit]] <- on_row[hit]
  for (col in intersect(
    c("label", "parent_var", "factor_term", "factor_level", "factor_level_pos"),
    names(ame_rows)
  )) {
    value <- coefs[[col]]
    ame_rows[[col]][own[hit]] <- (if (col == "label") bare(value) else value)[
      at
    ]
  }
  block <- intersect(c("parent_var", "factor_term"), names(ame_rows))
  level <- intersect(c("label", "factor_level"), names(ame_rows))[1L]
  read <- .glmmTMB_constants_by_value(fit)
  data <- .fit_data(fit) %||% .ame_model_data(fit)
  held <- .terms_on_own_levels(read, data)
  for (term in names(held)) {
    i <- which(ame_rows[[block]] == held[[term]]$variable)
    lv <- as.character(ame_rows[[level]][i])
    ame_rows$term[i] <- paste0(term, lv)
    ame_rows[[block]][i] <- term
    ame_rows$factor_level_pos[i] <- match(
      lv,
      .level_names(held[[term]]$levels)
    )
  }
  .ame_on_reference(ame_rows, .term_references(read, data), block, level)
}

# The rows of the levels against the reference of the coefficients, `terms`
# (.term_references()), when marginaleffects took them against another level:
# a logical variable is always FALSE then TRUE. The one difference between
# two levels changes its sign. Between more levels there is none to take,
# and the reason is given.
.ame_on_reference <- function(rows, terms, block, level) {
  for (term in names(terms)) {
    ref <- .level_names(terms[[term]]$reference)
    i <- which(rows[[block]] == term)
    is_ref <- (rows[["is_ref"]] %||% rows[["is_reference"]])[i] %in% TRUE
    lv <- as.character(rows[[level]][i])
    if (!any(lv == ref & !is_ref)) {
      next
    }
    pair <- .level_names(terms[[term]]$levels)
    if (length(pair) == 2L) {
      lv <- rev(pair)[match(lv, pair)]
      rows[[level]][i] <- lv
      rows$term[i] <- paste0(term, lv)
      rows$factor_level_pos[i] <- match(lv, pair)
      for (col in intersect(c("estimate", "statistic"), names(rows))) {
        rows[[col]][i] <- -rows[[col]][i]
      }
      ci <- if ("ci_low" %in% names(rows)) {
        c("ci_low", "ci_high")
      } else {
        c("ci_lower", "ci_upper")
      }
      rows[i, ci] <- -rows[i, rev(ci)]
      next
    }
    spicy_warn(
      c(
        sprintf(
          paste0(
            "No %s for `%s`%s: another term reads the order of its levels, and ",
            "they cannot be compared with \"%s\", the reference of its ",
            "coefficients."
          ),
          if (all(rows$estimate_type[i] == "ame")) {
            "AME"
          } else {
            "RMST or risk difference"
          },
          terms[[term]]$variable,
          .ame_where(),
          ref
        ),
        "i" = sprintf(
          "Refit the model on data where \"%s\" is the first level.",
          ref
        )
      ),
      class = "spicy_undefined_stat"
    )
    rows <- .ame_rows_at(rows, !seq_len(nrow(rows)) %in% i)
  }
  rows
}


# The term each numeric AME of `ame_terms` is shown on. A variable that
# enters the model through one term, of one coefficient and of no other
# variable, `log(x + 1)` or `I(x^2)`, takes the row of that coefficient.
# A variable that names a column of a matrix term called on bare
# variables, `cbind(x1, x2)` or the `FO(x1, x2)` of rsm, takes the row of
# that column. The column of a matrix whose name has backticks,
# `` `my M`a ``, takes them. Any other keeps its name. The coefficients of a
# multinom fit are named after their outcome, "b: log(x + 1)".
.ame_coef_terms <- function(ame_terms, fit, coefs) {
  labs <- tryCatch(
    attr(stats::terms(fit), "term.labels"),
    error = function(e) NULL
  )
  # Without the constants of the formula, `k` of `I(x - k)`.
  vars <- lapply(labs, .ame_row_vars)
  held <- .ame_without_constants(fit, unlist(vars), .ame_model_data(fit))
  vars <- lapply(vars, intersect, held)
  bare_call <- grepl("^[[:alnum:]._:]+\\([[:alnum:]._, ]+\\)$", labs)
  rows <- coefs$term
  if (!is.null(coefs$outcome_level)) {
    rows <- c(rows, sub("^.*?: ", "", rows[!is.na(coefs$outcome_level)]))
  }
  unticked <- gsub("`", "", rows)
  vapply(
    ame_terms,
    function(v) {
      i <- which(vapply(vars, function(x) v %in% x, logical(1)))
      one <- length(i) == 1L && length(vars[[i]]) == 1L && labs[[i]] %in% rows
      column <- intersect(paste0(labs[i[bare_call[i]]], v), rows)
      if (v %in% rows) {
        v
      } else if (one) {
        labs[[i]]
      } else if (length(column) == 1L) {
        column
      } else if (v %in% unticked) {
        rows[[match(v, unticked)]]
      } else {
        v
      }
    },
    character(1),
    USE.NAMES = FALSE
  )
}


# The AME is tested on the reference distribution of the coefficients
# it depends on (dev/decisions/2026-11-21-ame-reference-distribution.md):
# the df of each coefficient row, Inf for a z test, named by term. One
# value when they share it (t on the residual df, or z); several when the
# df go by coefficient (lme containment, lmerTest Satterthwaite, estimatr
# CR2), and .ame_rows_min_df() takes the smallest one each AME depends
# on. A frame without tested coefficients (a posterior) gives z.
.ame_reference_df <- function(coefs) {
  b <- coefs[
    coefs$estimate_type %in%
      "B" &
      !(coefs$is_ref %in% TRUE) &
      !is.na(coefs$estimate) &
      coefs$test_type %in% c("t", "z"),
    ,
    drop = FALSE
  ]
  stats::setNames(ifelse(b$test_type == "t", b$df, Inf), b$term)
}

# Each AME row on t with the smallest df among the coefficients its
# Jacobian loads on: in a model linear in its coefficients, those of the
# terms that hold the variable (an exact zero test, where the numerical
# Jacobian of avg_slopes() carries noise as large as a true small
# loading); every coefficient otherwise. The emmeans "containment" rule.
.ame_rows_min_df <- function(ame_rows, fit, df_coef, ci_level) {
  dep <- tryCatch(
    if (isTRUE(insight::model_info(fit, verbose = FALSE)$is_linear)) {
      # The design of the fit first, from what the fit stores: insight
      # reads the data again, and fails on a fit made in a function
      # (ivreg, iv_robust), which left the rule on every coefficient.
      # Only the "assign" attribute is read, which does not depend on
      # the rows; it is kept when its columns name the coefficients.
      X <- tryCatch(
        suppressWarnings(stats::model.matrix(fit)),
        error = function(e) NULL
      )
      if (
        is.null(attr(X, "assign")) ||
          !all(names(df_coef) %in% colnames(X))
      ) {
        X <- insight::get_modelmatrix(fit)
      }
      fac <- attr(stats::terms(fit), "factors")
      vars <- lapply(rownames(fac), function(r) all.vars(str2lang(r)))
      stats::setNames(
        lapply(attr(X, "assign"), function(k) {
          if (k == 0L) character(0) else unlist(vars[fac[, k] > 0])
        }),
        colnames(X)
      )
    },
    error = function(e) NULL
  )
  dep <- .ame_read_columns(dep, fit)
  columns <- unlist(.matrix_columns(fit))
  for (i in which(!(ame_rows$is_ref %in% TRUE))) {
    # The column of a matrix is a variable of its own.
    v <- if (ame_rows$term[i] %in% columns) {
      ame_rows$term[i]
    } else {
      .ame_row_vars(ame_rows$parent_var[i])
    }
    cf <- names(dep)[vapply(dep, function(u) any(v %in% u), logical(1))]
    cf <- intersect(cf, names(df_coef))
    df_i <- min(df_coef[if (length(cf)) cf else names(df_coef)])
    if (!is.finite(df_i)) {
      next
    }
    est <- ame_rows$estimate[i]
    se <- ame_rows$std_error[i]
    crit <- stats::qt(1 - (1 - ci_level) / 2, df_i)
    ame_rows$df[i] <- df_i
    ame_rows$test_type[i] <- "t"
    ame_rows$p_value[i] <- 2 * stats::pt(-abs(est / se), df_i)
    ame_rows$ci_lower[i] <- est - crit * se
    ame_rows$ci_upper[i] <- est + crit * se
  }
  ame_rows
}

# The fits whose upstream package gives the df of any contrast L'b, the
# AME being the contrast of its Jacobian row (decision of 2026-12-18):
# lmerTest's Satterthwaite df under the variance of the fit, pbkrtest's
# Kenward-Roger df under the variance of that name, mmrm's df
# of the method of the fit, clubSandwich's Satterthwaite df under CR0 to
# CR3 (the rule of an lm; "plm" for a panel fit, on the object its
# variance was computed on). NULL keeps .ame_rows_min_df(), the
# containment rule of an lme. Under `df`, the rows are tested again.
.ame_contrast_method <- function(fit, vcov_type) {
  if (.df_in_force()) {
    return(NULL)
  }
  if (inherits(fit, "mmrm")) {
    return("mmrm")
  }
  if (
    identical(vcov_type, "CR0") ||
      identical(vcov_type, "CR1") ||
      identical(vcov_type, "CR2") ||
      identical(vcov_type, "CR3")
  ) {
    # An lm comes here in place of an ivreg fit (.ivreg_ame_fit()).
    if (
      inherits(fit, c("lmerMod", "lme", "ivreg")) ||
        identical(class(fit), "lm")
    ) {
      "clubSandwich"
    } else if (inherits(fit, "plm")) {
      "plm"
    }
  } else if (identical(vcov_type, .KR_VCOV)) {
    "pbkrtest"
  } else if (inherits(fit, "lmerModLmerTest") && .is_model_vcov(vcov_type)) {
    "lmerTest"
  }
}

# The df of each row of `J`, a contrast of the coefficients, by the
# upstream package of `method` (.ame_contrast_method()).
.ame_contrast_df_of <- function(J, fit, method, vc) {
  d <- switch(
    method,
    lmerTest = apply(
      J[, names(lme4::fixef(fit)), drop = FALSE],
      1L,
      function(l) {
        lmerTest::contest1D(fit, l, ddf = "Satterthwaite")$df
      }
    ),
    pbkrtest = apply(
      J[, colnames(vc), drop = FALSE],
      1L,
      .kr_ddf,
      fit = fit,
      V = vc
    ),
    mmrm = apply(J[, names(fit$beta_est), drop = FALSE], 1L, function(l) {
      mmrm::df_1d(fit, l)$df
    }),
    clubSandwich = clubSandwich::linear_contrast(
      fit,
      vcov = vc,
      contrasts = J[, colnames(vc), drop = FALSE],
      test = "Satterthwaite"
    )$df,
    # `vc` is the pair of .plm_robust_vcov(): clubSandwich's matrix and
    # the fit it was computed on. Its coefficients are those of the plm
    # fit in the same order; the weighted lm of a weighted pooling fit
    # names them otherwise.
    plm = {
      L <- J[, names(stats::coef(fit)), drop = FALSE]
      colnames(L) <- colnames(vc$vcov)
      clubSandwich::linear_contrast(
        vc$fit,
        vcov = vc$vcov,
        contrasts = L,
        test = "Satterthwaite"
      )$df
    }
  )
  as.numeric(d)
}

# Each AME row on t with the df of its contrast, the Jacobian row read by
# .compute_ame_rows_for_frame(), computed by the upstream package of
# `method`; the estimate and the standard error stay. If the df cannot be
# computed, every row takes the smallest df among the coefficients it
# depends on (.ame_rows_min_df()), with a spicy_fallback warning, and the
# note says that rule.
.ame_rows_contrast_df <- function(
  ame_rows,
  fit,
  method,
  vc,
  df_coef,
  ci_level
) {
  on <- which(
    !(ame_rows$is_ref %in% TRUE) &
      is.finite(ame_rows$std_error) &
      ame_rows$std_error > 0
  )
  d <- tryCatch(
    {
      J <- attr(ame_rows, "ame_jacobian")
      if (inherits(J, "error")) {
        stop(J) # nocov -- components() failing on an avg_slopes() table; the fallback it leads to is tested by a mock
      }
      d <- .ame_contrast_df_of(J[on, , drop = FALSE], fit, method, vc)
      if (length(d) != length(on) || !all(is.finite(d) & d > 0)) {
        stop("the df are not all finite and positive.")
      }
      d
    },
    error = function(e) e
  )
  if (inherits(d, "error")) {
    spicy_warn(
      c(
        sprintf(
          "The df of the AME contrasts of this `%s` fit%s could not be computed.",
          .fit_class(fit),
          .ame_where()
        ),
        "x" = paste0("Reason: ", conditionMessage(d)),
        "i" = "Each AME takes the smallest df among the coefficients it depends on."
      ),
      class = "spicy_fallback"
    )
    return(.ame_rows_min_df(ame_rows, fit, df_coef, ci_level))
  }
  est <- ame_rows$estimate[on]
  se <- ame_rows$std_error[on]
  crit <- stats::qt(1 - (1 - ci_level) / 2, d)
  ame_rows$df[on] <- d
  ame_rows$test_type[on] <- "t"
  ame_rows$p_value[on] <- 2 * stats::pt(-abs(est / se), d)
  ame_rows$ci_lower[on] <- est - crit * se
  ame_rows$ci_upper[on] <- est + crit * se
  attr(ame_rows, "ame_contrast_df") <- TRUE
  ame_rows
}


# rbind two coefs-shaped data.frames with differing columns: pad each to the
# union (NA of the source column's type) and bind in the first frame's order.
#
# The padding is rep()'d to the target's own row count rather than left as
# the length-1 typed NA: `[[<-` on a data.frame recycles a scalar only
# into a frame that HAS rows, and errors against zero of them. `a` is
# the side that reaches here empty -- an intercept-only ordinal fit
# (`y ~ 1`) has no coefficient rows at all, and arrives with its
# cut-points as `b`. Every caller guards `b` on `nrow(b) > 0L`, so its
# own rep() is symmetry rather than a demonstrated case; it costs
# nothing and keeps the two halves readable as one rule.
.rbind_union <- function(a, b) {
  for (col in setdiff(names(b), names(a))) {
    a[[col]] <- rep(b[[col]][NA_integer_], nrow(a))
  }
  for (col in setdiff(names(a), names(b))) {
    b[[col]] <- rep(a[[col]][NA_integer_], nrow(b))
  }
  rbind(a, b[, names(a), drop = FALSE])
}
