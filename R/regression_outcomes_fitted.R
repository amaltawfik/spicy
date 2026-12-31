# One exposure across several outcomes, from models the user fitted:
# `table_regression_outcomes(outcomes = list(Death = m1, "Systolic BP" =
# m2), exposure = treatment)`. The models go into the same
# `spicy_outcomes_screen` bundle as the models the function fits itself,
# marked `fitted`, and are rendered by its as_regression_frame() method:
# each row is the exposure row of the table_regression() of its model.
# What the function would otherwise build from its arguments is read off
# each model here: the covariates (its other terms), the weights, the
# labels, the type of the model (the title, the N sentence).

# Is `x` a fitted model, as an element of `outcomes` must be? Any classed
# object that is not data, a formula or a table: the class gate of
# table_regression() then says whether the class is supported.
.outcomes_is_model <- function(x) {
  is.object(x) &&
    !is.atomic(x) &&
    !is.function(x) &&
    !is.data.frame(x) &&
    !inherits(
      x,
      c(
        "formula",
        "family",
        "quosure",
        "Surv",
        "spicy_screen",
        "spicy_regression_table",
        "survey.design"
      )
    )
}

# Is `x` a list of models, as a list passed to `data` by mistake is?
.outcomes_is_model_list <- function(x) {
  is.list(x) &&
    !is.object(x) &&
    length(x) > 0L &&
    any(vapply(x, .outcomes_is_model, logical(1)))
}

# The models of `outcomes`, when it is a list of fitted models: typed as
# `list(Death = m1, BP = m2)`, injected with `!!`, or an object holding
# the list (`outcomes = fits`, `outcomes = lapply(...)`). NULL for any
# other form (a tidyselect selection, a list of `Surv()` expressions),
# which the function reads as before. A list that mixes `Surv()`
# expressions and models is refused.
.outcomes_fitted_list <- function(quo, call = rlang::caller_env()) {
  if (rlang::quo_is_missing(quo)) {
    return(NULL)
  }
  expr <- rlang::quo_get_expr(quo)
  env <- rlang::quo_get_env(quo)
  is_surv <- function(e) {
    is.call(e) && deparse1(e[[1L]]) %in% c("Surv", "survival::Surv")
  }
  # Models joined by `c()` are merged into the list of their components.
  if (is.call(expr) && deparse1(expr[[1L]]) %in% c("c", "base::c")) {
    joined <- lapply(as.list(expr)[-1L], function(e) {
      tryCatch(rlang::eval_tidy(e, env = env), error = function(err) NULL)
    })
    if (any(vapply(joined, .outcomes_is_model, logical(1)))) {
      spicy_abort(
        c(
          "The models of `outcomes` are joined by `c()`, which merges their components.",
          "i" = "Put them in a list: `outcomes = list(Death = m1, \"Systolic BP\" = m2)`."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  items <- if (
    is.call(expr) && deparse1(expr[[1L]]) %in% c("list", "base::list")
  ) {
    as.list(expr)[-1L]
  } else if (is.list(expr) && !is.object(expr)) {
    expr
  }
  if (!is.null(items)) {
    if (length(items) == 0L) {
      return(NULL)
    }
    surv <- vapply(items, is_surv, logical(1))
    values <- lapply(seq_along(items), function(i) {
      if (surv[i]) {
        return(NULL)
      }
      tryCatch(
        rlang::eval_tidy(items[[i]], env = env),
        error = function(e) {
          structure(list(error = e), class = "spicy_eval_failed")
        }
      )
    })
    # An element that cannot be evaluated (an object that does not exist,
    # a fit that fails, a package that is not installed) is named, with
    # the error it raised. A list of `Surv()` expressions is read later.
    failed <- vapply(values, inherits, logical(1), "spicy_eval_failed")
    if (any(failed) && !any(surv)) {
      i <- which(failed)[1L]
      nm <- names(items)[i]
      spicy_abort(
        sprintf(
          "The element %s of `outcomes` cannot be evaluated.",
          if (is.null(nm) || is.na(nm) || !nzchar(nm)) {
            sprintf("%d", i)
          } else {
            sprintf("`%s`", nm)
          }
        ),
        class = "spicy_invalid_input",
        parent = values[[i]]$error,
        call = call
      )
    }
    values[failed] <- list(NULL)
    is_model <- vapply(values, .outcomes_is_model, logical(1))
    if (!any(is_model)) {
      return(NULL)
    }
    if (any(surv)) {
      spicy_abort(
        c(
          "`outcomes` mixes fitted models and `Surv()` expressions.",
          "i" = paste0(
            "Fit the survival models too and pass every outcome as a ",
            "model, or pass `Surv()` expressions alone with `data` and ",
            "`method = \"coxph\"`."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    names(values) <- names(items)
    return(values)
  }
  if (rlang::is_symbol(expr) || is.call(expr)) {
    value <- tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
    if (.outcomes_is_model_list(value)) {
      return(value)
    }
  }
  NULL
}

# The checks of a list of fitted models: each element a model, named once
# (the name labels its rows), two at least.
.outcomes_check_fitted <- function(fits, call = rlang::caller_env()) {
  form <- "E.g. `outcomes = list(Death = m1, \"Systolic BP\" = m2)`."
  nms <- names(fits)
  if (is.null(nms) || any(is.na(nms) | !nzchar(nms)) || anyDuplicated(nms)) {
    spicy_abort(
      c(
        "Each model of `outcomes` must be named, once: the name labels its rows.",
        "i" = form
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  bad <- !vapply(fits, .outcomes_is_model, logical(1))
  if (any(bad)) {
    what <- vapply(fits[bad], .screen_class_phrase, character(1))
    spicy_abort(
      c(
        sprintf(
          "Every element of `outcomes` must be a fitted model; %s.",
          paste(
            sprintf("`%s` is %s", nms[bad], what),
            collapse = ", "
          )
        ),
        "i" = form
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (length(fits) == 1L) {
    spicy_abort(
      c(
        "`table_regression_outcomes()` needs at least two outcomes.",
        "i" = sprintf(
          "For the one model `%s`, use `table_regression()`.",
          nms
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(NULL)
}

# The arguments a fitted model already carries: refused when typed beside
# a list of models, each with what to do instead. `data` is refused too:
# each model keeps its own.
.outcomes_refuse_fitted_args <- function(
  supplied,
  call = rlang::caller_env()
) {
  why <- c(
    data = "each model was fitted on its own data",
    covariates = "each model's other terms are its covariates",
    method = "the class of each model says how it was fitted",
    family = "the family is that of each model",
    weights = "each model carries its own weights",
    complete_cases = "each model was fitted on its own sample"
  )
  typed <- intersect(names(why), supplied)
  if (length(typed) == 0L) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "`%s` does not go with a list of fitted models in `outcomes`.",
        typed[1L]
      ),
      "i" = sprintf(
        "Drop `%s`: %s.",
        typed[1L],
        why[[typed[1L]]]
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# A list of models passed as the first argument, `data`.
.outcomes_refuse_models_as_data <- function(data, call = rlang::caller_env()) {
  if (!.outcomes_is_model_list(data)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      "A list of fitted models goes to `outcomes`, not to `data`.",
      "i" = paste0(
        "Write `table_regression_outcomes(outcomes = list(Death = m1, ",
        "BP = m2), exposure = treatment)`."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# The exposure of a list of models, without data to select it from: its
# name, unquoted or as a string. A bare name is the exposure itself, even
# when an object of that name holds a string (`exposure = e` names `e`);
# a string held in an object is injected (`exposure = !!e`), or given by
# a call that evaluates to it (`exposure = vars[1]`).
.outcomes_fitted_exposure <- function(quo, call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(quo)
  if (rlang::is_symbol(expr)) {
    return(rlang::as_string(expr))
  }
  value <- if (is.character(expr)) {
    expr
  } else {
    tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
  }
  if (!is.character(value) || length(value) != 1L || is.na(value)) {
    spicy_abort(
      c(
        "`exposure` must name one term of the models.",
        "i" = "E.g. `exposure = treatment` or `exposure = \"treatment\"`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  value
}

# The term labels of the fixed part of a model, as its terms() writes
# them, the random-effect bars left out. NULL when the model has none
# that can be read.
.outcomes_fit_term_labels <- function(fit) {
  labs <- attr(.outcomes_fit_terms(fit), "term.labels")
  if (is.null(labs)) {
    return(NULL)
  }
  labs[!grepl("|", labs, fixed = TRUE)]
}

# The terms object the term labels of a model are read from.
.outcomes_fit_terms <- function(fit) {
  tt <- tryCatch(stats::terms(fit), error = function(e) NULL)
  # The terms of a GAM name the variables of its smooths (`age`); its
  # formula names the smooths (`s(age)`), as the user wrote them.
  if (inherits(fit, "gam")) {
    tt <- NULL
  }
  # flic and flac keep the names of their coefficients as `terms`, which
  # carry no term labels: their formula does.
  if (is.null(attr(tt, "term.labels"))) {
    f <- tryCatch(stats::formula(fit), error = function(e) NULL)
    if (inherits(f, "brmsformula")) {
      f <- f$formula
    }
    tt <- if (inherits(f, "formula")) {
      tryCatch(stats::terms(f), error = function(e) NULL)
    }
  }
  tt
}

# The variables of each interaction among the term labels `labs` of a
# model (terms object `tt`), unticked, keyed by the unticked label: the
# `order` of a term says whether it is an interaction, the `factors`
# matrix gives its variables, so `factor(sex):dose` holds `factor(sex)`
# and `dose`, and a variable named `a:b` is no interaction. A terms
# object without them: the calls to `:` of the label, parsed.
.outcomes_interactions <- function(tt, labs) {
  ord <- attr(tt, "order")
  fac <- attr(tt, "factors")
  read <- !is.null(ord) && is.matrix(fac) && !is.null(colnames(fac))
  out <- lapply(labs, function(l) {
    parts <- if (read && l %in% colnames(fac)) {
      if (ord[[match(l, attr(tt, "term.labels"))]] > 1L) {
        rownames(fac)[fac[, l] > 0L]
      }
    } else {
      .outcomes_colon_parts(l)
    }
    if (length(parts) > 1L) gsub("`", "", parts, fixed = TRUE)
  })
  names(out) <- gsub("`", "", labs, fixed = TRUE)
  out[lengths(out) > 0L]
}

# The operands of the calls to `:` of a term label, as written; NULL for
# a label that is no interaction.
.outcomes_colon_parts <- function(label) {
  walk <- function(x) {
    if (is.call(x) && identical(x[[1L]], as.name(":"))) {
      c(walk(x[[2L]]), walk(x[[3L]]))
    } else {
      deparse1(x, backtick = TRUE)
    }
  }
  e <- tryCatch(str2lang(label), error = function(e) NULL)
  if (!is.null(e)) {
    parts <- walk(e)
    if (length(parts) > 1L) parts
  }
}

# The exposure in each model: a term of its own, entered once, as it is.
# Absent, transformed (`log(dose)`), or also in an interaction or another
# term: refused, naming the model. Returns, per model, the other terms
# (its covariates). `held` is the string an object named like the exposure
# holds where the function was called, for the hint of the refusal.
.outcomes_check_fitted_exposure <- function(
  fits,
  exposure,
  held = NULL,
  call = rlang::caller_env()
) {
  out <- vector("list", length(fits))
  for (k in seq_along(fits)) {
    who <- names(fits)[k]
    labs <- .outcomes_fit_term_labels(fits[[k]])
    inter <- .outcomes_interactions(.outcomes_fit_terms(fits[[k]]), labs)
    if (is.null(labs)) {
      spicy_abort(
        c(
          sprintf("The terms of the model for `%s` cannot be read.", who),
          "i" = "Pass that model to `table_regression()`."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    bare <- gsub("`", "", labs, fixed = TRUE)
    uses <- vapply(
      labs,
      function(l) {
        v <- tryCatch(all.vars(str2lang(l)), error = function(e) l)
        exposure %in% gsub("`", "", v, fixed = TRUE)
      },
      logical(1)
    )
    other <- labs[uses & bare != exposure]
    if (!exposure %in% bare || length(other) > 0L) {
      in_inter <- other[gsub("`", "", other, fixed = TRUE) %in% names(inter)]
      msg <- if (length(in_inter) > 0L) {
        sprintf(
          "The exposure `%s` is in an interaction in the model for `%s` (`%s`).",
          exposure,
          who,
          in_inter[1L]
        )
      } else if (length(other) > 0L) {
        sprintf(
          "The exposure `%s` enters the model for `%s` as `%s`.",
          exposure,
          who,
          other[1L]
        )
      } else if (exposure %in% .outcomes_zero_part_labels(fits[[k]])) {
        sprintf(
          "The exposure `%s` is in the zero part of the model for `%s` only, not in its count part.",
          exposure,
          who
        )
      } else {
        sprintf(
          "The exposure `%s` is not a term of the model for `%s`.",
          exposure,
          who
        )
      }
      inject <- if (
        is.character(held) && !exposure %in% bare && held %in% bare
      ) {
        sprintf(
          "`%s` holds \"%s\": write `exposure = !!%s` to name that term.",
          exposure,
          held,
          exposure
        )
      }
      spicy_abort(
        c(
          msg,
          "i" = inject,
          "i" = paste0(
            "The exposure must be a main effect, entered as it is, in every ",
            "model: its row is the one the table shows."
          ),
          "i" = if (length(labs) > 0L) {
            sprintf(
              "The terms of that model: %s.",
              paste0("`", labs, "`", collapse = ", ")
            )
          } else {
            "That model has no term."
          }
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    # The fixed effects fixest absorbs adjust the model too.
    absorbed <- if (inherits(fits[[k]], "fixest")) {
      as.character(fits[[k]]$fixef_vars)
    }
    # The interactions ride along, for the note.
    out[[k]] <- structure(
      c(bare[bare != exposure], absorbed),
      interactions = inter
    )
  }
  out
}

# The terms of the zero part of a zero-inflated or hurdle model, whose
# rows the table does not show. Empty for any other model.
.outcomes_zero_part_labels <- function(fit) {
  tt <- if (inherits(fit, c("zeroinfl", "hurdle"))) {
    fit$terms$zero
  } else if (inherits(fit, "glmmTMB")) {
    zi <- fit$modelInfo$allForm$ziformula
    if (inherits(zi, "formula") && length(all.vars(zi)) > 0L) {
      tryCatch(stats::terms(zi), error = function(e) NULL)
    }
  }
  gsub("`", "", attr(tt, "term.labels") %||% character(0), fixed = TRUE)
}

# The classes a table of outcomes cannot take, refused by name before
# their terms are read: a class table_regression() does not support, and
# a nonlinear model, whose rows are its parameters, not terms.
.outcomes_refuse_classes <- function(fits, call = rlang::caller_env()) {
  for (k in seq_along(fits)) {
    fit <- fits[[k]]
    who <- names(fits)[k]
    if (inherits(fit, "nls")) {
      spicy_abort(
        c(
          sprintf(
            "The model for `%s` is an `nls` fit: its rows are its parameters, not terms, and none of them is the row of an exposure.",
            who
          ),
          "i" = "Pass that model to `table_regression()`."
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    if (!.has_as_regression_frame_method(fit)) {
      spicy_abort(
        c(
          sprintf(
            "The model for `%s` is of class `%s`, which `table_regression()` does not support.",
            who,
            class(fit)[1L]
          ),
          "i" = paste0(
            "Supported model classes: ",
            paste(.supported_models_registry()$class, collapse = ", "),
            "."
          )
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    .refuse_inherited_subclass(fit, hint = FALSE)
  }
  invisible(NULL)
}

# Bayesian and frequentist models in one table: one interval column
# would hold credible intervals for some rows and confidence intervals for
# others, under one header, and one p-value family would count the
# frequentist models alone. Refused.
.outcomes_refuse_mixed_bayes <- function(fits, call = rlang::caller_env()) {
  bayes <- vapply(
    fits,
    function(f) inherits(f, c("brmsfit", "stanreg")),
    logical(1)
  )
  if (any(bayes) && !all(bayes)) {
    spicy_abort(
      c(
        "`outcomes` mixes Bayesian and frequentist models.",
        "x" = sprintf(
          "Bayesian: %s. Frequentist: %s.",
          .screen_join_names(names(fits)[bayes]),
          .screen_join_names(names(fits)[!bayes])
        ),
        "i" = paste0(
          "Their interval column would hold credible intervals for some ",
          "rows and confidence intervals for others, and their p-values ",
          "would be adjusted over the frequentist models alone."
        ),
        "i" = paste0(
          "Make two tables, one of each kind (`table_stack()` puts them ",
          "one above the other)."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  all(bayes)
}

# The display of each covariate in the note, and of the exposure in the
# title, for models without `data`: `labels` (a named vector, or TRUE for
# the `label` attribute each model's data gives the variable), then
# `note_labels`. A term that is not a bare variable (`log(age)`) keeps its
# term label unless a name gives it one.
.outcomes_fitted_labels <- function(vars, fits, labels, note_labels) {
  shown <- vars
  if (is.character(labels)) {
    hit <- vars %in% names(labels)
    shown[hit] <- unname(labels[vars[hit]])
  }
  if (.labels_attr_base(labels)) {
    found <- .reg_union_labels(lapply(fits, function(f) {
      tryCatch(.reg_model_var_labels(f, vars), error = function(e) character(0))
    }))
    hit <- shown == vars & vars %in% names(found)
    shown[hit] <- unname(found[vars[hit]])
  }
  .note_labels_of(vars, shown, note_labels)
}

# The table of a list of fitted models. Called by
# table_regression_outcomes() with its own arguments, `data` and the
# others a model carries already refused.
.outcomes_from_fits <- function(
  fits,
  exposure_quo,
  p_adjust,
  show_columns,
  show_intercept,
  labels,
  title,
  dots,
  show_columns_default = FALSE,
  note,
  note_add,
  note_source,
  note_labels,
  call_env,
  user_call
) {
  .outcomes_check_fitted(fits, call = call_env)
  .outcomes_refuse_classes(fits, call = call_env)
  # Each fit enters the table as it enters table_regression().
  fits <- lapply(fits, .fit_as_omit)
  exposure_name <- .outcomes_fitted_exposure(exposure_quo, call = call_env)
  if (exposure_name %in% names(fits)) {
    spicy_abort(
      c(
        sprintf("The outcome name `%s` is also the exposure.", exposure_name),
        "i" = "Give that outcome another name in the `outcomes` list."
      ),
      class = "spicy_invalid_input",
      call = call_env
    )
  }
  # A name that holds a string where the function was called: the refusal
  # of an exposure that is no term says how to inject it.
  held <- if (rlang::is_symbol(rlang::quo_get_expr(exposure_quo))) {
    tryCatch(rlang::eval_tidy(exposure_quo), error = function(e) NULL)
  }
  if (!(is.character(held) && length(held) == 1L && !is.na(held))) {
    held <- NULL
  }
  covariates <- .outcomes_check_fitted_exposure(
    fits,
    exposure_name,
    held = held,
    call = call_env
  )
  # A Bayesian table has no p-value: the default columns leave it out,
  # as table_regression() does for one such model.
  shown <- show_columns
  if (
    .outcomes_refuse_mixed_bayes(fits, call = call_env) && show_columns_default
  ) {
    shown <- setdiff(show_columns, "p")
  }
  if (
    !is.null(dots$cluster) &&
      is.atomic(dots$cluster) &&
      !is.character(dots$cluster)
  ) {
    spicy_abort(
      c(
        "`cluster` must name a column of each model's data for a list of models.",
        "i" = paste0(
          "The models need not share their rows, so one vector cannot ",
          "match them all: write `cluster = ~site` or `cluster = \"site\"`."
        )
      ),
      class = "spicy_invalid_input",
      call = call_env
    )
  }
  if (is.list(dots$cluster) && !inherits(dots$cluster, "formula")) {
    spicy_abort(
      c(
        "`cluster` must be one formula or one column name for a list of models.",
        "i" = "Write `cluster = ~site`: it is read in the data of each model."
      ),
      class = "spicy_invalid_input",
      call = call_env
    )
  }
  # The variables of a stratum, of a frailty and of an interaction between
  # covariates are named in the note by their labels.
  vars <- unique(c(
    exposure_name,
    unlist(covariates),
    unlist(lapply(covariates, function(v) {
      lapply(v, .outcomes_term_parts, inter = attr(v, "interactions"))
    }))
  ))
  # The names of `note_labels` are checked by table_regression(), which
  # knows the variables the notes of the models name.
  dots$note_labels <- note_labels
  noted <- .outcomes_fitted_labels(vars, fits, labels, note_labels)
  names(noted) <- vars
  exposure_note <- noted[[exposure_name]]
  # The random effects of a mixed model are not rows of the exposure: the
  # table has none, and its note does not speak of their cells.
  if (isTRUE(dots$show_re)) {
    spicy_abort(
      c(
        "`show_re = TRUE` is not available for `table_regression_outcomes()`.",
        "i" = "The table shows the exposure rows only: pass a mixed model to `table_regression()` for its random effects."
      ),
      class = "spicy_invalid_input",
      call = call_env
    )
  }
  dots$show_re <- FALSE
  # No fit-statistic row: the class defaults of table_regression() would
  # be read off the bundle, not off its models (a GEE or a design-based
  # model has no AIC). glance() keeps the statistics of each model.
  if (is.null(dots$show_fit_stats)) {
    dots$show_fit_stats <- FALSE
  }
  dots$show_intercept <- show_intercept
  dots$p_adjust <- p_adjust
  exponentiate_by <- .outcomes_exponentiate(dots, names(fits), call_env)
  if (!is.null(exponentiate_by)) {
    dots$exponentiate <- any(exponentiate_by)
  }

  bundle <- structure(
    list(
      fits = fits,
      outcomes = names(fits),
      exposure = exposure_name,
      covariates = unique(unlist(covariates)),
      covariates_by_fit = covariates,
      covariates_note = noted,
      exposure_note = exposure_note,
      methods = rep(NA_character_, length(fits)),
      families = vector("list", length(fits)),
      complete_cases = FALSE,
      n_data = NA_integer_,
      weights = NULL,
      show_intercept = show_intercept,
      exponentiate = exponentiate_by,
      fitted = TRUE
    ),
    class = c("spicy_outcomes_screen", "spicy_screen")
  )
  names(bundle$fits) <- names(fits)
  title_typed <- is.character(title) && nzchar(title)
  .screen_call_table_regression(
    list(bundle),
    c(
      list(
        show_columns = shown,
        labels = labels,
        title = title,
        note = note,
        note_add = note_add,
        note_source = note_source
      ),
      dots
    ),
    call = user_call,
    title_typed = title_typed
  )
}

# The rows of the exposure in the frame of fitted model `k`: at least one
# (a multinomial-choice model names its terms otherwise), and none in a
# second component (the zero part of a zero-inflated or hurdle model,
# the dispersion part), which would give the outcome two rows.
.outcomes_check_fitted_frame <- function(
  block,
  frame,
  bundle,
  k,
  call = rlang::caller_env()
) {
  who <- bundle$outcomes[[k]]
  cls <- class(bundle$fits[[k]])[1L]
  expo <- c(bundle$exposure, .reg_tick_names(bundle$exposure))
  in_component <- any(vapply(
    frame$info$extras$component_blocks %||% list(),
    function(b) {
      # A component block names its rows by term, as the main one does.
      is.data.frame(b$coefs) &&
        any(b$coefs$term %in% c(block$term, expo) & !is.na(b$coefs$estimate))
    },
    logical(1)
  ))
  if (in_component) {
    spicy_abort(
      c(
        sprintf(
          "The `%s` model for `%s` has the exposure in more than one component.",
          cls,
          who
        ),
        "i" = paste0(
          "A table of outcomes shows one row of the exposure per outcome: ",
          "pass that model to `table_regression()`."
        )
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  if (!any(block$estimate_type == "B")) {
    spicy_abort(
      c(
        if (inherits(bundle$fits[[k]], "vglm")) {
          # Its rows are grouped by linear predictor.
          sprintf(
            "The `%s` model for `%s` has one set of coefficients per linear predictor.",
            cls,
            who
          )
        } else {
          sprintf(
            "The `%s` model for `%s` has no coefficient row of the exposure `%s`.",
            cls,
            who,
            bundle$exposure
          )
        },
        "i" = "Pass that model to `table_regression()`."
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  invisible(NULL)
}

# The models of a list of fitted models that refuse the variance `vt`, as
# a refusal names them: by their outcomes, with their classes ("the
# model of `SBP` (`lmerMod`)").
.outcomes_vcov_refusers <- function(bundle, vt) {
  no <- !vapply(
    bundle$fits,
    function(f) vt %in% .robust_vcov_support(f),
    logical(1)
  )
  if (!any(no)) {
    # Unreachable: the refusal is raised when the bundle does not support
    # `vt`, and its support is the intersection of its fits' supports
    # (`.robust_vcov_support()`), so at least one fit refuses.
    no[] <- TRUE # nocov
  }
  cls <- unique(vapply(bundle$fits[no], function(f) class(f)[1L], character(1)))
  sprintf(
    "the model%s of %s (%s)",
    if (sum(no) > 1L) "s" else "",
    .screen_join_names(bundle$outcomes[no]),
    paste0("`", cls, "`", collapse = ", ")
  )
}

# The checks of the frames of a list of fitted models, once each frame is
# built: one row of the exposure per coefficient (a model that gives one
# per level of its outcome, or per component, has no one row per
# outcome), and the same coefficients of the exposure in every model.
.outcomes_check_fitted_blocks <- function(
  blocks,
  fits,
  call = rlang::caller_env()
) {
  who <- names(fits)
  terms_k <- vector("list", length(blocks))
  for (k in seq_along(blocks)) {
    b <- blocks[[k]]
    # The coefficient rows: the estimand columns of a Cox model (RMST,
    # risk difference) add rows of their own for the same terms.
    b <- b[!b$is_intercept & b$estimate_type == "B", , drop = FALSE]
    multi <- anyDuplicated(b$term) > 0L ||
      ("outcome_level" %in% names(b) && any(!is.na(b$outcome_level)))
    if (multi) {
      spicy_abort(
        c(
          sprintf(
            "The `%s` model for `%s` gives the exposure one row per level of its outcome.",
            class(fits[[k]])[1L],
            who[k]
          ),
          "i" = paste0(
            "A table of outcomes shows one row of the exposure per outcome: ",
            "pass that model to `table_regression()`."
          )
        ),
        class = "spicy_unsupported",
        call = call
      )
    }
    # The reference level is marked, so two references differ.
    terms_k[[k]] <- ifelse(
      b$is_ref,
      paste0(b$term, " (ref.)"),
      b$term
    )
  }
  ref <- terms_k[[1L]]
  for (k in seq_along(terms_k)[-1L]) {
    if (!setequal(terms_k[[k]], ref) || length(terms_k[[k]]) != length(ref)) {
      spicy_abort(
        c(
          "The exposure does not have the same coefficients in every model.",
          "x" = sprintf(
            "`%s`: %s.",
            who[1L],
            paste0("`", ref, "`", collapse = ", ")
          ),
          "x" = sprintf(
            "`%s`: %s.",
            who[k],
            paste0("`", terms_k[[k]], "`", collapse = ", ")
          ),
          "i" = paste0(
            "Code the exposure alike in every model: the same type, ",
            "levels and reference level."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  invisible(NULL)
}

# The design sentences of a table of fitted models: "One model per
# outcome, fitted separately.", then what each model is adjusted for,
# read off its terms, then the grouping factors of its random effects,
# whose rows the table does not show ("Random effects: site.",
# .outcomes_groups_note()). Each
# sentence is bare when every model says it; otherwise one sentence per
# distinct text, opening with the outcomes whose models it holds for
# ("Death, Relapse: Adjusted for age and sex."), and "Unadjusted." for a
# model without covariates beside adjusted ones.
.outcomes_fitted_design <- function(bundle) {
  lab <- function(v) {
    x <- unname(bundle$covariates_note[v])
    # `covariates_note` names every covariate and every variable of a
    # term, and its labels are never NA (an NA label attribute is not
    # read): the fallback is defensive.
    if (length(x) != 1L || is.na(x)) .reg_untick(v) else x # nocov
  }
  # A term is named by its label, an interaction of covariates by the
  # labels of its variables, joined as the rows of an interaction are
  # ("sex x dose"), any other term as it is written (`s(age)`).
  display <- function(t, inter) {
    own <- unname(bundle$covariates_note[t])
    if (
      identical(.outcomes_term_kind(t, inter), "interaction") &&
        identical(own, t)
    ) {
      return(paste(
        vapply(.outcomes_term_parts(t, inter), lab, character(1)),
        collapse = spicy_str("label_interaction_sep")
      ))
    }
    lab(t)
  }
  # A stratum of a Cox model is no covariate: the model is stratified by
  # it. A frailty is a random effect, said with the grouping factors.
  adjust <- vapply(
    bundle$covariates_by_fit,
    function(v) {
      inter <- attr(v, "interactions")
      kind <- vapply(
        v,
        .outcomes_term_kind,
        character(1),
        inter = inter,
        USE.NAMES = FALSE
      )
      adj <- vapply(
        v[kind %in% c("term", "interaction")],
        display,
        character(1),
        inter = inter,
        USE.NAMES = FALSE
      )
      strata <- unique(unlist(lapply(
        v[kind == "strata"],
        .outcomes_term_parts
      )))
      strata <- vapply(strata, lab, character(1), USE.NAMES = FALSE)
      if (length(adj) > 0L && length(strata) > 0L) {
        spicy_fmt(
          "note_outcomes_adjusted_stratified",
          .join_and(adj),
          .join_and(strata)
        )
      } else if (length(strata) > 0L) {
        spicy_fmt("note_outcomes_stratified", .join_and(strata))
      } else if (length(adj) > 0L) {
        spicy_fmt("note_outcomes_adjusted_for", .join_and(adj))
      } else {
        spicy_str("note_outcomes_unadjusted")
      }
    },
    character(1)
  )
  if (all(adjust == spicy_str("note_outcomes_unadjusted"))) {
    adjust[] <- NA_character_
  }
  # One sentence each, so that table_stack() prints a sentence its
  # panels share once.
  c(
    spicy_str("note_outcomes_separate"),
    .outcomes_lines_by_outcome(adjust, bundle$outcomes)
  )
}

# The grouping factors of the random effects of each fitted model, its
# frailties among them.
.outcomes_fitted_groups <- function(bundle, frames) {
  lapply(seq_along(frames), function(k) {
    re <- frames[[k]]$info$random_effects
    vc <- re$variance_components
    g <- if (is.data.frame(vc)) {
      as.character(.re_groups_of(vc))
    }
    # A block whose covariance matrix is given has no row.
    g <- c(g, vapply(re$structures, `[[`, character(1), "group"))
    v <- bundle$covariates_by_fit[[k]]
    frail <- v[vapply(v, .outcomes_term_kind, character(1)) == "frailty"]
    g <- unique(c(g, unlist(lapply(frail, .outcomes_term_parts))))
    g[!is.na(g) & nzchar(g)]
  })
}

# Their sentences, from the extras of the frame of the table.
.outcomes_groups_note <- function(x) {
  groups <- vapply(
    x$outcomes_groups,
    function(g) {
      if (length(g) == 0L) {
        return(NA_character_)
      }
      spicy_fmt("note_outcomes_random_effects", .join_and(g))
    },
    character(1)
  )
  .outcomes_lines_by_outcome(groups, x$outcome_blocks$outcome)
}

# The kind of a covariate term of a fitted model: the stratum of a Cox
# model (`strata(sex)`), a shared frailty (`frailty(site)`), an
# interaction of covariates (`sex:dose`, a name of `inter`, read by
# .outcomes_interactions()), or a term as it is written.
.outcomes_term_kind <- function(term, inter = NULL) {
  if (grepl("^(survival::)?strata\\(", term)) {
    "strata"
  } else if (grepl("^(survival::)?frailty(\\.[A-Za-z]+)?\\(", term)) {
    "frailty"
  } else if (term %in% names(inter)) {
    "interaction"
  } else {
    "term"
  }
}

# The variables a stratum, a frailty or an interaction names; none for
# any other term.
.outcomes_term_parts <- function(term, inter = NULL) {
  switch(
    .outcomes_term_kind(term, inter),
    strata = ,
    frailty = tryCatch(
      all.vars(str2lang(term)),
      error = function(e) character(0)
    ),
    interaction = inter[[term]],
    character(0)
  )
}

# A sentence said by some outcomes' models (`texts`, NA where a model has
# nothing to say): bare when every model says the same, else one sentence
# per distinct text, opening with its outcomes. NULL when none says any.
.outcomes_lines_by_outcome <- function(texts, outcomes) {
  said <- !is.na(texts)
  if (!any(said)) {
    return(NULL)
  }
  if (all(said) && length(unique(texts)) == 1L) {
    return(texts[[1L]])
  }
  vapply(
    unique(texts[said]),
    function(t) {
      spicy_fmt(
        "note_model_line",
        .join_note_vars(outcomes[said & texts == t]),
        .case_after_label(t)
      )
    },
    character(1),
    USE.NAMES = FALSE
  )
}

# The default title of a table of fitted models: the model, as the title
# of one such model names it, when every outcome has the same
# ("Linear mixed-effects regression of each outcome on treatment"), else
# "Regression of each outcome on treatment". The prefixes are those of the
# frames of the models.
.outcomes_fitted_title <- function(frames, exposure_note) {
  prefixes <- unique(.table_title_prefixes(frames))
  if (length(prefixes) == 1L) {
    disp <- .title_prefix_display(prefixes)
    if (!is.null(disp)) {
      return(spicy_fmt("title_outcomes_model", disp, exposure_note))
    }
    if (
      is.null(.spicy_title_prefix_table(.spicy_language_option(
        getOption("spicy.language", "en")
      )))
    ) {
      return(.spicy_fmt_en("title_outcomes_model", prefixes, exposure_note))
    }
  }
  spicy_fmt("title_outcomes", exposure_note)
}
