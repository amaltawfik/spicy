# ---------------------------------------------------------------------------
# Average marginal effects of a stats::nls() fit.
#
# The coefficients of an nls fit are the parameters of its formula, not the
# coefficients of predictors: the AME are those of the variables the formula
# reads, on rows of their own under the parameters. They are averaged over
# the rows the fit used, which its model object keeps, with the weights of
# the fit. .spicy_avg_ame() (R/regression_ame.R) computes them on the
# prediction f(x, theta) and the covariance of the parameters.
# ---------------------------------------------------------------------------

# Why an nls fit has no AME, NULL when it has.
.nls_ame_refused <- function(fit) {
  if (identical(fit$call$algorithm, "plinear")) {
    paste0(
      "with `algorithm = \"plinear\"`, the linear parameter is solved again ",
      "from the others each time they move: it cannot be moved on its own, and the ",
      "standard error of the AME needs it. Write this parameter in the ",
      "formula and refit with the default algorithm."
    )
  } else if (!is.language(stats::formula(fit)[[2L]])) {
    paste0(
      "the formula has no response, and its right-hand side is a residual, ",
      "not a prediction. Write the outcome on the left-hand side and refit."
    )
  } else if (length(.nls_predictors(fit, .nls_used_data(fit))) == 0L) {
    paste0(
      "no variable of the formula has a parameter: nothing it estimates is ",
      "the effect of a predictor."
    )
  }
}

# The names the formula of an nls fit gives its parameters: `Vm` for the
# coefficients `Vm1` and `Vm2` of `Vm[state]`.
.nls_parameters <- function(fit) {
  env <- fit$m$getEnv()
  Filter(
    function(v) {
      value <- mget(v, env, ifnotfound = NA)
      all(names(unlist(value)) %in% names(stats::coef(fit)))
    },
    all.vars(stats::formula(fit)[[3L]])
  )
}

# The variables on the right-hand side of an nls fit, on the rows the fit
# used: its model object holds them after `subset` and the missing values,
# whatever became of the data since. A constant of the formula is not one of
# them. A matrix stays one column, but for `scale(x)`, which is a vector.
.nls_used_data <- function(fit) {
  env <- fit$m$getEnv()
  n <- length(fit$m$resid())
  vars <- setdiff(all.vars(stats::formula(fit)[[3L]]), .nls_parameters(fit))
  data <- mget(vars, env, inherits = FALSE, ifnotfound = list(NULL))
  data <- Filter(function(x) NROW(x) == n, data)
  data <- lapply(data, function(x) {
    if (is.matrix(x) && ncol(x) == 1L) x[, 1L] else x
  })
  structure(data, class = "data.frame", row.names = .set_row_names(n))
}

# The variables of `data` that have an effect the fit estimates.
.nls_predictors <- function(fit, data) {
  rhs <- stats::formula(fit)[[3L]]
  intersect(.nls_read_with(rhs, .nls_parameters(fit)), names(data))
}

# The names the expression `e` reads together with a parameter: not those of
# a term added without one, `+ log(time)`, nor those inside offset().
.nls_read_with <- function(e, parameters) {
  if (is.call(e) && .call_name(e) %in% c("+", "-", "(")) {
    return(unique(unlist(lapply(
      as.list(e)[-1L],
      .nls_read_with,
      parameters = parameters
    ))))
  }
  read <- function(e) {
    if (!is.call(e)) {
      all.vars(e)
    } else if (.call_name(e) != "offset") {
      args <- as.list(e)[-1L]
      unlist(lapply(args[nzchar(as.character(args))], read))
    }
  }
  if (any(all.vars(e) %in% parameters)) {
    setdiff(read(e), parameters)
  }
}

# The variables of `e` inside the brackets of `Vm[state]`, or beside the
# `==` of `(batch == 2) * V2` with `calls` the comparisons.
.nls_index_vars <- function(e, calls = c("[", "[[")) {
  if (!is.call(e)) {
    return(character(0))
  }
  args <- as.list(e)[-1L]
  # Without the empty argument of `B[state, ]`.
  args <- args[nzchar(as.character(args))]
  inside <- if (.call_name(e) %in% calls) {
    read <- if (.call_name(e) %in% c("[", "[[")) args[-1L] else args
    unlist(lapply(read, all.vars))
  }
  unique(c(inside, unlist(lapply(args, .nls_index_vars, calls = calls))))
}

# TRUE when the value of a row of `data` depends on the other rows, as with
# `x - mean(x)` or a cumulated sum: predicted on a part of the rows, in
# another order, it changes. The parts are the halves of a number and the
# levels of a categorical variable. Each keeps a row per level, for
# `factor(g)` to have its levels, as marginaleffects does in the data it
# predicts, up to 100 levels in all.
.nls_reads_other_rows <- function(predict, data) {
  whole <- predict(data)
  first <- lapply(Filter(.spicy_is_categorical, data), function(x) {
    which(!duplicated(x))
  })
  kept <- if (sum(lengths(first)) <= 100L) unlist(first)
  parts <- lapply(data, function(x) {
    if (.spicy_is_categorical(x)) {
      split(seq_along(x), as.character(x))
    } else if (is.numeric(x) || .ame_is_time(x)) {
      at <- order(x)
      half <- seq_len(ceiling(length(at) / 2))
      list(at[half], rev(at)[half])
    }
  })
  for (part in unlist(parts, recursive = FALSE)) {
    rows <- rev(union(kept, part))
    if (!isTRUE(all.equal(predict(data[rows, , drop = FALSE]), whole[rows]))) {
      return(TRUE)
    }
  }
  FALSE
}

# The data and the variables of the AME of an nls fit on the rows `data`. A
# number that selects a parameter, `Vm[batch]` with batches 1 and 2 or
# `(batch == 2) * V2`, is a factor here: it has no slope. `without`: the
# variables without an AME, by name, with the reason.
.nls_ame_inputs <- function(fit, predict, data) {
  rhs <- stats::formula(fit)[[3L]]
  fitted <- predict(data)
  same <- function(d) isTRUE(all.equal(predict(d), fitted))
  vars <- .nls_predictors(fit, data)
  index <- .nls_index_vars(rhs)
  compared <- .nls_index_vars(rhs, c("==", "!=", "%in%"))
  without <- character(0)
  for (v in vars) {
    x <- data[[v]]
    binary <- all(x %in% 0:1)
    if (is.numeric(x) && (v %in% index || (v %in% compared && !binary))) {
      moved <- replace(data, v, list(factor(x)))
      if (same(moved)) {
        data <- moved
      } else if (v %in% index && !binary) {
        without[[v]] <- paste0(
          "it selects a parameter and enters the formula as a number too. ",
          "Select the parameter by a factor and refit."
        )
      }
    } else if (is.logical(x)) {
      # marginaleffects keeps the levels of a factor alone: `factor(on)`
      # would lose one.
      moved <- replace(data, v, list(factor(x)))
      if (same(moved)) {
        data <- moved
      }
    } else if (is.factor(x) && nlevels(x) > length(unique(x))) {
      moved <- replace(data, v, list(droplevels(x)))
      if (same(moved)) {
        data <- moved
      } else {
        without[[v]] <- paste0(
          "one of its levels has no row in the fit, and the formula reads ",
          "the position of the others. Drop that level and refit."
        )
      }
    }
    if (!(is.numeric(x) || .ame_is_time(x) || .spicy_is_categorical(x))) {
      without[[v]] <- sprintf(
        "it is of class `%s`, and an AME needs a number or a factor.",
        class(x)[1L]
      )
    } else if (.spicy_is_categorical(data[[v]]) && length(unique(x)) < 2L) {
      without[[v]] <- "it takes one value on the rows of the fit."
    }
  }
  list(data = data, vars = vars, without = without)
}

.warn_nls_without_ame <- function(without) {
  if (length(without) == 0L) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "No AME for %s in this `nls` fit.",
        paste0("`", names(without), "`", collapse = ", ")
      ),
      stats::setNames(
        paste0("`", names(without), "`: ", without),
        rep("x", length(without))
      )
    ),
    class = "spicy_undefined_stat"
  )
}

# Why the prediction of an nls fit cannot be moved, for
# .warn_ame_data_check(); NULL when it can. `data`: the rows of the fit,
# `moved`: those the AME is taken on (.nls_ame_inputs()).
.nls_prediction_refusal <- function(fit, predict, data, moved) {
  matrices <- names(Filter(is.matrix, data))
  if (length(matrices) > 0L) {
    structure(
      sprintf(
        "%s is a matrix, and the AME moves one variable at a time.",
        paste0("`", matrices[1L], "`")
      ),
      hint = paste0(
        "Put its columns in the data as variables, name them in the formula ",
        "and refit."
      )
    )
  } else if (!isTRUE(all.equal(predict(data), as.numeric(fit$m$fitted())))) {
    structure(
      paste0(
        "predicted on its own data, the model does not give back its fitted ",
        "values."
      ),
      hint = paste0(
        "A function the formula calls was probably changed after the model ",
        "was fitted. Refit the model."
      )
    )
  } else if (.nls_reads_other_rows(predict, moved)) {
    structure(
      paste0(
        "the value of its formula at a row depends on the other rows of the ",
        "data, and the prediction on moved data would change it."
      ),
      hint = paste0(
        "Compute the mean, the sum, the lag or the factor it reads in the ",
        "data before fitting the model."
      )
    )
  }
}

# The AME of the variables `vars` of an nls fit on `data`, under the weights
# `w`, a table of avg_slopes(); NULL, with a warning, when it fails.
.nls_avg_ame <- function(fit, vars, data, w, ci_level, df, ame_type) {
  # predict() refuses a factor in the place of a number.
  model <- fit
  model$dataClasses <- NULL
  model <- marginaleffects::set_modeldata(model, data)
  tab <- tryCatch(
    suppressWarnings(suppressMessages(.spicy_avg_ame(
      model,
      ame_type,
      variables = vars,
      newdata = data,
      wts = if (length(w) > 0L) w else FALSE,
      vcov = stats::vcov(fit),
      conf_level = ci_level,
      df = df
    ))),
    error = function(e) {
      spicy_warn(
        c(
          sprintf("AME computation via %s failed.", .ame_me_fun(ame_type)),
          "x" = paste0("Reason: ", conditionMessage(e)),
          "i" = "AME column will be en-dashed in the displayed table."
        ),
        class = "spicy_fallback"
      )
      NULL
    }
  )
  if (is.null(tab)) {
    return(NULL)
  }
  # A variable whose prediction jumps has no slope (.ame_step_check()), which
  # reads the calls of the terms: here one, the formula. Its row stays.
  model$terms <- stats::terms(
    eval(call("~", call("I", stats::formula(fit)[[3L]])))
  )
  step <- .ame_step_check(model, data, ame_type, vars)
  .ame_blank_step(as.data.frame(tab), structure(step, drop = NULL))
}

# The rows of the AME `tab` of one variable, a number (`levels` NULL) or a
# categorical variable, whose first level is the reference. Without `tab`,
# the cells are dashes.
.nls_variable_rows <- function(v, levels, tab, df) {
  name <- .reg_tick_names(v)
  on <- which(tab$term == v)
  at <- if (is.null(levels)) {
    on[1L]
  } else {
    c(NA, on[match(paste(levels[-1L], "-", levels[1L]), tab$contrast[on])])
  }
  value <- function(col) (tab[[col]] %||% NA_real_)[at]
  data.frame(
    term = paste0(name, levels),
    parent_var = name,
    label = levels %||% name,
    factor_level_pos = if (is.null(levels)) NA_integer_ else seq_along(levels),
    is_ref = !is.null(levels) & seq_along(at) == 1L,
    estimate_type = "ame",
    estimate = value("estimate"),
    std_error = value("std.error"),
    df = ifelse(is.na(value("estimate")), NA_real_, df),
    statistic = value("statistic"),
    p_value = value("p.value"),
    ci_lower = value("conf.low"),
    ci_upper = value("conf.high"),
    test_type = ifelse(is.na(value("estimate")), NA_character_, "t"),
    stringsAsFactors = FALSE
  )
}

# The AME rows of an nls fit, in the schema of the coefficients of its
# frame, in the order the formula names the variables. `df`: those of the t
# tests of the parameters, the AME being a function of them.
.nls_ame_rows <- function(
  fit,
  ci_level,
  df,
  ame_type = .ame_type_in_force()
) {
  .spicy_require(
    "marginaleffects",
    "The AME of an `nls()` fit",
    min = "1.0.0",
    info = paste0(
      "An older version moves the parameters inside the fit itself and ",
      "would leave it changed."
    )
  )
  .spicy_require("insight", "The AME column")
  predict <- function(data) {
    p <- tryCatch(
      suppressWarnings(fit$m$predict(data)),
      error = function(e) NULL
    )
    as.numeric(p)
  }
  data <- .nls_used_data(fit)
  # A row of zero weight is not an observation of the model.
  w <- fit$weights
  on <- if (is.null(w)) seq_len(nrow(data)) else which(w > 0)
  used <- .nls_ame_inputs(fit, predict, data[on, , drop = FALSE])
  why <- .nls_prediction_refusal(fit, predict, data, used$data)
  .warn_nls_without_ame(used$without)
  vars <- setdiff(used$vars, names(used$without))
  tab <- if (length(vars) == 0L) {
    NULL
  } else if (!is.null(why)) {
    .warn_ame_data_check(fit, why)
    NULL
  } else {
    .nls_avg_ame(
      fit,
      vars,
      used$data,
      as.numeric(w[on]),
      ci_level,
      df,
      ame_type
    )
  }
  do.call(
    rbind,
    lapply(used$vars, function(v) {
      levels <- if (v %in% vars && .spicy_is_categorical(used$data[[v]])) {
        .spicy_cat_levels(used$data[[v]])
      }
      .nls_variable_rows(v, levels, tab, df)
    })
  )
}
