# ---- Terms whose value depends on the other rows of the data ---------------

# predict() evaluates the terms of a model on the rows it is given. R keeps
# what `poly()`, `ns()`, `bs()` and `scale()` read off the data of the fit
# in the "predvars" of its terms object, and nothing else: `age - mean(age)`
# is centered again on the new rows. avg_slopes() stacks the copies of the
# data it predicts on, one per predictor, so the shift of `age` moved the
# mean, and with it the AME of every other predictor.
#
# .freeze_terms() writes the values of the fit in `predvars`, as R does for
# poly(). The AME and the survival estimands both go through it: a term it
# cannot hold (`rank(age)`, `ave(age, g)`) has no contrast of one more unit.
# The levels of `factor(k, labels = )` are written too: predict() fails on
# rows without all the values of `k`.

# The functions whose terms are left alone: those a model reads by itself
# (the design of rms, the strata, the frailties).
.OWN_BASIS_CALLS <- c(
  "rcs",
  "pol",
  "lsp",
  "catg",
  "scored",
  "matrx",
  "asis",
  "gTrans",
  "strat",
  "strata",
  "cluster",
  "frailty",
  "frailty.gamma",
  "frailty.gaussian",
  "frailty.t",
  "Surv"
)

# The name of the function a call calls, without its package.
.call_name <- function(e) {
  sub("^.*::", "", deparse1(e[[1L]]))
}

# The arguments of the call `e`, without the empty one of `x[, 1]`. A formula
# is a call too, and `[` reads a terms object as one.
.call_args <- function(e) {
  args <- as.list(unclass(e))[-1L]
  args[nzchar(as.character(args))]
}

# `x` with `f()` applied to each terms object it holds: the fit itself, its
# model frames, its lists and the slots of an S4 fit.
.map_terms <- function(x, f, depth = 4L) {
  if (inherits(x, "terms")) {
    return(f(x))
  }
  # The slots of an S4 fit are attributes too.
  for (a in c("frame", "terms")) {
    held <- attr(x, a, exact = TRUE)
    if (!is.null(held)) {
      attr(x, a) <- .map_terms(held, f, depth)
    }
  }
  if (isS4(x) || !is.list(x) || is.data.frame(x) || depth == 0L) {
    return(x)
  }
  cls <- oldClass(x)
  x <- unclass(x)
  for (i in which(vapply(x, function(e) is.object(e) || is.list(e), NA))) {
    x[[i]] <- .map_terms(x[[i]], f, depth - 1L)
  }
  oldClass(x) <- cls
  x
}

# The fit with a matrix of one column (`d$xs <- scale(d$x)`) read as the
# vector it holds. marginaleffects gives predict() the vector, and a class
# that compares the variables with the "dataClasses" of its terms
# (stats::.checkMFClasses()) stopped there, on the same design. Without the
# class of the column in the terms, it takes one and the other.
.columns_as_vectors <- function(fit) {
  .map_terms(fit, function(tt) {
    classes <- attr(tt, "dataClasses")
    attr(tt, "dataClasses") <- classes[classes != "nmatrix.1"]
    tt
  })
}

# TRUE when each row of `data` gives the expression `e` the same value alone
# and among the others: seen on the row of the smallest and of the largest
# value of each variable, and on one row in two. TRUE as well when that
# cannot be asked: `e` fails on the whole data, or reads a vector outside
# them. Rows it fails on tell nothing either: `relevel(g, "b")` wants a row
# of "b", and fails in a prediction as well, where it says so. `read`: eval(),
# or what evaluates a term of the class of the fit (.vglm_eval_on()).
.by_row <- function(e, data, env, read = eval) {
  value <- function(rows) {
    # The rows of a `pdata.frame` keep the index of the panel, which its
    # columns carry once it is a data frame.
    d <- as.data.frame(data[rows, , drop = FALSE])
    x <- tryCatch(
      suppressWarnings(suppressMessages(read(e, d, env))),
      error = function(e) NULL
    )
    if (is.null(x)) {
      return(NULL)
    }
    m <- if (.spicy_is_categorical(x)) as.character(x) else unclass(x)
    unname(matrix(as.vector(m), nrow = NROW(x)))
  }
  n <- nrow(data)
  all_rows <- value(seq_len(n))
  if (is.null(all_rows) || nrow(all_rows) != n) {
    return(TRUE)
  }
  held <- Filter(
    function(x) is.numeric(x) && NCOL(x) == 1L,
    as.list(data)[intersect(all.vars(e), names(data))]
  )
  ends <- unlist(lapply(held, function(x) c(which.min(x), which.max(x))))
  parts <- c(as.list(unique(c(1L, ends))), list(seq(1L, n, by = 2L)))
  for (rows in parts) {
    alone <- value(rows)
    if (is.null(alone)) {
      next
    }
    if (nrow(alone) == n) {
      return(TRUE)
    }
    if (!isTRUE(all.equal(alone, all_rows[rows, , drop = FALSE]))) {
      return(FALSE)
    }
  }
  TRUE
}

# The expression `e` with what it reads off all the rows of `data` written
# as values: a call shorter than the data (`mean(age)`), the basis of a call
# that makepredictcall() knows inside another one (`I(scale(age)^2)`), the
# breaks and labels of `cut(age, 3)`.
.freeze_call <- function(e, data, env) {
  if (
    !is.call(e) ||
      identical(e[[1L]], as.name("function")) ||
      !any(all.vars(e) %in% names(data))
  ) {
    return(e)
  }
  x <- tryCatch(
    suppressWarnings(suppressMessages(eval(e, data, env))),
    error = function(e) NULL
  )
  if (is.null(x)) {
    return(e)
  }
  if (is.atomic(x) && NROW(x) < nrow(data)) {
    return(x)
  }
  e <- switch(
    .call_name(e),
    cut = .freeze_cut(e, x, data, env),
    factor = ,
    ordered = .freeze_labels(e, data, env),
    stats::makepredictcall(x, e)
  )
  for (i in seq_along(e)[-1L]) {
    if (is.call(e[[i]])) {
      e[[i]] <- .freeze_call(e[[i]], data, env)
    }
  }
  e
}

# `cut(x, 3)`, of value `f`, with the breaks base::cut.default() places on
# the range of `x`, and its labels.
.freeze_cut <- function(e, f, data, env) {
  full <- match.call(base::cut.default, e)
  x <- eval(full$x, data, env)
  k <- eval(full$breaks, data, env)
  if (!is.numeric(x) || !is.numeric(k) || length(k) != 1L) {
    return(e)
  }
  r <- range(x, na.rm = TRUE)
  breaks <- seq(r[1L], r[2L], length.out = as.integer(k) + 1L)
  breaks[c(1L, length(breaks))] <- r + c(-1, 1) * diff(r) / 1000
  full$breaks <- breaks
  if (is.factor(f)) {
    full$labels <- levels(f)
  }
  # glmmTMB finds a term again by the start of its text, `cut(age`.
  names(full)[2L] <- ""
  full
}

# `factor(k, labels = )` with the levels of `k`. Without them its first label
# is that of the smallest value of the rows it is evaluated on, and it fails
# on rows that lack a value.
.freeze_labels <- function(e, data, env) {
  if (!.labels_by_rank(e)) {
    return(e)
  }
  full <- bare <- match.call(base::factor, e)
  bare$labels <- NULL
  full$levels <- levels(eval(bare, data, env))
  # glmmTMB finds a term again by the start of its text, `factor(k`.
  names(full)[2L] <- ""
  full
}

# Is there a `factor(k, labels = )` without its `levels` in `e`?
.labels_by_rank <- function(e) {
  if (!is.call(e)) {
    return(FALSE)
  }
  if (.call_name(e) %in% c("factor", "ordered")) {
    given <- names(match.call(base::factor, e))
    return("labels" %in% given && !"levels" %in% given)
  }
  any(vapply(.call_args(e), .labels_by_rank, NA))
}

# The data the terms of `fit` may have been evaluated on, the likeliest
# first: model.frame() evaluates them on every row of the `data` of the call
# before `subset` and the missing values, nlme on the rows used. A variable
# kept outside the data is read with them (.ame_add_outside()). Functions,
# so that a source is read only when the one before does not serve.
.freeze_sources <- function(fit) {
  if (inherits(fit, c("lme", "gls"))) {
    return(list(function() .nlme_get_data(fit)))
  }
  if (inherits(fit, "plm")) {
    return(list(function() .plm_panel(fit, .plm_sorted_data(fit))))
  }
  if (.is_design_fit(fit)) {
    return(list(
      function() fit$survey.design$variables,
      function() .design_ame_data(fit)
    ))
  }
  list(
    function() {
      cl <- stats::getCall(fit)
      env <- .ame_formula_env(fit)
      if (!is.null(cl$data)) .ame_add_outside(eval(cl$data, env), fit, env)
    },
    function() .ame_formula_env_data(fit),
    function() .ame_model_data(fit)
  )
}

# Whether the expressions `calls` give on `data` the columns of the model
# frame of the fit, which holds the rows `idx` of the data. TRUE when there is
# nothing to compare: the predictions are checked afterwards.
.freeze_agrees <- function(
  calls,
  data,
  env,
  mf,
  idx = .estimand_match_rows(rownames(mf), rownames(data))
) {
  at <- intersect(names(calls), names(mf))
  if (!is.data.frame(mf) || anyNA(idx)) {
    return(TRUE)
  }
  values <- function(x) {
    matrix(if (is.factor(x)) as.character(x) else as.vector(x), NROW(x))
  }
  all(vapply(
    at,
    function(k) {
      x <- tryCatch(
        suppressWarnings(eval(calls[[k]], data, env)),
        error = function(e) NULL
      )
      # all.equal() takes the matrix of 1935 for that of "1935".
      NROW(x) == nrow(data) &&
        is.numeric(x) == is.numeric(mf[[k]]) &&
        isTRUE(all.equal(
          values(x)[idx, , drop = FALSE],
          values(mf[[k]]),
          check.attributes = FALSE
        ))
    },
    NA
  ))
}

# Whether the term `e` names no column of the data: the names in
# `resid(first)` are those of objects found beside them, and `get("x")` has
# none.
.names_no_column <- function(e, data, env) {
  vars <- all.vars(e)
  !any(vars %in% names(data)) &&
    all(vapply(vars, exists, NA, envir = env %||% emptyenv())) &&
    !.call_is(e, "offset")
}

# A plm fit with, for formula, its terms and what `poly()` or `scale()` read
# off its data, which its model frame keeps (.own_predvars()): predict()
# makes the terms again of the formula, and the basis of the rows it is given.
.plm_on_own_terms <- function(fit) {
  tt <- stats::terms(fit)
  own <- attr(stats::model.frame(fit), "terms")
  attr(tt, "predvars") <- .own_predvars(tt, own)
  fit$formula <- tt
  fit
}

# The fit with its terms evaluated as on its own data, whatever the rows
# they are given. Returns
#   * `fit`;
#   * `found`: the terms that depend on the other rows of the data;
#   * `held`: the terms that cannot be written free of them;
#   * `unnamed`: the terms that name no column (.names_no_column());
#   * `basis`: those R already wrote so (`poly(age, 2)`), or the class keeps
#     itself (`i(k)` of fixest, `sm.os(age)` of VGAM);
#   * `calls`: the terms as predict() evaluates them.
# A fit without such a term is returned as it came, but for
# .columns_as_vectors(). `data`: the rows of the fit, when they are known (the
# replicates of a bootstrap).
.freeze_terms <- function(fit, data = NULL) {
  fit <- .columns_as_vectors(fit)
  out <- list(
    fit = fit,
    found = character(),
    held = character(),
    unnamed = character(),
    basis = character(),
    calls = list()
  )
  # The calls of the terms, as written and as predict() evaluates them.
  calls <- list()
  env <- NULL
  read <- function(tt) {
    v <- as.list(attr(tt, "variables"))[-1L]
    pv <- as.list(attr(tt, "predvars") %||% attr(tt, "variables"))[-1L]
    i <- setdiff(which(vapply(v, is.call, NA)), attr(tt, "response"))
    i <- i[!vapply(v[i], .call_name, "") %in% .OWN_BASIS_CALLS]
    calls[vapply(v[i], deparse1, "")] <<- pv[i]
    env <<- env %||% environment(tt)
    tt
  }
  .map_terms(fit, read)
  if (is.null(env)) {
    # A fit without terms (fixest, brms): its formulas, but that of the fixed
    # effects, which no AME reads (.fixest_for_ame()).
    fo <- .ame_formulas(fit)
    for (f in fo[names(fo) != "cluster"]) {
      read(tryCatch(stats::terms(f), error = function(e) NULL))
    }
  }
  if (inherits(fit, "fixest")) {
    # fixest keeps the levels of its own functions, not the bounds of the
    # classes that `"bin::2"` or `"cut::3"` make of a number. Its `l(x)`,
    # `f(x)` and `d(x)` read the other periods of the panel.
    text <- names(calls)
    own <- vapply(calls, .call_name, "") %in% c("i", "bin", "sunab")
    held <- (own & grepl("\"!*(bin|cut)::", text)) |
      grepl("(?<![._[:alnum:]])[lfd][(]", text, perl = TRUE)
    out$held <- text[held]
    out$basis <- text[own & !held]
    calls <- calls[!own & !held]
  }
  if (length(calls) == 0L) {
    return(out)
  }
  if (inherits(fit, "plm")) {
    out$fit <- fit <- .plm_on_own_terms(fit)
  }
  out$calls <- calls
  out$basis <- c(
    out$basis,
    names(calls)[!mapply(identical, calls, lapply(names(calls), str2lang))]
  )
  mf <- if (is.null(data)) {
    tryCatch(stats::model.frame(fit), error = function(e) NULL)
  }
  sources <- if (is.null(data)) .freeze_sources(fit) else list(function() data)
  for (source in sources) {
    d <- tryCatch(suppressWarnings(source()), error = function(e) NULL)
    if (!is.data.frame(d) || nrow(d) < 2L) {
      next
    }
    given <- d
    d <- as.data.frame(d)
    # Lost with the class of a `pdata.frame`.
    attr(d, "row.names") <- attr(given, "row.names")
    unnamed <- vapply(calls, .names_no_column, NA, data = d, env = env)
    out$unnamed <- names(calls)[unnamed]
    named <- calls[!unnamed]
    moving <- vapply(named, function(e) !.by_row(e, given, env), NA)
    read <- eval
    if (inherits(fit, "spicy_vglm")) {
      read <- .vglm_eval_on(d)
      kept <- moving & vapply(named, .by_row, NA, given, env, read)
      out$basis <- union(out$basis, names(named)[kept])
      moving <- moving & !kept
    }
    out$found <- names(named)[moving]
    loose <- named[moving | vapply(named, .labels_by_rank, NA)]
    if (length(loose) == 0L) {
      return(out)
    }
    frozen <- lapply(loose, .freeze_call, data = d, env = env)
    if (!.freeze_agrees(frozen, d, env, mf)) {
      next
    }
    free <- vapply(frozen, .by_row, NA, given, env, read)
    out$held <- c(out$held, names(loose)[!free])
    out$fit <- .map_terms(fit, function(tt) {
      .set_predvars(tt, loose[free], frozen[free])
    })
    return(out)
  }
  out
}

# The fit and its data with the terms no expression can hold (`rank(age)`,
# `ave(age, g)`, `frozen$held`) and those that name no column
# (`frozen$unnamed`) as columns of values, read off the model frame: the
# prediction reads them there, and the AME of the other predictors is that of
# a model on the computed column. The variables of these terms (`variables`)
# have no AME. The terms are then among those whose predictions
# .freeze_refusal() checks. NULL when the model frame does not hold them on
# the rows of `data`.
.ame_held_in_data <- function(frozen, fit, data) {
  terms <- c(frozen$held, frozen$unnamed)
  if (length(terms) == 0L || inherits(fit, "fixest")) {
    return(NULL)
  }
  mf <- tryCatch(stats::model.frame(fit), error = function(e) NULL)
  if (
    !is.data.frame(mf) ||
      !is.data.frame(data) ||
      !all(terms %in% names(mf)) ||
      nrow(mf) != nrow(data)
  ) {
    return(NULL)
  }
  if (inherits(mf, "pdata.frame")) {
    # Its columns carry the index of the panel.
    mf <- as.data.frame(mf, keep.attributes = FALSE)
  }
  held <- .held_columns(mf, terms)
  data[names(held$data)] <- held$data
  fit <- .map_terms(fit, function(tt) {
    .set_predvars(tt, frozen$calls[terms], held$calls)
  })
  attr(fit, "spicy_held") <- terms
  frozen$variables <- intersect(
    all.vars(str2expression(terms)),
    names(data)
  )
  frozen$found <- union(frozen$held, frozen$found)
  frozen$terms <- frozen$held
  frozen$held <- character()
  list(fit = fit, data = data, frozen = frozen)
}

# The terms `terms` of the model frame `mf` as columns of values (`data`), and
# what reads each of them there (`calls`). A matrix, `poly(rank(age), 2)`, goes
# by its columns: marginaleffects stacks vectors.
.held_columns <- function(mf, terms) {
  data <- calls <- list()
  for (i in seq_along(terms)) {
    x <- mf[[terms[i]]]
    at <- paste0(".spicy_held", i)
    if (NCOL(x) == 1L) {
      data[[at]] <- x
      calls[[i]] <- as.name(at)
    } else {
      at <- stats::setNames(paste0(at, "_", seq_len(ncol(x))), colnames(x))
      data[at] <- .matrix_vectors(x)
      calls[[i]] <- .bound_columns(at)
    }
  }
  list(data = data, calls = calls)
}

# The AME rows without those of the variables of a term held as a column
# (.ame_held_in_data()), whose reason is given: moving one row changes the
# term on the others. A term that names no column has no such row, and its
# reason is given too.
.ame_drop_held <- function(rows, frozen) {
  quoted <- function(x) paste0("`", x, "`", collapse = ", ")
  tell <- function(what, why) {
    spicy_warn(
      c(
        sprintf("No AME for %s%s: %s.", quoted(what), .ame_where(), why),
        "i" = paste0(
          "The AME of the other predictors are computed at its values in the ",
          "fit. For its own AME, compute the column in the data before ",
          "fitting the model."
        )
      ),
      class = "spicy_undefined_stat"
    )
  }
  if (length(frozen$unnamed) > 0L) {
    tell(frozen$unnamed, "no column of the data is named there")
  }
  if (length(frozen$variables) == 0L) {
    return(rows)
  }
  # A marginaleffects table as a plain data frame.
  if (!identical(class(rows), "data.frame")) {
    rows <- as.data.frame(rows)
  }
  about <- rows
  if (!is.null(rows$factor_term)) {
    about$term <- ifelse(is.na(rows$factor_term), rows$term, rows$factor_term)
  }
  hit <- vapply(
    .ame_rows_vars(about),
    function(v) any(v %in% frozen$variables),
    NA
  )
  tell(
    frozen$variables,
    sprintf(
      "the value of %s depends on the other rows of the data",
      quoted(frozen$terms)
    )
  )
  .ame_rows_at(rows, !hit)
}

# The terms object `tt` with the expressions `new` in place of `old` in its
# "predvars". lme4 has one more set for each part of its formula.
.set_predvars <- function(tt, old, new) {
  if (is.null(attr(tt, "predvars"))) {
    attr(tt, "predvars") <- attr(tt, "variables")
  }
  for (a in grep("^predvars", names(attributes(tt)), value = TRUE)) {
    pv <- attr(tt, a)
    for (i in seq_along(pv)[-1L]) {
      at <- which(vapply(old, identical, NA, pv[[i]]))
      if (length(at) > 0L) {
        pv[[i]] <- new[[at[1L]]]
      }
    }
    attr(tt, a) <- pv
  }
  tt
}

# Why a fit whose terms depend on the other rows has no AME, NULL when it
# has: a term that cannot be held (`frozen$held`), or a prediction on the
# half of `data` where its variable is the largest that differs from the
# prediction on all of them: a class that does not read "predvars". The same
# for a term that names no column, whose fit has no AME either when no other
# names one.
.freeze_refusal <- function(frozen, fit, data) {
  terms <- frozen$held
  moving <- unique(c(frozen$found, frozen$unnamed, frozen$basis))
  if (length(terms) == 0L && length(frozen$unnamed) > 0L) {
    named <- intersect(.ame_predictors(fit), names(data))
    terms <- if (length(named) == 0L) frozen$unnamed
  }
  if (length(terms) == 0L && length(moving) > 0L && is.data.frame(data)) {
    data <- as.data.frame(data)
    at <- function(rows) .ame_predicted(fit, data[rows, , drop = FALSE])
    held <- intersect(all.vars(str2lang(moving[1L])), names(data))
    n <- nrow(data)
    by <- if (length(held) > 0L) as.matrix(data[[held[1L]]])[, 1L] else seq(n)
    half <- order(by)[seq(ceiling(n / 2) + 1, n)]
    same <- tryCatch(
      suppressWarnings(suppressMessages(all.equal(
        at(seq_len(n))[half, , drop = FALSE],
        at(half)
      ))),
      # The AME of a model without predictions fails with its own warning.
      error = function(e) length(c(frozen$found, frozen$unnamed)) == 0L
    )
    if (!isTRUE(same)) terms <- moving
  }
  if (length(terms) == 0L) {
    return(NULL)
  }
  quoted <- function(x) paste0("`", x, "`", collapse = ", ")
  unnamed <- intersect(terms, frozen$unnamed)
  if (length(unnamed) > 0L) {
    return(structure(
      sprintf("no column of the data is named in %s.", quoted(unnamed)),
      hint = paste0(
        "Write the predictor in the formula as the name of a column of the ",
        "data, and refit."
      )
    ))
  }
  structure(
    sprintf(
      paste0(
        "the value of %s depends on the other rows of the data, and the ",
        "prediction on moved data would change it."
      ),
      quoted(terms)
    ),
    hint = paste0(
      if (inherits(fit, "rms") || (is.list(fit) && !is.null(fit$Design))) {
        paste0(
          "Use the transformations of rms, `rcs()` or `pol()`, in place of ",
          "those of stats or splines. "
        )
      },
      "Compute the column in the data before fitting the model."
    )
  )
}
