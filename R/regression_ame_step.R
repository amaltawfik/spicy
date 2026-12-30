# The step of the average slope of a numeric predictor.
#
# The AME of a numeric predictor is the average of dY/dX over the rows of
# the model, a centered difference between x - h/2 and x + h/2. The step of
# marginaleffects, 1e-4 times the range of x for every row, fails a predictor
# read through a transform in two ways. A row whose prediction does not exist
# on one side (`sqrt(x)` at 0, `log(x)` for x < h/2) leaves the average
# without a word, and a transform that bends within the step near its small
# values (`log(x)` over several orders of magnitude, `1/x`) gives another
# slope. One function chooses the step for every route, .ame_step_for(): the
# default step when it is good, the first tenth of it that is otherwise, or
# no AME, with its reason. It is asked before marginaleffects is, so that no
# result rests on what marginaleffects does with a missing prediction.

# The calls a slope can cross with the default step: defined and smooth on
# the whole line, and the operators of a formula. `^` and `/` depend on
# their arguments (.ame_regular_in()).
.AME_REGULAR_CALLS <- strsplit(
  paste(
    "+ - * ( I poly ns bs scale offset rcs lsp pol s te ti t2 exp abs",
    "pmin pmax : | || %in%"
  ),
  " ",
  fixed = TRUE
)[[1L]]

# TRUE when every occurrence of `v` in the expression `e` sits bare or
# inside such calls.
.ame_regular_in <- function(e, v) {
  if (!v %in% all.vars(e) || is.name(e)) {
    return(TRUE)
  }
  fn <- e[[1L]]
  if (is.call(fn) && identical(fn[[1L]], as.name("::"))) {
    fn <- fn[[3L]]
  }
  if (!is.name(fn)) {
    return(FALSE)
  }
  fn <- as.character(fn)
  if (fn == "^") {
    k <- e[[3L]]
    return(
      is.numeric(k) && k >= 1 && k == round(k) && .ame_regular_in(e[[2L]], v)
    )
  }
  if (fn == "/") {
    return(!v %in% all.vars(e[[3L]]) && .ame_regular_in(e[[2L]], v))
  }
  fn %in%
    .AME_REGULAR_CALLS &&
    all(vapply(.call_args(e), .ame_regular_in, logical(1), v = v))
}

# The numbers among `vars` whose slope may need another step: neither a 0/1
# variable nor one a term holds as classes, both compared by level, and read
# through another call than those above. `strata()` has no coefficient, and
# compares no level: a number another term reads is moved out of its stratum.
.ame_step_vars <- function(fit, vars, data) {
  by_class <- c(
    "factor as.factor ordered as.ordered as.character C cluster",
    "interaction i mo"
  )
  by_class <- unlist(strsplit(by_class, " ", fixed = TRUE))
  classes <- function(e) {
    if (!is.call(e) || .call_is(e, "strata")) {
      return(NULL)
    }
    if (.call_name(e) %in% by_class) {
      return(all.vars(e))
    }
    unlist(lapply(.call_args(e), classes))
  }
  numbers <- Filter(
    function(v) {
      x <- data[[v]]
      is.numeric(x) && is.null(dim(x)) && !all(x[!is.na(x)] %in% 0:1)
    },
    intersect(vars, names(data))
  )
  numbers <- .ame_irregular(fit, numbers)
  if (length(numbers) > 0L) {
    numbers <- setdiff(numbers, unlist(lapply(.ame_held(fit), classes)))
  }
  numbers
}

# The expressions the formulas of `fit` read their variables in, with the
# `offset` of its call, NULL for a fit without terms.
.ame_held <- function(fit) {
  tt <- tryCatch(stats::terms(fit), error = function(e) NULL)
  if (!is.null(tt)) {
    c(
      as.list(attr(stats::delete.response(tt), "variables"))[-1L],
      lapply(.ame_formulas(fit), function(f) f[[length(f)]]),
      .ame_call_offset(fit)
    )
  }
}

# The `offset` argument of a fit as its call writes it, in a list. NULL
# without one, and when the call holds its values.
.ame_call_offset <- function(fit) {
  off <- tryCatch(stats::getCall(fit)$offset, error = function(e) NULL)
  if (is.language(off)) list(off)
}

# Those of the variables `vars` that a formula of `fit` reads through
# another call: their step is checked. A variable no formula names, or a fit
# without terms (its formula is then no sum of terms), is checked too.
.ame_irregular <- function(fit, vars) {
  held <- if (length(vars) > 0L) .ame_held(fit)
  if (is.null(held)) {
    return(vars)
  }
  named <- unlist(lapply(held, all.vars))
  Filter(
    function(v) {
      !all(vapply(held, .ame_regular_in, logical(1), v = v)) ||
        !any(c(v, ".") %in% named)
    },
    vars
  )
}

# The step of the average slope of a predictor (`ame_type = "slope"`), or
# whether its comparison exists ("unit", "sd": `gap`, the increase).
#
# `at(delta, rows)`: the predictions of the rows `rows` with the predictor
# moved by `delta` from its observed values, a column per outcome category,
# on the scale of the AME. `x`: the observed values; `w`: the weights the
# AME is averaged with; `step`: the default step, when it is not 1e-4 times
# the range of these values (.ame_engine_step()).
#
# A step e is good when every row has its prediction on both sides, and
# when the slopes of the rows at e and at e / 10 agree: the mean of their
# absolute differences, weighted as the AME, is at most 1e-6 of the mean
# absolute slope, beyond the rounding of a slope at e / 10. The error of a
# centered difference falls as the square of its step, so that difference is
# the error at e. The rounding is .AME_ROUNDING units of the machine
# precision, on the prediction and on the moved value of x. The steps tried
# are the default one and its tenths, until the rounding passes 1e-4 of the
# slopes, or down to .AME_LAST_STEP of the default. A row without a
# prediction at its observed value is no row of the AME. Every quantity is
# relative to the values of x, to the predictions or to the machine
# precision: the decision does not depend on the unit of x.
#
# The value: `step`, and `reduced` when it is not the default one; without a
# good step, `reason`: "domain" (the prediction does not exist just beside
# `k` of the `n` values), "gap" (not after the increase), "unsettled" (the
# slopes of no step agree). `unit`: whether the comparison of
# `ame_type = "unit"` exists. `groups`: the outcome categories.
.AME_ROUNDING <- 4
.AME_LAST_STEP <- 1e-9

.ame_step_for <- function(at, x, w = NULL, gap = NULL, step = NULL) {
  w <- w %||% rep(1, length(x))
  rows <- which(is.finite(x) & w > 0)
  gone_at <- function(delta, rows) {
    if (length(rows) == 0L) {
      return(rows)
    }
    rows[rowSums(!is.finite(at(delta, rows))) > 0]
  }
  # The rows without a prediction after an increase, among those that have
  # one before it.
  lost_by <- function(gap) {
    gone <- gone_at(gap, rows)
    setdiff(gone, gone_at(0, gone))
  }
  if (!is.null(gap)) {
    gone <- lost_by(gap)
    return(
      if (length(gone) > 0L) {
        list(
          reason = "gap",
          k = length(gone),
          n = length(rows),
          groups = colnames(at(0, rows[1L]))
        )
      } else {
        list(reduced = FALSE)
      }
    )
  }
  refuse <- function(reason, ...) {
    list(
      reason = reason,
      unit = length(lost_by(1)) == 0L,
      groups = colnames(now$s),
      ...
    )
  }
  slopes_at <- function(e) {
    lo <- at(-e / 2, rows)
    hi <- at(e / 2, rows)
    s <- (hi - lo) / e
    wr <- w[rows] / sum(w[rows])
    size <- (abs(lo) + abs(hi)) / 2 + abs(s) * abs(x[rows])
    list(
      s = s,
      gone = rows[rowSums(!is.finite(s)) > 0],
      mean = function(m) colSums(wr * abs(m)),
      rounding = .AME_ROUNDING * .Machine$double.eps * colSums(wr * size) / e
    )
  }
  e <- default <- step %||% .ame_default_step(x[rows])
  now <- slopes_at(e)
  if (length(now$gone) > 0L) {
    out <- gone_at(0, now$gone)
    rows <- setdiff(rows, out)
    gone <- setdiff(now$gone, out)
    # The smallest move, or the smallest the values can tell.
    tiny <- pmax(.AME_LAST_STEP * e, 4 * .Machine$double.eps * abs(x))[gone]
    never <- union(gone_at(-tiny / 2, gone), gone_at(tiny / 2, gone))
    if (length(never) > 0L) {
      return(refuse("domain", k = length(never), n = length(rows)))
    }
    if (length(out) > 0L) {
      now <- slopes_at(e)
    }
  }
  repeat {
    finer <- slopes_at(e / 10)
    scale <- finer$mean(finer$s)
    if (length(now$gone) == 0L) {
      open <- finer$mean(finer$s - now$s) > 1e-6 * scale + finer$rounding
      if (!any(open)) {
        return(list(step = e, reduced = e < default))
      }
      if (any(open & finer$rounding > 1e-4 * scale)) {
        return(refuse("unsettled"))
      }
    }
    e <- e / 10
    now <- finer
    if (e < .AME_LAST_STEP * default) {
      return(refuse("unsettled"))
    }
  }
}

# The step of marginaleffects over the values `x`.
.ame_default_step <- function(x) {
  h <- 1e-4 * diff(range(x, finite = TRUE))
  if (h == 0) 1e-4 else h
}

# The step marginaleffects takes for `v`: over the data it holds as those of
# the model, which are not always the rows the AME is averaged over. NULL
# when it finds none.
.ame_engine_step <- function(model, v) {
  x <- tryCatch(
    suppressWarnings(marginaleffects::get_modeldata(model))[[v]],
    error = function(e) NULL
  )
  if (is.numeric(x) && any(is.finite(x))) .ame_default_step(as.numeric(x))
}

# `at()` of .ame_step_for() for a fit marginaleffects predicts: the
# predictions of `model` with the arguments of its AME (`dots`), on the scale
# of an AME (the default one of get_predict()), `v` moved in `data`. A
# Bayesian fit gives the mean of its draws, whose slope is the mean slope of
# the draws.
.ame_moved_predictions <- function(model, data, v, dots = list()) {
  data <- as.data.frame(data)
  if (!"rowid" %in% names(data)) {
    data$rowid <- seq_len(nrow(data))
  }
  predicted <- function(nd) {
    # Some predict() methods drop a dimension on one row.
    one <- nrow(nd) == 1L
    n <- nrow(nd)
    if (one) {
      nd <- nd[c(1L, 1L), , drop = FALSE]
    }
    p <- suppressWarnings(suppressMessages(do.call(
      marginaleffects::get_predict,
      c(list(quote(model), newdata = quote(nd)), dots)
    )))
    draws <- attr(p, "posterior_draws")
    est <- if (is.null(draws)) p$estimate else rowMeans(draws)
    g <- as.character(p$group %||% rep("", length(est)))
    # By category, as the rows were given.
    by_group <- lapply(stats::setNames(nm = unique(g)), function(lv) {
      i <- which(g == lv)
      if (!is.null(p$rowid)) {
        i <- i[order(match(p$rowid[i], nd$rowid))]
      }
      est[i]
    })
    if (any(lengths(by_group) != nrow(nd))) {
      stop("a prediction by row is expected.")
    }
    out <- do.call(cbind, by_group)
    # cbind() leaves out the name of a sole category, "".
    colnames(out) <- unique(g)
    out[seq_len(n), , drop = FALSE]
  }
  function(delta, rows) {
    nd <- data[rows, , drop = FALSE]
    nd[[v]] <- nd[[v]] + delta
    tryCatch(predicted(nd), error = function(e) {
      # A predict() method that stops on a missing term (rstanarm), or
      # leaves its row out: the other rows are asked alone.
      lost <- .ame_lost_rows(model, nd)
      if (!any(lost)) {
        stop(e)
      }
      some <- predicted(if (all(lost)) data[rows, ] else nd[!lost, ])
      out <- matrix(NA_real_, length(rows), ncol(some))
      colnames(out) <- colnames(some)
      out[!lost, ] <- if (!all(lost)) some
      out
    })
  }
}

# The rows of `nd` where a variable of the formulas of `fit`, evaluated as
# they write it, is not a finite number. One that gives no number,
# `s(log(x))`, is read in its arguments.
.ame_lost_rows <- function(fit, nd) {
  lost <- logical(nrow(nd))
  read <- function(e, env) {
    x <- tryCatch(suppressWarnings(eval(e, nd, env)), error = function(e) NULL)
    if (is.numeric(x) && NROW(x) == nrow(nd)) {
      lost <<- lost | rowSums(!is.finite(as.matrix(x))) > 0
    } else if (is.call(e)) {
      lapply(.call_args(e), read, env)
    }
  }
  for (f in .ame_formulas(fit)) {
    f <- stats::terms(f[c(1L, length(f))])
    lapply(as.list(attr(f, "variables"))[-1L], read, environment(f))
  }
  lost
}

# What .ame_step_for() says of each predictor of `vars`, those alone the
# default call is no good for: a smaller step, or no AME. `gap`, a function
# of the values, asks for the existence of a comparison.
.ame_find_steps <- function(vars, model, data, args, gap = NULL) {
  # What the call passes on to predict().
  dots <- args[setdiff(
    names(args),
    c("newdata", "variables", "vcov", "conf_level", "wts", "df")
  )]
  found <- lapply(stats::setNames(nm = vars), function(v) {
    x <- as.numeric(data[[v]])
    w <- args$wts
    tryCatch(
      .ame_step_for(
        .ame_moved_predictions(model, data, v, dots),
        x,
        if (is.numeric(w) && length(w) == length(x)) w,
        gap = if (!is.null(gap)) gap(x),
        step = .ame_engine_step(model, v)
      ),
      # The AME is computed all the same, and the user knows.
      error = function(e) {
        .warn_ame_unchecked(v, e, !is.null(gap))
        list(reduced = FALSE)
      }
    )
  })
  Filter(function(f) !is.null(f$reason) || f$reduced, found)
}

.warn_ame_unchecked <- function(v, e, moved) {
  spicy_warn(
    c(
      sprintf(
        if (moved) {
          "The increase of `%s`%s could not be checked for its AME."
        } else {
          "The step of the AME of `%s`%s could not be checked."
        },
        v,
        .ame_where()
      ),
      "x" = paste("Reason:", gsub("\\s+", " ", conditionMessage(e))),
      "i" = if (moved) {
        paste0(
          "Its AME leaves out the observations without a prediction after ",
          "the increase, if there are any."
        )
      } else {
        paste0(
          "Its AME is computed with the default step, 1e-4 times the range ",
          "of the predictor, which may not suit its transformation."
        )
      }
    ),
    class = "spicy_caveat",
    spicy_key = paste("ame_unchecked", v, .ame_where())
  )
}

# The part of the AME table of each predictor of `found`
# (.ame_find_steps()): its slope over its step, the change of the prediction
# between x - step / 2 and x + step / 2 (avg_comparisons()) over the step,
# or the rows of a predictor without AME, recorded for .ame_guard_step().
# `run(fun, more)` calls marginaleffects with the arguments `args`.
.ame_parts_of_steps <- function(found, model, args, run) {
  lapply(names(found), function(v) {
    f <- found[[v]]
    if (!is.null(f$reason)) {
      .ame_refuse(v, f)
      return(.ame_part_refused(v, f$groups, model))
    }
    around <- function(x) data.frame(lo = x - f$step / 2, hi = x + f$step / 2)
    more <- list(variables = stats::setNames(list(around), v))
    if (!inherits(model, c("stanreg", "brmsfit")) && !isFALSE(args$vcov)) {
      more$numderiv <- .ame_reduced_numderiv(
        marginaleffects::get_coef(model),
        if (is.matrix(args$vcov)) {
          args$vcov
        } else {
          marginaleffects::get_vcov(model, vcov = TRUE)
        }
      )
    }
    .ame_part(run(quote(marginaleffects::avg_comparisons), more), by = f$step)
  })
}

# The `numderiv` of a slope over a reduced step: Richardson's extrapolation,
# with a step of 0.01 standard error for each coefficient. The forward
# difference marginaleffects takes by default moves a coefficient by 1.5e-8
# of its value, and the rounding of a slope over a small step, divided by
# that, gave standard errors off by 1e-3 (polr). The steps of numDeriv are
# absolute for a coefficient near 1e-6, that of a predictor in large units.
# A coefficient the data say nothing of (the log of a variance of 0) has a
# standard error in the thousands: its step stays within 0.01 of its size, or
# of 1. `V`, the variance of the AME; a coefficient without a variance takes
# a step of its own size.
.ame_reduced_numderiv <- function(b, V) {
  list(
    "richardson",
    d = 0,
    eps = .ame_coef_steps(b, V),
    zero_tol = Inf,
    r = 2
  )
}

.ame_coef_steps <- function(b, V) {
  se <- suppressWarnings(sqrt(diag(as.matrix(V))))
  if (!is.null(names(b)) && all(names(b) %in% names(se))) {
    se <- se[names(b)]
  }
  if (length(se) != length(b)) {
    se <- rep(NA_real_, length(b))
  }
  own <- 1e-4 * pmax(abs(b), 1e-4, na.rm = TRUE)
  near <- 1e-2 * pmin(se, pmax(abs(b), 1))
  unname(ifelse(is.finite(se) & se > 0, near, own))
}

# ---- An AME table made of several ------------------------------------------

.ame_row_key <- function(tab) {
  paste(tab$term, tab$contrast %||% "", tab$group %||% "", sep = "\r")
}

# A table of marginaleffects as a part of an AME table. `by`: the step the
# differences of the predictions are divided by, for the slope over that
# step. What marginaleffects reads in its table is read when it is asked.
.ame_part <- function(tab, by = NULL) {
  rows <- as.data.frame(tab)
  if (!is.null(by)) {
    rows$contrast <- "dY/dX"
    on <- intersect(
      names(rows),
      c("estimate", "std.error", "conf.low", "conf.high")
    )
    rows[on] <- lapply(rows[on], `/`, by)
  }
  list(
    rows = rows,
    jacobian = function() {
      marginaleffects::components(tab, "jacobian") / (by %||% 1)
    },
    draws = function() {
      d <- as.data.frame(marginaleffects::posterior_draws(tab))
      if (!is.null(by)) {
        d$contrast <- "dY/dX"
        d$draw <- d$draw / by
      }
      d[intersect(c("term", "group", "contrast", "draw"), names(d))]
    }
  )
}

# The rows of a predictor without a good step, one per outcome category of
# `groups`, emptied by .ame_guard_step(). Zeros until then: a table that
# combines the categories (an ordinal lrm) multiplies them by other rows.
.ame_part_refused <- function(v, groups, model) {
  rows <- data.frame(
    term = v,
    contrast = "dY/dX",
    estimate = rep(0, length(groups)),
    std.error = NA_real_,
    statistic = NA_real_,
    p.value = NA_real_,
    conf.low = NA_real_,
    conf.high = NA_real_
  )
  if (length(groups) > 1L) {
    rows$group <- groups
  }
  list(
    rows = rows,
    jacobian = function() {
      b <- names(marginaleffects::get_coef(model))
      matrix(0, nrow(rows), length(b), dimnames = list(NULL, b))
    },
    draws = function() NULL
  )
}

# `tab`, a table of marginaleffects or NULL, with the rows of `parts`.
.ame_stack <- function(tab, parts) {
  if (length(parts) == 0L) {
    return(tab)
  }
  parts <- c(if (!is.null(tab)) list(.ame_part(tab)), parts)
  tabs <- lapply(parts, `[[`, "rows")
  out <- Reduce(
    .rbind_union,
    lapply(tabs, function(t) {
      if (!is.null(t$group)) {
        t$group <- as.character(t$group)
      }
      t
    })
  )
  attr(out, "spicy_parts") <- parts
  out
}

# The Jacobian of an AME table in the coefficients, row for row, and the
# draws of a Bayesian one.
.ame_jacobian <- function(tab) {
  parts <- attr(tab, "spicy_parts")
  if (is.null(parts)) {
    return(marginaleffects::components(tab, "jacobian"))
  }
  do.call(rbind, lapply(parts, function(p) p$jacobian()))
}

.ame_draws <- function(tab) {
  parts <- attr(tab, "spicy_parts")
  if (is.null(parts)) {
    return(marginaleffects::posterior_draws(tab))
  }
  do.call(rbind, lapply(parts, function(p) p$draws()))
}

# ---- The predictors without a good step ------------------------------------

# `found` (.ame_step_for()) held for the predictor `v`, until
# .ame_guard_step() has looked for a jump of its prediction, which is said
# in place of it. NULL forgets it.
.ame_refuse <- function(v, found) {
  refused <- .ame_state$refused %||% list()
  refused[[v]] <- found
  .ame_state$refused <- refused
}

# The predictors held whose rows are among those of `vars`, but for those of
# `jump`: each named in a warning, its reason recorded for the note of the
# table (`.ame_state$undefined`). The attribute `drop`: those of them that
# `cut()` and the like alone hold, which have no row of their own.
.ame_refused_steps <- function(fit, vars, jump, ame_type) {
  refused <- .ame_state$refused
  .ame_state$refused <- NULL
  refused <- refused[setdiff(intersect(names(refused), vars), jump)]
  held <- if (length(refused) > 0L) .ame_held(fit)
  # A number of `strata()`, but for the thresholds of `strata(x > 3)`.
  in_strata <- function(e, v) .call_is(e, "strata") && !.ame_step_in(e, v)
  for (v in names(refused)) {
    if (any(vapply(held, in_strata, NA, v = v))) {
      refused[[v]]$reason <- "stratum"
    }
    cut <- any(vapply(held, .ame_cut_holds, NA, v = v))
    .warn_ame_no_step(v, refused[[v]], ame_type, cut)
  }
  if (!is.null(.ame_state$undefined)) {
    .ame_state$undefined <- unique(c(
      .ame_state$undefined,
      vapply(refused, `[[`, character(1), "reason", USE.NAMES = FALSE)
    ))
  }
  in_classes <- function(v) {
    length(held) > 0L && all(vapply(held, .ame_step_in, NA, v = v))
  }
  lost <- as.character(names(refused))
  structure(lost, drop = Filter(in_classes, lost))
}

# Does a `cut()` of the expression `e` hold the variable `v`?
.ame_cut_holds <- function(e, v) {
  is.call(e) &&
    v %in% all.vars(e) &&
    (.call_name(e) == "cut" ||
      any(vapply(.call_args(e), .ame_cut_holds, NA, v = v)))
}

.warn_ame_no_step <- function(v, found, ame_type, cut = FALSE) {
  why <- switch(
    found$reason,
    domain = sprintf(
      paste0(
        "the prediction of the model does not exist just beside %d of its ",
        "%d observed values, and a slope needs it on both sides."
      ),
      found$k,
      found$n
    ),
    gap = sprintf(
      paste0(
        "the prediction of the model does not exist one %s above %d of its ",
        "%d observed values."
      ),
      if (identical(ame_type, "sd")) "standard deviation" else "unit",
      found$k,
      found$n
    ),
    unsettled = paste0(
      "its average slope does not settle as the step of the numerical ",
      "derivative decreases."
    ),
    stratum = paste0(
      "a number in `strata()` has no stratum, hence no median, away from ",
      "the values observed."
    )
  )
  spicy_warn(
    c(
      sprintf("No AME for `%s`%s: %s", v, .ame_where(), why),
      "i" = if (isTRUE(found$unit)) {
        paste0(
          "Use `ame_type = \"unit\"` for the average effect of a one-unit ",
          "increase, which is defined."
        )
      },
      "i" = if (cut && found$reason == "gap") {
        paste0(
          "Leave the last class of `cut()` open (a last break of `Inf`), or ",
          "cut the predictor into classes before fitting the model."
        )
      },
      "i" = if (found$reason == "stratum") {
        sprintf(
          "Write it as `factor(%s)` in the formula, and refit the model.",
          v
        )
      },
      "i" = "The AME cells are left empty."
    ),
    class = "spicy_undefined_stat",
    # Imputed data: one warning, whatever the count of each data set.
    spicy_key = paste("ame_no_step", v, .ame_where(), found$reason)
  )
}
