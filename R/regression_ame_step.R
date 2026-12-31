# The step of the average slope of a numeric predictor.
#
# The AME of a numeric predictor is the average of dY/dX over the rows of
# the model, a centered difference between x - h/2 and x + h/2. The step of
# marginaleffects, 1e-4 times the range of x for every row, fails a predictor
# read through a transform in two ways. A row whose prediction does not exist
# on one side (`sqrt(x)` at 0, `log(x)` for x < h/2) leaves the average
# without a word, and a transform that bends within the step near its small
# values (`log(x)` over several orders of magnitude, `1/x`) gives another
# slope. A few values far from the others do the same to a predictor read
# as it is: their range is then no measure of the others. Values far from 0
# for their range (a date-time in seconds over a minute) round the step that
# is added to them. One function chooses the step for every route,
# .ame_step_for(): the default step when it is good, the first tenth of it
# that is otherwise, or no AME, with its reason. It is asked before
# marginaleffects is, so that no result rests on what marginaleffects does
# with a missing prediction.

# The calls a slope can cross with the default step: defined and smooth on
# the whole line, and the operators of a formula. `^` and `/` depend on
# their arguments (.ame_regular_in()).
.AME_REGULAR_CALLS <- strsplit(
  paste(
    "+ - * ( I poly ns bs scale offset rcs lsp pol s te ti t2 exp abs",
    "pmin pmax i : | || %in%"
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

# The signs of a formula, between its terms.
.FORMULA_SIGNS <- c("~", "+", "-", "*", "/", "^", ":", "%in%", "|", "||", "(")

# The numbers among `vars` whose slope may need another step: neither a 0/1
# variable nor one that a term reads as classes, both compared by level. They
# are read through another call than those above, or marginaleffects does not
# take them for what they are (.ame_engine_01()), or `slope` rests on a step
# their values make unsafe (.ame_unsafe_step()). `strata()` has no
# coefficient, and compares no level: a number another term reads is moved out
# of its stratum. `plain`: the columns of a matrix that the formulas read as
# it stands (.ame_matrices()).
.ame_step_vars <- function(fit, vars, data, slope = TRUE, plain = NULL) {
  numbers <- Filter(
    function(v) {
      x <- data[[v]]
      is.numeric(x) && NCOL(x) == 1L && !all(x[!is.na(x)] %in% 0:1)
    },
    intersect(vars, names(data))
  )
  irregular <- .ame_irregular(fit, setdiff(numbers, plain))
  numbers <- Filter(
    function(v) {
      x <- data[[v]]
      v %in%
        irregular ||
        .ame_engine_01(x) ||
        slope && .ame_unsafe_step(x)
    },
    numbers
  )
  if (length(numbers) == 0L) {
    return(numbers)
  }
  # Those .ame_renamed() gives marginaleffects as factors, from 1.0.0 on.
  given <- if (utils::packageVersion("marginaleffects") >= "1.0.0") {
    names(.ame_by_class(data, fit, numbers))
  }
  setdiff(numbers, c(given, .ame_by_level(fit)))
}

# The variables that marginaleffects compares by level, a number included: it
# finds their name in a term that makes classes of them. `i(f, x)` of fixest
# takes the number `x` as it is, and `i(f, i.x)` its classes.
.ame_by_level <- function(fit) {
  classes <- function(e) {
    if (!is.call(e)) {
      return(NULL)
    }
    name <- .call_name(e)
    if (name %in% .FORMULA_SIGNS) {
      unlist(lapply(.call_args(e), classes))
    } else if (name %in% c("factor", "as.factor")) {
      if (is.name(e[[2L]])) as.character(e[[2L]])
    } else if (name == "i") {
      second <- if (length(e) > 2L) all.vars(e[[3L]])
      second <- grep("^i[.]", second, value = TRUE)
      c(all.vars(e[[2L]]), sub("^i[.]", "", second))
    } else if (name %in% c("mo", "cluster")) {
      all.vars(e)
    }
  }
  unlist(lapply(.ame_held(fit), classes))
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
# AME is averaged with; `step`: the default step, when it is not that of
# these values (.ame_default_step()).
#
# The steps tried are the default one and its tenths, exact for the values
# of x (.ame_exact_step()). The error of one is what separates the slopes of
# the rows from those of the next tenth: the mean of their absolute
# differences, weighted as the AME, over the mean absolute slope. It holds
# the error of a centered difference, which falls as the square of its step,
# and the rounding of the next tenth, which the default step is not charged
# with. A step is good when every row has its prediction on both sides, with
# an error of 1e-6 at most. The search ends there, or after a step of 1e-4 at
# most when the next one does worse, or where the rounding passes 1e-4 of the
# slopes, or the step the smallest move a value can tell. The step of the
# smallest error is then kept, if it is 1e-4 at most. A row without a
# prediction at its observed value is no row of the AME. Every quantity is
# relative to the values of x, to the predictions or to the machine
# precision: the decision does not depend on the unit of x, but for the
# power of two that may stand for a step.
#
# With far values in `x`, a prediction that a wide step takes from one flat
# end to the other has the same slope of 0 at the next tenth. When it bends
# over the default step, that step is judged on the tenth at the scale of the
# others too (.ame_far_tenths()), where the search goes on.
#
# The rounding of a slope is .AME_ROUNDING units of the machine precision, on
# the prediction, and on x where it is too large to tell half the step, over
# the step. The terms of a prediction may cancel out (the cube of a year, or
# a date-time in seconds and the intercept) and round more: it is then read
# in the slopes, for each tenth multiplies it by ten. A jump of the prediction
# does the same to the slopes: no more is read than .AME_CANCELLED of those
# units, 1e-8 of the prediction, or than the rounding of a multiple of x.
#
# The value: `step`, and `reduced` when it is not the default one; without a
# good step, `reason`: "domain" (the prediction does not exist just beside
# `k` of the `n` values), "gap" (not after the increase), "unsettled" (the
# slopes of no step agree). `unit`: whether the comparison of
# `ame_type = "unit"` exists. `groups`: the outcome categories.
.AME_ROUNDING <- 4
.AME_CANCELLED <- 1e7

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
  first <- step %||% .ame_default_step(x[rows])
  near <- max(1, .ame_far_tenths(x[rows], first))
  # The smallest move each value can tell; a value of 0 tells any.
  least <- 4 * .Machine$double.eps * ifelse(x == 0, first, abs(x))
  # The first step or its k-th tenth.
  step_at <- function(k) {
    if (k == 0) {
      return(first)
    }
    h <- max(first / 10^k, min(least[rows]), .Machine$double.xmin)
    .ame_exact_step(h, max(abs(x[rows])))
  }
  # The weighted mean of |m| over the rows that have it, by category.
  average <- function(m) {
    m <- abs(m)
    m[!is.finite(m)] <- 0
    colSums(w[rows] / sum(w[rows]) * m)
  }
  # The slopes over that step, computed once.
  seen <- list()
  slopes <- function(k) {
    key <- as.character(k)
    if (is.null(seen[[key]])) {
      e <- step_at(k)
      lo <- at(-e / 2, rows)
      hi <- at(e / 2, rows)
      s <- (hi - lo) / e
      size <- (abs(lo) + abs(hi)) / 2
      on_x <- abs(s) * abs(x[rows])
      # What the values too large to tell half the step add.
      size <- size + on_x * (.Machine$double.eps * abs(x[rows]) > e / 2)
      units <- .AME_ROUNDING * .Machine$double.eps / e
      seen[[key]] <<- list(
        s = s,
        middle = (lo + hi) / 2,
        gone = rows[rowSums(!is.finite(s)) > 0],
        rounding = units * average(size),
        on_x = units * average(on_x)
      )
    }
    seen[[key]]
  }
  # What separates the slopes over two tenths.
  apart <- function(k, j) average(slopes(k)$s - slopes(j)$s)
  # The error of the k-th tenth, judged on the j-th.
  error <- function(j, k) {
    beyond <- function(rounding) {
      d <- apart(k, j) - rounding
      max(ifelse(d > 0, d / average(slopes(j)$s), 0))
    }
    if (k > 0) {
      return(beyond(0))
    }
    units <- slopes(j)$rounding
    if (beyond(units) <= 1e-6) {
      return(beyond(units))
    }
    # Read over three tenths, and doubled: chance may spare one of them.
    read <- lapply(1:3, function(i) {
      2 * apart(j + i - 1, j + i) * step_at(j + i) / step_at(j)
    })
    read <- do.call(pmax, c(list(units), read))
    beyond(pmin(read, pmax(.AME_CANCELLED * units, slopes(j)$on_x)))
  }
  # Is the prediction at x off the middle of those at both ends of the
  # default step, by more than 1e-3 of what separates them?
  bends <- function() {
    off <- average(slopes(0)$middle - at(0, rows))
    any(off > 1e-3 * first * average(slopes(0)$s))
  }

  gone <- slopes(0)$gone
  groups <- colnames(slopes(0)$s)
  refuse <- function(reason, ...) {
    list(
      reason = reason,
      unit = length(lost_by(1)) == 0L,
      groups = groups,
      ...
    )
  }
  if (length(gone) > 0L) {
    out <- gone_at(0, gone)
    if (length(out) > 0L) {
      rows <- setdiff(rows, out)
      gone <- setdiff(gone, out)
      seen <- list()
    }
    never <- union(
      gone_at(-least[gone] / 2, gone),
      gone_at(least[gone] / 2, gone)
    )
    if (length(never) > 0L) {
      return(refuse("domain", k = length(never), n = length(rows)))
    }
  }
  k <- kept <- 0
  best <- Inf
  # The smallest step has no other to be judged on.
  while (step_at(k + 1) < step_at(k)) {
    if (length(slopes(k)$gone) == 0L) {
      judges <- c(k + 1, if (k == 0 && near > 1 && bends()) near)
      now <- max(vapply(judges, error, 0, k = k))
      if (now > best && best <= 1e-4) {
        break
      }
      if (now < best) {
        best <- now
        kept <- k
      }
      if (best <= 1e-6) {
        break
      }
    }
    k <- max(k + 1, near)
    if (any(slopes(k)$rounding > 1e-4 * average(slopes(k)$s))) {
      break
    }
  }
  if (best > 1e-4) {
    return(refuse("unsettled"))
  }
  list(step = step_at(kept), reduced = kept > 0)
}

# 1e-4 times the range of the values `x`, the step of marginaleffects, exact
# for them (.ame_exact_step()). It is at least twice the smallest move they
# can tell, the step that judges it. A single value, but for its rounding,
# has no range: 1e-4 times its size, where marginaleffects takes 1e-4 whatever
# the unit.
.ame_default_step <- function(x) {
  ends <- range(x, finite = TRUE)
  size <- max(abs(ends))
  least <- 8 * .Machine$double.eps * size
  spread <- ends[2L] - ends[1L]
  h <- if (spread > least) max(1e-4 * spread, least) else 1e-4 * size
  .ame_exact_step(if (h > 0) h else 1e-4, size)
}

# The step `h` for values up to `size`: itself, or, where they round it, the
# nearest power of two. Half of that is a multiple of their spacing, and is
# added to them exactly.
.ame_exact_step <- function(h, size) {
  if (.ame_rounds(h, size)) 2^round(log2(h)) else h
}

# Is the step `h` rounded by more than 1e-6 of it when it is added to values
# up to `size`? The rounding is about the same in every row: it does not
# average out.
.ame_rounds <- function(h, size) .Machine$double.eps * size > 1e-6 * h

# Do the values `x` round the step of marginaleffects? A single value has no
# range.
.ame_narrow <- function(x) {
  ends <- range(x, finite = TRUE)
  .ame_rounds(1e-4 * (ends[2L] - ends[1L]), max(abs(ends)))
}

# Do the values `x` make the step of marginaleffects unsafe, whatever the
# formula: they round it, or a few of them are far from the others?
.ame_unsafe_step <- function(x) .ame_narrow(x) || .ame_far_tenths(x) > 0

# The step of marginaleffects for `v`: over the data it holds as those of
# the model, which are not always the rows the AME is averaged over. NULL
# when it finds none.
.ame_engine_step <- function(model, v) {
  x <- tryCatch(
    suppressWarnings(marginaleffects::get_modeldata(model))[[v]],
    error = function(e) NULL
  )
  if (is.numeric(x) && any(is.finite(x))) .ame_default_step(as.numeric(x))
}

# Whether marginaleffects takes the number `x` for a 0/1 variable: it rounds
# the values within 1.5e-8 of 0 or 1, as those of a concentration in moles
# may all be. It then compares 0 and 1 for a slope, and stops on a function
# that moves the values.
.ame_engine_01 <- function(x) {
  x <- x[!is.na(x)]
  all(x >= 0 & x <= 1 & abs(x - round(x)) < sqrt(.Machine$double.eps))
}

# How many tenths of the step `e` come down to the scale of most values of
# `x`: 0, but for a few far values, whose distance is no measure of the
# others. That scale is 1e-4 times .AME_FAR times the shortest interval that
# holds a quarter of the distinct values.
.AME_FAR <- 100

.ame_far_tenths <- function(x, e = .ame_default_step(x)) {
  x <- sort(unique(x[is.finite(x)]))
  if (length(x) < 2L) {
    return(0)
  }
  width <- min(diff(x, lag = ceiling(length(x) / 4)))
  max(0, ceiling(log10(e / (1e-4 * .AME_FAR * width))))
}

# `at()` of .ame_step_for() for a fit marginaleffects predicts: `v` moved in
# `data`, with the arguments of its AME (`dots`).
.ame_moved_predictions <- function(model, data, v, dots = list()) {
  predicted <- function(nd) .ame_predicted(model, nd, dots)
  .ame_at_moved(predicted, model, as.data.frame(data), v)
}

# The predictions of `model` on the rows of `data`, as they are given, a
# column for each outcome category: on the scale of an AME, the default one
# of get_predict(), with the arguments `dots`. A Bayesian fit gives the mean
# of its draws, whose slope is the mean slope of the draws. predictions()
# would refuse a column of the data named `group`, and leave out the rows
# where one named `rowid` is not positive.
.ame_predicted <- function(model, data, dots = list()) {
  data <- as.data.frame(data)
  rows <- seq_len(nrow(data))
  if (length(rows) == 1L) {
    # Some predict() methods drop a dimension on one row.
    data <- data[c(1L, 1L), , drop = FALSE]
  }
  # A column so named is not the number of the row.
  numbered <- !"rowid" %in% names(data)
  if (numbered) {
    data$rowid <- seq_len(nrow(data))
  }
  p <- suppressWarnings(suppressMessages(do.call(
    marginaleffects::get_predict,
    c(list(quote(model), newdata = quote(data)), dots)
  )))
  draws <- attr(p, "posterior_draws")
  est <- if (is.null(draws)) p$estimate else rowMeans(draws)
  g <- as.character(p$group %||% rep("", length(est)))
  # The name of the sole group of a Bayesian fit, which is no category and
  # which the AME tables of marginaleffects leave out.
  if (all(g == "main_marginaleffect")) {
    g[] <- ""
  }
  by_group <- lapply(stats::setNames(nm = unique(g)), function(lv) {
    i <- which(g == lv)
    if (numbered && !is.null(p$rowid)) {
      i <- i[order(p$rowid[i])]
    }
    est[i]
  })
  if (any(lengths(by_group) != nrow(data))) {
    stop("a prediction by row is expected.")
  }
  out <- do.call(cbind, by_group)
  # cbind() leaves out the name of a sole category, "".
  colnames(out) <- unique(g)
  out[rows, , drop = FALSE]
}

# The predictions `predicted()` of `fit` on rows of `data`, the variable `v`
# moved by `delta`.
.ame_at_moved <- function(predicted, fit, data, v) {
  function(delta, rows) {
    nd <- data[rows, , drop = FALSE]
    # The labels of a labelled number are read by `haven::as_factor()`.
    nd[[v]] <- .ame_shifted(nd[[v]], delta)
    tryCatch(predicted(nd), error = function(e) {
      # A predict() method that stops on a missing term (rstanarm) or on a
      # class the fit does not have, or leaves its row out: the other rows
      # are asked alone. With none left, the data as they are give the
      # columns.
      lost <- .ame_lost_rows(fit, nd, data)
      if (!any(lost)) {
        stop(e)
      }
      some <- predicted(if (all(lost)) data else nd[!lost, , drop = FALSE])
      out <- matrix(NA_real_, length(rows), ncol(some))
      colnames(out) <- colnames(some)
      out[!lost, ] <- if (!all(lost)) some
      out
    })
  }
}

# The rows of `nd` where a variable of the formulas of `fit`, evaluated as
# they write it, is not a finite number, or is a class that no row of `data`
# has. One that gives neither, `s(log(x))`, is read in its arguments. All the
# rows when it fails on them and not on `data`: `relevel(factor(k), "2")`
# without a 2.
.ame_lost_rows <- function(fit, nd, data) {
  lost <- logical(nrow(nd))
  read <- function(e, env) {
    value <- function(d) {
      tryCatch(suppressWarnings(eval(e, d, env)), error = function(e) NULL)
    }
    x <- value(nd)
    by_row <- NROW(x) == nrow(nd)
    if (by_row && is.numeric(x)) {
      lost <<- lost | rowSums(!is.finite(as.matrix(x))) > 0
    } else if (by_row && .spicy_is_categorical(x)) {
      lost <<- lost | !as.character(x) %in% as.character(value(data))
    } else if (is.null(x) && NROW(value(data)) == nrow(data)) {
      lost[] <<- TRUE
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

# The arguments of a call for an AME, by name, that marginaleffects passes on
# to predict().
.ame_passed <- function(args) {
  setdiff(args, c("newdata", "variables", "vcov", "conf_level", "wts", "df"))
}

# What .ame_step_for() says of each predictor of `vars`, those alone the
# default call is no good for: another step, or no AME. `gap`, a function
# of the values, asks for the existence of a comparison, and is kept with it.
.ame_find_steps <- function(vars, model, data, args, gap = NULL) {
  dots <- args[.ame_passed(names(args))]
  found <- lapply(stats::setNames(nm = vars), function(v) {
    x <- as.numeric(data[[v]])
    w <- args$wts
    step <- if (is.null(gap)) {
      .ame_engine_step(model, v) %||% .ame_default_step(x)
    }
    f <- tryCatch(
      .ame_step_for(
        .ame_moved_predictions(model, data, v, dots),
        x,
        if (is.numeric(w) && length(w) == length(x)) w,
        gap = if (!is.null(gap)) gap(x),
        step = step
      ),
      # The AME is computed all the same, and the user knows.
      error = function(e) {
        .warn_ame_unchecked(v, e, !is.null(gap))
        list(step = step, reduced = FALSE)
      }
    )
    # The default call does not take this step, or compares 0 and 1.
    if (.ame_engine_01(x) || is.null(gap) && .ame_narrow(x)) {
      f$reduced <- TRUE
    }
    c(f, if (!is.null(gap)) list(gap = gap(x)))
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
# its change over its gap, or the rows of a predictor without AME, recorded
# for .ame_guard_step(). `run(fun, more, reduced)` calls marginaleffects with
# the arguments of the table, on the rows of `data`.
.ame_parts_of_steps <- function(found, model, data, run) {
  lapply(names(found), function(v) {
    f <- found[[v]]
    if (!is.null(f$reason)) {
      .ame_refuse(v, f)
      return(.ame_part_refused(v, f$groups, model))
    }
    slope <- !is.null(f$step)
    ends <- function(x) {
      if (slope) {
        data.frame(lo = x - f$step / 2, hi = x + f$step / 2)
      } else {
        data.frame(lo = x, hi = x + f$gap)
      }
    }
    # marginaleffects takes the values themselves alone.
    if (.ame_engine_01(data[[v]])) {
      ends <- ends(data[[v]])
    }
    more <- list(variables = stats::setNames(list(ends), v))
    tab <- run(quote(marginaleffects::avg_comparisons), more, slope)
    .ame_part(tab, by = f$step)
  })
}

# ---- The derivative of an AME in the coefficients ---------------------------

# The standard error of an AME rests on its derivative in the coefficients.
# marginaleffects has it in closed form for a few classes. For the others it
# moves each coefficient alone, by 1.5e-8 of its value, 1e-10 at least, and
# takes the difference. The standard error multiplies the error of that
# derivative by the standard error of the coefficient over the one it has with
# the others held: 1e5 beside a year and its square, not centered. It was off by
# 20 percent there, by 50 percent beside a predictor of order 1e9, whose
# coefficient was moved by twice its standard error, and by 3 percent where the
# coefficients are of order 1e-2 and the move lost in the rounding of the
# slopes.
#
# Such an AME is differentiated along the axes of the variance of the
# coefficients. They are independent, and nothing is multiplied. The model
# marginaleffects then differentiates has for coefficients the moves along the
# axes, in standard errors (.ame_on_axes()).

# The axes of the variance `V` of the coefficients `b`: those of their
# correlations, whatever the units. `moves`: the change of `b` over a standard
# error of each axis, in columns; `inverse`: the inverse of that matrix. `own`:
# the standard errors of the coefficients; `held`: those they have with the
# others held, 1 / sqrt(diag(solve(V))). Both are NA without a variance: such
# a coefficient is an axis of its own, moved in proportion to its size.
# `cancel`: how many times the largest term of the linear predictor is its sum,
# in the metric of the data that is solve(V): 1e5 for a year and its square,
# whose terms cancel out and leave their rounding.
#
# `V` may be singular, or no variance, for a fit that did not converge: an axis
# without a variance has the tolerance of .pseudo_inverse() for one.
.ame_axes_of <- function(b, V) {
  own <- suppressWarnings(sqrt(diag(V)))
  own[!is.finite(own) | own == 0] <- NA
  held <- own
  on <- which(!is.na(own))
  moves <- diag(1e-3 * pmax(abs(unname(b)), 1e-4), length(b))
  inverse <- diag(1 / diag(moves), length(b))
  cancel <- 1
  if (length(on) > 0L) {
    se <- own[on]
    e <- eigen(V[on, on, drop = FALSE] / tcrossprod(se), symmetric = TRUE)
    l <- sqrt(pmax(abs(e$values), 1e-14 * e$values[1L]))
    moves[on, on] <- se * t(t(e$vectors) * l)
    inverse[on, on] <- t(e$vectors / se) / l
    held[on] <- 1 / sqrt(colSums(inverse[on, on, drop = FALSE]^2))
    whole <- sqrt(sum((inverse[on, on, drop = FALSE] %*% b[on])^2))
    cancel <- max(1, abs(b[on]) / held[on] / whole, na.rm = TRUE)
  }
  list(
    moves = moves,
    inverse = inverse,
    own = own,
    held = held,
    cancel = cancel
  )
}

# The derivative along an axis is that of a move of 0.03 standard errors one
# way and of 0.7 times that the other way: small enough for the curvature, and
# large enough for the rounding, but in a fit almost without residual, whose
# axes are lengthened (.ame_on_axes()). Equal moves would agree where as many
# probabilities go to 1 one way as go to 0 the other.
.AME_AXIS_MOVE <- 0.03
.AME_AXIS_BACK <- 0.7

# It is good where the AME is straight over the moves, which it is not along an
# axis the data say nothing of. A level without events has a probability near 0
# whose standard error is in the thousands on the logit scale: 0.03 of it takes
# the probability to 1, and the standard error of the AME was 400 times too
# large.
#
# The first moves are good for an AME when the two ways along each axis agree,
# within .AME_AXIS_BEND of its standard error, and the derivative along all the
# axes at once is the sum of theirs, within .AME_AXIS_SAME. Otherwise its axes
# are cut to a tenth, .AME_AXIS_CUTS times at most, until the two ways agree,
# and with the tenth before, within .AME_AXIS_SAME, the rounding of the AME over
# the move included. One check alone is passed by chance, when the probabilities
# that go from 0 to 1 are in the right numbers. In 2376 simulated logits, two
# thirds of them with a level without events, every standard error given was
# within 0.1 percent of its closed form.
.AME_AXIS_BEND <- 0.02
.AME_AXIS_SAME <- 0.003
.AME_AXIS_CUTS <- 7L

# The derivative of the AME `est` in the coefficients, whose variance is `V`.
# `ways(moves)` gives it along the columns of `moves`, one way (`up`) and the
# other (`down`), a row per AME; `grain` is the rounding of each AME. `J`: the
# derivative; `se`: the standard errors; `no_se`: why an AME has none, as one
# whose derivative does not settle, which has no derivative either
# (.warn_ame_no_se()).
.ame_along_axes <- function(axes, est, V, ways, grain) {
  V <- axes$inverse %*% V %*% t(axes$inverse)
  # `V` may be no variance, for a fit that did not converge.
  sd <- sqrt(abs(diag(V)))
  in_se <- function(m) t(t(m) * sd)
  var_of <- function(J) {
    J[!is.finite(J)] <- 0
    rowSums((J %*% V) * J)
  }
  along <- function(moves, by = 1) {
    way <- ways(moves * by)
    list(
      J = (.AME_AXIS_BACK * way$up + way$down) / (1 + .AME_AXIS_BACK) / by,
      bend = abs(way$up - way$down) / by
    )
  }
  # Where the errors `off` of `J` count: not for an AME that does not exist, nor
  # without a variance. A move may end where the model predicts nothing.
  there <- is.finite(est) & !anyNA(V)
  far <- function(off, share) {
    there & (is.na(off) | off > share * sqrt(abs(var_of(J))))
  }
  # In the move along all the axes, half as long, each counts by its standard
  # error.
  size <- 2 * max(sqrt(sum(sd^2)), .Machine$double.xmin)
  got <- along(cbind(axes$moves, axes$moves %*% sd / size))
  k <- seq_along(sd)
  J <- got$J[, k, drop = FALSE]
  bad <- far(abs(got$J[, -k] * size - J %*% sd), .AME_AXIS_SAME) |
    rowSums(far(in_se(got$bend[, k, drop = FALSE]), .AME_AXIS_BEND)) > 0
  loose <- matrix(bad, length(est), length(k))
  off <- 0 * J
  for (cut in seq_len(.AME_AXIS_CUTS)) {
    on <- which(colSums(loose) > 0)
    if (length(on) == 0L) {
      break
    }
    by <- 10^-cut
    got <- along(axes$moves[, on, drop = FALSE], by)
    now <- bend <- J
    now[, on] <- got$J
    bend[, on] <- got$bend
    rounding <- grain / (.AME_AXIS_MOVE * .AME_AXIS_BACK * by)
    off[loose] <- in_se(pmax(bend, abs(now - J), rounding))[loose]
    J[loose] <- now[loose]
    loose <- far(off, .AME_AXIS_SAME)
  }
  lost <- rowSums(loose) > 0
  J[lost | !there, ] <- NA
  var <- var_of(J)
  # An AME that no coefficient moves has none, as in marginaleffects.
  var[lost | !there | rowSums(abs(J)) %in% 0] <- NA
  list(
    J = J %*% axes$inverse,
    se = sqrt(ifelse(var < 0, NA, var)),
    no_se = ifelse(lost, "unsettled", ifelse(var < 0, "negative", NA))
  )
}

# The axes along which `tab`, an AME table of `model`, is differentiated again,
# with `b`, the coefficients, `on`, the positions of those the table rests on,
# and `V`, their variance in the table. NULL when its standard errors
# stand: its derivative is analytic, or marginaleffects moved every coefficient
# by 1e-10 of its standard error at least, for the rounding, and by little
# enough. Moving a coefficient by `held` moves the linear predictor of a row by
# about 1 / sqrt(n), and the standard error is off by about
# move * own / held^2 / sqrt(n). Up to 1e-5, where only the rounding counts, it
# was off by less than 0.1 percent in 99 of 100 simulated fits, 0.4 at worst. A
# slope over a `reduced` step rounds more, and is differentiated again whatever
# the moves.
#
# They are the axes of the variance of the fit, whatever that of the table: how
# far a move goes is for the data to say, and a cluster-robust matrix over a
# few clusters is singular. That of a glmmTMB fit with a smooth is read with the
# coefficients of its curve (get_vcov.spicy_glmmTMB_free()). That of the table
# stands for it in a model that has none, the envelope of a marginal AME.
.ame_axes <- function(tab, model, reduced = FALSE) {
  got <- function(what) marginaleffects::components(tab, what)
  # A table that does not say how it was differentiated stands: that of
  # marginaleffects before 1.0.0, which has no set_modeldata() either.
  how <- tryCatch(got("jacobian_method"), error = function(e) NULL)
  if (!identical(how, "numeric") || is.null(got("jacobian"))) {
    return(NULL)
  }
  b <- marginaleffects::get_coef(model)
  # Those without a value, or a variance, are constants for marginaleffects.
  on <- which(!is.na(b))
  if (ncol(got("jacobian")) < length(on)) {
    on <- match(colnames(got("jacobian")), names(b))
  }
  V <- .ame_on_coefs(got("vcov_model"), b[on])
  if (anyNA(V)) {
    return(NULL)
  }
  own <- tryCatch(
    suppressWarnings(
      if (inherits(model, "spicy_glmmTMB_free")) {
        marginaleffects::get_vcov(model)
      } else {
        .fit_vcov(model)
      }
    ),
    error = function(e) V
  )
  axes <- .ame_axes_of(b[on], .ame_on_coefs(own, b[on]))
  move <- pmax(abs(b[on]) * sqrt(.Machine$double.eps), 1e-10)
  suits <- move >= 1e-10 * axes$own &
    move * axes$own <= 1e-5 * sqrt(nrow(got("newdata"))) * axes$held^2
  if (!reduced && all(suits, na.rm = TRUE)) {
    return(NULL)
  }
  c(axes[c("moves", "inverse", "cancel")], list(b = b, on = on, V = V))
}

# The variance `V` of the coefficients `b`, in their order: by name when it has
# their names (glmmTMB writes those of its conditional part without the "cond~"
# of marginaleffects, survey the cut-points without its "Intercept: "), by
# position when it has as many rows. A coefficient it does not hold has none,
# as in marginaleffects.
.ame_on_coefs <- function(V, b) {
  V <- as.matrix(V)
  bare <- function(x) sub("^(cond~|Intercept: )", "", x)
  at <- match(bare(names(b)), bare(rownames(V)))
  if (length(at) == 0L || anyDuplicated(at) || anyNA(at)) {
    if (nrow(V) == length(b)) {
      return(unname(V))
    }
    V <- rbind(cbind(V, 0), 0)
    at[is.na(at)] <- nrow(V)
  }
  unname(V[at, at, drop = FALSE])
}

# The AME table `tab` of `model`, that `ask(fun, model, args)` had from
# marginaleffects, with its derivative along `axes` (.ame_axes()): that of the
# same call on a view of the model, on the rows, the scale and the classes of
# the variables that marginaleffects read in the model for `tab`. The
# coefficients of the view are the moves along the axes, those one way, then
# those the other way.
.ame_on_axes <- function(tab, model, axes, ask, fun, args) {
  got <- function(what) marginaleffects::components(tab, what)
  passed <- .ame_passed(names(args))
  view <- structure(
    list(
      fit = model,
      b = axes$b,
      from = axes$b,
      on = axes$on,
      dots = c(args[setdiff(passed, "type")], list(type = got("type")))
    ),
    class = c("spicy_ame_axes", .AME_RE_CLASS)
  )
  old <- options(
    marginaleffects_model_classes = unique(c(
      getOption("marginaleffects_model_classes"),
      .AME_RE_CLASS
    ))
  )
  on.exit(options(old), add = TRUE)
  # The view has no "residual" df for marginaleffects to find: its tests are
  # not read.
  asked <- args[setdiff(names(args), c(passed, "df"))]
  # The classes are read in the rows when the model has no data.
  view <- marginaleffects::set_modeldata(view, data.frame())
  asked$newdata <- structure(
    got("newdata"),
    marginaleffects_variable_class = got("variable_class")
  )
  asked$variables <- asked$variables %||% unique(as.character(tab$term))
  asked$numderiv <- list("fdforward", eps = .AME_AXIS_MOVE)
  ways <- function(moves) {
    up <- seq_len(ncol(moves))
    at <- paste0("axis", seq_len(2L * ncol(moves)))
    view$moves <- cbind(moves, -.AME_AXIS_BACK * moves)
    view$at <- stats::setNames(numeric(length(at)), at)
    asked$vcov <- structure(diag(length(at)), dimnames = list(at, at))
    J <- marginaleffects::components(ask(fun, view, asked), "jacobian")
    list(
      up = J[, up, drop = FALSE],
      down = -J[, -up, drop = FALSE] / .AME_AXIS_BACK
    )
  }
  # The rounding of the predictions, over the step of a slope.
  data <- as.data.frame(got("newdata"))
  slope <- tab$contrast %in% "dY/dX"
  step <- rep(1, nrow(tab))
  values <- lapply(data[tab$term[slope]], as.numeric)
  step[slope] <- vapply(values, .ame_default_step, 0)
  p <- .ame_predicted(model, data, view$dots)
  grain <- .Machine$double.eps * mean(abs(p), na.rm = TRUE) / step
  # In a fit almost without residual, it hides a move of 0.03 standard errors:
  # the axes are longer, until it is a tenth of what .AME_AXIS_SAME allows.
  change <- sqrt(rowSums((got("jacobian") %*% axes$moves)^2))
  least <- 10 * axes$cancel * grain / .AME_AXIS_SAME
  least <- least / (.AME_AXIS_MOVE * .AME_AXIS_BACK)
  long <- max(1, (least / change)[change > 0], na.rm = TRUE)
  axes$moves <- axes$moves * long
  axes$inverse <- axes$inverse / long
  found <- .ame_along_axes(axes, tab$estimate, axes$V, ways, grain)
  colnames(found$J) <- names(axes$b)[axes$on]
  tab[.AME_INFERENCE] <- .ame_tests(
    tab$estimate,
    found$se,
    args$conf_level %||% 0.95,
    .ame_table_df(tab)
  )
  attr(tab, "spicy_derivative") <- found$J
  attr(tab, "spicy_no_se") <- found$no_se
  tab
}

# `tab`, an AME table that stands (.ame_axes()), with the standard errors of 0
# that marginaleffects leaves empty, for the arguments `args`. Those of the
# coefficients of a fit that reproduces its outcome are 0, and those of its AME
# with them. An AME that no coefficient moves has none, nor one that moves with
# a coefficient the variance does not hold.
.ame_zero_se <- function(tab, args) {
  got <- function(what) {
    tryCatch(marginaleffects::components(tab, what), error = function(e) NULL)
  }
  empty <- is.na(tab$std.error) & is.finite(tab$estimate)
  J <- got("jacobian")
  V <- got("vcov_model")
  if (!any(empty) || is.null(J) || !identical(nrow(V), ncol(J))) {
    return(tab)
  }
  V <- .ame_on_coefs(V, stats::setNames(numeric(ncol(J)), colnames(J)))
  var <- rowSums((J %*% V) * J)
  zero <- empty & var %in% 0 & rowSums(abs(J)) > 0
  if (any(zero)) {
    tab[zero, .AME_INFERENCE] <- .ame_tests(
      tab$estimate[zero],
      0,
      args$conf_level %||% 0.95,
      .ame_table_df(tab)[zero]
    )
  }
  attr(tab, "spicy_no_se") <- ifelse(empty & var < 0, "negative", NA)
  tab
}

# The degrees of freedom of each AME of `tab`, a table of marginaleffects: a
# number that it found itself when it was asked for the "residual" ones, and
# leaves out for the normal distribution.
.ame_table_df <- function(tab) tab[["df"]] %||% rep(Inf, nrow(tab))

# The columns .AME_INFERENCE of the AME `est`, for their standard errors `se`
# and `df` degrees of freedom.
.ame_tests <- function(est, se, ci_level, df) {
  half <- stats::qt(1 - (1 - ci_level) / 2, df) * se
  data.frame(
    std.error = se,
    statistic = est / se,
    p.value = 2 * stats::pt(-abs(est / se), df),
    conf.low = est - half,
    conf.high = est + half
  )
}

# Holds why the AME of the predictors `vars` have no standard error, NA for one
# that has it, until .warn_ame_no_se() has the rows of the table.
.ame_hold_no_se <- function(vars, why) {
  no <- which(!is.na(why))
  .ame_state$no_se[vars[no]] <- why[no]
}

# Names the predictors of the AME rows `rows` left without a standard error, a
# warning for each reason held (.ame_hold_no_se()).
.warn_ame_no_se <- function(rows) {
  se <- rows[["std.error"]] %||% rows[["se"]]
  empty <- is.finite(rows[["estimate"]]) & is.na(se)
  why <- .ame_state$no_se
  why <- why[names(why) %in% unlist(.ame_rows_vars(rows)[empty])]
  for (reason in unique(why)) {
    lost <- paste0("`", names(why)[why == reason], "`", collapse = ", ")
    lost <- paste0(lost, .ame_where())
    spicy_warn(
      if (reason == "negative") {
        c(
          sprintf(
            "Negative variance of the AME of %s; SE, CI and p are left empty.",
            lost
          ),
          "i" = paste0(
            "The variance matrix of the coefficients is not positive ",
            "definite."
          )
        )
      } else {
        c(
          sprintf(
            paste0(
              "No standard error for the AME of %s: the derivative in the ",
              "coefficients does not settle as they move less."
            ),
            lost
          ),
          "i" = paste0(
            "The usual cause is a coefficient without bound, as when a ",
            "predictor separates the outcomes. The AME is shown without SE, ",
            "CI and p."
          )
        )
      },
      class = "spicy_undefined_stat",
      # Imputed data: one warning for the same predictors.
      spicy_key = paste("ame_no_se", reason, lost)
    )
  }
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_ame_axes <- function(model, ...) {
  model$at
}

#' @exportS3Method marginaleffects::set_coef
#' @noRd
set_coef.spicy_ame_axes <- function(model, coefs, ...) {
  on <- model$on
  model$at <- coefs
  model$b[on] <- model$from[on] + drop(model$moves %*% coefs)
  model$fit <- marginaleffects::set_coef(model$fit, model$b)
  model
}

#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_ame_axes <- function(model, newdata, type = NULL, ...) {
  fit <- model$fit
  dots <- model$dots
  # predict() is given the coefficients of a glmmTMB fit, which holds none.
  if (inherits(fit, "glmmTMB")) {
    dots$newparams <- model$b
  }
  do.call(
    marginaleffects::get_predict,
    c(list(quote(fit), newdata = quote(newdata)), dots)
  )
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
    jacobian = function() .ame_jacobian(tab) / (by %||% 1),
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
  if (any(nzchar(groups))) {
    rows$group <- groups
  }
  list(
    rows = rows,
    jacobian = function() {
      b <- marginaleffects::get_coef(model)
      b <- names(b)[!is.na(b)]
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
  if (!is.null(parts)) {
    return(do.call(rbind, lapply(parts, function(p) p$jacobian())))
  }
  attr(tab, "spicy_derivative") %||%
    marginaleffects::components(tab, "jacobian")
}

.ame_draws <- function(tab) {
  parts <- attr(tab, "spicy_parts")
  if (is.null(parts)) {
    return(marginaleffects::posterior_draws(tab))
  }
  do.call(rbind, lapply(parts, function(p) p$draws()))
}

# ---- The predictors without a good step ------------------------------------

# Forgets what the table before left for .ame_guard_step(): the predictors
# without a good step, and those without a standard error.
.ame_forget <- function() {
  .ame_state$refused <- NULL
  .ame_state$no_se <- NULL
}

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
