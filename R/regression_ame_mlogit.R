# ---------------------------------------------------------------------------
# The average marginal effects of an mlogit::mlogit() fit.
#
# marginaleffects takes no slope of an mlogit fit, whose data hold one row
# per alternative of each choice situation. They are computed here, on the
# design of the fit and the closed form of its probabilities, P_j = exp(x_j b)
# / sum_k exp(x_k b), for the multinomial logit alone.
#
#   * A variable of the chooser (`income`: one value per choice situation)
#     moves in every row of the situation. It has one effect per
#     alternative, on the probability of that alternative, as the AME of a
#     multinom fit.
#   * A variable of the alternatives (`price`) moves in the row of one
#     alternative at a time. Only its own effect is given: that of the price
#     of j on the probability of j. The cross effects are left out, and the
#     note says so.
#
# Every effect is averaged over all the choice situations of the fit, with
# its weights; an alternative absent from a situation has probability 0 and
# effect 0 there. The SE are the delta method, the Jacobian of the average in
# the coefficients being exact: dP_j/db = P_j (x_j - sum_k P_k x_k).
# ---------------------------------------------------------------------------

# Why the AME of an mlogit fit are not computed, NULL when they are. The
# sentence goes to the error or the warning of table_regression(). A nested,
# a heteroscedastic, a mixed or a probit fit has parameters that are not
# coefficients of the design, but for a mixed one whose random coefficients
# have no scale to estimate ("zbu", "zbt"); `constPar` holds a coefficient
# at a value.
.mlogit_ame_refused <- function(fit) {
  if (sum(fit$npar) > fit$npar[["covariates"]] || !is.null(fit$rpar)) {
    return(paste0(
      "the AME is computed for the multinomial logit alone. With nests, random ",
      "coefficients, unequal variances or probit errors, the probabilities no ",
      "longer have the closed form its standard error is derived from."
    ))
  }
  if (any(attr(fit$coefficients, "fixed"))) {
    return(paste0(
      "the AME is not computed for a fit whose coefficients are partly held ",
      "at a value (`constPar`)."
    ))
  }
  NULL
}


# The coefficients of the frame with the AME rows below them, when an AME
# column is requested. `vc`: the covariance of the coefficients the table
# shows. The name of a row is that of the coefficient of its alternative,
# "income:boat"; an effect without a coefficient (the reference alternative,
# an attribute shared by all) has a row of its own. The reference alternative
# comes last, as in the table of a multinom fit.
.mlogit_attach_ame <- function(coefs, fit, vc, ci_level, show_columns) {
  if (
    !any(.AME_COLUMN_TOKENS %in% show_columns) ||
      !is.null(.mlogit_ame_refused(fit))
  ) {
    return(coefs)
  }
  ame <- .mlogit_ame_table(fit, vc, coefs$term)
  if (is.character(ame)) {
    .warn_ame_data_check(fit, ame)
    return(coefs)
  }
  if (nrow(ame) == 0L) {
    return(coefs)
  }
  alts <- colnames(fit$probabilities)
  with_b <- unique(coefs$outcome_level[!is.na(coefs$outcome_level)])
  alts <- c(intersect(alts, with_b), setdiff(alts, with_b))
  # The variables of the chooser first, as in the sections of the table.
  ame <- ame[order(match(ame$alt, alts), ame$own), ]
  z <- ame$estimate / ame$std.error
  crit <- stats::qnorm(0.5 + ci_level / 2)
  rows <- data.frame(
    term = paste0(ame$name, ":", ame$alt),
    parent_var = ame$alt,
    label = ame$name,
    factor_level_pos = NA_integer_,
    is_ref = FALSE,
    estimate_type = "ame",
    estimate = ame$estimate,
    std_error = ame$std.error,
    df = Inf,
    statistic = z,
    p_value = 2 * stats::pnorm(-abs(z)),
    ci_lower = ame$estimate - crit * ame$std.error,
    ci_upper = ame$estimate + crit * ame$std.error,
    test_type = "z",
    outcome_level = ame$alt,
    stringsAsFactors = FALSE
  )
  out <- .rbind_union(coefs, rows)
  # Read by the frame for the note.
  attr(out, "ame_own") <- any(ame$own)
  attr(out, "ame_numeric") <- any(ame$contrast == "dY/dX")
  out
}


# The AME of each variable of the formula: `term` the variable, `contrast`,
# `name` the name of its rows, `alt` the alternative whose probability is
# read, `own` TRUE for a variable of the alternatives. A character string,
# the reason, when they cannot be computed. `terms`: the names of the
# coefficients.
.mlogit_ame_table <- function(fit, vc, terms) {
  raw <- .mlogit_raw_data(fit)
  if (is.character(raw)) {
    return(raw)
  }
  if (length(raw$vars) == 0L) {
    return(data.frame())
  }
  # The terms that read the other rows (`price - mean(price)`) are held at
  # what the fit read (.freeze_terms()).
  frozen <- .freeze_terms(fit, data = raw$all)
  why <- .freeze_refusal(frozen["held"], fit, NULL)
  if (!is.null(why)) {
    return(why)
  }
  m <- .mlogit_ame_model(frozen$fit)
  data <- raw$rows
  changed <- .mlogit_changed_term(m, data)
  if (!is.null(changed)) {
    return(sprintf(
      "the data of the fit are no longer those it was fitted on (`%s` differs).",
      changed
    ))
  }
  X <- m$design(data)
  if (!.mlogit_same_design(m, X)) {
    return(structure(
      "the contrasts of its factors are no longer those it was fitted with.",
      hint = "Set `options(contrasts = )` as it was when the model was fitted."
    ))
  }
  type <- .ame_type_in_force()
  one <- function(v) {
    x <- data[[v]]
    own <- any(
      tapply(as.character(x[m$here]), m$chid[m$here], function(z) {
        length(unique(z))
      }) >
        1L
    )
    moves <- .mlogit_moves(m, data, v, own, type)
    if (length(moves) == 0L) {
      return(NULL)
    }
    name <- vapply(moves, `[[`, "", "name")
    if (identical(name, v)) {
      name <- .mlogit_coef_label(fit, v, terms, raw$vars)
    }
    do.call(
      rbind,
      lapply(seq_along(moves), function(k) {
        d <- lapply(moves[[k]][c("lo", "hi")], function(to) {
          moved <- data
          moved[[v]][m$here] <- to
          m$design(moved)
        })
        e <- .mlogit_mean_effect(m, X, d$lo, d$hi, own)
        J <- e$jacobian / moves[[k]]$by
        se <- sqrt(rowSums((J %*% vc) * J))
        data.frame(
          term = v,
          contrast = moves[[k]]$contrast,
          name = name[[k]],
          alt = m$alts,
          own = own,
          estimate = e$effect / moves[[k]]$by,
          # An effect of zero for any coefficients (a constant that rises by
          # its standard deviation) has none, as in the other classes.
          std.error = ifelse(se > 0, se, NA_real_),
          stringsAsFactors = FALSE
        )
      })
    )
  }
  .ame_state$refused <- NULL
  out <- do.call(rbind, lapply(raw$vars, one))
  .mlogit_guard_step(out, frozen$fit, data, type)
}


# ---- The data ---------------------------------------------------------------

# The variables of the formula of an mlogit fit on the rows of its model
# frame (`rows`: one per alternative of each situation, NA for one that is
# absent), and on all the rows the terms were evaluated on (`all`): those of
# `subset`, before `alt.subset` and the missing values. mlogit() itself puts
# the data of the call in the long shape: called with `estimate = FALSE` on
# the bare variables, it returns them as they are. A name it finds in no
# column (`k` of `I(price - k)`) is a constant, and has no effect. A
# character string when the data are not found or are not those of the fit.
.mlogit_raw_data <- function(fit) {
  env <- .ame_formula_env(fit)
  cl <- fit$call
  cl[[1L]] <- quote(mlogit::mlogit)
  cl[c("weights", "start", "alt.subset")] <- NULL
  cl$estimate <- FALSE
  cl$na.action <- quote(stats::na.pass)
  read <- function(vars) {
    cl$formula <- stats::reformulate(
      .reg_tick_names(vars),
      response = stats::formula(fit)[[2L]],
      env = env
    )
    tryCatch(
      suppressWarnings(suppressMessages(eval(cl, env))),
      error = function(e) NULL
    )
  }
  vars <- all.vars(stats::delete.response(stats::terms(fit)))
  if (length(vars) == 0L) {
    return(list(vars = vars))
  }
  all <- read(vars)
  if (is.null(all)) {
    vars <- Filter(function(v) !is.null(read(v)), vars)
    all <- if (length(vars) > 0L) read(vars)
  }
  pos <- if (!is.null(all)) {
    match(.mlogit_row_key(fit$model$idx), .mlogit_row_key(all$idx))
  }
  # A row filled for an absent alternative has no counterpart; any other is
  # looked for by its situation and its alternative.
  here <- .mlogit_rows_here(fit)
  if (is.null(pos) || anyNA(pos[here])) {
    lost <- .ame_call_data_lost(fit)
    return(
      if (is.null(lost)) {
        "the rows of the fit are no longer found in its data."
      } else {
        structure(
          sprintf("its data, `%s`, are not found.", lost),
          hint = paste0(
            "Refit the model where its data exist, its formula written in ",
            "the call of `mlogit()`."
          )
        )
      }
    )
  }
  all <- .mlogit_with_index(all)
  rows <- all[pos, , drop = FALSE]
  rownames(rows) <- NULL
  rows[!here, vars] <- NA
  # The index of the fit, whose reference comes first under `reflevel`.
  ix <- .mlogit_with_index(fit$model)
  rows[names(fit$model$idx)] <- ix[names(fit$model$idx)]
  # The rows mlogit() fills for an absent alternative are none of the data.
  filled <- rowSums(!is.na(all[c(.fit_dv(fit), vars)])) == 0L
  list(vars = vars, all = all[!filled, , drop = FALSE], rows = rows)
}

# The rows of the model frame that hold an alternative of the situation:
# mlogit() completes the others with missing values, the response included.
.mlogit_rows_here <- function(fit) {
  !is.na(fit$model[[.fit_dv(fit)]])
}


# ---- The model --------------------------------------------------------------

# The parts of an mlogit fit its probabilities are computed from. `order`
# sorts the rows by situation, then by alternative in the order of
# `alts`; `chid` is the number of the situation of each row and `w` the
# weight of each situation. `design(data)` is the design matrix on `data`,
# one row per row of the model frame, 0 for an absent alternative.
.mlogit_ame_model <- function(fit) {
  ix <- fit$model$idx
  alts <- colnames(fit$probabilities)
  chid <- match(ix[[1L]], unique(ix[[1L]]))
  alt <- match(as.character(ix[[.mlogit_alt_column(ix)]]), alts)
  here <- .mlogit_rows_here(fit)
  list(
    fit = fit,
    coef = stats::coef(fit),
    alts = alts,
    chid = chid,
    order = order(chid, alt),
    here = here,
    w = .fit_prior_weights(fit) %||% rep(1, max(chid)),
    design = function(data) {
      X <- .mlogit_design_columns(fit, .mlogit_frame_columns(fit, data))$X
      X[!here, ] <- 0
      X
    }
  )
}

# The terms of an mlogit fit without its index, which `fit$terms` holds as
# two more variables, with the "predvars" of the others. The response is the
# first variable.
.mlogit_terms <- function(fit) {
  tt <- stats::terms(fit)
  held <- fit$terms
  at <- match(.mlogit_term_names(tt), .mlogit_term_names(held))
  attr(tt, "predvars") <- attr(held, "predvars")[c(1L, at + 1L)]
  tt
}

# The variables of the terms `tt` as model.frame() names their columns.
.mlogit_term_names <- function(tt) {
  vapply(
    as.list(attr(tt, "variables"))[-1L],
    function(e) paste(deparse(e, width.cutoff = 500L), collapse = " "),
    ""
  )
}

# The variables of the terms `tt` (.mlogit_terms()) as a prediction evaluates
# them, the response left out; then their values on `data`.
.mlogit_term_calls <- function(tt) {
  calls <- as.list(attr(tt, "predvars"))[-1L]
  names(calls) <- .mlogit_term_names(tt)
  calls[-1L]
}
.mlogit_term_values <- function(tt, data) {
  lapply(.mlogit_term_calls(tt), eval, data, environment(tt))
}

# The first term whose values on `data`, the rows of the model frame read
# again, are not those the frame holds; NULL when there is none. The
# probabilities do not tell: mlogit() keeps them one step ahead of its
# coefficients when it stops on `ftol` (2.0-0, mlogit.optim()), and they do
# not move with a value added to every row of a situation.
.mlogit_changed_term <- function(m, data) {
  tt <- .mlogit_terms(m$fit)
  calls <- .mlogit_term_calls(tt)
  written <- as.list(attr(tt, "variables"))[-(1:2)]
  held <- .mlogit_with_index(m$fit$model)
  at <- Position(
    function(k) {
      now <- tryCatch(
        suppressWarnings(eval(calls[[k]], data, environment(tt))),
        error = function(e) NULL
      )
      basis <- !identical(calls[[k]], written[[k]])
      !.mlogit_same_values(held[[names(calls)[k]]], now, m$here, basis)
    },
    seq_along(calls)
  )
  if (!is.na(at)) names(calls)[at]
}

# Whether two columns hold the same values on the rows `here`: a number to a
# millionth of itself. Those of a `basis`, evaluated again from what the fit
# read of its data (`poly(x, 2)`, `x - mean(x)`), carry the rounding of its
# largest ones: to a millionth of their range or size.
.mlogit_same_values <- function(a, b, here, basis) {
  categorical <- .spicy_is_categorical(a)
  if (categorical != .spicy_is_categorical(b)) {
    return(FALSE)
  }
  if (categorical) {
    return(identical(as.character(a)[here], as.character(b)[here]))
  }
  near <- function(a, b) {
    size <- if (basis) max(diff(range(a)), abs(a[1L])) else abs(a)
    isTRUE(all(abs(a - b) <= 1e-6 * size))
  }
  columns <- function(x) {
    asplit(matrix(as.numeric(x), length(here))[here, , drop = FALSE], 2L)
  }
  length(a) == length(b) && all(mapply(near, columns(a), columns(b)))
}

# Whether the design `X` is that of the fit: its scores are the sums of
# (y - P) x over the rows of each situation, P the probabilities it keeps,
# whatever its convergence. Once the terms have their values, the coding of
# the factors is what can differ, `options(contrasts = )` read again.
.mlogit_same_design <- function(m, X) {
  score <- m$fit$gradient
  e <- numeric(nrow(X))
  e[m$order] <- as.vector(t(m$fit$probabilities))
  y <- as.logical(m$fit$model[[.fit_dv(m$fit)]])
  e[m$here] <- y[m$here] - e[m$here]
  now <- rowsum(X * e, m$chid) * m$w / mean(m$w)
  widest <- function(x) apply(abs(x), 2L, max)
  identical(dim(now), dim(score)) &&
    all(widest(now - score) <= 1e-6 * widest(X))
}

# The model frame of an mlogit fit with its terms evaluated on `data`, whose
# rows are its own. The categorical columns keep the levels and the coding of
# the fit, a character one the levels model.matrix() gives it.
.mlogit_frame_columns <- function(fit, data) {
  value <- .mlogit_term_values(.mlogit_terms(fit), data)
  out <- .mlogit_with_index(fit$model)
  for (nm in names(value)) {
    x <- value[[nm]]
    if (is.character(out[[nm]])) {
      out[[nm]] <- factor(out[[nm]])
    }
    if (is.factor(out[[nm]])) {
      out[[nm]][] <- as.character(x)
    } else {
      out[[nm]] <- x
    }
  }
  out
}

# The probabilities of the design `X`, in the order of `m$order`.
.mlogit_probabilities <- function(m, X) {
  eta <- drop(X %*% m$coef)
  eta[!m$here] <- -Inf
  eta <- matrix(eta[m$order], length(m$alts))
  # The largest predictor of a situation taken out, exp() stays finite.
  eta <- exp(sweep(eta, 2L, apply(eta, 2L, max)))
  as.vector(sweep(eta, 2L, colSums(eta), "/"))
}

# The weighted mean over the situations of the probability of each
# alternative under the design `X`, and its derivative in the coefficients:
# dP_j/db = P_j (x_j - sum_k P_k x_k).
.mlogit_mean_probability <- function(m, X) {
  p <- .mlogit_probabilities(m, X)
  X <- X[m$order, , drop = FALSE]
  chid <- m$chid[m$order]
  alt <- rep_len(seq_along(m$alts), length(p))
  w <- m$w[chid]
  center <- rowsum(X * p, chid)
  D <- (X - center[chid, , drop = FALSE]) * p * w
  list(
    p = as.vector(rowsum(p * w, alt)) / sum(m$w),
    jacobian = unname(rowsum(D, alt)) / sum(m$w)
  )
}

# The change of the mean probability of each alternative from the design `lo`
# to `hi`, and its derivative in the coefficients. `own`: the move is made in
# the row of the alternative alone, the others staying at `X`; the design of
# a row depends on that row only.
.mlogit_mean_effect <- function(m, X, lo, hi, own) {
  change <- function(lo, hi, k) {
    a <- .mlogit_mean_probability(m, lo)
    b <- .mlogit_mean_probability(m, hi)
    list(
      effect = b$p[k] - a$p[k],
      jacobian = (b$jacobian - a$jacobian)[k, , drop = FALSE]
    )
  }
  if (!own) {
    return(change(lo, hi, seq_along(m$alts)))
  }
  alt <- rep_len(seq_along(m$alts), nrow(X))[order(m$order)]
  each <- lapply(seq_along(m$alts), function(k) {
    at <- alt == k
    from <- to <- X
    from[at, ] <- lo[at, ]
    to[at, ] <- hi[at, ]
    change(from, to, k)
  })
  list(
    effect = vapply(each, `[[`, 0, "effect"),
    jacobian = do.call(rbind, lapply(each, `[[`, "jacobian"))
  )
}


# ---- The moves --------------------------------------------------------------

# What the AME of the variable `v` compares: for each comparison the values
# `lo` and `hi` of the variable on the rows present, the number its change
# is divided by (`by`), and the name of its row. A continuous variable
# takes the centered difference of a small step under `ame_type = "slope"`,
# and rises by its gap otherwise (.ame_gap_size()); a 0/1 number goes from 0
# to 1, and a categorical variable from the reference of the term that
# holds it to each of its other levels, as in the AME of every class.
.mlogit_moves <- function(m, data, v, own, type) {
  x <- data[[v]][m$here]
  tt <- .mlogit_terms(m$fit)
  reads <- vapply(
    as.list(attr(tt, "variables"))[-(1:2)],
    function(e) v %in% all.vars(e),
    NA
  )
  held <- .mlogit_term_values(tt, data[m$here, , drop = FALSE])[reads]
  factor_call <- vapply(names(held), .mlogit_is_factor_call, NA, v = v)
  as_levels <- any(factor_call)
  if ((is.numeric(x) || .ame_is_time(x)) && !as_levels) {
    move <- function(lo, hi, by, contrast) {
      list(list(lo = lo, hi = hi, by = by, contrast = contrast, name = v))
    }
    if (all(x %in% 0:1)) {
      return(move(0, 1, 1, "1 - 0"))
    }
    # The values of a variable of the chooser are those of the situations,
    # the values of a variable of the alternatives those of the rows.
    chid <- m$chid[m$here]
    take <- if (own) seq_along(x) else match(seq_along(m$w), chid)
    w <- m$w[chid]
    slope <- identical(type, "slope")
    gap <- if (!slope) .ame_gap_size(x[take], type, w[take])
    # A column of one value has no spread: its size scales the step, which is
    # at least what the largest value can tell.
    scale <- c(stats::sd(x), abs(as.numeric(x[1L])), 1)
    step <- max(
      2e-5 * scale[scale > 0][1L],
      4 * .Machine$double.eps * abs(as.numeric(x))
    )
    calls <- as.list(attr(tt, "variables"))[-(1:2)]
    found <- if (!all(vapply(calls, .ame_regular_in, NA, v = v))) {
      .ame_step_for(
        .mlogit_moved(m, data, v, own),
        as.numeric(x[take]),
        w[take],
        gap = gap,
        step = step
      )
    }
    if (!is.null(found$reason)) {
      # An effect of zero, emptied by .mlogit_guard_step().
      .ame_refuse(v, found)
      return(move(x, x, 1, "dY/dX"))
    }
    if (slope) {
      # A power of two: half of it is added to `x` without rounding, to a
      # date-time in seconds too, and the difference is divided by the move
      # made.
      step <- 2^floor(log2(found$step %||% step))
      return(move(x - step / 2, x + step / 2, step, "dY/dX"))
    }
    return(move(x, x + gap, 1, "dY/dX"))
  }
  # The levels of the one term that reads the variable, when it holds them
  # one for one (`factor(k)`, `relevel(g, "b")`), or else its own.
  if (as_levels) {
    held <- held[factor_call]
  }
  col <- names(held)[[1L]]
  held <- held[[1L]]
  pairs <- if (sum(reads) == 1L || as_levels) unique(paste(held, x, sep = "\r"))
  one_for_one <- .spicy_is_categorical(held) &&
    length(pairs) == length(unique(x)) &&
    length(pairs) == length(unique(held))
  if (!one_for_one) {
    held <- if (.spicy_is_categorical(x)) x else factor(x)
    col <- v
  }
  col <- .reg_tick_as_terms(col, m$fit)
  lev <- intersect(.spicy_cat_levels(held), as.character(held))
  value <- function(l) x[match(l, as.character(held))]
  lapply(lev[-1L], function(l) {
    list(
      lo = value(lev[1L]),
      hi = value(l),
      by = 1,
      contrast = paste(l, "-", lev[1L]),
      name = paste0(col, l)
    )
  })
}

# `at()` of .ame_step_for() for the number `v`: the probabilities with its
# values moved, NaN where a term has none (`sqrt(x)` below 0). `own`: that
# of the alternative of each row, the others of its situation staying as
# they are. Otherwise those of every alternative, by situation.
.mlogit_moved <- function(m, data, v, own) {
  x <- data[[v]][m$here]
  chid <- m$chid[m$here]
  unit <- if (own) seq_along(x) else chid
  design <- function(delta, rows) {
    by <- numeric(max(unit))
    by[rows] <- delta
    data[[v]][m$here] <- x + by[unit]
    suppressWarnings(m$design(data))
  }
  if (!own) {
    return(function(delta, rows) {
      p <- .mlogit_probabilities(m, design(delta, rows))
      p <- matrix(p, ncol = length(m$alts), byrow = TRUE)
      p[rows, , drop = FALSE]
    })
  }
  eta <- function(delta, rows) {
    drop(design(delta, rows) %*% m$coef)[m$here][rows]
  }
  still <- eta(0, unit)
  top <- stats::ave(still, chid, FUN = max)
  still <- exp(still - top)
  others <- pmax(stats::ave(still, chid, FUN = sum) - still, 0)
  function(delta, rows) {
    moved <- eta(delta, rows) - top[rows]
    moved[!is.finite(moved)] <- NaN
    matrix(stats::plogis(moved - log(others[rows])))
  }
}

# Whether the column `col` of the model frame is a factor made of the number
# `v`: `factor(k)`, `as.factor(k)`, `ordered(k)`.
.mlogit_is_factor_call <- function(col, v) {
  e <- tryCatch(str2lang(col), error = function(e) NULL)
  is.call(e) &&
    .call_name(e) %in% c("factor", "as.factor", "ordered", "as.ordered") &&
    identical(e[[2L]], as.name(v))
}

# The name of the AME rows of the number `v`: the term of its coefficients
# when it enters the model through that term alone, `log(income)`, or `v` as
# the terms write it. The rule of the other classes (.ame_coef_terms()).
# `vars`: the variables of the formula, its constants apart.
.mlogit_coef_label <- function(fit, v, terms, vars) {
  labs <- unlist(lapply(
    seq_len(length(fit$formula)[2L]),
    function(k) {
      attr(stats::terms(stats::formula(fit$formula, rhs = k)), "term.labels")
    }
  ))
  on <- labs[vapply(labs, function(l) v %in% .ame_row_vars(l), NA)]
  alts <- colnames(fit$probabilities)
  alone <- length(on) == 1L &&
    identical(intersect(.ame_row_vars(on), vars), v) &&
    any(paste0(on, ":", alts) %in% terms)
  if (alone) on else .reg_tick_as_terms(v, fit)
}

# The AME cells of a predictor whose prediction jumps at a threshold are
# emptied (.ame_guard_step()). The jump is sought on the terms that hold it:
# marginaleffects predicts them on an envelope of the fit.
.mlogit_guard_step <- function(ame, fit, data, type) {
  env <- structure(
    list(fit = fit, coef = stats::coef(fit), terms = .mlogit_terms(fit)),
    class = c("spicy_mlogit_ame", .AME_RE_CLASS)
  )
  old <- options(
    marginaleffects_model_classes = unique(c(
      getOption("marginaleffects_model_classes"),
      class(env)[1L]
    ))
  )
  on.exit(options(old), add = TRUE)
  # marginaleffects takes no column that is itself a data frame.
  data <- data[.mlogit_rows_here(fit), setdiff(names(data), "idx")]
  .ame_guard_step(ame, env, data, type)
}

# The terms of an mlogit fit on `newdata`, one group per term.
#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_mlogit_ame <- function(
  model,
  newdata,
  type = "response",
  ...
) {
  value <- lapply(.mlogit_term_values(model$terms, newdata), function(x) {
    if (.spicy_is_categorical(x)) {
      x <- match(x, unique(x))
    }
    rowSums(as.matrix(x))
  })
  data.frame(
    rowid = rep(newdata[["rowid"]] %||% seq_len(nrow(newdata)), length(value)),
    estimate = as.numeric(unlist(value)),
    group = rep(as.character(seq_along(value)), each = nrow(newdata))
  )
}
