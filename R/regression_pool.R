# ---------------------------------------------------------------------------
# Models fitted on multiply imputed data in table_regression().
#
# `with()` on imputed data returns one fit per data set: class "mira"
# (mice), or "mitml.result" (mitml), a list of the fits themselves. Both
# are read without loading either package.
#
# table_regression() sees the first fit wherever it asks for the class, the
# terms or the labels of a model (`.mi_unwrap()`), and the frame of the
# model is built from all of them (`.mi_frame()`): one frame per data set,
# by the method of the class, then one pooled frame. Exponentiation,
# adjustment, blocks and rendering then work on the pooled rows.
#
# The pooled frame is built from what may be pooled, and holds nothing else:
# a statistic without a rule stays blank rather than show the value of the
# first data set.
# ---------------------------------------------------------------------------

# The objects of an analysis of imputed data that reach table_regression():
# the fits, the result of mice::pool() and the imputed data themselves.
.MI_FIT_OBJECTS <- c("mira", "mitml.result")
.is_mi_object <- function(x) {
  inherits(x, c(.MI_FIT_OBJECTS, "mipo", "mids"))
}

# The fits of a "mira" or "mitml.result" object, as a plain list.
.mi_fits <- function(x) {
  fits <- if (inherits(x, "mira")) x[["analyses"]] else x
  lapply(seq_along(fits), function(k) fits[[k]])
}

# "imputed data set 3", "imputed data sets 3 and 5".
.mi_sets <- function(k) {
  paste0("imputed data set", if (length(k) > 1L) "s", " ", .fmt_and(k))
}

# Why an object of imputed data is refused, for the message of
# validate_models_input(); NULL when its fits can be pooled.
.mi_reason <- function(x) {
  if (inherits(x, "mipo")) {
    return(paste0(
      "`mipo` is the result of `pool()`: it keeps neither the fits nor ",
      "their variance matrices. Pass the object that `with()` returned, ",
      "`table_regression()` pools it."
    ))
  }
  if (inherits(x, "mids")) {
    return(paste0(
      "`mids` holds the imputed data, not a model. Fit the model in each ",
      "data set first: `with(imp, lm(y ~ x))`."
    ))
  }
  fits <- .mi_fits(x)
  if (length(fits) < 2L) {
    return(sprintf(
      "`%s` holds %d fit: pooling needs at least two imputed data sets.",
      class(x)[1L],
      length(fits)
    ))
  }
  cls <- unique(vapply(fits, function(f) class(f)[1L], character(1)))
  if (length(cls) > 1L) {
    return(sprintf(
      "the fits of this `%s` have several classes: %s.",
      class(x)[1L],
      .fmt_and(paste0("`", cls, "`"))
    ))
  }
  if (!cls %in% .REG_MI_CLASSES) {
    return(sprintf(
      "`%s` fits on imputed data are not pooled yet. Classes pooled: %s.",
      cls,
      paste(.REG_MI_CLASSES, collapse = ", ")
    ))
  }
  NULL
}

# `models` with the first fit in place of each imputed-data object, and the
# fits of each (NULL for an ordinary model). `wrapped` keeps the objects:
# a stacked table hands them to its panels.
.mi_unwrap <- function(models, call = rlang::caller_env()) {
  own <- function(f) {
    f <- .logistf_with_terms(.lm_with_frame(.fit_without_dot(f)))
    f <- .flic_with_data(f)
    if (inherits(f, "fixest")) {
      .fixest_on_data(.fixest_with_env(f))
    } else {
      .fit_on_own_levels(f)
    }
  }
  fits <- lapply(models, function(m) {
    if (inherits(m, .MI_FIT_OBJECTS)) {
      lapply(.mi_fits(m), function(f) own(.fit_as_omit(f)))
    }
  })
  for (f in fits) {
    if (!is.null(f)) {
      if (inherits(f[[1L]], c("polr", "clm"))) {
        lapply(f, .refuse_no_model_frame)
      }
      .refuse_factor_response(f[[1L]], call)
      .mi_check_outcome(f, call)
      .mi_check_clm(f, call)
      .mi_check_bases(f, call)
      .mi_check_random(f, call)
    }
  }
  first <- Map(
    function(m, f) if (is.null(f)) own(m) else f[[1L]],
    models,
    fits
  )
  list(
    first = first,
    fits = fits,
    wrapped = models,
    pooled = !vapply(fits, is.null, NA)
  )
}

# ---- Fits that do not match ------------------------------------------------

.mi_abort_mismatch <- function(what, why, remedy, call) {
  spicy_abort(
    c(what, "i" = why, "i" = remedy),
    class = "spicy_invalid_input",
    call = call
  )
}

.mi_abort_not_one <- function(what, call) {
  spicy_abort(
    c(
      "The fits of an imputed-data object must be one model fitted on each data set.",
      "i" = sprintf(
        "Their %s differs. Pass several models as a list of such objects.",
        what
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# The levels of a categorical outcome: a level drawn in some data sets only,
# or another order, changes what the model estimates. The frame of a polr or
# a multinom keeps a level without observations.
.mi_check_outcome <- function(fits, call) {
  y <- lapply(fits, function(f) {
    # The outcome of a Cox model is no factor, and the fit keeps no frame.
    if (!inherits(f, "coxph")) {
      stats::model.response(stats::model.frame(f))
    }
  })
  lev <- lapply(y, levels)
  lacks <- function(l, x) which(!vapply(x, function(v) l %in% v, NA))
  for (l in unique(unlist(lev))) {
    out <- lacks(l, lev)
    if (!length(out)) {
      out <- lacks(l, y)
    }
    # A level empty everywhere is the same model in every data set.
    if (length(out) %in% seq_len(length(fits) - 1L)) {
      .mi_abort_mismatch(
        sprintf(
          "Level \"%s\" of the outcome `%s` is absent from %s.",
          l,
          .fit_dv(fits[[1L]]),
          .mi_sets(out)
        ),
        "The models then do not estimate the same parameters, and they cannot be pooled.",
        "Impute or recode the outcome so that every level is present in every data set.",
        call
      )
    }
  }
  if (length(unique(lev)) > 1L) {
    .mi_abort_not_one("order of the outcome levels", call)
  }
}

# What the terms `trm` of a formula say, their environment left out.
.mi_written <- function(trm) {
  attributes(trm)[c("variables", "term.labels", "intercept", "offset")]
}

# The parts of a clm its location formula does not show. Their rows have no
# reference level: the levels of their factors are compared here.
.mi_check_clm <- function(fits, call) {
  if (!inherits(fits[[1L]], "clm")) {
    return(invisible(NULL))
  }
  differs <- function(read) length(unique(lapply(fits, read))) > 1L
  parts <- list(
    "threshold structure" = function(f) f$threshold,
    "`nominal` formula" = function(f) .mi_written(f$nom.terms),
    "`scale` formula" = function(f) .mi_written(f$S.terms)
  )
  for (p in names(parts)) {
    if (differs(parts[[p]])) {
      .mi_abort_not_one(p, call)
    }
  }
  if (differs(function(f) f[c("nom.xlevels", "S.xlevels")])) {
    .mi_abort_mismatch(
      "The levels of a factor of `nominal` or `scale` are not the same in every imputed data set.",
      "Its coefficients then compare other groups from one data set to another, and they cannot be pooled.",
      "Give the factor the same levels, in the same order, in every data set.",
      call
    )
  }
}

# A term whose columns are computed from the data (`poly()`, `ns()`, `bs()`,
# `scale()`) has the coefficients of another basis in each data set when its
# variable is imputed. The `predvars` of the terms hold the basis of each
# fit: knots, centers, coefficients of the polynomials.
.mi_check_bases <- function(fits, call) {
  trm <- lapply(fits, function(f) {
    # The frame of a clm has the terms of its three formulas.
    whole <- isS4(f) || inherits(f, "clm")
    if (whole) attr(stats::model.frame(f), "terms") else stats::terms(f)
  })
  written <- lapply(trm, .mi_written)
  if (length(unique(written)) > 1L) {
    .mi_abort_not_one("formula", call)
  }
  bases <- lapply(trm, function(t) as.list(attr(t, "predvars"))[-1L])
  same <- vapply(
    seq_along(bases[[1L]]),
    function(j) {
      all(vapply(
        bases[-1L],
        function(b) {
          isTRUE(all.equal(as.list(b[[j]]), as.list(bases[[1L]][[j]])))
        },
        NA
      ))
    },
    NA
  )
  vars <- as.list(attr(trm[[1L]], "variables"))[-1L]
  same[same] <- !.mi_moving_terms(fits, vars[same], bases[[1L]][same])
  if (all(same)) {
    return(invisible(NULL))
  }
  moved <- vars[[which(!same)[1L]]]
  .mi_abort_mismatch(
    sprintf(
      "The columns of `%s` are not the same in every imputed data set.",
      deparse1(moved)
    ),
    "They are computed from the data, so their coefficients are not the same parameters from one data set to another and cannot be pooled.",
    "Fix them: `poly(x, 2, raw = TRUE)`, `knots` and `Boundary.knots` in `ns()` and `bs()`, numbers as `center` and `scale` in `scale()`, a number in place of `mean(x)`, `sd(x)` or `median(x)`.",
    call
  )
}

# The random part of a mixed model: the effects of each bar and the structure
# of their covariance, which the terms of the model frame do not tell.
.mi_random_part <- function(fit) {
  if (isS4(fit)) {
    list(lme4::getME(fit, "cnms"), .merMod_re_types(fit))
  }
}

.mi_check_random <- function(fits, call) {
  if (length(unique(lapply(fits, .mi_random_part))) > 1L) {
    .mi_abort_not_one("random-effect structure", call)
  }
}

# Is each of the expressions `vars` of a formula computed from the data,
# `I(x - mean(x))`, on a variable that differs between the data sets? One
# with a basis of its own in `bases`, the `predvars`, has been compared
# there. FALSE where the data of the fits are not found.
.mi_moving_terms <- function(fits, vars, bases) {
  ask <- vapply(vars, is.call, NA) & unlist(Map(identical, vars, bases))
  data <- if (any(ask)) lapply(fits, .ame_formula_env_data)
  if (is.null(data) || any(vapply(data, is.null, NA))) {
    return(logical(length(vars)))
  }
  env <- .ame_formula_env(fits[[1L]])
  # FALSE too where an expression has no value on a part of the rows.
  moving <- function(e) {
    tryCatch(.mi_moving_term(e, data, env), error = function(err) FALSE)
  }
  ask[ask] <- vapply(vars[ask], moving, NA)
  ask
}

# One that depends on the row alone, `I(x^2)` or `I(x > 3)`, gives the lower
# and the upper half of the rows, in the order of each imputed variable, the
# values it gives them among all.
.mi_moving_term <- function(e, data, env) {
  d <- data[[1L]]
  same <- function(a, b) isTRUE(all.equal(a, b, check.attributes = FALSE))
  value <- function(i) {
    suppressWarnings(as.matrix(eval(e, d[i, , drop = FALSE], env)))
  }
  on <- intersect(all.vars(e), names(d))
  # A column kept outside the data is not cut with its rows.
  out <- mget(setdiff(all.vars(e), on), env, inherits = TRUE)
  if (any(lengths(out) >= nrow(d))) {
    return(FALSE)
  }
  for (v in on) {
    if (all(vapply(data, function(o) same(o[[v]], d[[v]]), NA))) {
      next
    }
    upper <- rank(d[[v]], ties.method = "first") > nrow(d) / 2
    for (i in list(which(upper), which(!upper))) {
      if (!same(value(seq_along(upper))[i, ], value(i)[,])) {
        return(TRUE)
      }
    }
  }
  FALSE
}

# The rows of the frames of the fits, those of one key in each frame, in the
# order of the first (the label tells the reference level "1" from the
# coefficient "g1" of another level); a row absent from some data sets, or a reference that
# changes, stops the table. `mice::pool()` averages the coefficients that
# are left, or those read against another reference, without a word.
.mi_match_rows <- function(frames) {
  coefs <- lapply(frames, function(f) f$coefs)
  id <- function(co) {
    paste(
      co$estimate_type,
      co$parent_var,
      co$term,
      co$label,
      co$outcome_level %||% "",
      sep = "\r"
    )
  }
  ids <- lapply(coefs, id)
  for (row in unique(unlist(ids))) {
    out <- which(!vapply(ids, function(x) row %in% x, NA))
    if (length(out)) {
      from <- which(vapply(ids, function(x) row %in% x, NA))[1L]
      co <- coefs[[from]][match(row, ids[[from]]), ]
      is_level <- co$parent_var != co$term
      .mi_abort_mismatch(
        if (is_level) {
          sprintf(
            "Level \"%s\" of `%s` is absent from %s.",
            co$label,
            co$parent_var,
            .mi_sets(out)
          )
        } else {
          sprintf("`%s` has no estimate in %s.", co$term, .mi_sets(out))
        },
        "The coefficients then do not compare the same groups in every data set, and they cannot be pooled.",
        "Impute or recode the variable so that every level is present in every data set.",
        NULL
      )
    }
  }
  coefs <- Map(function(co, x) co[match(ids[[1L]], x), ], coefs, ids)
  ref <- do.call(cbind, lapply(coefs, function(co) co$is_ref))
  moved <- which(rowSums(ref != ref[, 1L]) > 0)
  if (length(moved)) {
    .mi_abort_mismatch(
      sprintf(
        "The reference level of `%s` is not the same in every imputed data set.",
        coefs[[1L]]$parent_var[moved[1L]]
      ),
      "Its coefficients then compare other groups from one data set to another, and they cannot be pooled.",
      "Give the factor the same levels, in the same order, in every data set.",
      NULL
    )
  }
  .mi_check_estimated(coefs)
  coefs
}

# A coefficient a fit could not estimate (an aliased column) in some data
# sets only; `coefs`, the matched rows of each.
.mi_check_estimated <- function(coefs) {
  est <- vapply(coefs, function(co) co$estimate, numeric(nrow(coefs[[1L]])))
  gone <- is.na(matrix(est, ncol = length(coefs)))
  part <- which(
    coefs[[1L]]$estimate_type == "B" &
      rowSums(gone) > 0 &
      rowSums(gone) < length(coefs)
  )
  if (length(part)) {
    .mi_abort_mismatch(
      sprintf(
        "`%s` cannot be estimated in %s.",
        coefs[[1L]]$term[part[1L]],
        .mi_sets(which(gone[part[1L], ]))
      ),
      "The other coefficients then belong to different models, and they cannot be pooled.",
      "Look at the fit of that data set: a column of its design is a combination of others.",
      NULL
    )
  }
}

# ---- Rubin's rules ---------------------------------------------------------

# Missing information so small that it is rounding: the data sets agree, and
# the pooled test is that of the complete data.
.MI_NO_LOSS <- 1e-12

# The degrees of freedom of Barnard and Rubin (1999) for `m` data sets,
# `lambda` the share of the variance due to the missing data and `df_com`
# the complete-data df; those of Rubin (1987) when `df_com` is infinite.
.mi_df <- function(m, lambda, df_com) {
  old <- (m - 1) / lambda^2
  obs <- (df_com + 1) / (df_com + 3) * df_com * (1 - lambda)
  ifelse(
    lambda < .MI_NO_LOSS,
    df_com,
    ifelse(is.finite(df_com), old * obs / (old + obs), old)
  )
}

# What Rubin's rules say of a pooled row, the columns of tidy().
.MI_ROW_STATS <- c("riv", "lambda", "fmi")

# The rows `rows` (one data frame per data set, the same rows in each)
# pooled: the mean of the estimates, the total variance, its df, and the
# test and interval recomputed from them. A row without an estimate or a
# standard error in some data set stays empty, but for an effect of 0 in
# every one: a level the formula does not tell from the reference, as in
# `I(g == "b")`, has no standard error. An estimate without a standard
# error in any of them (an `lm()` without residual df) stays alone in its
# row, as in the ordinary table. A test on z has infinite
# complete-data df; when they differ between the data sets (Satterthwaite),
# their mean is taken, as Pustejovsky does with clubSandwich.
.mi_pool_rows <- function(rows, ci_level) {
  out <- rows[[1L]]
  m <- length(rows)
  get <- function(col) {
    matrix(
      vapply(rows, function(r) as.numeric(r[[col]]), numeric(nrow(out))),
      ncol = m
    )
  }
  q <- get("estimate")
  se <- get("std_error")
  within <- rowMeans(se^2)
  between <- apply(q, 1L, stats::var)
  total <- within + (1 + 1 / m) * between
  lambda <- (1 + 1 / m) * between / total
  df_com <- rowMeans(get("df"))
  df_com[!out$test_type %in% "t"] <- Inf
  # A logical for a model without coefficients, `y ~ 1`.
  df <- as.numeric(.mi_df(m, lambda, df_com))
  # Without an estimate or a standard error there is no test.
  off <- !is.finite(total) | !is.finite(rowMeans(q)) | total <= 0
  est <- rowMeans(q)
  out$estimate <- est
  out$std_error <- sqrt(total)
  out$statistic <- est / out$std_error
  out$df <- df
  out$p_value <- 2 * stats::pt(-abs(out$statistic), df)
  crit <- stats::qt((1 + ci_level) / 2, df)
  out$ci_lower <- est - crit * out$std_error
  out$ci_upper <- est + crit * out$std_error
  out$test_type <- ifelse(is.finite(df), "t", "z")
  out$df_com <- df_com
  # The relative increase in variance, the share of the variance and the
  # fraction of information due to the missing data, the last by Barnard and
  # Rubin (1999): it is 0 when the data sets agree.
  out$riv <- (1 + 1 / m) * between / within
  out$lambda <- lambda
  shrink <- function(u) ifelse(is.finite(u), (u + 1) / (u + 3), 1)
  out$fmi <- 1 - shrink(df) / shrink(df_com) * (1 - lambda)
  cols <- c(
    "estimate",
    "std_error",
    "statistic",
    "df",
    "p_value",
    "ci_lower",
    "ci_upper",
    "test_type",
    "df_com",
    .MI_ROW_STATS
  )
  out[off, cols] <- NA
  out$estimate[off & rowSums(abs(q)) %in% 0] <- 0
  alone <- off & rowSums(!is.na(se)) == 0
  out$estimate[alone] <- est[alone]
  out
}

# ---- The test of a term (D1) -----------------------------------------------

# The denominator df of D1 for a hypothesis of `k` coefficients over `m`
# data sets, `r` the average relative increase in variance and `df_com` the
# complete-data df. NA when no rule holds.
.mi_d1_df <- function(k, m, r, df_com) {
  t <- k * (m - 1)
  lambda <- r / (1 + r)
  if (k == 1L || lambda < .MI_NO_LOSS) {
    return(.mi_df(m, lambda, df_com))
  }
  if (is.infinite(df_com)) {
    return(
      if (t > 4) {
        # Li, Raghunathan and Rubin (1991), eq. 1.8.
        4 + (t - 4) * (1 + (1 - 2 / t) / r)^2
      } else {
        # Their eq. 1.9, eq. 3.1.13 of Rubin (1987).
        (m - 1) * (k + 1) / 2 * (1 + 1 / r)^2
      }
    )
  }
  if (t <= 4) {
    # The rule of the Stata manual (mi estimate): the df of Barnard and
    # Rubin at the average r, times (k + 1) / 2. The cap at the
    # complete-data df is ours.
    return(min((k + 1) / 2 * .mi_df(m, lambda, df_com), df_com))
  }
  # Reiter (2007), eqs. 1 and 2. The approximation matches the second
  # moment of an F, whose denominator df must be above 4: with few
  # complete-data df `c2` is not positive and the formula gives nonsense.
  a <- r * t / (t - 2)
  nu <- (df_com + 1) / (df_com + 3) * df_com
  c0 <- 1 / (t - 4)
  c1 <- nu - 2 * (1 + a)
  c2 <- nu - 4 * (1 + a)
  if (c2 <= 0) {
    return(NA_real_)
  }
  z <- 1 /
    c2 +
    c0 * (a^2 * c1 / ((1 + a)^2 * c2)) +
    c0 * (8 * a^2 * c1 / ((1 + a) * c2^2) + 4 * a^2 / ((1 + a) * c2)) +
    c0 * (4 * a^2 / (c2 * c1) + 16 * a^2 * c1 / c2^3) +
    c0 * (8 * a^2 / c2^2)
  4 + 1 / z
}

# The coefficients and their variance in one fit, by name, under the `vcov`
# of the table.
.mi_moments <- function(fit, vcov, cluster) {
  b <- nested_wald_coefs(fit)
  V <- if (.is_model_vcov(vcov)) {
    .fit_vcov(fit)
  } else {
    compute_model_vcov(fit, type = vcov, cluster = cluster)
  }
  b <- b[!is.na(b)]
  if (inherits(fit, "clm")) {
    # Two parts of a clm can give one name to their coefficients.
    dimnames(V) <- list(names(b), names(b))
  }
  list(b = b, V = as.matrix(V)[names(b), names(b), drop = FALSE])
}

# The hypothesis `L` on the coefficients `nm`: 0 for those it leaves out, and
# without the intercept of a design whose model has none.
.mi_widen <- function(L, nm) {
  if (is.null(L)) {
    return(NULL)
  }
  out <- matrix(0, nrow(L), length(nm), dimnames = list(NULL, nm))
  on <- intersect(colnames(L), nm)
  out[, on] <- L[, on]
  out
}

# The hypothesis of the term `k` of `fit`, on its coefficients: that of
# the ordinary table (`partial_type`) for the variance `V`; NULL when `V`
# is singular on the coefficients it takes.
.mi_hypothesis <- function(fit, b, V, k) {
  type <- .partial_type_in_force()
  if (!inherits(fit, "merMod")) {
    label <- attr(stats::terms(fit), "term.labels")[k]
    return(.mi_widen(.term_wald_test(fit, label, V, type)$L, names(b)))
  }
  ref <- .merMod_vcov(fit)
  x <- lme4::getME(fit, "X")
  td <- .type3_terms_data(fit)
  if (identical(type, "III")) {
    s3 <- .type3_coefs(b, V, x, td$terms, td$data)
    w <- .type3_wald(s3$b, s3$V, s3$assign, k, s3$m %*% ref %*% t(s3$m))
    return(if (!is.na(w$stat)) s3$m[s3$assign == k, , drop = FALSE])
  }
  w <- .type2_wald(b, V, td$terms, attr(x, "assign"), k, ref)
  if (!is.na(w$chi2)) w$L
}

# The D1 test of the hypothesis `L` over the moments `mom` of the data
# sets: the Wald statistic at the mean estimates and the mean variance,
# over 1 + r, and its two df.
.mi_d1 <- function(L, mom, df_com) {
  m <- length(mom)
  q <- L %*% do.call(cbind, lapply(mom, `[[`, "b"))
  W <- solve(L %*% (Reduce(`+`, lapply(mom, `[[`, "V")) / m) %*% t(L))
  r <- (1 + 1 / m) * sum(stats::cov(t(q)) * W) / nrow(L)
  est <- rowMeans(q)
  list(
    f = drop(t(est) %*% W %*% est) / (nrow(L) * (1 + r)),
    df = nrow(L),
    w = .mi_d1_df(nrow(L), m, r, df_com)
  )
}

# The D1 test of each term, on the rows of the partial F. `df_com`: the
# complete-data df of the coefficients.
.mi_term_rows <- function(fits, clusters, vcov, df_com, model_id = NULL) {
  fit <- fits[[1L]]
  m <- length(fits)
  mom <- Map(function(f, cl) .mi_moments(f, vcov, cl), fits, clusters)
  b <- Reduce(`+`, lapply(mom, `[[`, "b")) / m
  U <- Reduce(`+`, lapply(mom, `[[`, "V")) / m
  if (inherits(fit, "merMod")) {
    asgn <- attr(lme4::getME(fit, "X"), "assign")
    labels <- attr(.type3_terms_data(fit)$terms, "term.labels")
  } else {
    asgn <- .coef_term_assign(fit, b)
    labels <- attr(stats::terms(fit), "term.labels")
  }
  tests <- list()
  few <- FALSE
  free <- .clm_free_terms(fit)
  for (term in free) {
    .warn_partial_undefined("partial F", term, .clm_free_reason, model_id)
  }
  # NA for the cut-points of a clm, and its other effects.
  for (k in setdiff(unique(asgn), c(0L, NA, match(free, labels)))) {
    test <- tryCatch(
      {
        # The mean of singular matrices is not one: each data set must
        # have the test.
        for (j in seq_len(m)) {
          one <- .mi_hypothesis(fits[[j]], mom[[j]]$b, mom[[j]]$V, k)
          stopifnot(!is.null(one))
        }
        L <- .mi_hypothesis(fit, b, U, k)
        .mi_d1(L, mom, df_com)
      },
      error = function(e) NULL
    )
    if (is.null(test)) {
      # A cluster-robust matrix of fewer clusters than coefficients.
      .warn_partial_undefined(
        "partial F",
        labels[k],
        .wald_singular_reason,
        model_id
      )
    } else if (is.na(test$w)) {
      few <- TRUE
    } else {
      tests[[as.character(k)]] <- list(
        chi2 = test$f,
        df = test$df,
        p_value = stats::pf(test$f, test$df, test$w, lower.tail = FALSE),
        w = test$w
      )
    }
  }
  meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) list())
  rows <- .partial_chi2_rows(b, asgn, tests, labels, meta)
  if (!is.null(rows)) {
    rows$estimate_type <- "partial_f"
    rows$test_type <- "F"
    w <- vapply(tests, `[[`, 1, "w")
    rows$df_residual <- unname(w[as.character(match(rows$model_term, labels))])
  }
  list(rows = rows, few = few)
}

# ---- The change test of a nested pair --------------------------------------

# What makes two fits the same model but for their coefficients: the class,
# the family and the link, the thresholds of a clm, the random part, the
# strata, the offsets.
.mi_model_key <- function(fit) {
  fam <- tryCatch(stats::family(fit), error = function(e) NULL)
  tl <- attr(stats::terms(fit), "term.labels")
  mf <- stats::model.frame(fit)
  list(
    kind = c(
      sub("ModLmerTest$", "Mod", class(fit)[1L]),
      sub("[(].*", "", fam$family %||% ""),
      fam$link %||% "",
      # The link of a polr or a clm, the ties of a coxph.
      if (!isS4(fit)) fit$method %||% fit$link
    ),
    thresholds = if (inherits(fit, "clm")) fit$threshold,
    random = .mi_random_part(fit),
    strata = grep("^(survival::)?strata\\(", tl, value = TRUE),
    offset = grep("^\\(?offset\\(?", names(mf), value = TRUE)
  )
}

# Why the pooled models `prev` and `curr` (their fits, one per data set)
# have no change statistic, a sentence and its `hint`; NULL when the second
# holds the first. The data are compared one data set at a time.
.mi_pair_reason <- function(prev, curr) {
  if (is.null(prev) || is.null(curr)) {
    return(
      "One of the two models is fitted on imputed data, and not the other."
    )
  }
  if (length(prev) != length(curr)) {
    return(sprintf(
      "The two models are fitted on %d and %d imputed data sets.",
      length(prev),
      length(curr)
    ))
  }
  a <- .mi_model_key(prev[[1L]])
  b <- .mi_model_key(curr[[1L]])
  parts <- c(
    kind = "class, family or link",
    thresholds = "threshold structure",
    random = "random effects",
    strata = "strata",
    offset = "offset"
  )
  for (p in names(parts)) {
    if (!identical(a[[p]], b[[p]])) {
      return(structure(
        sprintf("The two models differ by their %s.", parts[[p]]),
        hint = "The change test of models fitted on imputed data is the pooled Wald test of the coefficients the second model adds."
      ))
    }
  }
  for (k in seq_along(prev)) {
    why <- nested_data_mismatch(prev[[k]], curr[[k]])
    if (!is.null(why)) {
      return(structure(
        why,
        hint = "Fit both models with `with()` on the same imputed data."
      ))
    }
  }
  lost <- setdiff(.mi_coef_names(prev[[1L]]), .mi_coef_names(curr[[1L]]))
  lost <- setdiff(lost, names(.clm_freed(lost, curr[[1L]])))
  if (length(lost)) {
    return(structure(
      sprintf(
        "The second model lacks the coefficient(s) %s of the first.",
        .fmt_and(paste0("`", lost, "`"))
      ),
      hint = "Code the predictors the same way in both models."
    ))
  }
  NULL
}

# The names of the coefficients of a fit, without those a clm leaves
# undetermined: an effect given in its formula and in `nominal` too.
.mi_coef_names <- function(fit) {
  b <- nested_wald_coefs(fit)
  names(if (inherits(fit, "clm")) b[!is.na(b)] else b)
}

# The D1 test of the coefficients the model `curr` adds to `prev`, or the
# reason why there is none. The complete-data df are those of the
# coefficients in `frame`, the pooled frame of `curr`; the residual df for
# an lm under its classical variance, whose change test is the partial F
# (van Ginkel 2019, p. 6).
.mi_change_test <- function(prev, curr, frame, vcov, cluster, classical_lm) {
  mom <- lapply(curr, function(f) {
    .mi_moments(f, vcov, resolve_cluster(cluster, f))
  })
  b <- names(mom[[1L]]$b)
  was <- .mi_coef_names(prev[[1L]])
  freed <- .clm_freed(setdiff(was, b), curr[[1L]])
  added <- setdiff(b, c(was, unlist(lapply(freed, colnames))))
  L <- rbind(
    diag(length(b))[match(added, b), , drop = FALSE],
    do.call(rbind, lapply(freed, .mi_widen, b))
  )
  if (classical_lm) {
    df_com <- mean(vapply(curr, stats::df.residual, 1))
  } else {
    rows <- frame$coefs[frame$coefs$estimate_type == "B", ]
    if (nrow(L) == 1L && all(added %in% rows$term)) {
      rows <- rows[rows$term == added, ]
    }
    df_com <- c(rows$df_com, frame$info$extras$thresholds$df_com)
    df_com <- tryCatch(.mi_one_df_com(df_com), error = function(e) NULL)
    if (is.null(df_com)) {
      return(structure(
        "The pooled Wald test needs one number of complete-data df, and the tests of the added coefficients have one each.",
        hint = "Set it with `df`: a number, or a rule such as `df = \"clusters\"` or `df = \"residual\"`."
      ))
    }
  }
  # Each data set must have the test: the mean of singular matrices is not
  # one.
  full <- vapply(
    mom,
    function(x) {
      V <- L %*% x$V %*% t(L)
      all(is.finite(V)) && qr(V)$rank == nrow(L)
    },
    NA
  )
  if (!all(full)) {
    return(structure(
      "The variance of the added coefficients is singular, so the pooled Wald test cannot be computed.",
      hint = "Use another `vcov`, or add fewer coefficients from one model to the next."
    ))
  }
  test <- .mi_d1(L, mom, df_com)
  if (is.na(test$w)) {
    return("The complete-data df are too few for the pooled Wald test.")
  }
  test
}

# The row of change statistics of a pair with a pooled model: the D1 test,
# in the row of the partial F for an lm, in those of the Wald test for the
# other classes and under a robust variance (a chi-square when nothing is
# missing and the coefficients are tested on z). The differences of
# R-squared are those of the pooled ones. `prev` and `curr` are lists of
# `fits` and of the `cluster` of the call, NULL for an ordinary model.
.mi_change_row <- function(prev, curr, frame, vcov, k) {
  row <- nested_empty_pair_row(k)
  reason <- .mi_pair_reason(prev$fits, curr$fits)
  if (!is.null(reason)) {
    warn_nested_pair_skipped(NULL, k, reason = reason)
    return(row)
  }
  is_lm <- identical(class(curr$fits[[1L]])[1L], "lm")
  if (is_lm) {
    r2 <- .mi_r2(curr$fits)
    was <- .mi_r2(prev$fits)
    row$r2_change <- r2$r2 - was$r2
    row$adj_r2_change <- r2$adj - was$adj
    row$f2_change <- scalar_or_na((r2$r2 - was$r2) / (1 - r2$r2))
  }
  is_lm <- is_lm && .is_model_vcov(vcov)
  test <- .mi_change_test(
    prev$fits,
    curr$fits,
    frame,
    vcov,
    curr$cluster,
    is_lm
  )
  if (is.character(test)) {
    spicy_warn(
      c(
        sprintf(
          "`nested = TRUE` has no change test of Model %d against Model %d; its statistic and p are left empty.",
          k + 1L,
          k
        ),
        "x" = as.character(test),
        "i" = attr(test, "hint")
      ),
      class = "spicy_undefined_stat",
      spicy_pair = c(test, attr(test, "hint"))
    )
    return(row)
  }
  row$p_change <- stats::pf(test$f, test$df, test$w, lower.tail = FALSE)
  if (is_lm) {
    row[c("f_change", "change_df1", "change_df2")] <- test
  } else if (is.finite(test$w)) {
    row[c("wald_f_change", "wald_df1", "wald_df2")] <- test
  } else {
    row[c("wald_chi2_change", "wald_df1", "wald_df2")] <- test
    row$wald_chi2_change <- test$f * test$df
  }
  row
}

# The complete-data df of the test of a term: those of the coefficients,
# when they share one number.
.mi_one_df_com <- function(df_com) {
  df_com <- df_com[!is.na(df_com)]
  if (length(df_com) && diff(range(1 / df_com)) > 1e-8) {
    spicy_abort(
      c(
        "`\"partial_f\"` needs one number of complete-data df, and the tests of this model have one per coefficient.",
        "i" = "Set it with `df`: a number, or a rule such as `df = \"clusters\"` or `df = \"residual\"`."
      ),
      class = "spicy_unsupported"
    )
  }
  df_com[1L]
}

# ---- The pooled frame ------------------------------------------------------

# The columns of the rows a pooled frame keeps: the key and the display of a
# row, then what is pooled. A count by row (`n_events`) is that of one data
# set, and is left out.
.MI_COEF_COLS <- c(
  "term",
  "parent_var",
  "label",
  "factor_level_pos",
  "is_ref",
  "estimate_type",
  "estimate",
  "std_error",
  "df",
  "df_com",
  "statistic",
  "p_value",
  "ci_lower",
  "ci_upper",
  "test_type",
  "outcome_level",
  "is_intercept",
  .MI_ROW_STATS
)

# The entries of `info$extras` that describe the model, not its data.
.MI_EXTRAS <- c(
  "title_prefix",
  "exp_header",
  "exp_key",
  "exp_rate_ratio",
  "response_levels",
  "reference_outcome",
  "rank_kept",
  "cluster_name",
  "no_coefficients",
  "standardized_used",
  "standardized_outcome",
  "structured_thresholds",
  "threshold_gloss"
)

# The estimates Rubin's rules combine.
.MI_ESTIMATES <- c("B", "beta", "ame", "rmst", "risk_diff")

# The frame of a model of table_regression(): that of the fit, or the pooled
# frame of `mi`, its fits on imputed data, whose clusters are read in each.
.reg_model_frame <- function(fit, mi, cluster, mi_cluster, ...) {
  if (is.null(mi)) {
    return(as_regression_frame_validated(fit, cluster = cluster, ...))
  }
  .mi_frame(mi, cluster = mi_cluster, ...)
}

.mi_frame <- function(
  fits,
  cluster,
  ...,
  exponentiate,
  show_columns,
  show_fit_stats,
  show_re,
  ci_level
) {
  m <- length(fits)
  clusters <- lapply(fits, function(f) resolve_cluster(cluster, f))
  # The survival estimands are bootstrapped in each data set, on the same
  # draws: data sets that agree then give the ordinary table.
  rng <- if (any(grepl("^(rmst|risk_diff)", show_columns))) {
    .p_family_rng_save()
  }
  frames <- .mi_each(m, function(k) {
    if (!is.null(rng)) {
      .p_family_rng_restore(rng)
    }
    as_regression_frame_validated(
      fits[[k]],
      cluster = clusters[[k]],
      ...,
      # The pooled rows are exponentiated by table_regression().
      exponentiate = FALSE,
      show_columns = setdiff(show_columns, .PARTIAL_ES_TOKENS),
      show_fit_stats = intersect(show_fit_stats, .MI_FIT_STATS),
      # The standard errors of the random part, which are not pooled, are
      # not computed.
      show_re = FALSE,
      ci_level = ci_level
    )
  })
  .mi_check_same_model(frames)
  coefs <- .mi_pool_rows(.mi_match_rows(frames), ci_level)
  coefs <- coefs[coefs$estimate_type %in% .MI_ESTIMATES, , drop = FALSE]
  coefs <- coefs[intersect(.MI_COEF_COLS, names(coefs))]
  rownames(coefs) <- NULL
  info <- .mi_info(frames, fits, coefs, ci_level)
  if (
    .wants_term_test(show_columns, "partial_f") &&
      isTRUE(info$supports$partial_effect_size)
  ) {
    df_com <- .mi_one_df_com(coefs$df_com[coefs$estimate_type == "B"])
    test <- .mi_term_rows(
      fits,
      clusters,
      list(...)$vcov,
      df_com,
      list(...)$model_id
    )
    if (!is.null(test$rows)) {
      coefs$df_residual <- NA_real_
      coefs <- .bind_partial_rows(coefs, test$rows)
    }
    info$extras$partial_f_test <- "d1"
    info$extras$mi$d1_few <- test$few
  }
  new_regression_frame(coefs, info, fits[[1L]])
}

# `build(k)` for each data set, its warnings held: one per distinct message,
# with the number of data sets that raised it when it is not all of them. A
# convergence problem is one warning, whatever the numbers it quotes.
.mi_each <- function(m, build) {
  held <- list()
  out <- lapply(seq_len(m), function(k) {
    withCallingHandlers(
      build(k),
      warning = function(w) {
        key <- if (inherits(w, "spicy_nonconvergence")) {
          "nonconvergence"
        } else {
          paste0("w", w$spicy_once %||% w$spicy_key %||% conditionMessage(w))
        }
        held[[key]]$cnd <<- held[[key]]$cnd %||% w
        held[[key]]$k <<- unique(c(held[[key]]$k, k))
        invokeRestart("muffleWarning")
      },
      # The advice to refit an lmer with lmerTest says that the table uses
      # the normal distribution, which a pooled table does not.
      spicy_lmertest_info = function(c) invokeRestart("muffleMessage")
    )
  })
  for (h in held) {
    cnd <- h$cnd
    if (length(h$k) < m) {
      cnd$message <- paste0(
        cnd$message,
        "\n",
        rlang::format_error_bullets(c(
          "i" = sprintf("In %d of %d imputed data sets.", length(h$k), m)
        ))
      )
    }
    warning(cnd)
  }
  out
}

# The fits of one object are one model, by their family and link too. The
# family of a negative-binomial fit writes its theta, estimated in each.
.mi_check_same_model <- function(frames) {
  key <- vapply(
    frames,
    function(f) {
      i <- f$info
      paste(sub("[(].*", "", i$family$family), i$family$link)
    },
    character(1)
  )
  if (length(unique(key)) > 1L) {
    .mi_abort_not_one("family or link", NULL)
  }
}

# The value the data sets share, NA when they do not share one.
.mi_shared <- function(x) {
  x <- as.numeric(unlist(x))
  if (length(x) && !anyNA(x) && diff(range(x)) < 1e-8) x[[1L]] else NA_real_
}

.mi_info <- function(frames, fits, coefs, ci_level) {
  first <- frames[[1L]]$info
  m <- length(frames)
  r2 <- .mi_r2(fits)
  pick <- function(f) lapply(frames, f)
  n <- vapply(frames, function(f) as.numeric(f$info$fit_stats$nobs), 1)
  if (diff(range(n)) > 0) {
    spicy_warn(
      c(
        sprintf(
          "The models were not fitted on the same number of observations in every imputed data set: %s to %s.",
          min(n),
          max(n)
        ),
        "i" = "A variable of the model still has missing values, or the rows were selected on an imputed variable. The table shows the smallest number."
      ),
      class = "spicy_caveat"
    )
  }
  fam <- first$family
  if (grepl("^Negative Binomial", fam$family)) {
    fam$family <- "Negative Binomial"
  }
  groups <- unique(pick(function(f) f$info$n_groups))
  extras <- first$extras[intersect(.MI_EXTRAS, names(first$extras))]
  extras$survival_estimands <- .mi_estimands(
    pick(function(f) f$info$extras$survival_estimands)
  )
  thr <- pick(function(f) f$info$extras$thresholds)
  if (NROW(thr[[1L]]) > 0L) {
    extras$thresholds <- .mi_pool_rows(thr, ci_level)
  }
  scl <- pick(function(f) f$info$extras$scale_effects)
  if (NROW(scl[[1L]]) > 0L) {
    .mi_check_estimated(scl)
    extras$scale_effects <- .mi_pool_rows(scl, ci_level)
  }
  lnk <- pick(function(f) f$info$extras$link_parameter)
  if (!is.null(lnk[[1L]])) {
    extras$link_parameter <- .mi_pool_rows(lnk, ci_level)
  }
  # A coefficient no data set can estimate: the note of the ordinary table.
  # A mixed model says it of its rows (build_singular_footer_block...()).
  mixed <- inherits(fits[[1L]], "merMod")
  aliased <- !mixed &
    coefs$estimate_type == "B" &
    !coefs$is_ref &
    is.na(coefs$estimate)
  if (any(aliased)) {
    extras$has_singular <- TRUE
    extras$singular_terms <- coefs$term[aliased]
  }
  singular <- if (mixed) {
    sum(vapply(frames, function(f) isTRUE(f$info$extras$has_singular), NA))
  } else {
    0L
  }
  if (singular > 0L) {
    spicy_warn(
      c(
        sprintf("Singular fit in %d of %d imputed data sets.", singular, m),
        "i" = "The random-effect structure is estimated at or near the boundary there: a variance of 0, or a correlation at its limit. Consider simplifying it."
      ),
      class = "spicy_caveat"
    )
  }
  random <- .mi_random_effects(frames, fits)
  if (nrow(random$variance_components) > 0L) {
    extras$re_se_unavailable <- "imputed"
  }
  df_com <- c(coefs$df_com, extras$thresholds$df_com)
  extras$mi <- list(
    m = m,
    n = n,
    # Rows left out for a missing value: said when it is one number.
    n_missing = .mi_shared(lapply(fits, .n_rows_missing)),
    finite_df = any(is.finite(df_com)),
    singular = singular,
    r2 = is.finite(r2$r2),
    # The R-squared left empty, with the reason of each.
    no_r2 = r2$blank,
    nonconvergence = sum(vapply(
      frames,
      function(f) !is.null(f$info$extras$convergence_note),
      NA
    ))
  )
  supports <- first$supports
  # No term test for a multinomial model, pooled or not.
  supports$partial_effect_size <- !inherits(
    fits[[1L]],
    c("multinom", "mblogit")
  )
  list(
    class = first$class,
    family = fam,
    dv = first$dv,
    dv_label = first$dv_label,
    n_obs = min(n),
    n_groups = if (length(groups) == 1L) groups[[1L]],
    weights_kind = first$weights_kind,
    random_effects = random,
    fit_stats = .mi_fit_stats(frames, n, r2),
    vcov_kind = first$vcov_kind,
    vcov_label = first$vcov_label,
    ci_level = ci_level,
    ci_method = "wald",
    supports = supports,
    extras = extras
  )
}

# What the note says of the survival estimands, `es` in each data set: the
# horizons, which must be the same everywhere, and the smallest number of
# valid replicates. NULL when the table has none.
.mi_estimands <- function(es) {
  out <- es[[1L]]
  if (is.null(out)) {
    return(NULL)
  }
  tau <- unlist(lapply(es, `[[`, "tau"))
  if (length(tau) && diff(range(tau)) > 0) {
    spicy_abort(
      c(
        sprintf(
          "`tau = \"minmax\"` gives another horizon from one imputed data set to another: %s to %s.",
          .estimand_horizon_str(min(tau)),
          .estimand_horizon_str(max(tau))
        ),
        "i" = "The horizon defines the estimand, and estimands over different horizons cannot be pooled.",
        "i" = sprintf(
          "Set `tau` to a number of at most %s.",
          .estimand_horizon_str(min(tau))
        )
      ),
      class = "spicy_unsupported"
    )
  }
  out$boot_valid <- min(vapply(es, function(x) x$boot_valid, 1L))
  out
}

# The pooled R-squared of an lm, standardization before pooling (van Ginkel
# 2020, p. 192): the sum over the columns of the design of the mean
# correlation with the outcome times the mean standardized coefficient. In
# one data set that sum is the R-squared of any least-squares fit. The
# article has continuous predictors; its use on dummies, products and
# spline columns, on weighted moments and, without an intercept, on moments
# about 0 is ours, and rests on that identity. A model with an offset is
# outside it. The adjusted one puts the pooled R-squared in the formula of
# summary.lm() (van Ginkel & Karch 2024, eq. 16, p. 678), which needs one n
# and one residual df. `blank`: the statistics left empty, with the string
# that gives the reason.
.mi_r2 <- function(fits) {
  out <- list(r2 = NA_real_, adj = NA_real_, blank = NULL)
  if (!identical(class(fits[[1L]])[1L], "lm")) {
    return(out)
  }
  if (!is.null(stats::model.offset(stats::model.frame(fits[[1L]])))) {
    out$blank <- c(r2 = "note_mi_no_r2", adj_r2 = "note_mi_no_r2")
    return(out)
  }
  const <- attr(stats::terms(fits[[1L]]), "intercept")
  parts <- lapply(fits, function(f) {
    b <- stats::coef(f)
    b <- b[!is.na(b) & !(const & names(b) == "(Intercept)")]
    w <- stats::weights(f) %||% rep(1, length(stats::residuals(f)))
    y <- as.numeric(stats::model.response(stats::model.frame(f)))
    v <- cbind(y, stats::model.matrix(f)[, names(b), drop = FALSE])
    if (const) {
      v <- sweep(v, 2L, colSums(w * v) / sum(w))
    }
    ss <- colSums(w * v^2)
    r <- colSums(w * v * v[, 1L]) / sqrt(ss * ss[1L])
    list(r = r[-1L], beta = b * sqrt(ss[-1L] / ss[1L]))
  })
  mean_of <- function(k) Reduce(`+`, lapply(parts, `[[`, k)) / length(fits)
  out$r2 <- scalar_or_na(sum(mean_of("r") * mean_of("beta")))
  # Over the rows that weigh something, as summary.lm() counts them.
  df <- vapply(fits, function(f) c(f$rank, f$df.residual), numeric(2))
  if (any(df != df[, 1L])) {
    out$blank <- c(adj_r2 = "note_mi_no_adj_r2")
  } else {
    rdf <- df[2L, 1L]
    out$adj <- scalar_or_na(1 - (1 - out$r2) * (sum(df[, 1L]) - const) / rdf)
  }
  out
}

# The fit statistics of a pooled model: the counts, blank when they differ
# from one data set to another (n: the smallest), and the R-squared pair.
.mi_fit_stats <- function(frames, n, r2) {
  stat <- function(nm) lapply(frames, function(f) f$info$fit_stats[[nm]])
  list(
    nobs = min(n),
    weighted_nobs = .mi_shared(stat("weighted_nobs")),
    n_events = .mi_shared(stat("n_events")),
    r_squared = r2$r2,
    adj_r_squared = r2$adj
  )
}

# The random part of a pooled model: the mean of the variances, and the
# correlations of the mean covariances. The correlation of a structured
# block, one parameter for several pairs of effects, is its mean. No rule
# gives their standard errors, left empty as for a singular fit. The ICC is
# that of the mean variances, for a model that has one.
.mi_random_effects <- function(frames, fits) {
  re <- lapply(frames, function(f) f$info$random_effects)
  vcs <- lapply(re, `[[`, "variance_components")
  vc <- vcs[[1L]]
  if (nrow(vc) == 0L) {
    return(empty_random_effects())
  }
  vcs <- lapply(vcs, function(v) v[match(.re_row_key(vc), .re_row_key(v)), ])
  mean_of <- function(f) {
    rowMeans(matrix(vapply(vcs, f, numeric(nrow(vc))), ncol = length(vcs)))
  }
  vc$variance <- mean_of(function(v) v$variance)
  vc$sd <- sqrt(vc$variance)
  block <- !is.na(vc$param %||% rep(NA, nrow(vc)))
  vc$corr[block] <- mean_of(function(v) v$corr)[block]
  # Each correlation row: the rows of its two terms, whose names it joins.
  for (r in which(vc$is_correlation & !block)) {
    own <- which(vc$group == vc$group[r] & !vc$is_correlation)
    two <- expand.grid(i = own, j = own)
    two <- two[
      match(vc$term[r], paste(vc$term[two$i], vc$term[two$j], sep = ", ")),
    ]
    cov <- vapply(vcs, function(v) v$corr[r] * v$sd[two$i] * v$sd[two$j], 1)
    vc$corr[r] <- mean(cov) / (vc$sd[two$i] * vc$sd[two$j])
  }
  vc[intersect(c("std_error", "ci_lower", "ci_upper"), names(vc))] <- NA_real_
  # The residual term of the ICC of each fit (`.merMod_icc()`), read from
  # the ICC the fit would have with a random variance of 1.
  resid <- mapply(
    function(v, fit) {
      v$variance[v$group != "Residual"] <- 1
      1 / .merMod_icc(v, fit) - 1
    },
    vcs,
    fits
  )
  icc <- if (anyNA(resid) || is.na(re[[1L]]$icc)) {
    NA_real_
  } else {
    var_r <- vc$variance[vc$group != "Residual"]
    var_r / (var_r + mean(resid))
  }
  list(
    variance_components = vc,
    icc = icc,
    icc_omitted = re[[1L]]$icc_omitted,
    method = re[[1L]]$method,
    null_lrt = NULL,
    structures = re[[1L]]$structures
  )
}

# ---- What a pooled model refuses -------------------------------------------

# The fit statistics a pooled model can show.
.MI_FIT_STATS <- c(
  "nobs",
  "weighted_nobs",
  "n_events",
  "n_groups",
  "icc",
  "r2",
  "adj_r2"
)

# The arguments and the tokens a model fitted on imputed data refuses, once
# for the table. A statistic of the ordinary models beside it is not
# refused: the cell of the pooled model stays empty, as that of a class
# without the statistic. `args` holds the values of the call.
.mi_refuse_args <- function(mi, args, call = rlang::caller_env()) {
  pooled <- mi$pooled
  if (!any(pooled)) {
    # In a panel of a stacked table the column belongs to another model.
    if ("fmi" %in% args$show_columns && !args$panel) {
      spicy_abort(
        c(
          "`\"fmi\"` in `show_columns` needs a model fitted on imputed data.",
          "i" = "The fraction of missing information compares the fits of the imputed data sets: pass what `with()` returns on them."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    return(invisible(NULL))
  }
  no <- function(what, ...) {
    spicy_abort(
      c(
        sprintf(
          "%s is not available for a model fitted on imputed data.",
          what
        ),
        ...
      ),
      class = "spicy_unsupported",
      call = call
    )
  }
  set <- function(arg, value) sprintf("`%s = \"%s\"`", arg, value)
  if (!identical(args$ci_method, "wald")) {
    no(
      set("ci_method", args$ci_method),
      "i" = "Rubin's rules give an interval from the pooled standard error: `ci_method = \"wald\"`."
    )
  }
  if (!identical(args$re_test, "none")) {
    no(
      set("re_test", args$re_test),
      "i" = "The tests of the random effects are not pooled."
    )
  }
  if (!identical(args$re_ci, "wald")) {
    no(
      set("re_ci", args$re_ci),
      "i" = "A pooled variance component has no interval."
    )
  }
  vcov <- if (is.list(args$vcov)) args$vcov[pooled] else list(args$vcov)
  for (v in vcov) {
    # A value that is not a string has the error of validate_vcov_arg().
    if (!is.character(v) || length(v) != 1L) {
      next
    }
    if (identical(v, .KR_VCOV)) {
      no(
        set("vcov", v),
        "i" = "The Kenward-Roger variance is not pooled.",
        "i" = "Use the default `vcov`, or `\"CR2\"` with `cluster`."
      )
    }
    if (v %in% c("bootstrap", "jackknife")) {
      no(
        set("vcov", v),
        "i" = "Resampling within each imputed data set is not offered. The sandwich variances (`\"HC3\"`, `\"CR2\"`, ...) are pooled."
      )
    }
  }
  tokens <- args$show_columns
  if ("n_events" %in% tokens) {
    no(
      "`\"n_events\"` in `show_columns`",
      "i" = "The events of a level differ from one imputed data set to another. The total is a fit statistic: `show_fit_stats = \"n_events\"`."
    )
  }
  if (!all(pooled)) {
    return(invisible(NULL))
  }
  partial <- intersect(
    tokens,
    c(setdiff(.PARTIAL_ES_TOKENS, c("partial_f", "partial_p")), "vif")
  )
  if (length(partial)) {
    no(
      sprintf("`\"%s\"` in `show_columns`", partial[1L]),
      "i" = "Rubin's rules combine an estimate and its variance, which this statistic does not have."
    )
  }
  # The statistics of variance explained of another class have a refusal of
  # their own (validate_class_appropriate_tokens()).
  likelihood <- c("aic_change", "aicc_change", "bic_change", "deviance_change")
  stats <- setdiff(
    if (is.character(args$show_fit_stats)) args$show_fit_stats,
    c(.MI_FIT_STATS, setdiff(.NESTED_CHANGE_TOKENS, likelihood))
  )
  if (length(intersect(stats, .regression_tokens$show_fit_stats))) {
    stats <- intersect(stats, .regression_tokens$show_fit_stats)
    no(
      .token_msg("{Tokens} in `show_fit_stats`", stats),
      "i" = "No accepted rule combines it over the imputed data sets.",
      "i" = if (any(stats %in% likelihood)) {
        "`\"p_change\"` is the p-value of the pooled Wald test of the added coefficients."
      }
    )
  }
  invisible(NULL)
}

# ---- The note --------------------------------------------------------------

# "Estimates pooled over 5 imputed data sets (Rubin's rules).", then what
# the reader must know of the data sets: a number of observations that
# varies, a fit that did not converge.
build_pooled_footer_block_from_frames <- function(frames, show_fit_stats) {
  mi <- lapply(frames, function(f) f$info$extras$mi)
  idx <- which(!vapply(mi, is.null, NA))
  if (length(idx) == 0L) {
    return(NULL)
  }
  .note_lines_by_model(
    frames,
    idx,
    vapply(
      mi[idx],
      .mi_note,
      character(1),
      shown = show_fit_stats
    )
  )
}

# `shown`: the fit statistics of the table.
.mi_note <- function(x, shown) {
  empty <- unique(unname(x$no_r2[names(x$no_r2) %in% shown]))
  paste(
    c(
      spicy_fmt("note_mi_pooled", x$m),
      if (diff(range(x$n)) > 0) {
        spicy_fmt(
          "note_mi_n_varies",
          .fmt_range(min(x$n), max(x$n), count = TRUE)
        )
      },
      if (x$nonconvergence > 0) {
        spicy_fmt("note_mi_nonconvergence", x$nonconvergence, x$m)
      },
      if (x$singular > 0) {
        spicy_fmt("note_mi_singular", x$singular, x$m)
      },
      if (x$r2 && any(setdiff(c("r2", "adj_r2"), names(x$no_r2)) %in% shown)) {
        spicy_str("note_mi_r2")
      },
      vapply(empty, spicy_str, character(1)),
      if (isTRUE(x$d1_few)) spicy_str("note_mi_d1_few")
    ),
    collapse = " "
  )
}
