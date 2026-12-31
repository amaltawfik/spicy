# Opt-in per-term significance tests for random-effect variance components
# (`table_regression(re_test = )`). Fills the statistic / df / p_value columns
# of the "Random effects" rows block, which are NA by default.
#
# Never a Wald z: H0 sigma = 0 sits on the boundary of the parameter space, so
# the estimate/SE ratio is invalid there (Self & Liang 1987). Two engines:
#
#   * "lrt"  -- per-term likelihood-ratio test: refit the model WITHOUT the
#     random term (its variance + its covariances with the other terms of the
#     same bar) and compare log-likelihoods, referring the statistic to the
#     chi-bar-squared mixture 0.5 * chi2_{q-1} + 0.5 * chi2_{q}, where q =
#     1 + (number of dropped covariances) (Self & Liang 1987; Stram & Lee
#     1994). REML fits are compared on the REML likelihood -- valid for nested
#     RANDOM structures with an identical fixed part (Pinheiro & Bates 2000).
#     This is the lmerTest::ranova() reduction scheme with the boundary
#     correction ranova leaves out (its plain chi-square p is conservative).
#     Slopes are tested by removal from their bar; a bar's intercept is tested
#     only when it is the bar's ONLY term (dropping the whole bar), matching
#     ranova. The effects of a diagonal bar are independent: each is tested.
#     Supported: lmer / glmer / glmmTMB / lme.
#
#   * "rlrt" -- exact restricted likelihood-ratio test via RLRsim::exactRLRT()
#     (Crainiceanu & Ruppert 2004; Scheipl, Greven & Kuchenhoff 2008), the
#     finite-sample-exact test. Only defined for a Gaussian lmer or lme fit
#     with a SINGLE variance component; anything richer errors with a
#     pointer to "lrt".
#
# The whole-block significance signal (LR test vs the no-random-effects model,
# chi-bar-squared) stays in the footer regardless of `re_test`.

# Dispatch. Returns a data.frame(group, term, statistic, df, p_value) whose
# (group, term) keys match the variance_components rows, with the `component`
# of a term of another part of a glmmTMB fit, or NULL when nothing is
# testable. Failures of individual refits leave that term untested (NA row)
# with a spicy_fallback warning rather than erroring the whole table.
# `components`: FALSE when the table leaves out the other parts.
.compute_re_term_tests <- function(fit, re_test, components = TRUE) {
  if (identical(re_test, "rlrt")) {
    .re_term_tests_rlrt(fit)
  } else if (inherits(fit, "lme")) {
    .re_term_tests_lrt_lme(fit)
  } else if (inherits(fit, "glmmTMB")) {
    .re_term_tests_lrt_glmmTMB(fit, components)
  } else {
    .re_term_tests_lrt(fit)
  }
}


# The random terms of each part of a glmmTMB fit, and its smooths.
.re_term_tests_lrt_glmmTMB <- function(fit, components = TRUE) {
  if (!is.finite(stats::logLik(fit))) {
    spicy_warn(
      c(
        "Per-term LR tests are not computed: the model has no log-likelihood.",
        "x" = "The Hessian matrix of the fit is not positive definite.",
        "i" = "The test columns of the random terms stay NA."
      ),
      class = "spicy_fallback"
    )
    return(NULL)
  }
  parts <- names(.GLMMTMB_RE_PARS)
  n_terms <- vapply(
    parts,
    function(part) {
      length(.re_terms_by_group(stats::formula(fit, component = part)))
    },
    integer(1)
  )
  shown <- if (components) parts else "cond"
  tests <- lapply(shown, function(part) {
    out <- rbind(
      .re_term_tests_lrt(fit, part, sum(n_terms)),
      .re_term_tests_smooth(fit, part)
    )
    if (part != "cond" && !is.null(out)) {
      out$component <- .glmmTMB_component_label(fit, part)
    }
    out
  })
  Reduce(.rbind_union, Filter(Negate(is.null), tests))
}


# The random terms of a formula, those of a nested group `a / b` apart, each as
# it is written: `(x | g)`, `(x || g)`, `ar1(t + 0 | g)`.
.re_terms_by_group <- function(f) {
  terms <- lapply(.re_terms_of(f), function(term) {
    bar <- term[[2L]]
    bar[[1L]] <- as.name("|")
    lapply(.re_findbars(call("(", bar)), function(one) {
      term[[2L]][[3L]] <- one[[3L]]
      term
    })
  })
  unlist(terms, recursive = FALSE)
}

# Whether the effects of a random term are independent, as those of
# `diag(x | g)` and, in glmmTMB, of `(x || g)`: lme4 writes the last as two
# terms. FALSE for `(x | g)`, NA for a structure whose effects share a
# parameter, `ar1(t + 0 | g)`.
.re_term_independent <- function(term) {
  structure <- deparse1(term[[1L]])
  if (length(term) > 2L || !structure %in% c("(", "us", "diag")) {
    return(NA)
  }
  structure == "diag" || identical(term[[2L]][[1L]], as.name("||"))
}


# The random terms of a lme4 fit, or those of a `part` of a glmmTMB fit.
# `n_terms`: those of the whole model.
.re_term_tests_lrt <- function(fit, part = NULL, n_terms = NULL) {
  # With `component = "cond"`, the formula would hold the `offset =` argument
  # of glmmTMB(), which the call of the refit keeps.
  f <- if (is.null(part) || part == "cond") {
    stats::formula(fit)
  } else {
    stats::formula(fit, component = part)
  }
  terms <- .re_terms_by_group(f)
  n_terms <- n_terms %||% length(terms)
  effects <- .re_effects(fit, part)

  out <- list()
  for (k in seq_along(terms)) {
    independent <- .re_term_independent(terms[[k]])
    if (is.na(independent)) {
      spicy_warn(
        c(
          sprintf(
            "Per-term LR tests are not computed with the covariance structure `%s`.",
            deparse1(terms[[k]])
          ),
          "i" = "The test columns of this term stay NA."
        ),
        class = "spicy_fallback"
      )
      next
    }
    bar <- terms[[k]][[2L]]
    grp <- deparse1(bar[[3L]])
    tt <- stats::terms(stats::reformulate(deparse1(bar[[2L]])))
    slopes <- attr(tt, "term.labels")
    has_int <- attr(tt, "intercept") == 1L
    n_effects <- length(slopes) + as.integer(has_int)

    # ranova reduction scheme: test each slope that no interaction of the bar
    # contains; test the intercept only when it is the bar's only term (the
    # test then drops the whole bar). Without covariances, each has its test,
    # as in the bars lme4 makes of `(x || g)`.
    tests <- if (independent) {
      c(if (has_int) "(Intercept)", slopes)
    } else {
      c(
        stats::drop.scope(tt),
        if (has_int && length(slopes) == 0L) "(Intercept)"
      )
    }
    for (s in tests) {
      # Dropping the model's ONLY bar leaves no random part -- lmer / glmer
      # cannot fit that reduced model. The test is then exactly the
      # whole-block LR vs the fixed-effects-only model, already computed (on
      # the ML scale) by the null-LRT machinery: reuse it. The same holds
      # for the only term of a bar without intercept, `(0 + x | g)`.
      if (n_effects == 1L && n_terms == 1L) {
        own <- .re_dropped_effect(effects, character(0), s, grp)
        nl <- if (!is.null(own)) .compute_null_model_lrt(fit)
        if (!is.null(nl)) {
          out[[length(out) + 1L]] <- data.frame(
            group = grp,
            term = own,
            statistic = nl$chi2,
            df = as.numeric(nl$df),
            p_value = nl$p_chibar2,
            stringsAsFactors = FALSE
          )
        }
        next
      }
      left <- c(
        if (has_int && s != "(Intercept)") "1" else "0",
        setdiff(slopes, s)
      )
      red <- .refit_without_re_term(fit, f, terms, k, left, part)
      if (is.null(red)) {
        .warn_reduced_refit(sprintf("random term `%s` (%s)", s, grp))
        next
      }
      own <- .re_dropped_effect(effects, .re_effects(red, part), s, grp)
      if (!is.null(own)) {
        out[[length(out) + 1L]] <- .re_term_lrt_row(grp, own, fit, red)
      }
    }
  }
  do.call(rbind, out)
}


# A term is left untested: the model without it could not be fitted.
.warn_reduced_refit <- function(term) {
  spicy_warn(
    c(
      sprintf("Per-term LR test: the reduced refit for %s failed.", term),
      "i" = "The row's test columns stay NA."
    ),
    class = "spicy_fallback"
  )
  invisible(NULL)
}


# The random effects of a fit, or those of a `part` of a glmmTMB fit: one
# standard deviation each, under the name of its row, named by its group too.
.re_effects <- function(fit, part = NULL) {
  effects <- if (inherits(fit, "glmmTMB")) {
    terms <- .glmmTMB_effect_names(fit, part)
    terms[setdiff(seq_along(terms), which(.glmmTMB_smooths(fit, part)))]
  } else if (inherits(fit, "clmm")) {
    lapply(fit$ST, rownames)
  } else if (inherits(fit, "lme")) {
    list(names(nlme::ranef(fit)))
  } else {
    lme4::getME(fit, "cnms")
  }
  own <- as.character(unlist(effects))
  group <- rep(names(effects), lengths(effects))
  stats::setNames(own, paste(group, own, sep = "\r"))
}

# The effect that the random term `s` stands for, dropped from the `effects`
# of the fit in the `reduced` ones. NULL, with a warning, when the formula
# without the term is not this model less a standard deviation: a factor of
# three levels or a polynomial has several, and without the intercept of a
# diagonal bar a factor has one more, for its first level.
.re_dropped_effect <- function(effects, reduced, s, grp) {
  own <- effects[!names(effects) %in% names(reduced)]
  new <- reduced[!names(reduced) %in% names(effects)]
  why <- if (length(own) == 0L) {
    "Another random term of the model has the same effects."
  } else if (length(own) > 1L) {
    sprintf(
      paste0(
        "It has %d standard deviations, and a row of the table tests one ",
        "standard deviation."
      ),
      length(own)
    )
  } else if (length(new) > 0L) {
    sprintf(
      paste0(
        "Without it, the formula has a standard deviation for %s too: the two ",
        "models are not nested."
      ),
      paste0("`", new, "`", collapse = ", ")
    )
  } else {
    return(unname(own))
  }
  spicy_warn(
    c(
      sprintf(
        "Per-term LR test: the random term `%s` (%s) is not tested.",
        s,
        grp
      ),
      "x" = why,
      "i" = "Its test columns stay NA."
    ),
    class = "spicy_fallback"
  )
  NULL
}

# The test of a random effect against the model `red` without it. That model
# drops q parameters, a variance and its q - 1 covariances with the other
# effects of the bar: chi-bar-squared mixture 0.5 chi2_{q-1} + 0.5 chi2_{q}.
.re_term_lrt_row <- function(group, term, fit, red) {
  full <- stats::logLik(fit)
  reduced <- stats::logLik(red)
  chi2 <- .lrt_statistic(2 * (as.numeric(full) - as.numeric(reduced)))
  q <- attr(full, "df") - attr(reduced, "df")
  p <- 0.5 *
    stats::pchisq(chi2, df = q, lower.tail = FALSE) +
    if (q > 1) {
      0.5 * stats::pchisq(chi2, df = q - 1, lower.tail = FALSE)
    } else {
      0.5 * as.numeric(chi2 == 0) # chi2_0 point mass at 0
    }
  data.frame(
    group = group,
    term = term,
    statistic = chi2,
    df = as.numeric(q),
    p_value = p,
    stringsAsFactors = FALSE
  )
}


# The test of each smooth of a part of a glmmTMB fit against its unpenalized
# part, the rest of the model kept (.glmmTMB_smooth_lrt()). NULL without a
# smooth.
.re_term_tests_smooth <- function(fit, part) {
  own <- .glmmTMB_smooth_pars(fit, part)
  terms <- .glmmTMB_smooth_names(fit, part)
  rows <- lapply(seq_along(own), function(k) {
    lrt <- tryCatch(
      .glmmTMB_smooth_lrt(fit, own[k]),
      error = function(e) .warn_reduced_refit(sprintf("smooth `%s`", terms[k]))
    )
    if (!is.null(lrt)) {
      data.frame(
        group = terms[k],
        term = "",
        statistic = lrt$chi2,
        df = as.numeric(lrt$df),
        p_value = lrt$p_chibar2,
        stringsAsFactors = FALSE
      )
    }
  })
  do.call(rbind, rows)
}


# Refit `fit` with the effects `left` alone in the `k`th of its random `terms`,
# "0" for none: the whole term goes. The others stay as they are written, with
# their structure. NULL on any failure. `f` is the formula of the model, or
# that of a `part` of a glmmTMB fit.
.refit_without_re_term <- function(fit, f, terms, k, left, part = NULL) {
  if (identical(left, "0")) {
    terms[[k]] <- NULL
  } else {
    terms[[k]][[2L]][[2L]] <- stats::reformulate(left)[[2L]]
  }
  fixed <- .re_nobars(f)[[length(f)]]
  f[[length(f)]] <- Reduce(
    function(a, b) call("+", a, b),
    c(list(fixed), terms)
  )

  # The call is evaluated where the model formula was made, as lme4's
  # update() does: glmmTMB's update() evaluates it from spicy's frame,
  # where data local to the user's function (lapply, purrr::map) is not
  # visible. The formula goes in as it is: update() puts `diag(x | g)` in
  # parentheses, which lme4 does not read back.
  env <- environment(f) %||% parent.frame()
  tryCatch(
    suppressWarnings(suppressMessages({
      cl <- if (length(f) == 3L) {
        own <- stats::getCall(fit)
        own$formula <- f
        if (!is.null(part)) {
          # glmmTMB reads `ziformula = ~ .` in the formula of the call.
          own$ziformula <- stats::formula(fit, component = "zi")
        }
        own
      } else {
        # The zero-inflation or the dispersion of a glmmTMB fit.
        .glmmTMB_call_with_part(fit, part, f, env)
      }
      red <- .merMod_in_data_units(eval(cl, env))
      # glmmTMB gives no log-likelihood to a fit it judges not converged.
      if (is.finite(stats::logLik(red))) red
    })),
    error = function(e) NULL
  )
}


# The call of a glmmTMB fit with the formula `f` in its zero-inflation or its
# dispersion. A part left with nothing keeps its predictor of 0
# (.glmmTMB_null_part()).
.glmmTMB_call_with_part <- function(fit, part, f, env) {
  cl <- fit$call
  args <- if (length(.re_findbars(f)) > 0L) {
    stats::setNames(list(f), paste0(part, "formula"))
  } else {
    held <- as.list(cl)[names(cl) %in% c("map", "start")]
    .glmmTMB_null_part(lapply(held, eval, env), fit, part, f)
  }
  for (arg in names(args)) {
    cl[[arg]] <- args[[arg]]
  }
  cl
}


# nlme::lme sibling of .re_term_tests_lrt(). The random structure lives in
# the `random =` argument (not the formula), so the reduced refits go through
# `update(fit, random = ...)`. Only the simple single-level formula case
# (`~ terms | group`, incl. the `random = ~ terms` shorthand) is handled;
# pdMat / multilevel list structures leave the rows untested with a warning.
.re_term_tests_lrt_lme <- function(fit) {
  # The call is evaluated where the fit was made (the environment its terms
  # keep), on the fit's own data: data local to the user's function (lapply,
  # purrr::map) is not visible from spicy's frame.
  env <- environment(fit$terms) %||% parent.frame()
  rnd <- tryCatch(fit$call$random, error = function(e) NULL)
  rnd <- tryCatch(eval(rnd, envir = env), error = function(e) rnd)
  unsupported <- function() {
    spicy_warn(
      c(
        "Per-term LR tests support only a simple `random = ~ terms | group` lme structure.",
        "i" = "The random-effect rows' test columns stay NA."
      ),
      class = "spicy_fallback"
    )
    NULL
  }
  if (
    !inherits(rnd, "formula") || length(rnd) != 2L || length(fit$groups) > 1L
  ) {
    return(unsupported())
  }
  rhs <- rnd[[2L]]
  if (is.call(rhs) && identical(rhs[[1L]], as.name("|"))) {
    lhs_expr <- rhs[[2L]]
    grp <- deparse1(rhs[[3L]])
  } else {
    # `random = ~ terms` shorthand: the group comes from the fitted object.
    lhs_expr <- rhs
    grp <- names(fit$groups)[1L]
  }
  tt <- tryCatch(
    stats::terms(stats::reformulate(deparse1(lhs_expr))),
    error = function(e) NULL
  )
  if (is.null(tt)) {
    return(unsupported()) # nocov
  }
  slopes <- attr(tt, "term.labels")
  has_int <- attr(tt, "intercept") == 1L
  n_terms_bar <- length(slopes) + as.integer(has_int)
  effects <- .re_effects(fit)

  out <- list()
  tests <- c(
    stats::drop.scope(tt),
    if (has_int && length(slopes) == 0L) "(Intercept)"
  )
  for (s in tests) {
    if (n_terms_bar == 1L) {
      # Dropping the only random term leaves no random part: reuse the
      # whole-block null LRT (against gls/lm).
      own <- .re_dropped_effect(effects, character(0), s, grp)
      nl <- if (!is.null(own)) .compute_null_model_lrt(fit)
      if (!is.null(nl)) {
        out[[length(out) + 1L]] <- data.frame(
          group = grp,
          term = own,
          statistic = nl$chi2,
          df = as.numeric(nl$df),
          p_value = nl$p_chibar2,
          stringsAsFactors = FALSE
        )
      }
      next
    }
    keep <- setdiff(slopes, s)
    new_rnd <- tryCatch(
      stats::as.formula(
        paste0(
          "~",
          paste(c(if (has_int) "1" else "0", keep), collapse = " + "),
          " | ",
          grp
        ),
        env = environment(stats::formula(fit))
      ),
      error = function(e) NULL
    )
    # Re-evaluate the captured call with the reduced random structure.
    # stats::update(fit, random = ...) fails when nlme is not attached (the
    # captured call is unqualified `lme(...)`): requalify to nlme::lme first,
    # exactly like .null_lrt_lme().
    red <- if (is.null(new_rnd)) {
      # Unreachable: new_rnd is assembled by paste0() from the term
      # labels of the fitted random structure, and as.formula() on that
      # deparse-built string cannot fail.
      NULL # nocov
    } else {
      tryCatch(
        {
          call_copy <- fit$call
          call_copy[[1L]] <- quote(nlme::lme)
          call_copy$random <- new_rnd
          # getData() has already applied `subset`.
          dat <- .nlme_get_data(fit)
          if (!is.null(dat)) {
            call_copy$data <- dat
            call_copy$subset <- NULL
          }
          suppressWarnings(suppressMessages(eval(call_copy, envir = env)))
        },
        error = function(e) NULL
      )
    }
    if (is.null(red)) {
      spicy_warn(
        c(
          sprintf(
            "Per-term LR test: the reduced refit for random term `%s` (%s) failed.",
            s,
            grp
          ),
          "i" = "The row's test columns stay NA."
        ),
        class = "spicy_fallback"
      )
      next
    }
    own <- .re_dropped_effect(effects, .re_effects(red), s, grp)
    if (!is.null(own)) {
      out[[length(out) + 1L]] <- .re_term_lrt_row(grp, own, fit, red)
    }
  }
  if (length(out) == 0L) {
    return(NULL)
  }
  do.call(rbind, out)
}


.re_term_tests_rlrt <- function(fit) {
  .spicy_require(
    "RLRsim",
    "`re_test = \"rlrt\"`",
    info = "Or use `re_test = \"lrt\"`."
  )
  # exactRLRT() is exact for ONE variance component in a Gaussian LMM
  # (lmer or lme fits are both accepted by RLRsim).
  is_lmer <- inherits(fit, "lmerMod") && !inherits(fit, "glmerMod")
  is_lme <- inherits(fit, "lme")
  n_var <- if (is_lmer) {
    vc <- lme4::VarCorr(fit)
    sum(vapply(vc, function(m) nrow(as.matrix(m)), integer(1)))
  } else if (is_lme) {
    # One unconstrained reStruct parameter <=> a single variance component.
    length(tryCatch(stats::coef(fit$modelStruct$reStruct), error = function(e) {
      numeric(2)
    }))
  } else {
    NA_integer_
  }
  if (!(is_lmer || is_lme) || !identical(as.integer(n_var), 1L)) {
    spicy_abort(
      c(
        paste0(
          "`re_test = \"rlrt\"` (exact restricted LRT) is only defined for a ",
          "Gaussian `lmer` / `lme` fit with a single variance component."
        ),
        "i" = "Use `re_test = \"lrt\"` (chi-bar-squared LR test) for richer random structures."
      ),
      class = "spicy_unsupported"
    )
  }
  # RLRsim builds the design of an lme fit from `fit$data`, the whole data
  # frame given to lme(), and drops every row with a missing value in ANY
  # of its columns, with a warning. A column the model does not use then
  # takes rows out of the random-effects design and leaves the response
  # whole, so the two disagree. Keep the variables of the model only, on
  # the rows lme() used.
  if (is_lme && is.data.frame(fit$data)) {
    used <- intersect(
      names(fit$data),
      c(
        all.vars(stats::formula(fit)),
        unlist(lapply(stats::formula(fit$modelStruct$reStruct), all.vars)),
        names(fit$groups)
      )
    )
    keep <- stats::complete.cases(fit$data[used])
    fit$data <- fit$data[keep, used, drop = FALSE]
  }
  res <- tryCatch(RLRsim::exactRLRT(fit), error = function(e) NULL)
  if (is.null(res)) {
    return(NULL) # nocov
  }
  if (is_lmer) {
    vc <- lme4::VarCorr(fit)
    grp <- names(vc)[1L]
    term <- rownames(as.matrix(vc[[1L]]))[1L]
  } else {
    grp <- names(fit$groups)[1L]
    vcn <- rownames(nlme::VarCorr(fit))
    term <- setdiff(vcn, "Residual")[1L]
  }
  data.frame(
    group = grp,
    term = term,
    statistic = unname(res$statistic),
    df = NA_real_,
    p_value = unname(res$p.value),
    stringsAsFactors = FALSE
  )
}


# Validate the `re_test` argument: "none" (default), "lrt", or "rlrt".
.validate_re_test <- function(x, call = rlang::caller_env()) {
  choices <- c("none", "lrt", "rlrt")
  if (identical(x, choices)) {
    return("none")
  } # unset default vector
  if (length(x) == 1L && !is.na(x) && x %in% choices) {
    return(x)
  }
  spicy_abort(
    c(
      "`re_test` must be one of \"none\", \"lrt\", or \"rlrt\".",
      "x" = sprintf(
        "You supplied %s.",
        paste(.quote_val(x), collapse = ", ")
      ),
      "i" = paste0(
        "There is deliberately no Wald test: a variance's null hypothesis ",
        "sits on the boundary of the parameter space."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}


# `re_ci`: uncertainty route for the random-effect variance-component
# rows. "wald" = SE from the Hessian of the deviance (observed
# information) + Wald CI; "profile" = lme4's profile-likelihood
# intervals (no SE, asymmetric CI -- lme4's own supported route).
.validate_re_ci <- function(x, models, call = rlang::caller_env()) {
  choices <- c("wald", "profile")
  val <- if (identical(x, choices)) {
    "wald" # unset default vector
  } else if (length(x) == 1L && !is.na(x) && x %in% choices) {
    x
  } else {
    spicy_abort(
      c(
        "`re_ci` must be \"wald\" or \"profile\".",
        "x" = sprintf(
          "You supplied %s.",
          paste(.quote_val(x), collapse = ", ")
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (identical(val, "profile")) {
    # Profile CIs run through lme4's confint machinery: lmer / glmer
    # only. glmmTMB, nlme::lme and ordinal::clmm have their own native
    # CI routes (TMB::sdreport; apVar; the clmm Hessian), which the
    # default already uses.
    bad <- vapply(
      models,
      function(m) {
        inherits(m, c("glmmTMB", "lme", "clmm"))
      },
      logical(1)
    )
    if (any(bad)) {
      spicy_abort(
        c(
          "`re_ci = \"profile\"` is available for lme4 fits (`lmer` / `glmer`) only.",
          "x" = sprintf(
            "Model%s %s %s not fitted with lme4.",
            if (sum(bad) > 1L) "s" else "",
            paste(which(bad), collapse = ", "),
            if (sum(bad) > 1L) "are" else "is"
          ),
          "i" = paste0(
            "glmmTMB, nlme::lme and ordinal::clmm variance-component CIs ",
            "already come from their own engines (TMB's sdreport; nlme's ",
            "apVar; the clmm Hessian) under the default `re_ci = \"wald\"`."
          )
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  val
}
