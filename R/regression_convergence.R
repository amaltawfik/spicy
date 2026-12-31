# ---------------------------------------------------------------------------
# Non-convergence disclosure, for every class whose fitted object keeps a
# verdict of convergence.
#
# A fit that stopped before converging prints in full, and its numbers
# look like any other. When the object says so, the table carries a
# footer note (`note_nonconvergence`) and the build raises one classed
# warning (spicy_nonconvergence, under spicy_caveat). The estimates
# still print: they are what the object holds, and the note says what
# they are worth.
#
# The verdict is READ from the object: no refit, no second run of the
# optimizer. Each branch below names the engine function that writes the
# field and the warning it raises at fit time; each was checked against a
# converged fit and one capped at its iteration limit
# (tests/testthat/test-nonconvergence_note.R). Some optimizers stop off
# the maximum and say that they converged: the distance left is then
# computed from the gradient at the estimates (.off_maximum()).
#
# Classes with no trace in the object, and so no detection:
#   * survreg (and AER's tobit): survreg.fit() warns "Ran out of
#     iterations" from fit$flag, which is not kept; fit$iter equals the
#     cap both for a fit that converged on its last iteration and for one
#     that did not, and the control is not stored.
#   * coxph without (start, stop] data, and rms::cph: coxph.fit() warns
#     from coxfit$flag == 1000, not kept (agreg.fit() keeps it, below).
#   * nlme's lme and gls: lme.formula() warns under returnObject = TRUE
#     but keeps neither optRes nor the iteration count; gls() stops.
#   * rms::lrm: a failed lrm.fit() returns list(fail = TRUE), no fit.
#   * logistf's profile-likelihood limits: the cap they are compared
#     against (plcontrol$maxit) is not stored on the object.
#   * ivreg::ivreg(method = "M" / "MM"): MASS::rlm() warns in either
#     stage, and the fit keeps neither verdict.
#   * The closed-form fits (lm, ols, ivreg, rq, lm_robust, iv_robust).
# ---------------------------------------------------------------------------

# A problem record: the `kind` of the verdict, and the datum it carries.
.conv_problem <- function(kind, value = NULL) {
  list(kind = kind, value = value)
}

# The records for optimizer return codes: `ok` are the codes of a
# converged fit, `iter` those of an iteration limit; any other code is
# reported as itself.
.optim_code_problems <- function(code, ok = 0L, iter = 1L) {
  code <- code[!is.na(code)]
  lapply(unique(code[!code %in% ok]), function(cd) {
    if (cd %in% iter) {
      .conv_problem("iterations")
    } else {
      .conv_problem("code", as.character(cd))
    }
  })
}

# The shared detector: the list of problem records for `fit`, empty for
# a converged fit or a class that keeps no verdict. An object shaped
# otherwise than the one read here (another version of its engine) gives
# no verdict: the disclosure never fails a table that builds without it.
.convergence_problems <- function(fit) {
  problems <- tryCatch(.read_convergence_fields(fit), error = function(e) NULL)
  if (length(problems) == 0L) {
    left <- .off_maximum(fit)
    problems <- if (!is.null(left)) list(.conv_problem("gradient", left))
  }
  # Wherever the search stopped, an information that is not positive definite
  # leaves a betareg without a variance (.betareg_with_hessian()).
  if (inherits(fit, "betareg") && anyNA(fit[["vcov"]])) {
    problems <- c(problems, list(.conv_problem("hessian")))
  }
  unique(problems)
}

# The distance to the maximum, in standard errors, within which a fit reached
# it. At .1, a p-value of .05 is between .039 and .063 at the maximum, and the
# log-likelihood is .005 under it (half the square of the distance). Of 408
# fits of the tests, at the tolerance of their engine, 400 ended within .02 and
# five over .1, all on a predictor around 2000 (a calendar year).
.MAXIMUM_REACHED <- 0.1

# The distance to the maximum of a fit that says it converged and stopped off
# it; NULL for the others. optim() and nnet end a search at a step that gains
# less than 1e-8 of the criterion, and mlogit halves its steps down to such a
# gain. Far from the maximum, a step gains as little when the values of a
# predictor are far from 0 for their spread (a calendar year) or very small.
# For the extended support of betareg (3.2-6) and most distributions of
# flexsurv (2.4.0), optim() differentiates by steps of 1e-3 in the
# coefficients, too long for a predictor of large values, which comes to the
# same. No verdict when the distance cannot be computed on the data of the fit.
.off_maximum <- function(fit) {
  left <- tryCatch(
    .mute_nan_warnings(TRUE, .distance_left(fit)),
    error = function(e) 0
  )
  if (isTRUE(left > .MAXIMUM_REACHED)) left
}

# The distance from the estimates to the maximum, in standard errors. The
# Newton step from the one to the other is V g, g the score at the estimates
# and V their variance: its length is sqrt(g' V g).
.distance_left <- function(fit) {
  g <- .fit_score(fit)
  if (is.null(g)) {
    return(0)
  }
  V <- if (inherits(fit, "betareg")) {
    .betareg_inverse(fit)
  } else if (inherits(fit, c("zeroinfl", "hurdle"))) {
    .pscl_vcov(fit, theta = TRUE)
  } else {
    .fit_vcov(fit)
  }
  sqrt(abs(drop(g %*% V %*% g)))
}

# The field reads, one branch per class.
.read_convergence_fields <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    .glmmTMB_convergence_problems(fit)
  } else if (inherits(fit, "merMod")) {
    # lme4::optwrap() warns "convergence code %d from <optimizer>" and
    # keeps it in @optinfo$conv$opt; lme4::checkConv() warns and keeps
    # its own code in @optinfo$conv$lme4$code: -1, -2 and -5 for the
    # gradient, -3, -4 and -6 for the Hessian (lme4:::checkHess()). A
    # singular fit returns from checkConv() with messages and no code,
    # and positive codes are the "nearly unidentifiable" advisories:
    # neither is a failure to converge.
    cv <- fit@optinfo$conv
    lc <- cv$lme4$code
    c(
      .optim_code_problems(cv$opt, iter = integer(0)),
      if (any(lc %in% c(-1L, -2L, -5L))) list(.conv_problem("gradient")),
      if (any(lc %in% c(-3L, -4L, -6L))) list(.conv_problem("hessian"))
    )
  } else if (inherits(fit, "spicy_vglm")) {
    if (.vglm_out_of_iterations(fit)) list(.conv_problem("iterations"))
  } else if (inherits(fit, "clm")) {
    # ordinal:::conv.check() keeps fit$convergence$code: -1 when the
    # gradient is not zero, -2 for a degenerate Hessian, -3 for
    # thresholds out of order; positive codes are identifiability
    # advisories. clm() warns from it.
    cd <- fit$convergence$code
    c(
      if (any(cd == -1L)) list(.conv_problem("gradient")),
      if (any(cd == -2L)) list(.conv_problem("hessian")),
      if (any(cd < -2L)) list(.conv_problem("flag"))
    )
  } else if (inherits(fit, "clmm")) {
    # ordinal:::clmm.fit.env() keeps the nlminb() result in fit$optRes,
    # whose convergence is 0 or 1.
    if (isTRUE(fit$optRes$convergence != 0)) list(.conv_problem("flag"))
  } else if (inherits(fit, c("polr", "svyolr", "flexsurvreg"))) {
    # optim()'s code, kept as fit$convergence by MASS::polr() and
    # survey:::svyolr.survey.design2(), and in fit$opt by
    # flexsurv::flexsurvreg(). None of the three warns.
    .optim_code_problems(fit$convergence %||% fit$opt$convergence)
  } else if (inherits(fit, "multinom")) {
    # nnet::nnet.default() keeps the ifail of its optimizer as
    # fit$convergence: 1 when maxit is reached. multinom() does not warn.
    .optim_code_problems(fit$convergence)
  } else if (inherits(fit, c("hurdle", "zeroinfl"))) {
    # pscl::hurdle() and zeroinfl() warn "optimization failed to
    # converge" from optim()'s code, kept in fit$optim (one per part for
    # a hurdle fitted separately). `[[` and not `$`: optim()'s `counts`
    # would answer to `$count`.
    o <- fit$optim
    .optim_code_problems(c(
      o[["convergence"]],
      o[["count"]][["convergence"]],
      o[["zero"]][["convergence"]]
    ))
  } else if (inherits(fit, "selection")) {
    # maxLik keeps its return code in fit$code (maxLik::returnCode()):
    # 1, 2 and 8 end a Newton-type search, 4 is its iteration limit
    # (maxLik:::maximMessage()); the optim()-based methods keep optim()'s
    # code instead (maxLik:::maxOptim()). selection() does not warn.
    if (grepl("^(BFGS|Nelder-Mead|SANN|CG) ", fit$type %||% "")) {
      .optim_code_problems(fit$code)
    } else {
      .optim_code_problems(fit$code, ok = c(1L, 2L, 8L), iter = 4L)
    }
  } else if (inherits(fit, "mlogit")) {
    # mlogit:::mlogit.optim() keeps fit$est.stat$code: 1 and 2 converged,
    # 4 the iteration limit (mlogit:::print.est.stat()). No warning.
    .optim_code_problems(fit$est.stat$code, ok = c(1L, 2L), iter = 4L)
  } else if (inherits(fit, "logistf")) {
    # logistf::logistf() warns "Maximum number of iterations for full
    # model exceeded" when fit.full$iter >= control$maxit, and keeps both.
    if (isTRUE(fit$iter[["full"]] >= fit$control$maxit)) {
      list(.conv_problem("iterations"))
    }
  } else if (inherits(fit, "coxph")) {
    # survival::agreg.fit() ((start, stop] data) warns "Ran out of
    # iterations and did not converge" from flag[4], kept in
    # fit$info["convergence"]. coxph.fit() keeps no flag (see above).
    if (isTRUE(fit[["info"]]["convergence"] > 0)) {
      list(.conv_problem("iterations"))
    }
  } else if (inherits(fit, "fixest")) {
    # fixest:::feglm.fit() and feols() warn and set fit$convStatus to
    # FALSE (iteration limit of the IRLS or of the demeaning, or varying
    # slopes); a model without fixed effects has no convStatus.
    if (isFALSE(fit$convStatus)) list(.conv_problem("flag"))
  } else if (inherits(fit, "betareg")) {
    # betareg::betareg.fit() warns "optimization failed to converge" and
    # keeps fit$converged.
    if (isFALSE(fit$converged)) list(.conv_problem("flag"))
  } else if (inherits(fit, "rlm")) {
    # MASS:::rlm.default() warns "'rlm' failed to converge in %d steps"
    # and keeps fit$converged, FALSE only when maxit is reached.
    if (isFALSE(fit$converged)) list(.conv_problem("iterations"))
  } else if (inherits(fit, "lmrob")) {
    # robustbase::lmrob() warns when its M step or the refinements of its
    # S step reach their iteration limit and keeps fit$converged. A fit
    # whose variance is then missing is refused by its frame first
    # (.lmrob_refuse_unestimated()).
    if (isFALSE(fit$converged)) list(.conv_problem("flag"))
  } else if (inherits(fit, "nls")) {
    # stats::nls() returns a non-converged fit under warnOnly = TRUE,
    # with fit$convInfo$isConv FALSE.
    if (isFALSE(fit$convInfo$isConv)) list(.conv_problem("flag"))
  } else if (inherits(fit, "geeglm")) {
    # geepack::geese.fit() keeps the error flag of its C routine in
    # fit$geese$error, 1 when maxit is reached. No warning.
    if (isTRUE(fit$geese$error != 0)) list(.conv_problem("flag"))
  } else if (inherits(fit, "gam")) {
    # mgcv::gam.fit3() keeps fit$converged for the penalized IRLS and
    # warns "gam.fit3 algorithm did not converge"; mgcv:::newton() and
    # bfgs() keep the outer verdict in fit$outer.info$conv ("full
    # convergence", "iteration limit reached", "step failed") and warn.
    oc <- fit$outer.info$conv
    c(
      if (isFALSE(fit$converged)) list(.conv_problem("flag")),
      if (is.character(oc) && !identical(oc, "full convergence")) {
        list(.conv_problem(
          if (identical(oc, "iteration limit reached")) "iterations" else "flag"
        ))
      }
    )
  } else if (inherits(fit, "glmrob")) {
    # robustbase::glmrob() keeps fit$converged for the Mqle and MT methods
    # and fit$convergence for the Bianco-Yohai methods (BY, WBY).
    if (isFALSE(fit$converged) || isFALSE(fit$convergence)) {
      list(.conv_problem("flag"))
    }
  } else if (inherits(fit, "glm")) {
    # stats::glm.fit() warns "algorithm did not converge" and keeps
    # fit$converged; svyglm, rms::Glm and brglm2::brglmFit() keep the
    # same field. MASS::glm.nb() adds fit$th.warn when the estimation of
    # theta or the alternation reaches its iteration limit.
    c(
      if (isFALSE(fit$converged)) list(.conv_problem("flag")),
      if (!is.null(fit$th.warn)) list(.conv_problem("iterations"))
    )
  }
}

# The remedy of each class, for the warning: the argument that raises its
# iteration budget or changes its optimizer, named as the help of the
# engine names it (read on 2026-12-16 in the installed versions; the
# capped fits of tests/testthat/test-nonconvergence_note.R pass the same
# arguments). One sentence a class, in the order of
# .read_convergence_fields(); NULL for a class without one. NULL too when
# every one of the `problems` is a return code other than the iteration
# limit and the sentence only raises that limit: more iterations do not
# help a search that could not improve on its last step (code 3 of maxLik).
# Nor do they help one that ended off the maximum (.off_maximum()):
# other units of the predictors do, or a smaller tolerance, which changes
# nothing for mlogit and for a numerical gradient (flexsurvreg).
.convergence_remedy <- function(fit, problems = NULL) {
  kinds <- vapply(problems, function(p) p[["kind"]], character(1))
  if (
    length(kinds) > 0L &&
      all(kinds == "code") &&
      !inherits(fit, c("glmmTMB", "merMod"))
  ) {
    return(NULL)
  }
  if (
    length(kinds) > 0L &&
      all(kinds == "gradient") &&
      !inherits(fit, c("merMod", "clm", "betareg"))
  ) {
    return(paste0(
      "Center a predictor far from 0 (a year), or change the unit of one with ",
      "very large or very small values (an income, a share).",
      if (inherits(fit, "flexsurvreg")) {
        " Or give the times in another unit (years for days)."
      } else if (!inherits(fit, "mlogit")) {
        " Or lower `reltol`, the tolerance of the search."
      }
    ))
  }
  optim_maxit <- "Raise `maxit` in `control = list()`, passed to optim()."
  remedies <- list(
    glmmTMB = paste0(
      "Raise `iter.max` and `eval.max` in `control = glmmTMBControl(optCtrl ",
      "= list())`, or change the optimizer with `optimizer`."
    ),
    merMod = paste0(
      "Change the optimizer or raise its budget with `optimizer` and ",
      "`optCtrl` in `control = lmerControl()` (`glmerControl()` for a ",
      "glmer fit); see `?lme4::convergence`."
    ),
    # clm() fits a link with a parameter by nlminb(), and passes it no limit.
    clm = if (inherits(fit, "clm") && !is.null(fit[["lambda"]])) {
      paste0(
        "Raise `gradTol` in `control = clm.control()`, to 1e-3 for instance: ",
        "the optimizer of this link stops at a larger gradient than the ",
        "default."
      )
    } else {
      "Raise `maxIter` in `control = clm.control()`."
    },
    clmm = "Raise `iter.max` and `eval.max` in `control = clmm.control()`.",
    polr = optim_maxit,
    svyolr = optim_maxit,
    flexsurvreg = optim_maxit,
    multinom = "Raise `maxit`.",
    vglm = "Raise `maxit` in `vglm()`.",
    hurdle = "Raise `maxit` in `control = hurdle.control()`.",
    zeroinfl = "Raise `maxit` in `control = zeroinfl.control()`.",
    selection = "Raise `iterlim`.",
    mlogit = "Raise `iterlim`.",
    logistf = "Raise `maxit` in `control = logistf.control()`.",
    coxph = "Raise `iter.max` in `control = coxph.control()`.",
    fixest = paste0(
      "Raise `glm.iter` (the iterations of a GLM) or `fixef.iter` (those ",
      "of the fixed-effects demeaning)."
    ),
    betareg = if (.betareg_is_extended(fit)) {
      paste0(
        "Center or rescale a predictor of large values (a year, an income), ",
        "or raise `maxit` in `control = betareg.control()`. If nu is very ",
        "large, the likelihood may have no maximum: fix `nu` in the call, or ",
        "model the precision."
      )
    } else if (identical(kinds, "hessian")) {
      "The data may not identify every parameter: simplify the model."
    } else {
      "Raise `maxit` in `control = betareg.control()`."
    },
    rlm = "Raise `maxit`.",
    nls = "Raise `maxiter` in `control = nls.control()`.",
    lmrob = "Raise `max.it` in `control = lmrob.control()`.",
    glmrob = paste0(
      "Raise `maxit` in `control = glmrobMqle.control()` (`glmrobMT.control()` ",
      "for the MT method, `glmrobBY.control()` for BY and WBY)."
    ),
    geeglm = "Raise `maxit` in `control = geese.control()`.",
    gam = "Raise `maxit` in `control = gam.control()`.",
    glm = "Raise `maxit` in `control = glm.control()`."
  )
  hit <- names(remedies)[vapply(
    names(remedies),
    function(k) inherits(fit, k),
    logical(1)
  )]
  if (length(hit)) remedies[[hit[1L]]]
}

# The verdict alone, side-effect free.
.is_nonconverged <- function(fit) {
  length(.convergence_problems(fit)) > 0L
}


# The words for a list of problem records, joined the way the note joins
# them. `translated = TRUE` resolves through `spicy_str()` and so follows
# `spicy.language`; `FALSE` reads the registry's English defaults
# directly, for the condition, which stays English in every locale
# (dev/i18n_string_census.md section 6). One code path either way, so
# the two vocabularies cannot say different things about the same flag.
# glmmTMB's own message is DATA and passes through verbatim. The distance to
# the maximum is in whole percents: the note is built with the frame, before
# the decimal mark of the table is known.
.convergence_problem_text <- function(problems, translated = TRUE) {
  lookup <- function(key) {
    if (translated) spicy_str(key) else unname(.spicy_strings[[key]])
  }
  vapply(
    problems,
    function(p) {
      switch(
        p$kind,
        engine_message = p$value,
        code = sprintf(lookup("note_nonconvergence_code"), p$value),
        hessian = lookup("note_nonconvergence_hessian"),
        iterations = lookup("note_nonconvergence_iterations"),
        evaluations = lookup("note_nonconvergence_evaluations"),
        gradient = if (is.null(p$value)) {
          lookup("note_nonconvergence_gradient")
        } else {
          sprintf(
            lookup("note_nonconvergence_distance"),
            sprintf("%.0f", 100 * p$value)
          )
        },
        flag = lookup("note_nonconvergence_flag")
      )
    },
    character(1)
  )
}


# The footer note for a list of problem records. PURE: it builds a
# string and returns it, and NULL when there is nothing to report.
# Construction and signaling are separate, so asking what the note says
# never raises the warning.
.convergence_note <- function(problems) {
  if (length(problems) == 0L) {
    return(NULL)
  }
  spicy_fmt(
    "note_nonconvergence",
    paste(
      .convergence_problem_text(problems),
      collapse = spicy_str("note_nonconvergence_sep")
    )
  )
}


# The signal. English throughout: a condition is read by developers and
# quoted in bug reports, so it does not follow `spicy.language` even
# though the note it accompanies does. `hint` is the engine's own
# troubleshooting pointer, when it has one; `remedy` the argument that
# raises the budget of the class (.convergence_remedy()); `empty`, no estimate
# has a standard error.
.warn_nonconvergence <- function(
  problems,
  dv = NA_character_,
  hint = NULL,
  remedy = NULL,
  empty = FALSE
) {
  spicy_warn(
    c(
      sprintf(
        "Model convergence problem (outcome: %s) -- %s",
        if (is.character(dv) && length(dv) == 1L && !is.na(dv)) {
          dv
        } else {
          "unknown" # nocov
        },
        paste(
          .convergence_problem_text(problems, translated = FALSE),
          collapse = "; "
        )
      ),
      "i" = paste0("The table reports what the object holds.", hint),
      if (empty) c("i" = "SE, CI and p are left empty."),
      if (!is.null(remedy)) c("i" = remedy)
    ),
    class = c(
      "spicy_nonconvergence",
      if (empty) "spicy_undefined_stat",
      "spicy_caveat"
    )
  )
  invisible(NULL)
}


# Called once per fit by the dispatch boundary: the note into the frame
# and the warning, unless the class method already disclosed it (glmmTMB
# does, for it blanks its fit statistics on the same verdict).
.disclose_nonconvergence <- function(frame, problems, fit = NULL) {
  if (length(problems) == 0L || !is.null(frame$info$extras$convergence_note)) {
    return(frame)
  }
  frame$info$extras$convergence_note <- .convergence_note(problems)
  se <- frame$coefs$std_error
  .warn_nonconvergence(
    problems,
    frame$info$dv,
    remedy = .convergence_remedy(fit, problems),
    empty = length(se) > 0L && all(is.na(se))
  )
  frame
}


# Selectively muffle the anonymous "NaNs produced" warnings that a
# summary() or a Wald extractor raises on a fit whose information matrix
# is not positive definite: sqrt() of a negative variance, a ratio
# through zero. They restate, anonymously and in the session's own
# locale, what the classed spicy_nonconvergence caveat already says
# precisely; muting them BY MESSAGE keeps every other warning flowing,
# the classed caveat included. The message is matched against base R's
# own string in the active locale (gettext), so it fires under an
# English or a translated session alike.
#
# `active` narrows it further: the caller mutes only where the noise is
# expected (a non-converged fit), and `expr` is evaluated untouched
# otherwise -- a mute that is never armed cannot swallow anything.
# `on_mute` gets each muted warning, for a caller that may give it back.
.mute_nan_warnings <- function(active, expr, on_mute = identity) {
  if (!isTRUE(active)) {
    return(expr)
  }
  nan_msgs <- unique(c("NaNs produced", gettext("NaNs produced", domain = "R")))
  withCallingHandlers(
    expr,
    warning = function(w) {
      # The restart exists for a warning signaled by warning() itself,
      # but not for one delivered through some other condition path;
      # invoking a restart that is not established would error, turning
      # a muted nuisance into a failed build.
      if (
        conditionMessage(w) %in%
          nan_msgs &&
          !is.null(findRestart("muffleWarning"))
      ) {
        on_mute(w)
        invokeRestart("muffleWarning")
      }
    }
  )
}


# A fit that says it converged can still hold a negative variance, whose
# sqrt() is NaN, or a singular information, which has no inverse and leaves
# every variance NA. One classed warning names the coefficients, as vcov()
# does; TRUE when given. vcov() is read only after a NaN that R warned about
# (`nan`), or when an estimate or a cut-point of the frame has no standard
# error. Not for a glmmTMB fit, which says it did not converge.
.warn_negative_variance <- function(frame, fit, nan) {
  empty <- c(
    is.na(frame$coefs$std_error) & !is.na(frame$coefs$estimate),
    is.na(frame$info$extras$thresholds$std_error)
  )
  if (inherits(fit, "glmmTMB") || (!nan && !any(empty))) {
    return(FALSE)
  }
  v <- tryCatch(diag(as.matrix(.fit_vcov(fit))), error = function(e) NULL)
  gone <- names(v)[which(v < 0)]
  singular <- length(v) > 0L && all(is.na(v) & !is.nan(v))
  if (length(gone) == 0L && !singular) {
    return(FALSE)
  }
  spicy_warn(
    c(
      sprintf(
        "%s (outcome: %s); SE, CI and p are left empty.",
        if (singular) {
          sprintf("Singular information matrix of a `%s` fit", class(fit)[1L])
        } else {
          paste(
            "Negative variance of",
            paste0("`", gone, "`", collapse = ", ")
          )
        },
        frame$info$dv
      ),
      "i" = "The data may not identify every parameter: simplify the model."
    ),
    class = "spicy_undefined_stat"
  )
  TRUE
}

# maxLik() gives an infinite variance to every coefficient of a fit whose
# information matrix is singular to the precision of the machine, and the
# parts computed from it are NaN (the second step of a heckit()). The cells
# are emptied by .unestimated_coefs(), and one classed warning says why; TRUE
# when given.
.warn_infinite_variance <- function(frame) {
  cf <- frame$coefs
  if (!any(is.infinite(cf$std_error))) {
    return(FALSE)
  }
  gone <- is.infinite(cf$std_error) | is.nan(cf$std_error)
  b <- cf$estimate_type == "B" & !cf$is_ref & !is.na(cf$estimate)
  spicy_warn(
    c(
      sprintf(
        "Infinite variance of %s (outcome: %s); SE, CI and p are left empty.",
        if (all(gone[b])) {
          "every coefficient"
        } else {
          paste0("`", unique(cf$term[gone]), "`", collapse = ", ")
        },
        frame$info$dv
      ),
      "i" = paste0(
        "The information matrix of the fit is singular: a predictor is a ",
        "combination of the others, or the units of the predictors are too ",
        "far apart. Drop the predictor, or rescale the largest ones, and ",
        "refit."
      )
    ),
    class = "spicy_undefined_stat"
  )
  TRUE
}
