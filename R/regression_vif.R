# The variance inflation factor of each term (`show_columns = "vif"`).
#
# One value per model term: the generalized variance inflation factor of
# Fox and Monette (1992), GVIF = det(R[t, t]) det(R[-t, -t]) / det(R), with
# R the correlation matrix of the coefficients of the mean model without
# the intercept and t the coefficients of the term, raised to 1 / df (df =
# the number of these coefficients). It is the ordinary VIF of a term of
# one coefficient, comparable across terms, and does not depend on the
# coding of a factor (Fox and Weisberg 2019, section 8.8).
#
# The computation is the same for every class; what a class must give is
#   (i) the terms of its mean model, with the coefficients of each;
#   (ii) a model-based covariance of these coefficients, whatever `vcov`
#       the table asks for, never a sandwich nor a posterior: collinearity
#       is a property of the predictors. Where the fit has a sandwich or a
#       robust variance only, it is that of least squares on its design,
#       (X'WX)^-1;
#   (iii) an intercept, or parameters that stand for it: thresholds, a
#       baseline hazard, the parameters of a survival distribution,
#       absorbed fixed effects.
# Every other parameter stays out of R: thresholds, scale, dispersion,
# precision model, zero part, variance components. The column `vif` of
# table_regression_models() lists the classes read so; a class enters it
# with a test of its reading (tests/testthat/test-vif_classes.R).
#
# A term that takes part in an interaction has none: its value would depend
# on where the other variable is centered. The value is stored as the
# term-level tests are, on each coefficient row of the term
# (`estimate_type = "vif"`), with the number of coefficients in `df`.

# Refuses the token `"vif"` where no model of the table has one, and says
# which models leave its cells empty otherwise.
.check_vif_token <- function(
  models,
  show_columns,
  pooled = FALSE,
  panel = NULL,
  call = rlang::caller_env()
) {
  if (!"vif" %in% show_columns) {
    return(invisible(NULL))
  }
  if (any(vapply(models, inherits, logical(1), "spicy_screen"))) {
    spicy_abort(
      c(
        "Token `\"vif\"` in `show_columns` is not available for a table of univariable models or of several outcomes.",
        "i" = "The variance inflation factor compares the predictors of one model: ask for it in `table_regression()`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  pooled <- rep_len(pooled, length(models))
  ok <- !pooled &
    vapply(models, .fit_class, character(1)) %in% .vif_classes()
  if (all(ok)) {
    return(invisible(NULL))
  }
  # The reason of the registry class: a `bam` has that of `gam`.
  refused <- models[!ok & !pooled]
  reasons <- .REG_VIF[vapply(refused, .reg_registry_class, character(1))]
  reasons <- unique(sprintf(
    "`%s`: %s.",
    vapply(refused, .fit_class, character(1)),
    reasons
  )[!reasons %in% c("yes", NA)])
  why <- c(
    stats::setNames(reasons, rep("x", length(reasons))),
    "i" = "The column `vif` of `table_regression_models()` lists the classes that have it."
  )
  if (!any(ok)) {
    spicy_abort(
      c(
        sprintf(
          "Token `\"vif\"` in `show_columns` is not available for %s.",
          .fit_classes_label(models)
        ),
        why,
        "i" = "Drop the token from `show_columns`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  spicy_warn(
    c(
      sprintf(
        "The VIF is not computed for %s: %s cells are left empty.",
        .fmt_and(vapply(
          which(!ok),
          function(i) {
            .reg_model_tag(
              models,
              i,
              panel,
              detail = if (pooled[[i]]) "fitted on imputed data"
            )
          },
          character(1)
        )),
        if (sum(!ok) > 1L) "their" else "its"
      ),
      why
    ),
    class = "spicy_undefined_stat"
  )
  invisible(NULL)
}

# The design of the terms `trm` on the model frame of `fit`.
.vif_design <- function(fit, trm) {
  stats::model.matrix(
    stats::delete.response(trm),
    stats::model.frame(fit),
    contrasts.arg = fit$contrasts
  )
}

# The columns of `X` without the means of the groups `fe` (one column per
# fixed effect), weighted by `w`: one pass for one fixed effect, repeated
# until nothing moves for several.
.vif_within <- function(X, w, fe) {
  size <- sqrt(colSums(X^2))
  for (it in seq_len(10000L)) {
    before <- X
    for (g in seq_len(ncol(fe))) {
      id <- match(fe[, g], unique(fe[, g]))
      m <- rowsum(w * X, id, reorder = FALSE) /
        drop(rowsum(w, id, reorder = FALSE))
      X <- X - m[id, , drop = FALSE]
    }
    if (ncol(fe) == 1L || all(sqrt(colSums((X - before)^2)) <= 1e-12 * size)) {
      return(X)
    }
  }
  stop("the fixed effects do not converge", call. = FALSE) # nocov
}

# The covariance of least squares on the design `X`, up to its variance:
# (X'WX)^-1. NA when a column is a combination of the others.
.vif_ls_cov <- function(X, w = NULL) {
  w <- w %||% rep(1, nrow(X))
  q <- qr(sqrt(w) * X)
  V <- if (q$rank < ncol(X)) NA_real_ else chol2inv(qr.R(q))
  matrix(V, ncol(X), ncol(X), dimnames = rep(list(colnames(X)), 2L))
}

# The mean model of `fit`: its terms, its coefficients, their covariance
# (model-based), its design and the term of each coefficient. The
# covariance may hold more parameters than the coefficients (thresholds,
# scale): the caller picks the block of the coefficients by name. `base`
# is TRUE when other parameters stand for the intercept. `rows` gives the
# names of the rows of the table when they are not those of the
# coefficients. `reason` says why a fit of an open class has no VIF.
.vif_mean_model <- function(fit) {
  x <- NULL
  V <- NULL
  assign <- NULL
  rows <- NULL
  # A Cox model, an ordinal model: the baseline hazard, the thresholds.
  base <- inherits(fit, c("polr", "clm", "clmm", "coxph", "lrm"))
  if (inherits(fit, "clm")) {
    trm <- fit$terms
    x <- stats::model.matrix(fit)$X
    b <- fit$beta
    V <- stats::vcov(fit)
  } else if (inherits(fit, "clmm")) {
    trm <- stats::terms(fit)
    x <- stats::model.matrix(fit)
    b <- fit$beta
    V <- stats::vcov(fit)
  } else if (inherits(fit, "glmmTMB")) {
    trm <- stats::terms(
      stats::formula(fit, fixed.only = TRUE, component = "cond")
    )
    x <- glmmTMB::getME(fit, "X")
    b <- glmmTMB::fixef(fit)$cond
    V <- .fit_vcov(fit)[names(b), names(b), drop = FALSE]
  } else if (inherits(fit, "merMod")) {
    trm <- stats::terms(fit)
    x <- lme4::getME(fit, "X")
    b <- lme4::fixef(fit)
    V <- .merMod_vcov(fit)
  } else if (inherits(fit, c("lme", "gls"))) {
    trm <- stats::terms(fit)
    data <- .nlme_get_data(fit)
    if (is.null(data)) {
      stop("the data of the fit cannot be found", call. = FALSE)
    }
    x <- stats::model.matrix(trm, data, contrasts.arg = fit$contrasts)
    b <- if (inherits(fit, "lme")) nlme::fixef(fit) else stats::coef(fit)
    V <- stats::vcov(fit)
  } else if (inherits(fit, "rms")) {
    # rms keeps the columns of each term by the label of the term, and the
    # variance of the model beside that of robcov().
    trm <- stats::terms(fit)
    b <- stats::coef(fit)
    names(b)[names(b) == "Intercept"] <- "(Intercept)"
    V <- if (.rms_has_own_vcov(fit)) {
      .rms_model_vcov(fit)
    } else {
      .model_own_vcov(fit, names(stats::coef(fit)))
    }
    if (is.null(V)) {
      return(list(reason = "bootcov() did not keep the variance of the model"))
    }
    dimnames(V) <- rep(list(names(b)), 2L)
    assign <- integer(length(b))
    for (tl in names(fit$assign)) {
      assign[fit$assign[[tl]]] <- match(tl, attr(trm, "term.labels"))
    }
    rows <- .rms_row_terms(
      names(b),
      .rms_logical_vars(fit),
      .rms_transformed_terms(fit)
    )
  } else if (inherits(fit, "fixest")) {
    base <- length(.fixest_intercept_fixefs(fit)) > 0L
    b <- stats::coef(fit)
    b <- b[names(b) != ".theta"]
    V <- stats::vcov(fit, vcov = "iid")
    rows <- .fixest_row_terms(names(b), fit)
    a <- .fixest_assign(fit, rows)
    trm <- a$terms
    assign <- a$assign
    if (a$aliased) {
      b[] <- NA_real_
    }
  } else if (inherits(fit, "plm")) {
    base <- .plm_model(fit) == "within"
    trm <- stats::terms(stats::formula(fit), rhs = 1L)
    b <- stats::coef(fit)
    V <- stats::vcov(fit)
    # The untransformed design: the within one loses its intercept, and
    # the regressors its transformation removes, but not their number.
    X <- stats::model.matrix(fit, model = "pooling")
    assign <- attr(X, "assign")[match(names(b), colnames(X))]
    if (anyNA(.plm_dropped_terms(fit))) {
      b[] <- NA_real_
    }
  } else if (inherits(fit, "flexsurvreg")) {
    # The covariates of the location parameter; those of the others
    # (`anc`) are no part of the mean model.
    base <- TRUE
    loc <- fit$dlist$location
    trm <- stats::terms(fit$all.formulae[[loc]])
    x <- .vif_design(fit, trm)
    b <- stats::coef(fit)[fit$covpars[fit$mx[[loc]]]]
    V <- .fit_vcov(fit)
  } else if (inherits(fit, "selection")) {
    if (identical(fit$method, "2step")) {
      return(list(
        reason = "a two-step fit has no covariance from a likelihood"
      ))
    }
    fit <- .selection_fill_names(fit)
    at <- fit$param$index$betaO
    b <- stats::coef(fit)[at]
    d <- .selection_design(fit, "outcome", names(b))
    trm <- d$terms
    x <- stats::model.matrix(trm, d$model)
    V <- .fit_vcov(fit)[at, at]
    rows <- paste0("outcome: ", names(b))
  } else if (inherits(fit, c("logistf", "flic", "flac"))) {
    d <- .logistf_design(fit)
    if (isTRUE(d$coding_lost)) {
      return(list(reason = .LOGISTF_CODING_LOST))
    }
    x <- d$X
    trm <- stats::terms(fit$model)
    b <- stats::coef(fit)
    V <- .logistf_vcov(fit)
  } else if (inherits(fit, "betareg")) {
    trm <- stats::terms(fit)
    x <- stats::model.matrix(fit)
    b <- stats::coef(fit, model = "mean")
    V <- stats::vcov(fit)
  } else if (inherits(fit, c("zeroinfl", "hurdle"))) {
    trm <- stats::terms(fit)
    x <- stats::model.matrix(fit)
    b <- fit$coefficients$count
    V <- .fit_vcov(fit)
    dimnames(V) <- lapply(
      dimnames(V),
      sub,
      pattern = "^count_",
      replacement = ""
    )
  } else if (inherits(fit, "ivreg")) {
    trm <- fit$terms$regressors
    x <- stats::model.matrix(fit, component = "regressors")
    b <- stats::coef(fit)
    V <- stats::vcov(fit)
  } else if (inherits(fit, c("lm_robust", "iv_robust"))) {
    iv <- inherits(fit, "iv_robust")
    base <- isTRUE(fit$fes)
    # terms() of an lm_robust fit adds the absorbed effects.
    trm <- if (iv) fit$terms_regressors else fit$terms
    x <- .vif_design(fit, trm)
    b <- stats::coef(fit)
    w <- fit$weights %||% rep(1, nrow(x))
    X <- x[, names(b)[!is.na(b)], drop = FALSE]
    z <- if (iv) stats::model.matrix(fit, component = "instruments")
    if (base) {
      fe <- as.matrix(stats::model.frame(fit)[["(fixed_effects)"]])
      X <- .vif_within(X, w, fe)
      if (iv) {
        z <- .vif_within(z[, colnames(z) != "(Intercept)", drop = FALSE], w, fe)
      }
    }
    # The regressors as the instruments predict them: the second stage.
    if (iv) {
      X <- as.matrix(stats::lm.wfit(z, X, w)$fitted.values)
    }
    V <- .vif_ls_cov(X, w)
  } else if (inherits(fit, c("rlm", "lmrob", "rq", "glmrob"))) {
    trm <- stats::terms(fit)
    x <- .vif_design(fit, trm)
    b <- stats::coef(fit)
    X <- x[, names(b)[!is.na(b)], drop = FALSE]
    w <- fit$weights
    if (inherits(fit, "glmrob")) {
      # The working weights of the glm at the estimates. A Bianco-Yohai
      # fit keeps no family: it is logistic.
      fam <- .glmrob_family(fit)
      eta <- drop(X %*% b[colnames(X)]) + (fit$offset %||% 0)
      w <- (fit$ni %||% fit$prior.weights) *
        fam$mu.eta(eta)^2 /
        fam$variance(fam$linkinv(eta))
    }
    V <- .vif_ls_cov(X, w)
  } else {
    trm <- stats::terms(fit)
    if (!inherits(fit, "coxph")) {
      x <- stats::model.matrix(fit)
    }
    b <- stats::coef(fit)
    V <- if (inherits(fit, "mmrm")) {
      # vcov() is the adjusted or the empirical matrix the fit asked for.
      fit$beta_vcov
    } else if (inherits(fit, "geeglm")) {
      # Under the working correlation; vcov() is the sandwich.
      matrix(
        fit$geese$vbeta.naiv,
        length(b),
        length(b),
        dimnames = rep(list(names(b)), 2L)
      )
    } else {
      .model_own_vcov(fit, names(b))
    }
  }
  if (is.null(assign)) {
    assign <- if (is.null(x)) {
      .coef_term_assign(fit, b)
    } else {
      attr(x, "assign")[match(names(b), colnames(x))]
    }
  }
  if (inherits(fit, "survreg")) {
    # The design numbers the terms without strata() and cluster(), which
    # terms() keeps: back to the numbers of terms().
    out <- c(
      survival::untangle.specials(trm, "strata", 1L)$terms,
      survival::untangle.specials(trm, "cluster", 1:10)$terms
    )
    kept <- setdiff(seq_along(attr(trm, "order")), out)
    assign <- c(0L, kept)[assign + 1L]
  }
  list(
    terms = trm,
    x = x,
    b = b,
    V = as.matrix(V),
    assign = assign,
    base = base,
    rows = rows %||% names(b)
  )
}

# The terms of a fixest fit and the term of each coefficient, by the name
# of its row. fixest keeps no such map: the names are those of the design
# of the same terms, on the data of the fit, with `i(x)` written as the
# factor it shows and the endogenous regressors of the second stage put
# back. A name the design does not have (an i() with a second variable,
# sunab()) has no term. `aliased` is TRUE when fixest dropped a regressor
# that the fixed effects alone, their varying slopes included, do not
# absorb: it is collinear with others.
.fixest_assign <- function(fit, rows) {
  tl <- attr(stats::terms(fit), "term.labels")
  if (.fixest_is_iv_second_stage(fit)) {
    tl <- c(attr(stats::terms(fit$iv_endo_fml), "term.labels"), tl)
  }
  tl <- vapply(tl, .unwrap_double_I, character(1), USE.NAMES = FALSE)
  fac <- .fixest_i_factors(fit)
  for (f in fac) {
    tl[tl == f$term] <- f$key
  }
  trm <- stats::terms(stats::reformulate(tl, env = environment(fit$fml)))
  X <- .under_fit_contrasts(
    fit,
    stats::model.matrix(trm, .fixest_model_data(fit))
  )
  assign <- attr(X, "assign")[match(rows, colnames(X))]
  for (f in fac) {
    assign[rows %in% paste0(f$key, f$levels)] <-
      match(f$key, attr(trm, "term.labels"))
  }
  lost <- .fixest_row_terms(as.character(fit[["collin.var"]]), fit)
  lost <- X[, colnames(X) %in% lost, drop = FALSE]
  fe <- do.call(cbind, lapply(fit$fixef_id, as.integer))
  left <- if (is.null(fe) || nrow(fe) != nrow(X)) {
    lost
  } else if (!is.null(fit$slope_flag) && ncol(lost) > 0L) {
    # fixest keeps the slopes in the order it swept the fixed effects,
    # those of most levels first.
    fixest::demean(
      lost,
      fit$fixef_id[order(fit$fixef_sizes, decreasing = TRUE)],
      slope.vars = fit$slope_variables_reordered,
      slope.flag = fit$slope_flag_reordered,
      weights = fit$weights,
      tol = 1e-8,
      iter = 10000L
    )
  } else {
    .vif_within(lost, fit$weights %||% rep(1, nrow(X)), fe)
  }
  list(
    terms = trm,
    assign = assign,
    aliased = any(colSums(left^2) > 1e-12 * colSums(lost^2))
  )
}

# The terms of `trm` that take part in an interaction: the interactions
# and every term whose variables one of them holds.
.vif_interacting <- function(trm) {
  has <- attr(trm, "factors") > 0
  order <- attr(trm, "order")
  vapply(
    seq_along(order),
    function(j) {
      any(vapply(
        which(order > 1L),
        function(k) all(has[has[, j], k]),
        logical(1)
      ))
    },
    logical(1)
  )
}

# The VIF of each term of `fit`: a data frame of one row per coefficient
# that has one (`term`, `estimate`, `df`), whether a term takes part in an
# interaction, and the reason when the model has no VIF at all.
.vif_of_fit <- function(fit) {
  none <- function(reason) list(reason = reason, interaction = FALSE)
  m <- tryCatch(.vif_mean_model(fit), error = function(e) NULL)
  if (is.null(m)) {
    return(none("the terms or the data of the model cannot be read"))
  }
  if (!is.null(m$reason)) {
    return(none(m$reason))
  }
  if (!"(Intercept)" %in% names(m$b) && !m$base) {
    return(none("the model has no intercept"))
  }
  # An aliased coefficient is NA, or its column is dropped from the
  # coefficients (polr) or from the design (lme4).
  if (
    anyNA(m$b) ||
      !all(setdiff(colnames(m$x), "(Intercept)") %in% names(m$b)) ||
      length(attr(m$x, "col.dropped")) > 0L
  ) {
    return(none("the model has an aliased coefficient"))
  }
  if (anyNA(m$assign)) {
    return(none("its coefficients cannot be assigned to the terms"))
  }
  on <- m$assign > 0L
  asgn <- m$assign[on]
  nm <- names(m$b)[on]
  terms_k <- unique(asgn)
  if (length(terms_k) < 2L) {
    return(none("the model has fewer than two terms"))
  }
  V <- m$V[nm, nm, drop = FALSE]
  # chol() fails on a matrix of NaN with one LAPACK and returns NaN with
  # another: the values are tested here, before and after it.
  singular <- "the covariance matrix of the coefficients is singular or not finite"
  if (!all(is.finite(V))) {
    return(none(singular))
  }
  # The logarithm of the determinant of a block of the correlation matrix.
  log_det <- function(R, i) {
    2 * sum(log(diag(chol(R[i, i, drop = FALSE]))))
  }
  log_gvif <- tryCatch(
    {
      R <- V / tcrossprod(sqrt(diag(V)))
      all <- log_det(R, seq_along(asgn))
      vapply(
        terms_k,
        function(k) log_det(R, asgn == k) + log_det(R, asgn != k) - all,
        numeric(1)
      )
    },
    error = function(e) NULL
  )
  if (is.null(log_gvif) || !all(is.finite(log_gvif))) {
    return(none(singular))
  }
  df <- tabulate(asgn)[terms_k]
  inter <- .vif_interacting(m$terms)[terms_k]
  at <- match(asgn, terms_k)
  shown <- !inter[at]
  list(
    rows = data.frame(
      term = m$rows[on][shown],
      estimate = exp(log_gvif / df)[at][shown],
      df = as.numeric(df[at][shown])
    ),
    interaction = any(inter)
  )
}

# `frame` with the VIF rows of `fit`, each on the label of its coefficient,
# when the table asks for them. A model without VIF says why, in a warning
# that names it by `who`, NULL in a table of one model.
.attach_vif_to_frame <- function(frame, fit, show_columns, who = NULL) {
  if (!"vif" %in% show_columns || !.fit_class(fit) %in% .vif_classes()) {
    return(frame)
  }
  v <- .vif_of_fit(fit)
  if (!is.null(v$reason)) {
    spicy_warn(
      c(
        sprintf(
          "The VIF%s is not computed: %s.",
          if (is.null(who)) "" else paste(" of", who),
          v$reason
        ),
        "i" = "Its cells are left empty."
      ),
      class = "spicy_undefined_stat"
    )
    return(frame)
  }
  frame$info$extras$vif_interaction <- v$interaction
  cf <- frame$coefs
  b <- cf[cf$estimate_type == "B" & !cf$is_ref, , drop = FALSE]
  # A coefficient without a B row in the frame has no row to label.
  v$rows <- v$rows[v$rows$term %in% b$term, , drop = FALSE]
  at <- match(v$rows$term, b$term)
  keep <- c(
    "term",
    "parent_var",
    "label",
    "factor_level_pos",
    "is_ref",
    # The equation of a selection fit.
    "outcome_level"
  )
  rows <- b[at, intersect(keep, names(b))]
  rows$estimate_type <- rep("vif", length(at))
  rows$estimate <- v$rows$estimate
  rows$df <- v$rows$df
  frame$coefs <- .rbind_union(cf, rows)
  frame
}
