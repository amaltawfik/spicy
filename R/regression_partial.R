# Partial effect-size extraction for table_regression().
#
# Per dev/table_regression_design.md Q19 -- three term-level estimands
# rendered as `value [CI]` cells:
#
#   * partial_f2     -- Cohen's f^2 for the term         (Cohen 1988)
#   * partial_eta2   -- partial eta^2 for the term         (Pearson)
#   * partial_omega2 -- Hays bias-corrected partial omega^2  (Olejnik & Algina 2003)
#
# All three are *term-level* (not coef-level): for a factor with k
# levels the partial F is a joint k-1 df Wald test, so all k-1
# non-reference dummies share the same effect-size value (the renderer
# is responsible for displaying it only once per term).
#
# CIs come from noncentral-F inversion (Steiger 2004), shared with
# `compute_omega2_ci_lm()` / `compute_f2_ci_lm()` in R/lm_compute.R.
# Cross-validation against `effectsize::eta_squared(partial = TRUE)` /
# `cohens_f_squared(partial = TRUE)` on a Type II reference (`car::Anova`)
# matches to machine epsilon for the point estimates of all three
# metrics, eta^2 CI bounds, and f^2 CI bounds. The point estimate of
# partial omega^2 uses the Olejnik & Algina (2003) formula, which also
# matches effectsize numerically. The CI for omega^2 uses the same
# noncentral-F bounds as eta^2 (Steiger 2004 / MBESS convention) -- this
# diverges from effectsize's internal "implied-F" heuristic but is
# the conventional Steiger inversion and always brackets the
# Olejnik & Algina point estimate in non-degenerate cases.

# Every show_columns token that asks for a term-level partial effect
# size: the four estimands and the `_ci` variants that reuse the same
# underlying computation. Single producer, so the capability guard in
# table_regression() and the extraction gate below can never disagree
# about what "a partial effect size was requested" means.
.PARTIAL_ES_TOKENS <- c(
  "partial_f2",
  "partial_f2_ci",
  "partial_eta2",
  "partial_eta2_ci",
  "partial_omega2",
  "partial_omega2_ci",
  "partial_chi2",
  "partial_f",
  "partial_p"
)

# The rows of the term-level tests, by their `estimate_type`: the
# chi-square of a glm and the F of an lm or of a glm whose dispersion is
# estimated. A fit carries one of the two, except an lmer() fit under
# `vcov = "kenward-roger"`, which can carry both. `partial_p` reads the
# first of this order a fit carries (.partial_p_rows()): the F, then.
# Their p-values are a family of
# their own under `p_adjust`, one test per term, apart from the
# coefficients' (apply_p_adjust_to_frame_coefs(), .p_adjust_families()):
# this is its one definition.
.TERM_TEST_TYPES <- c("partial_f", "partial_chi2")
# The rows of a coefs table whose p-value `partial_p` reads: the F rows,
# and the chi-square rows of the fits that carry no F. A table of outcomes
# holds one fit per `outcome`, each with its own test.
.partial_p_rows <- function(coefs) {
  type <- coefs[["estimate_type"]]
  col <- function(nm) coefs[[nm]] %||% rep(NA_character_, length(type))
  fit <- paste(col("model_id"), col("outcome"))[seq_along(type)]
  is_f <- type %in% "partial_f"
  is_f | (type %in% "partial_chi2" & !(fit %in% fit[is_f]))
}
# The tests those rows hold, the F first.
.partial_p_tests <- function(coefs) {
  intersect(.TERM_TEST_TYPES, coefs[["estimate_type"]][.partial_p_rows(coefs)])
}
# The header of that column over the tests `tests`: "p (F)", "p (chi2)", or
# "p" alone when it holds both (a table of outcomes), whose note names them;
# "p (F, chi2)" then beside the p-values of the coefficients, which are
# headed "p" too. "p adj." in the place of "p" beside `p_adj`.
.partial_p_header <- function(
  tests,
  show_columns,
  lab = spicy_str,
  lab_fmt = spicy_fmt
) {
  p <- lab(if ("p_adj" %in% show_columns) "header_p_adj" else "header_p")
  if (length(tests) > 1L && !any(c("p", "p_adj") %in% show_columns)) {
    return(p)
  }
  sym <- c(partial_f = "symbol_f", partial_chi2 = "symbol_chi_sq")[tests]
  sym <- vapply(sym, lab, character(1))
  lab_fmt("header_partial_p", p, paste(sym, collapse = ", "))
}
# The key of that family, whichever of the two tests a model carries: in
# each model, and over the tables of `p_adjust_tables()` when `partial_p`
# shows its p-values (`.reg_p_families_shown()`).
.TERM_TEST_FAMILY <- "term_test"

# The variance-explained half of the set: everything above except the
# two term-level tests, which are tests rather than a partition of sums
# of squares, and the p-value of either (`partial_p`). This is the
# subset the class refusals name -- glm, GEE and mixed fits each reject
# exactly these, for the same reason -- and, with the partial F, the
# subset the lm extractor computes. Derived, not re-spelled, so adding an
# estimand upstream cannot leave one of the four readers behind.
.PARTIAL_VARIANCE_ES_TOKENS <- setdiff(
  .PARTIAL_ES_TOKENS,
  c(.TERM_TEST_TYPES, "partial_p")
)

# Whether a table asks for the term-level test `token` ("partial_chi2",
# "partial_f") of a fit that carries it: its own column, or `partial_p`,
# the column of the p-value of whichever test the fit carries.
.wants_term_test <- function(show_columns, token) {
  any(c(token, "partial_p") %in% show_columns)
}

# ---- The hypothesis of the term-level tests (`partial_type`) --------------

# `table_regression(partial_type = )`: "II" (default) tests a term with its
# higher-order relatives out of both compared models (`car::Anova(type =
# 2)`); "III" tests it with them kept, each unordered factor coded to sum
# to zero (`car::Anova(type = 3)` on a `contr.sum` refit, SPSS UNIANOVA,
# SAS PROC GLM). The value is set by table_regression() for the frames of
# one call, as `.ame_state` is (R/regression_ame.R), so the lm, glm and
# mixed extractors read it without an argument of their own.
.partial_state <- new.env(parent = emptyenv())
.partial_state$type <- NULL

.partial_type_in_force <- function() {
  .partial_state$type %||% "II"
}

# The fixed-effect terms of a fit with a term-level test and the model
# frame its design is built from. The frame of an `lme` is rebuilt from
# its data, so that a variable written in the formula (`factor(g)`) is a
# column of it.
.type3_terms_data <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    trm <- stats::terms(
      stats::formula(fit, fixed.only = TRUE, component = "cond")
    )
    data <- stats::model.frame(fit)
  } else if (inherits(fit, "merMod")) {
    trm <- stats::terms(stats::formula(.re_nobars(stats::formula(fit))))
    data <- stats::model.frame(fit)
  } else if (inherits(fit, "lme")) {
    trm <- stats::terms(stats::formula(fit))
    d <- .nlme_get_data(fit)
    if (is.null(d)) {
      stop("the data of the lme cannot be found", call. = FALSE)
    }
    data <- stats::model.frame(trm, d)
  } else {
    trm <- .drop_special_terms(stats::terms(fit))
    data <- stats::model.frame(fit)
  }
  list(terms = trm, data = data)
}

# The terms of `trm` without those that hold a special of the formula
# (`strata()` and `cluster()` of a coxph or survreg fit): they have no
# coefficient, and the design of the coefficients is built without them.
.drop_special_terms <- function(trm) {
  sp <- unlist(attr(trm, "specials"), use.names = FALSE)
  fac <- attr(trm, "factors")
  if (!length(sp) || !length(fac)) {
    return(trm)
  }
  drop <- which(colSums(fac[sp, , drop = FALSE] != 0) > 0)
  if (!length(drop)) {
    # A special of the formula is a variable of some term (no special
    # is a response), so `drop` is never empty.
    return(trm) # nocov
  }
  stats::drop.terms(trm, drop, keep.response = TRUE)
}

# The variables of the terms of `trm` (the response is in no term).
.type3_term_vars <- function(trm, data) {
  fac <- attr(trm, "factors")
  if (!length(fac)) {
    return(character(0))
  }
  intersect(rownames(fac)[rowSums(fac != 0) > 0], names(data))
}

# The design of the Type III tests: every unordered factor (character and
# logical variables included) coded to sum to zero, every ordered factor
# by orthogonal polynomials, whatever coding the model was fitted with.
.type3_sum_design <- function(trm, data) {
  ca <- list()
  for (v in .type3_term_vars(trm, data)) {
    x <- data[[v]]
    if (is.ordered(x)) {
      ca[[v]] <- "contr.poly"
    } else if (is.factor(x) || is.character(x) || is.logical(x)) {
      ca[[v]] <- "contr.sum"
    }
  }
  stats::model.matrix(trm, data, contrasts.arg = if (length(ca)) ca)
}

# The matrix M that carries the coefficients of the fitted design to those
# of the sum-to-zero design: both code the same terms, so they span one
# column space and x_fit = x_sum M exactly. NULL when they do not (the
# test is then not computed).
.type3_reparam <- function(x_fit, x_sum) {
  if (!identical(dim(x_fit), dim(x_sum))) {
    return(NULL)
  }
  # Defensive: a design of full rank coded with any full-rank contrasts
  # spans the sum-to-zero one (an aliased fit is refused before, by
  # .check_partial_type()), and a contrast of fewer columns already
  # differs in dim.
  m <- tryCatch(qr.solve(x_sum, unclass(x_fit)), error = function(e) NULL)
  if (is.null(m)) {
    return(NULL) # nocov
  }
  err <- max(abs(x_sum %*% m - x_fit))
  if (!is.finite(err) || err > 1e-7 * max(1, abs(x_fit))) {
    return(NULL) # nocov
  }
  m
}

# The Type III Wald statistic of term `k`: the block of its own
# coefficients in the sum-to-zero parametrization, b = M b_fit with
# variance M V M', every other coefficient (its higher-order relatives
# included) left free. This is the test `car::Anova(type = 3)` reports on a
# `contr.sum` refit (`linearHypothesis()` on the term's rows).
# `ref`: the model's own variance in the same parametrization, when `V` is
# another one (.wald_singular()).
.type3_wald <- function(b, V, asgn, k, ref = NULL) {
  i <- which(asgn == k)
  # Defensive: `k` is a term of the design, and every term has a column.
  if (length(i) == 0L) {
    return(NULL) # nocov
  }
  bb <- b[i]
  stat <- if (.wald_singular(V, ref, i)) {
    NA_real_
  } else {
    drop(crossprod(bb, solve(V[i, i, drop = FALSE], bb)))
  }
  list(stat = .wald_stat(stat), df = length(i))
}

# Whether the variance `V` is singular on the coefficients `i`, by its
# eigenvalues relative to those of the model's own variance `ref`: they do
# not depend on the scale of the variables nor on the coding of the
# factors, and all are 1 when the two agree. A cluster-robust matrix has at
# most as many of them as clusters. Those it lacks come out of the
# arithmetic as rounding, of either sign, which grows with the condition
# number of the design: the tolerance follows it. `ref` NULL: `V` is the
# model's own. FALSE too without a `ref` to compare to.
.wald_singular <- function(V, ref, i) {
  if (is.null(ref) || !all(is.finite(ref))) {
    return(FALSE)
  }
  s <- sqrt(diag(ref)[i])
  U <- tryCatch(
    chol(ref[i, i, drop = FALSE] / tcrossprod(s)),
    error = function(e) NULL
  )
  if (is.null(U)) {
    return(FALSE)
  }
  on <- diag(ref) > 0
  kappa <- 1 / rcond(stats::cov2cor(ref[on, on, drop = FALSE]))
  tol <- min(1e-4, max(1e-10, 100 * .Machine$double.eps * kappa))
  half <- backsolve(U, V[i, i, drop = FALSE] / tcrossprod(s), transpose = TRUE)
  e <- eigen(
    backsolve(U, t(half), transpose = TRUE),
    symmetric = TRUE,
    only.values = TRUE
  )$values
  min(e) <= tol * max(e)
}

# A quadratic form in the inverse of a variance cannot be negative: one
# that is comes from a matrix that rounding made indefinite.
.wald_stat <- function(x) if (is.finite(x) && x >= 0) x else NA_real_

# The model's own variance of the coefficients `nm` of `fit`: survival
# keeps it beside the robust one of a clustered fit. NULL when it is not
# there.
.model_own_vcov <- function(fit, nm) {
  V <- fit[["naive.var"]]
  if (is.null(V)) {
    V <- as.matrix(stats::vcov(fit))
  } else {
    # Without names: the coefficients, then the scale of a survreg.
    at <- seq_len(nrow(V))
    dimnames(V) <- rep(list(names(stats::coef(fit))[at]), 2L)
  }
  if (all(nm %in% rownames(V))) V[nm, nm, drop = FALSE]
}

# The coefficients and variance of a fit in the sum-to-zero
# parametrization, with the assignment of their columns to the terms of
# `trm`. `x_fit` is the design the coefficients `b` belong to.
.type3_coefs <- function(b, V, x_fit, trm, data) {
  x_sum <- .type3_sum_design(trm, data)
  m <- .type3_reparam(x_fit, x_sum)
  if (is.null(m)) {
    return(NULL)
  }
  list(
    b = drop(m %*% b),
    V = m %*% V %*% t(m),
    assign = attr(x_sum, "assign"),
    # The map itself: its rows of a term are the hypothesis of its Type
    # III test on the fitted coefficients.
    m = m
  )
}

# The Wald chi-square of one term of a fit whose coefficients are
# `stats::coef(fit)` on the columns of `stats::model.matrix(fit)`, with
# the variance `V` (robust or model-based): Type II as
# `car::Anova(type = 2, test.statistic = "Wald", vcov. = V)`, through the
# hypothesis matrix of the mixed models, or Type III on the sum-to-zero
# design. The columns are matched by name, so a design column without
# coefficient (the intercept of a polr) is fixed at 0, and a design
# without intercept (coxph) gets one: neither changes the test of a term.
# NULL when the term has no estimable column or the test fails.
.term_wald_test <- function(fit, term_label, V, type = "II") {
  b <- if (inherits(fit, "clm")) fit$beta else stats::coef(fit)
  V <- as.matrix(V)
  # A sandwich of survreg or polr comes without names: its rows are the
  # coefficients, then the scale or the cut-points.
  if (is.null(rownames(V)) && nrow(V) >= length(b)) {
    nm <- c(names(b), paste0(".aux", seq_len(nrow(V) - length(b))))
    dimnames(V) <- list(nm, nm)
  }
  if (identical(type, "III")) {
    x <- .location_design(fit)
    td <- .type3_terms_data(fit)
    k <- match(term_label, attr(td$terms, "term.labels"))
    # Defensive: .check_partial_type() refuses a fit with an aliased
    # coefficient under Type III before any frame is built.
    if (anyNA(b)) {
      return(NULL) # nocov
    }
    if (is.na(k)) {
      return(.type3_unbuilt)
    }
    if (!"(Intercept)" %in% colnames(x)) {
      x <- cbind(`(Intercept)` = 1, x)
    }
    if (!all(names(b) %in% colnames(x))) {
      return(.type3_unbuilt)
    }
    bf <- stats::setNames(numeric(ncol(x)), colnames(x))
    bf[names(b)] <- b
    Vf <- matrix(0, ncol(x), ncol(x), dimnames = list(names(bf), names(bf)))
    Vf[names(b), names(b)] <- V[names(b), names(b)]
    s3 <- .type3_coefs(bf, Vf, x, td$terms, td$data)
    if (is.null(s3)) {
      return(.type3_unbuilt)
    }
    ref <- .model_own_vcov(fit, names(b))
    if (!is.null(ref)) {
      m <- s3$m[, names(b), drop = FALSE]
      ref <- m %*% ref %*% t(m)
    }
    w <- .type3_wald(s3$b, s3$V, s3$assign, k, ref)
    return(
      if (!is.null(w) && !is.na(w$stat)) {
        list(
          chi2 = w$stat,
          df = w$df,
          L = s3$m[s3$assign == k, , drop = FALSE]
        )
      }
    )
  }
  asgn <- .coef_term_assign(fit, b)
  keep <- !is.na(b)
  b <- b[keep]
  asgn <- asgn[keep]
  if (anyNA(asgn)) {
    # Every coefficient of a class tested by Wald under Type II is a
    # column of its design (coxph through its assign list).
    return(NULL) # nocov
  }
  trm <- stats::terms(fit)
  k <- match(term_label, attr(trm, "term.labels"))
  if (is.na(k) || !any(asgn == k)) {
    return(NULL)
  }
  w <- .type2_wald(
    b,
    V[names(b), names(b), drop = FALSE],
    trm,
    asgn,
    k,
    .model_own_vcov(fit, names(b))
  )
  # A matrix singular on the hypothesis (a cluster-robust matrix of fewer
  # clusters than the coefficients it tests) has no test.
  if (is.na(w$chi2) || qr(w$M)$rank < nrow(w$M)) {
    return(NULL)
  }
  # The hypothesis, on the named coefficients (`.htz_wald_test()`).
  colnames(w$L) <- names(b)
  w[c("chi2", "df", "L")]
}

# The Type II Wald chi-square of term `k` of the terms `trm`, on the
# coefficients `b` with variance `V`, whose term indices are `asgn`: the
# hypothesis matrix of `car::Anova(type = 2)` (type2_wald_hypothesis_matrix())
# and its quadratic form. Shared by the mixed models and `.term_wald_test()`.
# list(chi2, df, L, M), M being the variance of the hypothesis. The test
# takes the coefficients of the term and of its higher-order relatives:
# `chi2` is NA when `V` is singular on them (.wald_singular(), `ref` as in
# `.type3_wald()`), which also shows as a hypothesis of more rows than the
# term has coefficients.
.type2_wald <- function(b, V, trm, asgn, k, ref = NULL) {
  masks <- type2_nested_column_masks(trm, asgn, attr(trm, "term.labels")[k])
  rel <- which(!masks$keep_with)
  own <- which(asgn == k)
  L <- type2_wald_hypothesis_matrix(length(b), rel, own, V)
  Lb <- as.numeric(L %*% b)
  M <- L %*% V %*% t(L)
  off <- nrow(L) != length(own) || .wald_singular(V, ref, union(rel, own))
  list(
    chi2 = .wald_stat(
      if (off) NA_real_ else as.numeric(t(Lb) %*% solve(M) %*% Lb)
    ),
    df = nrow(L),
    L = L,
    M = M
  )
}

# The term index of each coefficient `b` of `fit`, as
# `attr(model.matrix(fit), "assign")` matched by name. A coxph carries the
# map itself (`fit$assign`, the coefficients of each term): reading it
# needs no data, where `model.matrix()` evaluates the data again from the
# environment of the formula and fails when the model was fitted inside a
# function on a local data frame.
.coef_term_assign <- function(fit, b = stats::coef(fit)) {
  if (inherits(fit, "coxph") && is.list(fit$assign)) {
    labels <- attr(stats::terms(fit), "term.labels")
    asgn <- rep(NA_integer_, length(b))
    for (nm in names(fit$assign)) {
      # The penalized terms of a coxph.penal (frailty(), pspline()) map
      # to no coefficient of `coef()`.
      idx <- fit$assign[[nm]]
      asgn[idx[idx <= length(b)]] <- match(nm, labels)
    }
    return(asgn)
  }
  x <- .location_design(fit)
  attr(x, "assign")[match(names(b), colnames(x))]
}

# The design of the coefficients of a fit, the location part of a clm.
.location_design <- function(fit) {
  x <- stats::model.matrix(fit)
  if (inherits(fit, "clm")) x$X else x
}

# The terms of a clm without one effect for all its cut-points: those of
# `nominal`, and those a term of `nominal` interacts with something else.
.clm_free_terms <- function(fit) {
  if (!inherits(fit, "clm")) {
    return(NULL)
  }
  nominal <- as.character(attr(fit$nom.terms, "term.labels"))
  parts <- function(x) strsplit(x, ":", fixed = TRUE)
  held <- Filter(
    function(l) {
      any(vapply(parts(nominal), function(p) all(parts(l)[[1L]] %in% p), NA))
    },
    attr(fit$terms, "term.labels")
  )
  union(nominal, held)
}

.clm_free_reason <- paste0(
  "its effect is not the same at every cut-point. `nested = TRUE` tests it, ",
  "beside the model without it"
)

# The effects `lost` of a model that the clm `fit` moves to `nominal`, one
# list element each: the hypothesis that the effect is the same at every
# cut-point, on the coefficients of `fit`. None under "symmetric2", whose
# thresholds cannot all shift alike.
.clm_freed <- function(lost, fit) {
  if (!inherits(fit, "clm")) {
    return(NULL)
  }
  jac <- fit$tJac
  own <- lapply(rlang::set_names(lost), function(v) {
    paste0(colnames(jac), ".", v)
  })
  own <- own[vapply(own, function(x) all(x %in% names(fit$alpha)), NA)]
  shift <- qr.coef(qr(jac), rep(1, nrow(jac)))
  same <- t(qr.Q(qr(shift), complete = TRUE)[, -1L, drop = FALSE])
  if (max(abs(jac %*% shift - 1)) < 1e-8) {
    lapply(own, function(x) `colnames<-`(same, x))
  }
}

# How these warnings name the model `model_id`: by its display name in a
# table of several (`.estimand_state$names`), "the model" in a table of one.
.partial_model <- function(model_id) {
  nm <- .estimand_state$names[model_id]
  if (length(nm) != 1L || is.na(nm)) "the model" else unname(nm)
}

# The warning of a term-level statistic that is not computed: `stat`
# ("partial chi-squared", "partial F") of the term `term` (in the model
# `model_id`, when given) is left empty, for the reason `reason`.
.warn_partial_undefined <- function(stat, term, reason, model_id = NULL) {
  spicy_warn(
    c(
      sprintf(
        "The %s of `%s`%s is not computed: %s.",
        stat,
        term,
        if (is.null(model_id)) "" else paste(" in", .partial_model(model_id)),
        reason
      ),
      "i" = "Its cell is left empty."
    ),
    class = "spicy_undefined_stat"
  )
}

# The Wald test of `term_label` under the robust variance `V`
# (`.term_wald_test()`, of the type in force), or NULL with a warning
# when it cannot be computed: a matrix singular on the coefficients of the
# term (fewer clusters than coefficients) has no test, and an empty cell
# says so where a blank or a dash would not.
.robust_term_wald <- function(fit, term_label, V, stat, model_id = NULL) {
  w <- tryCatch(
    .term_wald_test(fit, term_label, V, .partial_type_in_force()),
    error = function(e) NULL
  )
  if (is.null(w) || !is.finite(w$chi2) || w$df < 1L) {
    .warn_partial_undefined(
      stat,
      term_label,
      w$reason %||% .wald_singular_reason,
      model_id
    )
    return(NULL)
  }
  w
}

# The reason a Wald test is not computed, under any variance: the
# variance matrix is singular on the coefficients of the term (few
# clusters, an aliased coefficient). A leverage of 1 under HC2 to HC5 is
# refused before, with the whole table (.abort_hc_not_finite()).
.wald_singular_reason <- paste0(
  "the variance matrix is singular on the coefficients of the term, ",
  "so its Wald test cannot be computed"
)

# What `.term_wald_test()` returns when the sum-to-zero design of a Type
# III test cannot be rebuilt on the coefficients of the fit: a term
# without design column of its own (`tt()`, `frailty()`, `ridge()` of a
# coxph) is dropped from it, or its columns do not match.
.type3_unbuilt <- list(
  chi2 = NA_real_,
  df = 0L,
  reason = paste0(
    "its Type III design (factors coded to sum to zero) cannot be ",
    "rebuilt on the coefficients of this model (`partial_type = \"II\"` ",
    "tests it)"
  )
)

# The HTZ test of `clubSandwich::Wald_test()` (approximate Hotelling's
# T^2, with the df of the cluster-robust matrix `V`) of the hypothesis
# `constraints`, as the nested change test and the partial F of an lm
# under a clubSandwich matrix compute it. list(f, chi2, df1, df2, p) in
# the shape of nested_wald_change(), NULL when the test fails.
.htz_wald_test <- function(fit, constraints, V) {
  wt <- tryCatch(
    clubSandwich::Wald_test(
      fit,
      constraints = constraints,
      vcov = V,
      test = "HTZ"
    ),
    error = function(e) NULL
  )
  if (!is.data.frame(wt) || nrow(wt) < 1L) {
    return(NULL)
  }
  list(
    f = as.numeric(wt$Fstat[1L]),
    chi2 = NA_real_,
    df1 = as.numeric(wt$df_num[1L]),
    df2 = as.numeric(wt$df_denom[1L]),
    p = as.numeric(wt$p_val[1L])
  )
}

# The reason of a term whose columns the other terms span (`z = 2 * x`
# beside `x`): the model without it is the same model.
.partial_no_coef_reason <-
  "the refit without it changes no estimable coefficient"

# TRUE when the other terms of its Type II pair span the columns of
# `term_label` in the design `mm`.
.term_in_other_columns <- function(fit, mm, term_label) {
  masks <- type2_nested_column_masks(
    stats::terms(fit),
    attr(mm, "assign"),
    term_label
  )
  qr(mm[, masks$keep_with, drop = FALSE])$rank ==
    qr(mm[, masks$keep_base, drop = FALSE])$rank
}

# ---- Public-internal entry point ------------------------------------------

extract_partial_effect_rows <- function(
  fit,
  ci_level,
  show_columns,
  model_id,
  outcome,
  vcov_matrix = NULL
) {
  # `vcov_matrix`: the robust (or resampled) variance of the coefficient
  # rows, NULL under the model's own. With it the term-level test is the
  # Wald test of that variance (`.term_wald_test()`): a likelihood ratio
  # or a classical F next to robust standard errors would test the term
  # under the very assumptions the robust variance drops.
  #
  # glm path: one term-level test per fit -- the F that
  # `anova(reduced, full, test = "F")` reports when the dispersion is
  # estimated (`partial_f`), the likelihood-ratio chi-square otherwise
  # (`partial_chi2`). The other token leaves this fit's cells empty, as
  # in any table that mixes classes; variance-explained tokens were
  # rejected upstream by validate_class_appropriate_tokens. The
  # dispersion is asked once per fit, quietly (its warnings are the
  # coefficient rows').
  if (inherits(fit, "glm")) {
    disp <- suppressWarnings(has_estimated_dispersion(fit))
    token <- if (disp) "partial_f" else "partial_chi2"
    if (!.wants_term_test(show_columns, token)) {
      return(empty_coefs_long())
    }
    return(extract_partial_test_rows_glm(
      fit = fit,
      model_id = model_id,
      outcome = outcome,
      token = token,
      vcov_matrix = vcov_matrix
    ))
  }

  # lm path: variance-explained partition (partial_f2 / partial_eta2 /
  # partial_omega2) and the Type II partial F they are built on
  # (partial_f, the F of `car::Anova(type = 2)`, as for the gaussian glm
  # twin). partial_chi2 was rejected upstream for lm.
  # Map both atomic tokens AND their _ci counterparts to the same
  # underlying long-data computation: `partial_f2_ci` reuses the same
  # CI columns built by `partial_f2`.
  active <- intersect(
    show_columns,
    c(.PARTIAL_VARIANCE_ES_TOKENS, "partial_f")
  )
  if (.wants_term_test(show_columns, "partial_f")) {
    active <- union(active, "partial_f")
  }
  if (length(active) == 0L) {
    return(empty_coefs_long())
  }
  active_tokens <- unique(sub("_ci$", "", active))
  # The F alone needs none of the noncentral-F inversions.
  with_ci <- !identical(active_tokens, "partial_f")

  cf <- stats::coef(fit)
  cf_names <- names(cf)
  mm <- stats::model.matrix(fit)
  assign_idx <- attr(mm, "assign")
  term_labels <- attr(stats::terms(fit), "term.labels")
  if (length(assign_idx) != length(cf_names) || length(term_labels) == 0L) {
    return(empty_coefs_long())
  }

  factor_meta <- detect_factor_term_meta(fit)

  # Cache: one partial-effect computation per unique non-intercept term.
  # Factor coefs (k-1 dummies) and interaction coefs (multi-df) all
  # share the same partial F-test, so caching by term avoids duplicate
  # nested-refit + uniroot() work.
  # An aliased coefficient has no estimate: its dash is not a test undone.
  unique_term_idx <- unique(assign_idx[assign_idx != 0L & !is.na(cf)])
  cache <- setNames(
    vector("list", length(unique_term_idx)),
    as.character(unique_term_idx)
  )
  for (k in unique_term_idx) {
    eff <- compute_partial_effects_for_term(
      fit = fit,
      term_label = term_labels[k],
      ci_level = ci_level,
      with_ci = with_ci,
      type = .partial_type_in_force()
    )
    if (is.null(eff) && .term_in_other_columns(fit, mm, term_labels[k])) {
      .warn_partial_undefined(
        "partial F",
        term_labels[k],
        .partial_no_coef_reason,
        model_id
      )
    }
    # Under a robust variance the partial F is the Wald F of that
    # variance, W / q, as `car::Anova(vcov. = )` reports it; its p-value
    # follows the coefficient tests (.align_wald_f_rows()). The
    # variance-explained partials keep the classical F they are defined
    # from.
    if (!is.null(eff) && !is.null(vcov_matrix)) {
      w <- .robust_term_wald(
        fit,
        term_labels[k],
        vcov_matrix,
        "partial F",
        model_id
      )
      eff$partial_f <- if (!is.null(w)) {
        list(
          estimate = w$chi2 / w$df,
          ci_low = NA_real_,
          ci_high = NA_real_,
          statistic = w$chi2 / w$df,
          p_value = NA_real_
        )
      }
    }
    cache[[as.character(k)]] <- eff
  }

  rows <- list()
  model_term <- character(0)
  for (i in seq_along(cf_names)) {
    term_idx <- assign_idx[i]
    if (term_idx == 0L) {
      next
    } # intercept -- no partial effect
    if (is.na(cf[i])) {
      next
    } # singular coef -- en-dashed by renderer
    eff <- cache[[as.character(term_idx)]]
    if (is.null(eff)) {
      next
    } # focal F unavailable -- renderer en-dashes

    nm <- cf_names[i]
    fmeta <- factor_meta[[nm]]
    for (tok in active_tokens) {
      vals <- eff[[tok]]
      if (is.null(vals)) {
        next
      } # its robust Wald test failed, with a warning
      model_term <- c(model_term, term_labels[term_idx])
      rows[[length(rows) + 1L]] <- build_one_b_row(
        nm = nm,
        model_id = model_id,
        outcome = outcome,
        estimate_type = tok,
        estimate = vals$estimate,
        se = NA_real_,
        ci_low = vals$ci_low,
        ci_high = vals$ci_high,
        statistic = vals$statistic %||% eff$f_obs,
        df = as.double(eff$df1),
        p_value = vals$p_value %||% eff$p_value,
        test_type = "F",
        is_singular = FALSE,
        is_intercept = FALSE,
        is_reference = FALSE,
        factor_term = fmeta$factor_term %||% NA_character_,
        factor_level = fmeta$factor_level %||% NA_character_,
        factor_level_pos = fmeta$factor_level_pos %||% NA_integer_,
        # The second df of the F every row of the term is tested on; the
        # partial F cell prints both, "7.29 (2, 28)".
        df_residual = eff$df_residual
      )
    }
  }
  if (length(rows) == 0L) {
    return(empty_coefs_long())
  }
  # The model term each row is tested with, the key of its p_adjust family.
  out <- do.call(rbind, rows)
  out$model_term <- model_term
  out
}


# The partial F rows of a frame whose F is the Wald F of a robust variance
# (`info$extras$partial_f_test == "wald"`), tested on the distribution of
# the coefficient tests of the same model: F(q, d) when they are t tests
# on d df (the residual df, G - 1, or the `df` of the table), and
# W / q against chi^2(q) / q, F(q, Inf), when they are z tests, as Stata's
# `test` after the same estimation. Called by the lm / glm builder and
# again after `df` has tested the coefficients anew (.apply_df_to_frame()).
# The statistic stays W / q (computed by the extractor); only its
# distribution follows the coefficients, and its p-value is computed here
# alone (on the residual df the extractor recorded when the coefficient
# tests share no distribution).
#
# The coefficients of an lm, or of a glm whose dispersion is estimated,
# under a clubSandwich matrix (CR0 to CR3, not CR1S) are t tests on
# Satterthwaite df of their own when `df` is not set: the F of a term is
# then the HTZ test of `clubSandwich::Wald_test()`
# (.htz_wald_test()), as the nested change test computes it. For one df it
# is the t test of the coefficient (F = t^2, same df, same p), so the row
# of the term never contradicts the row of the coefficient. A test that
# fails leaves the cells of its term empty, with a warning.
.align_wald_f_rows <- function(frame, model_id = NULL) {
  if (!identical(frame$info$extras$partial_f_test, "wald")) {
    return(frame)
  }
  co <- frame$coefs
  f_rows <- which(co$estimate_type == "partial_f")
  if (!length(f_rows)) {
    return(frame)
  }
  b_rows <- co$estimate_type == "B" &
    !(co$is_ref %in% TRUE) &
    is.finite(co$std_error) &
    co$test_type %in% c("t", "z")
  V <- frame$info$vcov_matrix
  if (
    any(b_rows) &&
      !.df_in_force() &&
      all(co$test_type[b_rows] == "t") &&
      inherits(V, "vcovCR") &&
      !identical(frame$info$vcov_kind, "CR1S")
  ) {
    return(.htz_f_rows(frame, f_rows, V, model_id))
  }
  # Without one distribution shared by the coefficient tests, the residual
  # df the extractor recorded.
  d <- unique(ifelse(co$test_type[b_rows] == "z", Inf, co$df[b_rows]))
  if (length(d) == 1L && !is.na(d) && isTRUE(d >= 1)) {
    co$df_residual[f_rows] <- d
  }
  d <- co$df_residual[f_rows]
  q <- co$df[f_rows]
  f <- co$estimate[f_rows]
  co$p_value[f_rows] <- ifelse(
    is.finite(d),
    stats::pf(f, q, d, lower.tail = FALSE),
    stats::pchisq(f * q, q, lower.tail = FALSE)
  )
  frame$coefs <- co
  frame
}


# The partial F rows `f_rows` of `frame` as HTZ tests of the clubSandwich
# matrix `V`, one per term, on the hypothesis of its Wald test
# (`.term_wald_test()`: Type II or III).
.htz_f_rows <- function(frame, f_rows, V, model_id = NULL) {
  fit <- attr(frame, "fit")
  co <- frame$coefs
  drop <- integer(0)
  for (term in unique(co$model_term[f_rows])) {
    rows <- f_rows[co$model_term[f_rows] %in% term]
    w <- tryCatch(
      .term_wald_test(fit, term, V, .partial_type_in_force()),
      error = function(e) NULL
    )
    L <- w$L
    ht <- if (!is.null(L) && ncol(L) == length(stats::coef(fit))) {
      .htz_wald_test(fit, unname(L), V)
    }
    if (is.null(ht) || !all(is.finite(c(ht$f, ht$df1, ht$df2, ht$p)))) {
      .warn_partial_undefined(
        "partial F",
        term,
        "its HTZ test (approximate Hotelling's T^2 with cluster-robust df) failed",
        model_id
      )
      drop <- c(drop, rows)
      next
    }
    co$estimate[rows] <- ht$f
    co$statistic[rows] <- ht$f
    co$df[rows] <- ht$df1
    co$df_residual[rows] <- ht$df2
    co$p_value[rows] <- ht$p
  }
  if (length(drop)) {
    co <- co[-drop, , drop = FALSE]
  }
  frame$coefs <- co
  frame$info$extras$partial_f_test <- "htz"
  frame
}


# ---- Per-term computation -------------------------------------------------

# Compute the partial F (Type II, or Type III under `type = "III"`) + the
# three effect-size estimands and their CIs for one model term. Returns
# NULL on any failure (nested refit failure, non-finite F, etc.) -- the
# caller skips the term and the renderer en-dashes the corresponding
# cells. `with_ci = FALSE` skips the noncentral-F inversions (the CIs
# come back NA), for a table that asks for the partial F alone.
compute_partial_effects_for_term <- function(
  fit,
  term_label,
  ci_level,
  with_ci = TRUE,
  type = "II"
) {
  fs <- extract_lm_focal_f_stat(fit, term_label, type = type)
  if (is.null(fs) || !is.finite(fs$f_obs) || fs$f_obs < 0) {
    return(NULL)
  }
  f_obs <- fs$f_obs
  df1 <- fs$df1
  df2 <- fs$df2

  p_value <- if (!is.finite(df2) || df2 <= 0) {
    NA_real_
  } else {
    stats::pf(f_obs, df1 = df1, df2 = df2, lower.tail = FALSE)
  }

  # Partial eta^2 closed-form: (F.df1) / (F.df1 + df2)
  eta2 <- if (!is.finite(df2) || df2 <= 0) {
    NA_real_
  } else {
    (f_obs * df1) / (f_obs * df1 + df2)
  }
  # Partial f^2 = eta^2 / (1 - eta^2) = F.df1 / df2
  f2 <- if (!is.finite(eta2) || eta2 >= 1) {
    NA_real_
  } else {
    eta2 / (1 - eta2)
  }
  # Partial omega^2 -- Hays / Olejnik & Algina, via shared helper.
  omega2 <- compute_lm_partial_omega2(fit, fs)

  # CIs -- Steiger 2004 noncentral-F inversion. omega^2 CI uses eta^2 scale
  # bounds (matches effectsize / MBESS convention).
  if (with_ci) {
    ci_eta2 <- compute_omega2_ci_lm(fit, ci_level, term_label, type)
    ci_f2 <- compute_f2_ci_lm(fit, ci_level, term_label, type)
  } else {
    ci_eta2 <- ci_f2 <- c(NA_real_, NA_real_)
  }
  ci_omega2 <- ci_eta2

  list(
    f_obs = f_obs,
    df1 = df1,
    df_residual = df2,
    p_value = p_value,
    partial_f = list(
      estimate = f_obs,
      ci_low = NA_real_,
      ci_high = NA_real_
    ),
    partial_f2 = list(
      estimate = f2,
      ci_low = ci_f2[1],
      ci_high = ci_f2[2]
    ),
    partial_eta2 = list(
      estimate = eta2,
      ci_low = ci_eta2[1],
      ci_high = ci_eta2[2]
    ),
    partial_omega2 = list(
      estimate = omega2,
      ci_low = ci_omega2[1],
      ci_high = ci_omega2[2]
    )
  )
}


# ---- glm path: term-level test via the Type-II nested refits ---------------

# Build the term-level test rows of one glm fit: `partial_chi2` (the
# likelihood-ratio chi-square) or `partial_f` (the F of a glm whose
# dispersion is estimated). One row per non-intercept coef; factor terms
# emit one row per non-reference dummy, all sharing the same term-level
# statistic (the renderer collapses to a single display per term via
# the same factor-term grouping used for partial_f2). The df column
# carries the term's q; the residual df of the F, the model's, goes in
# df_residual.
extract_partial_test_rows_glm <- function(
  fit,
  model_id,
  outcome,
  token = "partial_chi2",
  vcov_matrix = NULL
) {
  is_f <- identical(token, "partial_f")
  type <- .partial_type_in_force()
  undefined <- function(stat, term) {
    function(reason) .warn_partial_undefined(stat, term, reason, model_id)
  }
  compute <- if (!is.null(vcov_matrix)) {
    # A robust variance: the Wald test of that variance, the chi-square
    # itself or W / q for the F, whose p-value follows the coefficient
    # tests (.align_wald_f_rows(), on the residual df by default).
    function(fit, term_label) {
      w <- .robust_term_wald(
        fit,
        term_label,
        vcov_matrix,
        if (is_f) "partial F" else "partial chi-squared",
        model_id
      )
      if (is.null(w)) {
        return(NULL)
      }
      list(
        chi2 = w$chi2,
        f = w$chi2 / w$df,
        df = as.integer(w$df),
        df_residual = stats::df.residual(fit),
        p_value = if (is_f) {
          NA_real_
        } else {
          stats::pchisq(w$chi2, w$df, lower.tail = FALSE)
        }
      )
    }
  } else if (is_f) {
    # The dispersion of the full model, read once for every term.
    phi <- .glm_dispersion_quiet(fit)
    function(fit, term_label) {
      compute_partial_f_for_term(
        fit,
        term_label,
        phi = phi,
        type = type,
        on_fail = undefined("partial F", term_label)
      )
    }
  } else {
    function(fit, term_label) {
      compute_partial_chi2_for_term(
        fit,
        term_label,
        type = type,
        on_fail = undefined("partial chi-squared", term_label)
      )
    }
  }
  cf <- stats::coef(fit)
  cf_names <- names(cf)
  mm <- stats::model.matrix(fit)
  assign_idx <- attr(mm, "assign")
  term_labels <- attr(stats::terms(fit), "term.labels")
  if (length(assign_idx) != length(cf_names) || length(term_labels) == 0L) {
    return(empty_coefs_long())
  }

  factor_meta <- detect_factor_term_meta(fit)

  # An aliased coefficient has no estimate: its dash is not a test undone.
  unique_term_idx <- unique(assign_idx[assign_idx != 0L & !is.na(cf)])
  cache <- setNames(
    vector("list", length(unique_term_idx)),
    as.character(unique_term_idx)
  )
  for (k in unique_term_idx) {
    cache[[as.character(k)]] <- compute(
      fit = fit,
      term_label = term_labels[k]
    )
  }

  rows <- list()
  model_term <- character(0)
  for (i in seq_along(cf_names)) {
    term_idx <- assign_idx[i]
    if (term_idx == 0L) {
      next
    }
    if (is.na(cf[i])) {
      next
    }
    eff <- cache[[as.character(term_idx)]]
    if (is.null(eff)) {
      next
    }

    nm <- cf_names[i]
    fmeta <- factor_meta[[nm]]
    stat <- if (is_f) eff$f else eff$chi2
    rows[[length(rows) + 1L]] <- build_one_b_row(
      nm = nm,
      model_id = model_id,
      outcome = outcome,
      estimate_type = token,
      estimate = stat,
      se = NA_real_,
      ci_low = NA_real_,
      ci_high = NA_real_,
      statistic = stat,
      df = as.double(eff$df),
      p_value = eff$p_value,
      test_type = if (is_f) "F" else "X2",
      is_singular = FALSE,
      is_intercept = FALSE,
      is_reference = FALSE,
      factor_term = fmeta$factor_term %||% NA_character_,
      factor_level = fmeta$factor_level %||% NA_character_,
      df_residual = if (is_f) eff$df_residual else NA_real_
    )
    model_term <- c(model_term, term_labels[term_idx])
  }
  if (length(rows) == 0L) {
    return(empty_coefs_long())
  }
  out <- do.call(rbind, rows)
  out$model_term <- model_term
  out
}


# ---- Phase 7c18: Type-II Wald chi^2 for mixed-effects fits --------------
#
# For each non-intercept term (numeric or factor), compute the joint
# Wald chi^2 test of the term's fixed-effect coefficients under the
# marginality-respecting Type-II hypothesis of `car::Anova(type = 2)`
# (car's `Anova_II_mer` mechanics): the tested rows span the
# V-orthogonal complement of any higher-order relative of the focal
# term (A:B is projected out when testing A), so main effects under
# interactions are invariant to the factor coding (treatment / sum /
# Helmert). When no relative contains the term -- additive models and
# highest-order terms -- the hypothesis matrix reduces to the identity
# block of the term's own coefficients and the statistic is the plain
# block Wald
#
#     chi^2(k) = beta_hat[term]' * V[term, term]^{-1} * beta_hat[term]
#
# where k is the number of coefficients spanned by the term (1 for a
# numeric / Boolean, k-1 for a k-level factor) and V is the vcov of the
# coefficient rows: model-based by default, the robust matrix under a
# robust `vcov` (`vcov_matrix`), in the hypothesis matrix as in the
# quadratic form, as `car::Anova(type = 2, vcov. = V)` does.
#
# Convention note: SAS PROC MIXED / SPSS GENLINMIXED / Stata `mixed,
# testparm` and `lmerTest::anova()` report Type-III tests by default.
# spicy deliberately follows the Type-II convention instead, for
# coherence with the lm partial F and the glm partial LRT (see
# `type2_nested_column_masks()` in R/lm_compute.R for the shared
# containment logic). The two conventions coincide for models without
# interactions, so those outputs match this column there.
#
# Engine support:
#   * lmer / glmer / glmmTMB: standard `model.matrix(fit)` + `vcov(fit)`.
#     The fixed-effect coefficient vector aligns 1-to-1 with
#     model.matrix columns via attr(., "assign").
#   * nlme::lme: model.matrix uses nlme::getData(fit), in the same
#     column order as fixef(fit).
#
# Returns a frame-schema data.frame ready to rbind onto coefs (same
# columns as the AME helper's output) with estimate_type = "partial_chi2".

# Internal: Type-II Wald hypothesis matrix for one focal term,
# replicating car's `Anova_II_mer` / `ConjComp` mechanics. `rel_cols`
# indexes the coefficients of the higher-order relatives, `focal_cols`
# those of the focal term, in a length-`p` coefficient vector with
# covariance `V`. Without relatives the matrix is the identity block of
# the focal coefficients (the plain block Wald). With relatives, the
# rows form a basis of the V-orthogonal complement of the relatives'
# identity rows within the span of { relatives + focal } rows; the
# quadratic form is invariant to the basis choice, so the statistic
# matches `car::Anova(type = 2)` for any factor coding.
type2_wald_hypothesis_matrix <- function(p, rel_cols, focal_cols, V) {
  I_p <- diag(p)
  L2 <- I_p[c(rel_cols, focal_cols), , drop = FALSE]
  if (length(rel_cols) == 0L) {
    return(L2)
  }
  L1 <- I_p[rel_cols, , drop = FALSE]
  # car:::ConjComp(t(L1), t(L2), V): QR of L2 %*% V %*% t(L1).
  xq <- qr(L2 %*% V %*% t(L1))
  L <- if (xq$rank == 0L) {
    L2 # nocov: identity rows of distinct coefficients are never rank-0
  } else {
    t(t(L2) %*% qr.Q(xq, complete = TRUE)[, -seq_len(xq$rank), drop = FALSE])
  }
  L[!apply(L, 1L, function(x) all(x == 0)), , drop = FALSE]
}

# `kr_f = TRUE`: the Kenward-Roger F of each term instead of its Wald
# chi-square, on the same hypothesis (.kr_f_test()), `vcov_matrix` being
# the adjusted matrix.
.compute_partial_chi2_rows_for_mixed <- function(
  fit,
  vcov_matrix = NULL,
  kr_f = FALSE,
  model_id = NULL
) {
  fixed_form <- tryCatch(
    if (inherits(fit, "glmmTMB")) {
      stats::formula(fit, fixed.only = TRUE, component = "cond")
    } else if (inherits(fit, c("lmerMod", "glmerMod"))) {
      stats::formula(.re_nobars(stats::formula(fit)))
    } else {
      stats::formula(fit)
    },
    error = function(e) NULL
  )
  if (is.null(fixed_form)) {
    return(NULL) # nocov
  }

  bhat <- tryCatch(
    if (inherits(fit, "glmmTMB")) {
      # glmmTMB::fixef returns a list with $cond / $zi / $disp slots;
      # the $cond element is the named numeric for the conditional model.
      cond <- glmmTMB::fixef(fit)$cond
      setNames(as.numeric(cond), names(cond))
    } else if (inherits(fit, c("lmerMod", "glmerMod"))) {
      lme4::fixef(fit)
    } else {
      nlme::fixef(fit)
    },
    error = function(e) NULL
  )
  if (is.null(bhat) || length(bhat) == 0L) {
    return(NULL) # nocov
  }

  V <- tryCatch(
    {
      v <- if (inherits(fit, "merMod")) .merMod_vcov(fit) else stats::vcov(fit)
      # glmmTMB::vcov returns an S3 object of class c("vcov.glmmTMB",
      # "matrix") -- the $cond slot is accessible via `$cond` /
      # `[["cond"]]`. lme4 / nlme return a plain matrix-like object.
      if (inherits(fit, "glmmTMB")) {
        v_cond <- tryCatch(v$cond, error = function(e) NULL)
        if (is.null(v_cond)) {
          v_cond <- tryCatch(v[["cond"]], error = function(e) NULL) # nocov: v$cond never NULL for glmmTMB
        }
        if (!is.null(v_cond)) v <- v_cond
      }
      as.matrix(v)
    },
    error = function(e) NULL
  )
  if (is.null(V) || nrow(V) != length(bhat)) {
    return(NULL) # nocov
  }
  # A coefficient glmmTMB maps out -- the intercept of the ordinal family,
  # fixed at 0 because the cut-points carry the location -- has an all-NA
  # row in vcov(). It is a constant: variance and covariances 0, which
  # keeps the NA out of every other term's quadratic form.
  fixed_par <- apply(is.na(V), 1L, all)
  V[fixed_par, ] <- 0
  V[, fixed_par] <- 0
  # The robust matrix of the coefficient rows, read against the model's
  # own. glmmTMB's sandwich covers every fixed parameter: the conditional
  # block is tested.
  ref <- NULL
  if (!is.null(vcov_matrix)) {
    ref <- V
    V <- as.matrix(vcov_matrix)[names(bhat), names(bhat), drop = FALSE]
    V[fixed_par, ] <- 0
    V[, fixed_par] <- 0
  }

  # The design of the fit itself for lme4 and glmmTMB, so that a user
  # contrast is the one tested. The design of an lme is rebuilt from its
  # data (nlme completes a contrast of too few columns before it fits).
  mm <- tryCatch(
    if (inherits(fit, "merMod")) {
      lme4::getME(fit, "X")
    } else if (inherits(fit, "glmmTMB")) {
      glmmTMB::getME(fit, "X")
    } else {
      stats::model.matrix(fixed_form, data = .nlme_get_data(fit))
    },
    error = function(e) NULL
  )
  # The data of an lme that cannot be found, or a column lme4 dropped:
  # no test.
  if (
    is.null(mm) ||
      ncol(mm) != length(bhat) ||
      length(attr(mm, "assign")) != ncol(mm)
  ) {
    return(NULL)
  }

  assign_idx <- attr(mm, "assign")
  trm <- stats::terms(fixed_form)
  term_labels <- attr(trm, "term.labels")
  if (
    is.null(assign_idx) || is.null(term_labels) || length(term_labels) == 0L
  ) {
    return(NULL)
  }

  factor_meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) {
    list()
  })

  # Type III: the coefficients carried to the sum-to-zero design, from the
  # design the fit estimated them on. The design of an `lme` is rebuilt
  # with its contrasts and checked against its population-level fitted
  # values, those of the rows it was fitted on (`fitted()` pads them to
  # the data under `na.action = na.exclude`).
  type3 <- identical(.partial_type_in_force(), "III")
  if (type3) {
    sum3 <- tryCatch(
      {
        td <- .type3_terms_data(fit)
        x_fit <- if (inherits(fit, "lme")) {
          x <- stats::model.matrix(
            td$terms,
            td$data,
            contrasts.arg = fit$contrasts
          )
          fx <- fit$fitted[, "fixed"]
          # Defensive: the design is that of the fit, rebuilt from its own
          # data and contrasts; no fit is known that fails the check.
          if (
            length(fx) != nrow(x) ||
              max(abs(drop(x %*% bhat) - fx)) > 1e-6 * max(1, abs(fx))
          ) {
            NULL # nocov
          } else {
            x
          }
        } else {
          lme4::getME(fit, "X")
        }
        if (is.null(x_fit)) {
          NULL # nocov
        } else {
          .type3_coefs(bhat, V, x_fit, td$terms, td$data)
        }
      },
      error = function(e) NULL
    )
    # Defensive: reached only through the guards marked above. A user
    # contrast of fewer columns stops earlier, at the column count of `mm`.
    if (is.null(sum3)) {
      return(NULL) # nocov
    }
  }

  unique_terms <- unique(assign_idx[assign_idx != 0L])
  chi2_cache <- list()
  for (k in unique_terms) {
    cols <- which(assign_idx == k)
    # The Type II hypothesis projects out the higher-order relatives of the
    # focal term, via the shared containment logic (.type2_wald()).
    res <- tryCatch(
      if (type3) {
        ref3 <- if (!is.null(ref)) sum3$m %*% ref %*% t(sum3$m)
        w <- .type3_wald(sum3$b, sum3$V, sum3$assign, k, ref3)
        list(
          chi2 = w$stat %||% NA_real_,
          df = w$df %||% length(cols),
          L = sum3$m[sum3$assign == k, , drop = FALSE]
        )
      } else {
        .type2_wald(bhat, V, trm, assign_idx, k, ref)
      },
      error = function(e) list(chi2 = NA_real_, df = length(cols))
    )
    chi2_val <- res$chi2
    df_val <- res$df
    kr <- if (kr_f && is.finite(chi2_val)) {
      .kr_f_test(fit, res$L, vcov_matrix)
    }
    if (!is.finite(if (is.null(kr)) chi2_val else kr$p)) {
      .warn_partial_undefined(
        if (kr_f) "partial F" else "partial chi-squared",
        term_labels[k],
        if (is.null(kr)) {
          .wald_singular_reason
        } else {
          "its Kenward-Roger F could not be computed"
        },
        model_id
      )
      next
    }
    if (!is.null(kr)) {
      chi2_cache[[as.character(k)]] <- list(
        chi2 = kr$f,
        df = kr$df1,
        df_residual = kr$df2,
        p_value = kr$p
      )
      next
    }
    chi2_cache[[as.character(k)]] <- list(
      chi2 = chi2_val,
      df = df_val,
      p_value = stats::pchisq(chi2_val, df = df_val, lower.tail = FALSE)
    )
  }

  .partial_chi2_rows(bhat, assign_idx, chi2_cache, term_labels, factor_meta)
}

# The partial chi-square rows of the coefficients `b`, whose term indices
# are `asgn`, from the tests `tests` of each term (list(chi2, df, p_value),
# by term index): one row per coefficient of a tested term, in the frame
# schema. NULL when no term is tested. Shared by the mixed models and
# coxph, survreg and polr. A test with a `df_residual` is an F, whose rows
# carry both df.
.partial_chi2_rows <- function(b, asgn, tests, labels, factor_meta) {
  rows <- list()
  for (i in seq_along(b)) {
    eff <- if (!is.na(asgn[i]) && asgn[i] != 0L) {
      tests[[as.character(asgn[i])]]
    }
    if (is.null(eff) || is.na(b[i])) {
      next
    }
    is_f <- !is.null(eff$df_residual)
    nm <- names(b)[i]
    fmeta <- factor_meta[[nm]]
    rows[[length(rows) + 1L]] <- data.frame(
      term = nm,
      parent_var = fmeta$factor_term %||% nm,
      label = fmeta$factor_level %||% nm,
      factor_level_pos = as.integer(fmeta$factor_level_pos %||% NA_integer_),
      is_ref = FALSE,
      estimate_type = if (is_f) "partial_f" else "partial_chi2",
      estimate = eff$chi2,
      std_error = NA_real_,
      df = as.numeric(eff$df),
      statistic = eff$chi2,
      p_value = eff$p_value,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      test_type = if (is_f) "F" else "X2",
      model_term = labels[asgn[i]],
      stringsAsFactors = FALSE
    )
    if (is_f) {
      rows[[length(rows)]]$df_residual <- eff$df_residual
    }
  }
  if (length(rows) == 0L) {
    return(NULL)
  }
  do.call(rbind, rows)
}

# `coefs` with the term-level rows `rows` appended, the columns the rows
# lack filled with NA, and `model_term` (the key of the p_adjust family of
# a term-level row) NA on the coefficient rows.
.bind_partial_rows <- function(coefs, rows) {
  coefs$model_term <- rep(NA_character_, nrow(coefs))
  for (col in setdiff(colnames(coefs), colnames(rows))) {
    rows[[col]] <- coefs[[col]][NA_integer_]
  }
  rbind(coefs, rows[, colnames(coefs), drop = FALSE])
}


# Append Wald chi^2 partial-effect rows to a frame's coefs when
# `partial_chi2` or `partial_p` is in show_columns. No-op otherwise. Mirrors the
# AME-attach helper in regression_ame.R. `vcov_matrix` is the robust
# matrix of the coefficient rows (NULL under the model-based default).
# `kr = TRUE` (the Kenward-Roger matrix): `partial_f` adds the F of that
# method. `partial_p` is the p-value of that F, also when both statistics
# are shown (.partial_p_rows()), and the one of the chi-square only when
# `partial_chi2` is the one statistic shown.
.attach_partial_chi2_to_frame_coefs <- function(
  coefs,
  fit,
  show_columns,
  vcov_matrix = NULL,
  kr = FALSE,
  model_id = NULL
) {
  p <- "partial_p" %in% show_columns
  chi2 <- "partial_chi2" %in% show_columns
  f <- kr && ("partial_f" %in% show_columns || (p && !chi2))
  for (is_f in c(if (f) TRUE, if (chi2 || (p && !f)) FALSE)) {
    rows <- .compute_partial_chi2_rows_for_mixed(
      fit,
      vcov_matrix,
      is_f,
      model_id
    )
    if (!is.null(rows)) {
      coefs <- .rbind_union(coefs, rows)
    }
  }
  coefs
}


# ---- coxph, survreg, polr: term-level chi-square ----------------------------
#
# The test of a term of a model fitted by maximum (partial) likelihood:
#
#   * under the model's own variance, the Type II likelihood-ratio test,
#     by refitting the model without the term and its higher-order
#     relatives, and without the relatives alone when it has some, as
#     `car::Anova(type = 2, test.statistic = "LR")` (and `drop1(test =
#     "Chisq")` for an additive model). The refit is the fit's own call
#     with the reduced formula, on the rows of the full model, so strata,
#     clusters, weights, ties, offsets, the distribution and `subset` are
#     those of the fit;
#   * under a robust variance (a `cluster` or `robust = TRUE` of the fit,
#     or `vcov`), and for every Type III test, the Wald test of that
#     variance (`.term_wald_test()`), as for the mixed models.
#
# A refit that fails or warns (no convergence, an infinite coefficient)
# leaves the cell of its term empty and says so in a warning: no Wald
# test stands in for it.

# The robust matrix of `vcov` for a frame whose term tests read it, NULL
# under the model's own variance or when no term test is shown (the
# coefficient rows then compute it themselves).
.partial_chi2_vcov <- function(fit, vcov, cluster, show_columns) {
  if (!.wants_term_test(show_columns, "partial_chi2") || .is_model_vcov(vcov)) {
    return(NULL)
  }
  compute_model_vcov(fit, type = vcov, cluster = cluster)
}

# Attach the rows of `partial_chi2` to the coefficient rows of a coxph,
# survreg or polr frame. `vcov_matrix`: the robust matrix of `vcov`, NULL
# under the fit's own variance. Returns the coefficient rows and the test
# ("lrt" or "wald") the note names.
.attach_partial_chi2_ml <- function(
  coefs,
  fit,
  show_columns,
  vcov_matrix = NULL,
  model_id = "M1"
) {
  if (!.wants_term_test(show_columns, "partial_chi2")) {
    return(list(coefs = coefs, test = NULL))
  }
  type <- .partial_type_in_force()
  own_robust <- inherits(fit, c("coxph", "survreg")) &&
    !is.null(fit$naive.var)
  wald <- !is.null(vcov_matrix) || own_robust || identical(type, "III")
  V <- if (wald) vcov_matrix %||% stats::vcov(fit)
  test <- if (wald) "wald" else "lrt"
  b <- stats::coef(fit)
  trm <- stats::terms(fit)
  labels <- attr(trm, "term.labels")
  asgn <- tryCatch(.coef_term_assign(fit, b), error = function(e) NULL)
  if (is.null(asgn)) {
    # A survreg or polr fitted inside a function on a local data frame:
    # its design cannot be rebuilt from where the table is made.
    .warn_ml_model_undefined(model_id, .ml_data_unreachable)
    return(list(coefs = coefs, test = test))
  }
  # The likelihood ratios compare refits, made by one path: the model is
  # refitted first, whole, by that path. Its warnings are the model's own,
  # which every reduced refit repeats; its log-likelihood must be the
  # fit's, or the data have changed since the fit.
  ref <- NULL
  if (!wald) {
    ref <- .ml_refit_without(fit, character(0), reference = TRUE)
    why <- ref$reason %||% .ml_reference_mismatch(fit, ref$fit)
    if (!is.null(why)) {
      .warn_ml_model_undefined(model_id, why, hint = attr(why, "hint"))
      return(list(coefs = coefs, test = test))
    }
  }
  terms_k <- unique(asgn[!is.na(asgn) & asgn != 0L & !is.na(b)])
  tests <- list()
  for (k in terms_k) {
    res <- if (wald) {
      w <- tryCatch(
        .term_wald_test(fit, labels[k], V, type),
        error = function(e) NULL
      )
      if (is.null(w) || !is.finite(w$chi2)) {
        list(reason = w$reason %||% .wald_singular_reason)
      } else {
        w
      }
    } else {
      .ml_type2_lrt(fit, trm, asgn, labels[k], ref)
    }
    if (!is.null(res$reason)) {
      .warn_partial_undefined(
        "partial chi-squared",
        labels[k],
        res$reason,
        model_id
      )
      next
    }
    tests[[as.character(k)]] <- list(
      chi2 = res$chi2,
      df = res$df,
      p_value = stats::pchisq(res$chi2, res$df, lower.tail = FALSE)
    )
  }
  factor_meta <- tryCatch(detect_factor_term_meta(fit), error = function(e) {
    list()
  })
  rows <- .partial_chi2_rows(b, asgn, tests, labels, factor_meta)
  if (is.null(rows)) {
    return(list(coefs = coefs, test = test))
  }
  list(coefs = .bind_partial_rows(coefs, rows), test = test)
}

# The reason a term-level test of a model whose data cannot be reached is
# not computed.
.ml_data_unreachable <- paste0(
  "the data of the model cannot be reached from here; fit the model ",
  "where its data is visible (not on a data frame local to a function)"
)

# The warning of a model none of whose partial chi-squares is computed,
# for the reason `reason`.
.warn_ml_model_undefined <- function(model_id, reason, hint = NULL) {
  spicy_warn(
    c(
      sprintf(
        "The partial chi-squared of %s is not computed: %s.",
        .partial_model(model_id),
        reason
      ),
      "i" = hint,
      "i" = "Its cells are left empty."
    ),
    class = "spicy_undefined_stat"
  )
}

# The relative gap between the log-likelihood of the reference refit and
# that of the fit beyond which the data are taken to have changed since
# the fit. It is set by the stopping rule of the optimizer, measured as
# the gap between two paths to the maximum: each model refitted from its
# default start and from five starts perturbed by 1e-3 (2026-12-09).
# The Newton-Raphson of coxph and survreg (tobit included) gave at most
# 2e-15 on four models: 1e-9. The BFGS of polr stops short of the
# maximum, at most 2.3e-7 on three models (integer weights, non-integer
# weights, an interaction), so a polr fitted on another machine or under
# another MASS can differ by that much: 1e-5, a factor 40. For a polr the
# guard therefore sees a change of the data only when it moves the
# log-likelihood by more than 1e-5 of its value. A changed column gives
# 1e-2 and more.
.ml_reference_tol <- function(fit) {
  if (inherits(fit, "polr")) 1e-5 else 1e-9
}

# NULL when the refit `ref` of the whole model reproduces the
# log-likelihood of `fit`; otherwise the reason, with the hint of data
# that are not those of the fit (.hint_data_modified()).
.ml_reference_mismatch <- function(fit, ref) {
  ll_fit <- as.numeric(stats::logLik(fit))
  ll_ref <- as.numeric(stats::logLik(ref))
  if (
    is.finite(ll_ref) &&
      abs(ll_ref - ll_fit) <= .ml_reference_tol(fit) * max(1, abs(ll_fit))
  ) {
    return(NULL)
  }
  structure(
    sprintf(
      paste0(
        "the data of the fit are no longer those it was fitted on (its ",
        "refit has log-likelihood %s, the fit %s)"
      ),
      format(ll_ref, digits = 8L),
      format(ll_fit, digits = 8L)
    ),
    hint = .hint_data_modified()
  )
}

# The number of coefficients a fit estimates: its aliased coefficients
# (NA) are not parameters, though the log-likelihood of a survreg counts
# them in its "df".
.ml_n_estimated <- function(fit) {
  sum(!is.na(stats::coef(fit)))
}

# The normal form of a warning, for the comparison of the warnings of a
# reduced refit with those of the reference: whitespace collapsed and
# every number, or list of numbers, written "#", so that "Loglik
# converged before variable 1,2" and "... variable 2" (the numbering moves
# with the terms removed) are one warning.
.ml_warning_key <- function(x) {
  gsub("[0-9]+([ ,]+[0-9]+)*", "#", gsub("\\s+", " ", trimws(x)))
}

# The Type II likelihood-ratio test of `term_label`: the fit refitted
# without the term and its higher-order relatives against the reference
# refit of the whole model `ref` (or, when relatives contain the term,
# against the refit without the relatives alone). Its df is the number of
# coefficients the larger refit estimates beyond the smaller one.
# list(chi2, df), or list(reason) when a refit fails or the ratio is
# negative beyond rounding (a refit that fits better than the larger
# model: that model did not reach its maximum).
.ml_type2_lrt <- function(fit, trm, asgn, term_label, ref) {
  masks <- type2_nested_column_masks(trm, asgn[!is.na(asgn)], term_label)
  labels <- attr(trm, "term.labels")
  k <- match(term_label, labels)
  rel <- setdiff(unique(asgn[!is.na(asgn)][!masks$keep_with]), k)
  base <- .ml_refit_without(fit, labels[c(k, rel)], ref$warnings)
  if (!is.null(base$reason)) {
    return(base)
  }
  with <- if (length(rel)) {
    .ml_refit_without(fit, labels[rel], ref$warnings)
  } else {
    ref
  }
  if (!is.null(with$reason)) {
    return(with)
  }
  ll_base <- as.numeric(stats::logLik(base$fit))
  ll_with <- as.numeric(stats::logLik(with$fit))
  df <- .ml_n_estimated(with$fit) - .ml_n_estimated(base$fit)
  chi2 <- 2 * (ll_with - ll_base)
  if (!is.finite(chi2) || !isTRUE(df >= 1)) {
    return(list(reason = .partial_no_coef_reason))
  }
  # Rounding of the optimizers: 1e-6 of the log-likelihood.
  if (chi2 < -1e-6 * max(1, abs(ll_with))) {
    return(list(
      reason = sprintf(
        paste0(
          "its likelihood ratio is negative (%s): the refit without it ",
          "fits better than the model with it, which did not reach its ",
          "maximum"
        ),
        format(chi2, digits = 3L)
      )
    ))
  }
  list(chi2 = max(0, chi2), df = df)
}

# Refit a coxph, survreg or polr fit without the terms `drop`, through its
# own call, on the rows the fit used: a term whose missing values excluded
# rows must not give them back. list(fit, warnings) or list(reason).
# `reference = TRUE` refits the whole model (`drop` empty) and keeps its
# warnings, the model's own. A reduced refit fails on an error, or on a
# warning the reference does not give (`ref_warnings`, compared in their
# normal form, .ml_warning_key()).
.ml_refit_without <- function(
  fit,
  drop,
  ref_warnings = character(0),
  reference = FALSE
) {
  fail <- function(msg) {
    list(reason = sprintf("the refit without it failed (%s)", msg))
  }
  if (inherits(fit, "coxph.penal")) {
    return(list(
      reason = paste0(
        "the model has a penalized term, whose likelihood has no ",
        "likelihood-ratio test"
      )
    ))
  }
  cl <- stats::getCall(fit)
  env <- environment(stats::formula(fit)) %||% globalenv()
  f_old <- stats::formula(fit)
  if (inherits(fit, "tobit")) {
    # The formula of the tobit() call: the fit's own wraps the response in
    # the Surv() that tobit() builds.
    f_old <- tryCatch(
      stats::as.formula(eval(cl$formula, env)),
      error = function(e) NULL
    )
    if (is.null(f_old)) {
      # AER::tobit() writes the formula itself in its call, which then
      # always evaluates.
      return(list(reason = .ml_data_unreachable)) # nocov
    }
  }
  f_new <- if (length(drop)) {
    stats::update.formula(
      f_old,
      stats::as.formula(
        paste(". ~ . -", paste(drop, collapse = " - ")),
        env = env
      )
    )
  } else {
    f_old
  }
  environment(f_new) <- env
  rows <- tryCatch(
    {
      used <- rownames(stats::model.frame(fit))
      data <- if (!is.null(cl$data)) eval(cl$data, env)
      if (is.null(data)) as.integer(used) else match(used, rownames(data))
    },
    error = function(e) NULL
  )
  if (is.null(rows)) {
    return(list(reason = .ml_data_unreachable))
  }
  if (anyNA(rows)) {
    return(list(
      reason = structure(
        "the rows of the fit are no longer in its data",
        hint = .hint_data_modified()
      )
    ))
  }
  cl$formula <- f_new
  cl$subset <- rows
  if (length(drop)) {
    cl <- .ml_restrict_start(cl, fit, drop, env)
  }
  cl[[1L]] <- if (inherits(fit, "coxph")) {
    quote(survival::coxph)
  } else if (inherits(fit, "tobit")) {
    # Its own call: `left` and `right` are arguments of AER::tobit().
    quote(AER::tobit)
  } else if (inherits(fit, "survreg")) {
    quote(survival::survreg)
  } else {
    cl$Hess <- FALSE
    quote(MASS::polr)
  }
  warned <- NULL
  refit <- tryCatch(
    withCallingHandlers(
      eval(cl, env),
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  if (inherits(refit, "error")) {
    return(
      if (reference) {
        list(
          reason = sprintf(
            "the refit of the model failed (%s)",
            conditionMessage(refit)
          )
        )
      } else {
        fail(conditionMessage(refit))
      }
    )
  }
  if (inherits(fit, "polr") && isTRUE(refit$convergence > 0)) {
    warned <- c(warned, "no convergence")
  }
  if (!reference) {
    new <- warned[
      !.ml_warning_key(warned) %in% .ml_warning_key(ref_warnings)
    ]
    if (length(new)) {
      return(fail(new[[1L]]))
    }
  }
  list(fit = refit, warnings = warned)
}

# The call `cl` of a refit without the terms `drop`, its starting values
# (`init` of coxph and survreg, `start` of polr) restricted to the
# coefficients the refit keeps: the full vector has the length of the
# model, and the refit stops on it. The values that follow the
# coefficients stay (the thresholds of a polr, the log-scale of a
# survreg). When the restriction is not sure (values that cannot be
# evaluated, unexpected length, names that are not those of the
# coefficients, a term not found), the refit starts from its default.
.ml_restrict_start <- function(cl, fit, drop, env) {
  arg <- if (inherits(fit, "polr")) "start" else "init"
  if (is.null(cl[[arg]])) {
    return(cl)
  }
  sv <- tryCatch(eval(cl[[arg]], env), error = function(e) NULL)
  b <- stats::coef(fit)
  p <- length(b)
  asgn <- tryCatch(.coef_term_assign(fit, b), error = function(e) NULL)
  k_drop <- match(drop, attr(stats::terms(fit), "term.labels"))
  extra <- if (inherits(fit, "polr")) {
    length(fit$zeta)
  } else if (inherits(fit, "survreg") && length(sv) > p) {
    length(fit$scale)
  } else {
    0L
  }
  sure <- is.numeric(sv) &&
    length(sv) == p + extra &&
    length(asgn) == p &&
    !anyNA(k_drop) &&
    (is.null(names(sv)) || identical(names(sv)[seq_len(p)], names(b)))
  if (!sure) {
    cl[[arg]] <- NULL
    return(cl)
  }
  keep <- is.na(asgn) | !asgn %in% k_drop
  cl[[arg]] <- c(sv[seq_len(p)][keep], sv[-seq_len(p)])
  cl
}
