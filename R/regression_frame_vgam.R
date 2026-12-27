# ---------------------------------------------------------------------------
# as_regression_frame() method for VGAM::vglm() fits (vector generalized
# linear models).
#
# A vglm fit is an S4 object with one linear predictor per parameter of its
# family: M equations over one design. Each column of the design enters them
# through its constraint matrix (`VGAM::constraints()`), M rows and one
# column per coefficient: the identity for a separate effect in each
# equation, a column of 1 for one effect common to all (`parallel = TRUE`).
#
# Two readings:
#   * the generic one, for every family: the effects common to all the
#     equations first, then one group of rows per linear predictor, headed
#     by the name VGAM gives it ("loglink(size)");
#   * the named families (.vglm_kind()), whose model another class of spicy
#     already shows: the thresholds and nominal terms of an ordinal model,
#     the category columns of a multinomial one, the rate ratios and theta
#     of a count model. A fit of such a family whose constraints do not
#     give that layout takes the generic one.
#
# The numbers are those of `summary(fit)`: the estimates as estimated (no
# sign is flipped, the note says what is modelled), the standard errors of
# the expected information, the z tests. `df.residual()` counts n * M - p
# and is never read.
#
# The common code reads fits as S3 lists (`fit$call`, `stats::nobs(fit)`),
# so the fit goes through it as a view, `spicy_vglm`: a list with the call,
# the terms and the levels the fit holds, and methods of its own for the
# generics of stats. VGAM's do not all answer when VGAM is not attached
# (`model.frame()`, `anova()`), and `stats::AIC()` returns numeric(0).
# ---------------------------------------------------------------------------

# ---- The view -------------------------------------------------------------

# The view of a vglm fit; any other fit passes through. The rows, the levels
# and the counts are read in the fit. The model frame, which the fit does
# not keep, serves the labels, the missing rows and the names of the
# weights only: NULL when the data are gone or no longer have its rows.
.as_vglm_view <- function(fit) {
  if (!isS4(fit) || !inherits(fit, "vglm") || .vglm_is_other(fit)) {
    return(fit)
  }
  .check_vgam_available()
  cl <- fit@call
  w <- if (!is.null(cl[["weights", exact = TRUE]])) {
    as.numeric(fit@prior.weights)
  }
  structure(
    list(
      s4 = fit,
      call = cl,
      terms = fit@terms$terms,
      xlevels = fit@xlevels,
      contrasts = fit@contrasts,
      columns = setdiff(names(VGAM::constraints(fit)), .vglm_basis(fit)),
      na.action = if (length(fit@na.action)) fit@na.action[[1L]],
      model = .vglm_model_frame(fit),
      weights = w
    ),
    class = c("spicy_vglm", if (class(fit)[1L] == "pvgam") "pvgam", "vglm")
  )
}

# The classes that inherit from "vglm" and are other models: every one but
# vglm() itself and vgam() with penalized smooths ("pvgam").
.vglm_is_other <- function(fit) {
  !class(fit)[1L] %in% c("vglm", "pvgam")
}

# TRUE for a vgam() fit with sm.os() or sm.ps() terms.
.vglm_is_smooth <- function(fit) {
  class(fit$s4)[1L] == "pvgam"
}

# The basis columns of the smooth terms, which summary() tests as terms.
.vglm_basis <- function(fit) {
  if (class(fit)[1L] != "pvgam") {
    return(character(0))
  }
  at <- unlist(fit@ospsslot$sm.osps.list$which.X.sm.osps, use.names = FALSE)
  names(VGAM::constraints(fit))[at]
}

.vglm_model_frame <- function(fit) {
  if (nrow(fit@model) > 0L) {
    return(fit@model)
  }
  cl <- fit@call
  keep <- c("data", "weights", "subset", "na.action", "offset")
  cl <- cl[c(1L, which(names(cl) %in% keep))]
  cl[[1L]] <- quote(stats::model.frame)
  cl$formula <- fit@terms$terms
  mf <- tryCatch(
    suppressWarnings(eval(cl, environment(fit@terms$terms))),
    error = function(e) NULL
  )
  if (isTRUE(nrow(mf) == fit@misc$n)) mf
}

#' @exportS3Method stats::nobs
nobs.spicy_vglm <- function(object, ...) {
  object$s4@misc$n
}

#' @exportS3Method stats::coef
coef.spicy_vglm <- function(object, ...) {
  VGAM::coef(object$s4)
}

#' @exportS3Method stats::vcov
vcov.spicy_vglm <- function(object, ...) {
  VGAM::vcov(object$s4)
}

#' @exportS3Method stats::formula
formula.spicy_vglm <- function(x, ...) {
  stats::formula(x$terms)
}

#' @exportS3Method stats::model.frame
model.frame.spicy_vglm <- function(formula, ...) {
  formula$model %||%
    stop("the data of the fit cannot be found", call. = FALSE)
}

#' @exportS3Method stats::weights
weights.spicy_vglm <- function(object, ...) {
  object$weights
}

# NULL for the families without one.
#' @exportS3Method stats::deviance
deviance.spicy_vglm <- function(object, ...) {
  dev <- tryCatch(
    as.numeric(VGAM::deviance(object$s4)),
    error = function(e) NULL
  )
  if (length(dev) == 1L) dev
}

# The degrees of freedom are the coefficients, the observations the rows:
# AIC() and BIC() of this object are those of VGAM. A family without a
# log-likelihood has none. With penalized smooths VGAM counts every
# coefficient of the basis as a parameter, whatever the penalty leaves of
# it: no number of parameters, no information criterion. That of dirichlet()
# adds lgamma(sum of the shapes) once per column of the response, not once
# per row (VGAM 1.1-15): it is read as absent.
#' @exportS3Method stats::logLik
logLik.spicy_vglm <- function(object, ...) {
  family <- object$s4@family
  ll <- if (
    length(body(family@loglikelihood)) > 1L &&
      family@vfamily[1L] != "dirichlet"
  ) {
    tryCatch(as.numeric(VGAM::logLik(object$s4)), error = function(e) NULL)
  }
  structure(
    if (length(ll) == 1L) ll else NA_real_,
    df = if (.vglm_is_smooth(object)) NA else length(stats::coef(object)),
    nobs = stats::nobs(object),
    class = "logLik"
  )
}

# ---- The kind of model ----------------------------------------------------

# The families with a layout of their own. `family` is the name the measure
# and the intercept note read (spicy_glm_exp_header(), .exp_intercept_key()),
# `title` the title, `aux` the fit statistic of the second parameter when it
# is one number.
.VGLM_ORDINAL <- c("cumulative", "acat", "cratio", "sratio")
.VGLM_MEAN_FAMILIES <- list(
  poissonff = c(family = "poisson", title = "Poisson regression"),
  negbinomial = c(
    family = "negbinomial",
    title = "Negative-binomial regression",
    aux = "theta"
  ),
  pospoisson = c(
    family = "truncated_poisson",
    title = "Zero-truncated Poisson regression"
  ),
  posnegbinomial = c(
    family = "truncated_nbinom2",
    title = "Zero-truncated negative-binomial regression",
    aux = "theta"
  ),
  binomialff = c(family = "binomial", title = NA),
  tobit = c(family = "tobit", title = "Tobit regression", aux = "sigma"),
  betabinomial = c(
    family = "betabinomial",
    title = "Beta-binomial regression",
    aux = "phi"
  )
)

.VGLM_LINKS <- c(
  logitlink = "logit",
  probitlink = "probit",
  clogloglink = "cloglog",
  cauchitlink = "cauchit",
  loglink = "log",
  identitylink = "identity",
  multilogitlink = "logit"
)

# What the rows are built from. `H` the constraint matrices, `at` one row
# per coefficient (its design column, its column in the constraint matrix),
# `eq` the names of the linear predictors, `link` their links.
.vglm_model <- function(fit) {
  s4 <- fit$s4
  H <- VGAM::constraints(s4)[fit$columns]
  M <- nrow(H[[1L]])
  eq <- s4@misc$predictors.names %||% colnames(s4@predictors)
  link <- s4@misc$link
  if (length(link) == 1L) {
    link <- rep(link, M)
  }
  link <- if (length(link) == M && is.character(link)) {
    unname(ifelse(link %in% names(.VGLM_LINKS), .VGLM_LINKS[link], link))
  } else {
    rep(NA_character_, M)
  }
  q <- vapply(H, ncol, integer(1))
  m <- list(
    family = s4@family@vfamily[1L],
    M = M,
    eq = as.character(eq),
    link = link,
    H = H,
    at = data.frame(
      col = rep(names(H), q),
      j = sequence(q),
      stringsAsFactors = FALSE
    )
  )
  m$kind <- .vglm_kind(fit, m)
  m
}

# TRUE for each design column with one coefficient per equation, or with one
# coefficient common to all.
.vglm_separate <- function(H) {
  vapply(
    H,
    function(h) {
      identical(dim(h), rep(nrow(h), 2L)) &&
        all(h == diag(nrow(h)))
    },
    logical(1)
  )
}
.vglm_common <- function(H) {
  vapply(H, function(h) ncol(h) == 1L && all(h == 1), logical(1))
}

# "ordinal", "multinomial", "mean" (one equation, and a second parameter that
# is one number) or "generic".
.vglm_kind <- function(fit, m) {
  misc <- fit$s4@misc
  sep <- .vglm_separate(m$H)
  common <- .vglm_common(m$H)
  if (m$family %in% .VGLM_ORDINAL && !isTRUE(misc$multiple.responses)) {
    ok <- length(misc$ynames) == m$M + 1L &&
      isTRUE(sep["(Intercept)"]) &&
      all(sep | common) &&
      length(unique(m$link)) == 1L &&
      m$link[1L] %in% setdiff(.VGLM_LINKS, "identity")
    return(if (ok) "ordinal" else "generic")
  }
  if (identical(m$family, "multinomial")) {
    ok <- all(sep) &&
      isTRUE(length(misc$refLevel) == 1L) &&
      is.numeric(misc$refLevel) &&
      length(.vglm_levels(fit)) == m$M + 1L
    return(if (ok) "multinomial" else "generic")
  }
  named <- .VGLM_MEAN_FAMILIES[[m$family]]
  if (is.null(named) || is.na(m$link[1L])) {
    return("generic")
  }
  has_aux <- "aux" %in% names(named)
  if (m$M == 1L && !has_aux) {
    return("mean")
  }
  # The second equation: its intercept alone.
  one <- vapply(m$H, function(h) all(h[-1L, ] == 0), logical(1))
  if (
    m$M == 2L &&
      has_aux &&
      isTRUE(sep["(Intercept)"]) &&
      all(one[names(m$H) != "(Intercept)"])
  ) {
    return("mean")
  }
  "generic"
}

.vglm_levels <- function(fit) {
  as.character(fit$s4@misc$ynames %||% fit$s4@extra$colnames.y)
}

# TRUE for a vglm fit of the kind `kind`.
.is_named_vglm <- function(fit, kind) {
  inherits(fit, "spicy_vglm") && identical(.vglm_model(fit)$kind, kind)
}

# TRUE for a vglm fit with a pseudo-R-squared: one of a named family. A fit
# with penalized smooths has no number of parameters to read its likelihood
# against, and the likelihood of a tobit, whose response is continuous,
# depends on the unit of the response.
.vglm_has_pseudo_r2 <- function(fit) {
  if (!inherits(fit, "spicy_vglm") || .vglm_is_smooth(fit)) {
    return(FALSE)
  }
  m <- .vglm_model(fit)
  m$kind != "generic" && m$family != "tobit"
}

# TRUE for a fit of one of these named families shown as such.
.vglm_family_in <- function(fit, families) {
  m <- .vglm_model(fit)
  m$kind == "mean" && m$family %in% families
}

# TRUE when the iterations stopped at `maxit` short of the tolerance: the
# rule of vglm.control(), on the last two values of the criterion.
.vglm_out_of_iterations <- function(fit) {
  s4 <- fit$s4
  h <- as.matrix(s4@misc$history)
  if (!isTRUE(s4@iter >= s4@control$maxit) || nrow(h) < 2L) {
    return(FALSE)
  }
  a <- h[nrow(h), ]
  b <- h[nrow(h) - 1L, ]
  eps <- s4@control$epsilon
  mult <- if (identical(s4@control$criterion, "coefficients")) {
    1
  } else {
    sqrt(stats::nobs(fit))
  }
  isTRUE(max(mult * abs(a - b) / (abs(b) + eps)) > eps)
}

# ---- The method -----------------------------------------------------------

#' `as_regression_frame()` method for `vglm` fits (VGAM::vglm()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.vglm <- function(
  fit,
  vcov = "classical",
  vcov_label = NULL,
  cluster = NULL,
  ci_level = 0.95,
  ci_method = NULL,
  exponentiate = FALSE,
  model_id = "M1",
  show_columns = character(0),
  ...
) {
  fit <- .as_vglm_view(fit)
  # The public validator refuses these first; the guards cover a direct
  # frame call. `cluster` without a `vcov` that uses it is ignored, with the
  # warning of validate_vcov_arg().
  if (!.is_model_vcov(vcov)) {
    .vglm_refuse_vcov(vcov, fit)
  }
  m <- .vglm_model(fit)
  est <- .vglm_estimates(fit, m, ci_level, ci_method)
  rows <- switch(
    m$kind,
    ordinal = .vglm_ordinal_rows(fit, m, est),
    multinomial = .vglm_multinomial_rows(fit, m, est),
    mean = .vglm_generic_rows(
      fit,
      m,
      est[!(m$at$col == "(Intercept)" & m$at$j == 2L), ],
      blocks = FALSE
    ),
    .vglm_generic_rows(fit, m, est)
  )
  open <- !rows$is_ref & (is.na(rows$ci_lower) | is.na(rows$ci_upper))
  if (any(open)) {
    spicy_warn(
      c(
        sprintf(
          "The profile interval of %s has no bound on one side.",
          .fmt_and(paste0("`", rows$term[open], "`"))
        ),
        "i" = "The likelihood stays flat there; the bound is left empty."
      ),
      class = "spicy_undefined_stat"
    )
  }
  info <- .vglm_info(fit, m, ci_level, ci_method, vcov_label)
  if (identical(m$kind, "ordinal")) {
    cut <- est$col == "(Intercept)"
    lev <- .vglm_levels(fit)
    if (!identical(m$family, "cumulative")) {
      info$extras$threshold_gloss <- "note_vglm_intercepts_gloss"
    }
    info$extras$thresholds <- .threshold_frame(
      paste0(lev[-length(lev)], "|", lev[-1L]),
      est$estimate[cut],
      est$std_error[cut],
      df = Inf,
      test = "z"
    )
  }
  if (.vglm_is_smooth(fit)) {
    info$extras$smooth_terms <- .vglm_smooth_terms(fit)
  }
  if (isTRUE(exponentiate)) {
    out <- .vglm_exponentiate(rows, info, m, model_id)
    rows <- out$rows
    info <- out$info
  }
  rows$exp_link <- NULL
  if (isTRUE(info$supports$ame)) {
    rows <- .attach_ame_to_frame_coefs(rows, fit, ci_level, show_columns)
  }
  new_regression_frame(rows, info, fit)
}

#' `as_regression_frame()` method for `pvgam` fits (VGAM::vgam() with
#' `sm.os()` or `sm.ps()` terms).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.pvgam <- as_regression_frame.vglm

# The estimates, one row per coefficient in the order of coef(): those of
# summary(). `block` is the linear predictor the coefficient belongs to, NA
# for an effect common to all, and `exp_link` TRUE where each equation it
# enters is on a log or a logit scale.
.vglm_estimates <- function(fit, m, ci_level, ci_method) {
  tab <- .vglm_summary(fit)@coef3
  se <- unname(tab[, "Std. Error"])
  b <- unname(tab[, "Estimate"])
  ci <- if (identical(ci_method, "profile")) {
    .vglm_profile_ci(fit, ci_level)
  } else {
    b + outer(se, c(-1, 1) * stats::qnorm(0.5 + ci_level / 2))
  }
  where <- lapply(seq_len(nrow(m$at)), function(i) {
    h <- m$H[[m$at$col[i]]][, m$at$j[i]]
    on <- h != 0
    mult <- ifelse(h[on] == 1, "", paste0(format(h[on]), " \u00D7 "))
    list(
      block = if (m$M > 1L && !all(h == 1)) {
        paste0(mult, m$eq[on], collapse = ", ")
      } else {
        NA_character_
      },
      exp = all(h[on] == 1) && all(m$link[on] %in% c("log", "logit"))
    )
  })
  data.frame(
    col = m$at$col,
    j = m$at$j,
    block = vapply(where, `[[`, character(1), "block"),
    exp_link = vapply(where, `[[`, logical(1), "exp"),
    estimate = b,
    std_error = se,
    statistic = unname(tab[, "z value"]),
    p_value = .vglm_p_values(tab, m$family),
    ci_lower = unname(ci[, 1L]),
    ci_upper = unname(ci[, 2L]),
    stringsAsFactors = FALSE
  )
}

# The p-values of summary(), empty for the families VGAM gives none for (an
# irregular likelihood: laplace).
.vglm_p_values <- function(tab, family) {
  if ("Pr(>|z|)" %in% colnames(tab)) {
    return(unname(tab[, "Pr(>|z|)"]))
  }
  spicy_warn(
    c(
      sprintf("The p-values of the `%s` family are left empty.", family),
      "i" = paste0(
        "`summary()` of VGAM gives none: the likelihood of this family is ",
        "not regular, and the z statistic has no normal distribution to be ",
        "read against."
      )
    ),
    class = "spicy_undefined_stat"
  )
  rep(NA_real_, nrow(tab))
}

# The smooth terms of vgam() with sm.os() or sm.ps(), one row per term and
# linear predictor: the table of its summary().
.vglm_smooth_terms <- function(fit) {
  st <- .vglm_summary(fit)@post$s.table
  data.frame(
    term = rownames(st),
    edf = unname(st[, "edf"]),
    ref_df = unname(st[, "Est.rank"]),
    statistic = unname(st[, "Chi.sq"]),
    stat_type = "chi2",
    p_value = unname(st[, "p-value"]),
    stringsAsFactors = FALSE
  )
}

.vglm_summary <- function(fit) {
  if (.vglm_is_smooth(fit)) {
    VGAM::summarypvgam(fit$s4)
  } else {
    VGAM::summaryvglm(fit$s4)
  }
}

# The profile-likelihood intervals of VGAM. It refits the model on the
# response and the weights of the model frame, which the fit does not keep and
# which VGAM does not find when it is not attached: the fit is handed those it
# holds, so the data of the user are not read.
.vglm_profile_ci <- function(fit, ci_level) {
  s4 <- fit$s4
  yw <- .vglm_response(fit)
  mf <- data.frame(y = seq_len(stats::nobs(fit)))
  mf$y <- yw$y
  mf[["(weights)"]] <- yw$w
  attr(mf, "terms") <- stats::terms(y ~ 1)
  s4@model <- mf
  fail <- function(why) {
    spicy_abort(
      c(
        "`ci_method = \"profile\"` failed for this `vglm` fit.",
        "x" = why,
        "i" = "Use `ci_method = \"wald\"` (default)."
      ),
      class = "spicy_unsupported"
    )
  }
  if (is.na(stats::logLik(fit))) {
    fail("VGAM has no usable log-likelihood for its family.")
  }
  tryCatch(
    suppressWarnings(as.matrix(
      VGAM::confintvglm(s4, level = ci_level, method = "profile")
    )),
    error = function(e) {
      fail(sprintf("VGAM: %s.", sub("[.]$", "", conditionMessage(e))))
    }
  )
}

# The response and the weights a refit takes, read in the fit. The binomial
# families hold proportions, and their trials as weights.
.vglm_response <- function(fit) {
  y <- fit$s4@y
  w <- if (length(fit$s4@prior.weights)) as.numeric(fit$s4@prior.weights)
  if (
    fit$s4@family@vfamily[1L] %in%
      c("binomialff", "betabinomial") &&
      !is.null(w)
  ) {
    y <- cbind(y, 1 - y) * w
    w <- NULL
  }
  list(y = y, w = w)
}

# Rows of the frame from a slice of the estimates.
.vglm_rows <- function(est, term, parent_var, label, pos, is_intercept) {
  n <- nrow(est)
  data.frame(
    term = term,
    parent_var = parent_var,
    label = label,
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, n),
    estimate_type = rep("B", n),
    estimate = est$estimate,
    std_error = est$std_error,
    df = rep(Inf, n),
    statistic = est$statistic,
    p_value = est$p_value,
    ci_lower = est$ci_lower,
    ci_upper = est$ci_upper,
    test_type = rep("z", n),
    is_intercept = is_intercept,
    exp_link = est$exp_link,
    stringsAsFactors = FALSE
  )
}

# The factor, level and position of each design column.
.vglm_columns <- function(fit) {
  meta <- detect_factor_term_meta(fit)
  pick <- function(what, none) {
    vapply(
      fit$columns,
      function(n) meta[[n]][[what]] %||% none,
      none
    )
  }
  data.frame(
    col = fit$columns,
    factor = pick("factor_term", NA_character_),
    level = pick("factor_level", NA_character_),
    pos = pick("factor_level_pos", NA_integer_),
    stringsAsFactors = FALSE
  )
}

# Ordinary rows, one per design column, with the reference levels of their
# factors.
.vglm_plain_rows <- function(fit, est) {
  meta <- .vglm_columns(fit)
  meta <- meta[match(est$col, meta$col), ]
  rows <- .vglm_rows(
    est,
    term = est$col,
    parent_var = as.character(ifelse(is.na(meta$factor), est$col, meta$factor)),
    label = as.character(ifelse(is.na(meta$level), est$col, meta$level)),
    pos = meta$pos,
    is_intercept = est$col == "(Intercept)"
  )
  refs <- .ordinal_reference_rows(fit)
  .rbind_union(rows, refs[refs$parent_var %in% meta$factor, , drop = FALSE])
}

# The generic layout: the effects common to all the linear predictors, then
# one group of rows per linear predictor. An intercept alone in its group is
# the parameter itself, no intercept `show_intercept` hides.
.vglm_generic_rows <- function(fit, m, est, blocks = TRUE) {
  if (!blocks) {
    est$block <- NA_character_
  }
  out <- .vglm_plain_rows(fit, est[is.na(est$block), , drop = FALSE])
  meta <- .vglm_columns(fit)
  refs <- .ordinal_reference_rows(fit)
  groups <- unique(est$block[!is.na(est$block)])
  groups <- groups[order(match(groups, m$eq))]
  for (g in groups) {
    e <- est[est$block %in% g, , drop = FALSE]
    mt <- meta[match(e$col, meta$col), ]
    rows <- .vglm_rows(
      e,
      term = e$col,
      parent_var = g,
      label = ifelse(is.na(mt$level), e$col, paste0(mt$factor, ": ", mt$level)),
      pos = mt$pos,
      is_intercept = e$col == "(Intercept)" & nrow(e) > 1L
    )
    ref <- refs[refs$parent_var %in% mt$factor, , drop = FALSE]
    ref$label <- sprintf("%s: %s", ref$parent_var, ref$label)
    # Each reference level at its place among the levels of its factor.
    first <- match(ref$parent_var, mt$factor)
    ord <- order(
      c(
        ifelse(is.na(mt$factor), seq_along(e$col), match(mt$factor, mt$factor)),
        first
      ),
      c(mt$pos, ref$factor_level_pos)
    )
    ref$parent_var <- rep(g, nrow(ref))
    rows <- .rbind_union(rows, ref)[ord, , drop = FALSE]
    rows$term <- paste0(g, "::", rows$term)
    rows$factor_level_pos <- seq_len(nrow(rows))
    out <- .rbind_union(out, rows)
  }
  out$is_intercept <- out$is_intercept %in% TRUE
  out
}

# An ordinal model: the effects common to the cut-points, then those that
# differ, one row per cut-point in the block of clm's `nominal =` terms.
.vglm_ordinal_rows <- function(fit, m, est) {
  est <- est[est$col != "(Intercept)", , drop = FALSE]
  out <- .vglm_plain_rows(fit, est[is.na(est$block), , drop = FALSE])
  e <- est[!is.na(est$block), , drop = FALSE]
  if (nrow(e) > 0L) {
    lev <- .vglm_levels(fit)
    cut <- paste0(lev[-length(lev)], "|", lev[-1L])[e$j]
    rows <- .vglm_rows(
      e,
      term = paste0(cut, ".", e$col),
      parent_var = .REG_BLOCK_NPO,
      label = paste0(e$col, " @ ", .prettify_threshold_label(cut)),
      pos = seq_len(nrow(e)),
      is_intercept = FALSE
    )
    out <- .rbind_union(out, rows)
  }
  out
}

# A multinomial model: the rows of nnet::multinom(), one set per category.
.vglm_multinomial_rows <- function(fit, m, est) {
  lev <- .vglm_levels(fit)[-fit$s4@misc$refLevel]
  meta <- .vglm_columns(fit)
  sets <- lapply(seq_along(lev), function(k) {
    e <- est[est$j == k, , drop = FALSE]
    mt <- meta[match(e$col, meta$col), ]
    rows <- .vglm_rows(
      e,
      term = paste0(lev[k], ": ", e$col),
      parent_var = ifelse(is.na(mt$factor), e$col, mt$factor),
      label = paste0(lev[k], ": ", ifelse(is.na(mt$level), e$col, mt$level)),
      pos = mt$pos,
      is_intercept = e$col == "(Intercept)"
    )
    rows$outcome_level <- lev[k]
    .rbind_union(rows, .multinom_reference_rows(fit, lev[k]))
  })
  do.call(rbind, sets)
}

# ---- exp(B) ---------------------------------------------------------------

# A named family goes through the gate and the header of its model; the
# generic layout exponentiates the rows on a log or a logit scale, and the
# note says that the others stay on theirs.
.vglm_exponentiate <- function(rows, info, m, model_id) {
  if (!identical(m$kind, "generic")) {
    if (identical(info$family$link, "identity")) {
      return(list(rows = rows, info = info))
    }
    .assert_exp_link_ok(
      info$family$family,
      info$family$link,
      model_id = model_id,
      call = NULL
    )
    info$extras$exp_header <- spicy_glm_exp_header(
      info$family$family,
      info$family$link
    )
    on <- rep(TRUE, nrow(rows))
  } else {
    on <- rows$exp_link %in% TRUE
    if (!any(on)) {
      return(list(rows = rows, info = info))
    }
    info$extras$exp_header <- spicy_str("header_exp_generic")
    left <- unique(rows$parent_var[!on & !(rows$is_ref %in% TRUE)])
    info$extras$vglm_note <- paste(
      c(
        info$extras$vglm_note,
        if (length(left)) {
          spicy_fmt("note_vglm_not_exp", .join_note_vars(left))
        }
      ),
      collapse = " "
    )
  }
  rows[on, ] <- apply_exponentiate_to_frame_coefs(rows[on, , drop = FALSE])
  info$extras$exp_applied <- TRUE
  # The rows left on their scale (read by .reg_rows_exponentiated()).
  rows$exponentiated <- on & !(rows$is_ref %in% TRUE)
  list(rows = rows, info = info)
}

# ---- Average marginal effects ---------------------------------------------

# Why the AME of a fit are not computed, NULL when they are. The sentence
# goes to the error or the warning of table_regression().
.vglm_ame_refused <- function(fit, m) {
  s4 <- fit$s4
  if (.vglm_is_smooth(fit)) {
    paste0(
      "the AME of a `vgam()` fit with `sm.os()` or `sm.ps()` terms is not ",
      "computed. `mgcv::gam()` fits such smooths and has the AME."
    )
  } else if (length(s4@control$xij) > 0L) {
    paste0(
      "with `xij`, a predictor is another variable in each linear ",
      "predictor, and the effect of one variable is not defined."
    )
  } else if (!is.null(s4@misc$form2)) {
    paste0(
      "with `form2`, the variables of a second formula can enter the model, ",
      "and the prediction the AME rests on does not read them."
    )
  } else if (m$family %in% names(.VGLM_MEAN_FAMILIES) && NCOL(s4@y) > 1L) {
    "the fit has several responses. Fit one model per response."
  } else if (!identical(m$kind, "generic")) {
    NULL
  } else if (
    m$family %in% c(.VGLM_ORDINAL, "multinomial", names(.VGLM_MEAN_FAMILIES))
  ) {
    sprintf(
      paste0(
        "the rows of this `%s()` fit are grouped by linear predictor, and an ",
        "effect on the outcome belongs to none of them. The AME is computed ",
        "when the fit has the table of its model (see ?table_regression_vglm)."
      ),
      m$family
    )
  } else {
    sprintf(
      paste0(
        "the fitted values of a family are not always a mean or a ",
        "probability (`laplace()` gives a median, `gev()` quantiles). The ",
        "AME is computed for the families with the table of their model (see ",
        "?table_regression_vglm), and `%s()` is not one of them."
      ),
      m$family
    )
  }
}

# The predictors of the terms of a vglm fit, offsets left out; NULL for any
# other fit.
.vglm_ame_variables <- function(fit) {
  if (!inherits(fit, "spicy_vglm")) {
    return(NULL)
  }
  in_terms <- attr(fit$terms, "factors")
  if (length(in_terms) == 0L) {
    return(NULL)
  }
  v <- as.list(attr(fit$terms, "variables"))[-1L]
  unique(unlist(lapply(v[rowSums(in_terms) > 0], all.vars)))
}

# The object marginaleffects differentiates in place of a vglm fit. Its
# second class gives it the coefficient methods of the envelope of a mixed
# model (R/regression_ame_marginal.R). The prediction is the probability of
# each category or the mean, whatever `type.fitted` the fit was given: for a
# zero-truncated count the mean of the positive counts, for a tobit that of
# the latent outcome.
.vglm_ame_envelope <- function(fit) {
  s4 <- fit$s4
  extra <- s4@extra
  if (!is.null(extra$type.fitted)) {
    extra$type.fitted <- if (s4@family@vfamily[1L] == "tobit") {
      "uncensored"
    } else {
      "mean"
    }
  }
  H <- VGAM::constraints(s4)
  tt <- fit$terms
  structure(
    list(
      fit = fit,
      coef = stats::coef(fit),
      terms = tt,
      call = fit$call,
      extra = extra,
      # One column per coefficient, its loadings on the linear predictors,
      # and the design column it multiplies.
      load = do.call(cbind, H),
      at = rep(seq_along(H), vapply(H, ncol, integer(1))),
      offset = c(
        as.list(attr(tt, "variables"))[-1L][attr(tt, "offset")],
        fit$call$offset
      )
    ),
    class = c("spicy_vglm_ame", .AME_RE_CLASS)
  )
}

# The prediction of the envelope `e` on `newdata`, one column per category;
# without `newdata`, on the linear predictors of the fit. Not by
# predictvglm(), which leaves out or misplaces some offsets (VGAM 1.1-15).
.vglm_ame_predict <- function(e, newdata = NULL) {
  s4 <- e$fit$s4
  if (is.null(newdata)) {
    eta <- s4@predictors
  } else {
    # The knots of sm.ns(), the scale of sm.scale(): those of the fit.
    if (length(s4@smart.prediction) > 0L) {
      VGAM::setup.smart("read", smart.prediction = s4@smart.prediction)
      on.exit(VGAM::wrapup.smart())
    }
    rhs <- stats::delete.response(e$terms)
    X <- stats::model.matrix(
      rhs,
      stats::model.frame(
        rhs,
        newdata,
        na.action = stats::na.pass,
        xlev = s4@xlevels
      ),
      contrasts.arg = if (length(s4@contrasts)) s4@contrasts
    )
    eta <- X[, e$at, drop = FALSE] %*% (e$coef * t(e$load))
    off <- lapply(e$offset, function(o) {
      as.matrix(eval(o, newdata, environment(e$terms)))
    })
    if (all(vapply(off, nrow, integer(1)) %in% c(1L, nrow(eta)))) {
      for (o in off) {
        eta <- eta + as.vector(o)
      }
    } else {
      # An `offset =` kept outside the data: that of the rows of the fit.
      rows <- newdata[["rowid"]] %||% seq_len(nrow(eta))
      eta <- eta + s4@offset[rows, , drop = FALSE]
    }
  }
  # The first row twice: linkinv() of acat(reverse = TRUE) fails on one row.
  i <- c(1L, seq_len(nrow(eta)))
  P <- as.matrix(s4@family@linkinv(eta[i, , drop = FALSE], extra = e$extra))
  P <- P[-1L, , drop = FALSE]
  if (ncol(P) > 1L) {
    colnames(P) <- .vglm_levels(e$fit)
  }
  P
}

#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_vglm_ame <- function(model, newdata, type = "response", ...) {
  P <- .vglm_ame_predict(model, newdata)
  out <- data.frame(
    rowid = rep(newdata[["rowid"]] %||% seq_len(nrow(P)), ncol(P)),
    estimate = as.vector(P)
  )
  if (ncol(P) > 1L) {
    out$group <- factor(rep(colnames(P), each = nrow(P)), levels = colnames(P))
  }
  out
}

# ---- The information ------------------------------------------------------

.vglm_info <- function(fit, m, ci_level, ci_method, vcov_label) {
  s4 <- fit$s4
  dv <- .fit_dv(fit)
  n <- as.integer(stats::nobs(fit))
  lev <- .vglm_levels(fit)
  desc <- .vglm_describe(fit, m)
  ll <- stats::logLik(fit)
  dev <- stats::deviance(fit)
  pr2 <- if (
    .vglm_has_pseudo_r2(fit) &&
      (.fit_stat_shown("pseudo_r2_mcfadden") ||
        .fit_stat_shown("pseudo_r2_nagelkerke"))
  ) {
    .lr_pseudo_r2(as.numeric(ll), .vglm_null_loglik(fit, m), n)
  } else {
    list(mcfadden = NA_real_, nagelkerke = NA_real_)
  }
  fit_stats <- list(
    r_squared = NA_real_,
    adj_r_squared = NA_real_,
    pseudo_r2 = list(
      mcfadden = pr2$mcfadden,
      nagelkerke = pr2$nagelkerke,
      tjur = NA_real_
    ),
    pseudo_r2_mcfadden = pr2$mcfadden,
    pseudo_r2_nagelkerke = pr2$nagelkerke,
    aic = stats::AIC(ll),
    bic = stats::BIC(ll),
    log_lik = as.numeric(ll),
    deviance = dev %||% NA_real_,
    sigma = NA_real_,
    nobs = n,
    weighted_nobs = .weighted_n_or_na(fit$weights)
  )
  fit_stats[names(desc$aux)] <- desc$aux
  no_ame <- .vglm_ame_refused(fit, m)
  list(
    class = .fit_class(fit),
    family = desc$family,
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = n,
    n_groups = NULL,
    weights_kind = .weights_kind_from_fit(fit),
    random_effects = empty_random_effects(),
    fit_stats = fit_stats,
    vcov_kind = "model",
    # The inverse of the expected information; with penalized smooths, of
    # the information plus the penalty, the covariance of mgcv::gam().
    vcov_label = vcov_label %||%
      spicy_str(
        if (.vglm_is_smooth(fit)) {
          "note_vcov_bayesian_mgcv"
        } else {
          "note_vcov_classical_glm"
        }
      ),
    ci_level = as.numeric(ci_level),
    ci_method = ci_method %||% "wald",
    supports = list(
      nested_lrt = is.finite(ll) && !.vglm_is_smooth(fit),
      exponentiate = TRUE,
      ame = is.null(no_ame)
    ),
    extras = list(
      ame_refused = no_ame,
      weighted_n = fit_stats$weighted_nobs,
      title_prefix = desc$title,
      vglm_note = desc$note,
      response_levels = if (identical(m$kind, "multinomial")) lev,
      reference_outcome = if (identical(m$kind, "multinomial")) {
        lev[s4@misc$refLevel]
      }
    )
  )
}

# The family, the title, the note and the second parameter of the model.
.vglm_describe <- function(fit, m) {
  link <- m$link[1L]
  aux <- list()
  if (identical(m$kind, "ordinal")) {
    return(.vglm_describe_ordinal(fit, m))
  }
  if (identical(m$kind, "multinomial")) {
    fam <- "multinomial"
    title <- "Multinomial logistic regression"
    note <- NULL
  } else if (identical(m$kind, "mean")) {
    named <- .VGLM_MEAN_FAMILIES[[m$family]]
    fam <- named[["family"]]
    title <- if (is.na(named[["title"]])) {
      spicy_glm_title_prefix(fam, link)
    } else {
      named[["title"]]
    }
    note <- NULL
    if ("aux" %in% names(named)) {
      aux <- .vglm_aux_stat(fit, named[["aux"]])
    }
  } else {
    fam <- m$family
    link <- if (length(unique(m$link)) == 1L) link else "mixed"
    title <- "Vector generalized linear model"
    note <- if (m$M > 1L) {
      spicy_fmt("note_vglm_predictors", m$family)
    } else {
      spicy_fmt("note_vglm_predictor", m$family, m$eq)
    }
  }
  list(
    family = list(family = fam, link = link),
    title = title,
    note = note,
    aux = aux
  )
}

# The second parameter on its own scale, under the statistic spicy gives it
# for the same model elsewhere: the size of a negative binomial is theta, the
# standard deviation of a tobit sigma, and phi = 1 / rho - 1 the precision
# of a beta-binomial (as glmmTMB reports it).
.vglm_aux_stat <- function(fit, stat) {
  s4 <- fit$s4
  v <- as.numeric(VGAM::eta2theta(
    stats::coef(fit)[["(Intercept):2"]],
    s4@misc$link[2L],
    s4@misc$earg[[2L]]
  ))
  switch(
    stat,
    theta = list(theta = v, alpha = 1 / v),
    phi = list(phi = 1 / v - 1),
    list(sigma = v)
  )
}

# What each ordinal family models, and towards which categories a positive
# coefficient goes. `reverse = TRUE` turns the comparison round.
.vglm_describe_ordinal <- function(fit, m) {
  rev <- isTRUE(fit$s4@misc$reverse)
  link <- m$link[1L]
  common <- .vglm_common(m$H[names(m$H) != "(Intercept)"])
  prob <- switch(
    m$family,
    cumulative = if (rev) "P(Y \u2265 j)" else "P(Y \u2264 j)",
    acat = if (rev) {
      "P(Y = j) / P(Y = j + 1)"
    } else {
      "P(Y = j + 1) / P(Y = j)"
    },
    cratio = if (rev) "P(Y < j | Y \u2264 j)" else "P(Y > j | Y \u2265 j)",
    sratio = if (rev) "P(Y = j | Y \u2264 j)" else "P(Y = j | Y \u2265 j)"
  )
  up <- xor(rev, m$family %in% c("acat", "cratio"))
  # The names the header and the link gate know: a cloglog coefficient is a
  # log hazard ratio on P(Y <= j) and on the hazard P(Y = j | Y >= j) only.
  hazard <- !rev && m$family %in% c("cumulative", "sratio")
  list(
    family = list(
      family = if (hazard || link %in% c("log", "logit")) {
        "cumulative"
      } else {
        paste0(m$family, if (rev) " (reversed)")
      },
      # The ratio of two probabilities whose log is modelled is an odds.
      link = if (link == "log") "logit" else link
    ),
    title = switch(
      m$family,
      cumulative = .ordinal_title_prefix(link, common = common),
      acat = "Adjacent-category logit regression",
      cratio = "Continuation-ratio regression",
      sratio = "Stopping-ratio regression"
    ),
    note = spicy_fmt(
      if (up) "note_vglm_ordinal_up" else "note_vglm_ordinal_down",
      switch(
        link,
        logit = spicy_str("note_vglm_scale_logit"),
        probit = spicy_str("note_vglm_scale_probit"),
        cloglog = spicy_str("note_vglm_scale_cloglog"),
        cauchit = spicy_str("note_vglm_scale_cauchit"),
        spicy_str("note_vglm_scale_log")
      ),
      prob
    ),
    aux = list()
  )
}

# The log-likelihood of the model with intercepts only, on the response, the
# weights and the offset the fit holds.
.vglm_null_loglik <- function(fit, m) {
  s4 <- fit$s4
  yw <- .vglm_response(fit)
  y <- yw$y
  w <- yw$w
  off <- if (nrow(s4@offset) == nrow(y)) s4@offset else matrix(0, nrow(y), m$M)
  args <- list(y ~ 1, family = s4@family, offset = quote(off))
  args$weights <- if (!is.null(w)) quote(w)
  null <- tryCatch(
    suppressWarnings(do.call(VGAM::vglm, args)),
    error = function(e) NULL
  )
  if (is.null(null)) NA_real_ else as.numeric(VGAM::logLik(null))
}

# ---- Refusals -------------------------------------------------------------

.check_vgam_available <- function() {
  .spicy_require("VGAM", "A vglm fit")
}

# Classed refusal of a robust `vcov` (or of `cluster`) on a vglm fit.
.vglm_refuse_vcov <- function(vt, fit, call = rlang::caller_env()) {
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` is not available for `vglm` models.", vt),
      "i" = if (grepl("^(HC|CR)", vt)) {
        "The sandwich package has no method for the score of a `vglm` fit."
      },
      "i" = .vcov_supports_sentence(fit)
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# The classes that inherit from "vglm" and are refused, each with what it is.
# Run on the S4 fit, before it becomes a view: NULL for the fits that do.
.vglm_other_reason <- function(fit) {
  if (!.vglm_is_other(fit)) {
    return(NULL)
  }
  cls <- class(fit)[1L]
  is_a <- function(cl) inherits(fit, cl)
  table_way <- paste0(
    "For the row and column effects alone, put the table in long form and ",
    "fit `vglm(count ~ row + column, poissonff)`, which is supported."
  )
  what <- if (is_a(c("qrrvglm", "rrvgam"))) {
    c(
      paste0(
        "An ordination (`cqo()`, `cao()`) places sites and species on latent ",
        "variables: its results are optima, tolerances and curves, and no ",
        "row of a regression table holds them."
      ),
      NA_character_
    )
  } else if (is_a(c("grc", "rcim0"))) {
    c(
      paste0(
        "A `rcim()` or `grc()` fit models the cells of a two-way table: its ",
        "predictors are the rows and columns of the table, not variables."
      ),
      table_way
    )
  } else if (is_a("rrvglm")) {
    c(
      paste0(
        "The coefficients of a reduced-rank model are products of two ",
        "estimated matrices, and `summary()` gives the loadings, not a ",
        "standard error for each effect."
      ),
      "Fit the full-rank model with `VGAM::vglm()`, which is supported."
    )
  } else if (is_a("vgam") && length(fit@nl.df) == 0L) {
    # No s() term: vgam() ran the iterations of vglm().
    c(
      paste0(
        "This `vgam()` fit has no smooth term that `vgam()` recognizes: it ",
        "is the fit `vglm()` gives."
      ),
      paste0(
        "Fit it with `VGAM::vglm()`, which is supported. A smooth is written ",
        "`sm.os()` or `sm.ps()` without the `VGAM::` prefix, which `vgam()` ",
        "does not read."
      )
    )
  } else if (is_a("vgam")) {
    c(
      paste0(
        "`summary()` of a `vgam()` fit with `s()` terms gives no standard ",
        "error and no test for the parametric coefficients."
      ),
      paste0(
        "Use `sm.os()` or `sm.ps()` in place of `s()`: the fit then has ",
        "both, and is supported. So is `mgcv::gam()`."
      )
    )
  } else {
    c(
      sprintf(
        "The class `%s` inherits from `vglm`, but spicy has not checked it.",
        cls
      ),
      NA_character_
    )
  }
  c(class = cls, is = what[1L], do = what[2L], head = NA_character_)
}
