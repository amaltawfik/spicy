# Association measures for contingency tables.
#
# Formulas for asymptotic standard errors follow the implementations in
# DescTools (Signorell et al.), which in turn implement the formulas from
# Agresti (2002) and Liebetrau (1983).

# -- Internal helpers ----------------------------------------------------------

.validate_table <- function(x, min_dim = c(2L, 2L)) {
  if (!inherits(x, "table")) {
    spicy_abort(
      "`x` must be a contingency table (class `table`).",
      class = "spicy_invalid_data"
    )
  }
  if (length(dim(x)) != 2L) {
    spicy_abort(
      "`x` must be a two-dimensional table.",
      class = "spicy_invalid_data"
    )
  }
  if (nrow(x) < min_dim[1] || ncol(x) < min_dim[2]) {
    spicy_abort(
      sprintf("`x` must be at least %dx%d.", min_dim[1], min_dim[2]),
      class = "spicy_invalid_data"
    )
  }
  if (anyNA(x)) {
    spicy_abort(
      "`x` must not contain NA cells.",
      class = "spicy_invalid_data"
    )
  }
  if (any(x < 0)) {
    spicy_abort(
      "`x` must contain non-negative counts.",
      class = "spicy_invalid_data"
    )
  }
  if (sum(x) == 0) {
    spicy_abort(
      "`x` has zero total count; association is undefined.",
      class = "spicy_invalid_data"
    )
  }
  invisible(NULL)
}


# Shared `conf_level` gate for the association family (the 11
# measures + `assoc_measures()`). `NULL` is the documented opt-out
# (omit the CI); anything else must be a single number strictly
# inside (0, 1). Out-of-range values used to flow silently into
# `qnorm()`, yielding `Inf` / `NaN` confidence bounds (printed as the
# undefined-cell en dash, indistinguishable from a legitimately
# unavailable CI); the
# common percent-scale mistake (`conf_level = 95`) gets an
# actionable hint. Same contract as `validate_ci_level()` on the
# regression side.
.validate_conf_level <- function(conf_level) {
  if (is.null(conf_level)) {
    return(invisible(NULL))
  }
  is_scalar_num <- is.numeric(conf_level) &&
    length(conf_level) == 1L &&
    !is.na(conf_level) &&
    is.finite(conf_level)
  if (is_scalar_num && conf_level > 0 && conf_level < 1) {
    return(invisible(NULL))
  }
  hint <- if (is_scalar_num && conf_level > 1 && conf_level <= 100) {
    c(
      "i" = sprintf(
        "`conf_level` is a proportion, not a percentage: did you mean `conf_level = %s`?",
        format(conf_level / 100)
      )
    )
  } else {
    NULL
  }
  spicy_abort(
    c(
      "`conf_level` must be a single number strictly between 0 and 1, or NULL to omit the confidence interval.",
      hint
    ),
    class = "spicy_invalid_input",
    call = rlang::caller_env()
  )
}


.assoc_result <- function(
  estimate,
  se = NA_real_,
  conf_level = 0.95,
  p_value = NA_real_,
  lower_bound = -Inf,
  upper_bound = Inf,
  ci_lower = NULL,
  ci_upper = NULL,
  digits = 3L
) {
  if (is.null(conf_level) || is.na(conf_level)) {
    out <- c(estimate = estimate, se = se, p_value = p_value)
    class(out) <- "spicy_assoc_detail"
    attr(out, "digits") <- digits
    return(out)
  }
  if (is.null(ci_lower)) {
    z <- stats::qnorm(1 - (1 - conf_level) / 2)
    ci_lower <- max(lower_bound, estimate - z * se)
    ci_upper <- min(upper_bound, estimate + z * se)
  }
  out <- c(
    estimate = estimate,
    se = se,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    p_value = p_value
  )
  class(out) <- "spicy_assoc_detail"
  attr(out, "digits") <- digits
  out
}


#' Print a detailed association measure result
#'
#' Formats a `spicy_assoc_detail` vector (returned by association
#' functions with `detail = TRUE`) with fixed decimal places and
#' `< 0.001` notation for small p-values.
#'
#' @param x A `spicy_assoc_detail` object.
#' @param digits Number of decimal places for the estimate, SE, and
#'   confidence interval. Defaults to 3. The p-value is always
#'   formatted separately using APA notation (`<.001` or three
#'   decimal places, no leading zero), via the shared
#'   `format_p_value()` helper used by `cross_tab()` and the
#'   `table_*()` family.
#' @param ... Ignored.
#' @return `x`, invisibly.
#'
#' @seealso [cramer_v()], [assoc_measures()]
#'
#' @keywords internal
#' @export
print.spicy_assoc_detail <- function(
  x,
  digits = attr(x, "digits") %||% 3L,
  ...
) {
  nms <- names(x)
  labels <- c(
    estimate = "Estimate",
    se = "SE",
    ci_lower = "CI lower",
    ci_upper = "CI upper",
    p_value = "p"
  )
  hdr <- labels[nms]
  vals <- vapply(
    nms,
    function(nm) {
      v <- x[[nm]]
      if (is.na(v)) {
        return(spicy_str("cell_undefined"))
      }
      if (nm == "p_value") {
        # APA-style: `<.001` / `.045`, no leading zero. Same helper
        # as `cross_tab()` and the `table_*()` family.
        format_p_value(v, decimal_mark = ".", digits = 3L)
      } else {
        s <- .group_digits(
          formatC(v, format = "f", digits = digits, decimal.mark = ".")
        )
        # A bound keeps the sign of a zero, the other values do not.
        if (nm %in% c("ci_lower", "ci_upper")) s else .unsign_zero(s)
      }
    },
    character(1)
  )
  widths <- pmax(nchar(hdr), nchar(vals))
  hdr_parts <- mapply(formatC, hdr, width = widths)
  val_parts <- mapply(formatC, vals, width = widths)
  cat(
    paste(hdr_parts, collapse = "  "),
    "\n",
    paste(val_parts, collapse = "  "),
    "\n",
    sep = ""
  )
  invisible(x)
}


# Internal: assemble the documented NA return shape, respecting `detail`,
# `conf_level`. Used by the degenerate-table branches
# of `yule_q()`, `lambda_gk()`, `goodman_kruskal_tau()`,
# `uncertainty_coef()`, `gamma_gk()`, `kendall_tau_b()` and
# `somers_d()` so they keep returning the same shape as the happy path
# instead of a bare length-1 named vector.
.na_assoc_result <- function(detail, conf_level, digits) {
  if (!detail) {
    return(NA_real_)
  }
  .assoc_result(
    NA_real_,
    NA_real_,
    conf_level = conf_level,
    p_value = NA_real_,
    ci_lower = NA_real_,
    ci_upper = NA_real_,
    digits = digits
  )
}


.concordance_counts <- function(x) {
  r <- nrow(x)
  k <- ncol(x)
  pi_c <- matrix(0, r, k)
  pi_d <- matrix(0, r, k)

  for (i in seq_len(r)) {
    for (j in seq_len(k)) {
      if (i < r && j < k) {
        pi_c[i, j] <- sum(x[(i + 1):r, (j + 1):k, drop = FALSE])
      }
      if (i < r && j > 1L) {
        pi_d[i, j] <- sum(x[(i + 1):r, 1:(j - 1), drop = FALSE])
      }
    }
  }

  # Also count from other direction for symmetry
  pi_c2 <- matrix(0, r, k)
  pi_d2 <- matrix(0, r, k)
  for (i in seq_len(r)) {
    for (j in seq_len(k)) {
      if (i > 1L && j > 1L) {
        pi_c2[i, j] <- sum(x[1:(i - 1), 1:(j - 1), drop = FALSE])
      }
      if (i > 1L && j < k) {
        pi_d2[i, j] <- sum(x[1:(i - 1), (j + 1):k, drop = FALSE])
      }
    }
  }

  C <- sum(x * pi_c)
  D <- sum(x * pi_d)

  list(
    C = C,
    D = D,
    pi_c = pi_c + pi_c2,
    pi_d = pi_d + pi_d2
  )
}


# -- Nominal measures ---------------------------------------------------------

#' Cram&eacute;r's V
#'
#' `cramer_v()` computes Cram&eacute;r's V for a two-way contingency table,
#' measuring the strength of association between two categorical variables.
#'
#' @param x A contingency table (of class `table`).
#' @param detail Logical. If `FALSE` (default), return the estimate
#'   as a numeric scalar. If `TRUE`, return a named numeric vector
#'   including confidence interval and p-value.
#' @param conf_level A single number strictly between 0 and 1 giving
#'   the confidence level (default `0.95`). Only used when
#'   `detail = TRUE`. Set to `NULL` to omit the confidence interval.
#'   Any other value -- including percentages such as `95` -- raises
#'   a classed error (`spicy_invalid_input`).
#' @param digits Number of decimal places used when printing the
#'   result (default `3`). Only affects the `detail = TRUE` output.
#'
#' @return When `detail = FALSE`: a single numeric value (the
#'   estimate).
#'   When `detail = TRUE` and `conf_level` is non-`NULL`:
#'   `c(estimate, se, ci_lower, ci_upper, p_value)`.
#'   When `detail = TRUE` and `conf_level = NULL`:
#'   `c(estimate, se, p_value)`.
#'   The p-value tests the null hypothesis of no association
#'   (Pearson chi-squared test).
#'
#' @details
#' Cram&eacute;r's V is computed as
#' \eqn{V = \sqrt{\chi^2 / (n \cdot (k - 1))}}, where \eqn{\chi^2}
#' is the Pearson chi-squared statistic, \eqn{n} is the total count,
#' and \eqn{k = \min(r, c)}. The point estimate matches the
#' DescTools (Signorell et al., 2024) and SPSS implementations.
#' The confidence interval uses the Fisher z-transformation
#' on \eqn{V} (\eqn{\tanh(\mathrm{atanh}(V) \pm z_{\alpha/2} /
#' \sqrt{n - 3})}), which differs from the noncentral chi-squared
#' or bootstrap CIs reported by `DescTools::CramerV()`.
#'
#' @references
#' Agresti, A. (2002). *Categorical Data Analysis* (2nd ed.). Wiley.
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' Liebetrau, A. M. (1983). *Measures of Association*. Sage.
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' cramer_v(tab)
#' cramer_v(tab, detail = TRUE)
#' cramer_v(tab, detail = TRUE, conf_level = NULL)
#'
#' @seealso [phi()], [contingency_coef()], [assoc_measures()]
#' @family association measures
#' @export
cramer_v <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  n <- sum(x)
  k <- min(nrow(x), ncol(x)) - 1L
  chi <- suppressWarnings(stats::chisq.test(x, correct = FALSE))
  chi2 <- as.numeric(chi$statistic)
  # A zero row / column margin gives zero expected counts, so the
  # chi-squared statistic is NaN (0/0). Without this guard the
  # no-detail branch returns a silent NaN and the detail branch
  # crashes at the `V > 0` CI condition. Same warn-and-NA policy as
  # the degenerate branches of `lambda_gk()` and the ordinal
  # measures; the message is shared by all three chi-squared-derived
  # measures so `assoc_measures()` re-emits it once.
  if (!is.finite(chi2)) {
    spicy_warn(
      "The chi-squared statistic is NaN on this table (zero row or column margin); returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }
  V <- sqrt(chi2 / (n * k))

  if (!detail) {
    return(V)
  }

  p_value <- as.numeric(chi$p.value)

  ci_lower <- NULL
  ci_upper <- NULL
  if (!is.null(conf_level) && !is.na(conf_level) && n > 3 && V > 0) {
    z_alpha <- stats::qnorm(1 - (1 - conf_level) / 2)
    ci_lower <- max(0, tanh(atanh(V) - z_alpha / sqrt(n - 3)))
    ci_upper <- min(1, tanh(atanh(V) + z_alpha / sqrt(n - 3)))
  }

  .assoc_result(
    V,
    conf_level = conf_level,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    digits = digits
  )
}


#' Phi coefficient
#'
#' `phi()` computes the phi coefficient for a 2x2 contingency table.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests the null hypothesis of no association
#'   (Pearson chi-squared test).
#'
#' @details
#' The phi coefficient is \eqn{\phi = \sqrt{\chi^2 / n}}. It is
#' equivalent to Cram&eacute;r's V for 2x2 tables and equals the absolute
#' value of the Pearson correlation between the two binary
#' variables -- spicy returns only the magnitude (always
#' non-negative), matching the DescTools (Signorell et al., 2024)
#' and PSPP conventions. SPSS itself SIGNS phi on 2x2 tables (its
#' CROSSTABS algorithm sets the sign to that of the Pearson
#' correlation), so SPSS output can show a negative value of the
#' same magnitude. To recover the signed direction of the
#' 2x2 association, compute the Pearson correlation directly
#' (e.g. `cor(x, y)` after coding both variables 0/1).
#'
#' The confidence interval uses the Fisher z-transformation on
#' \eqn{\phi}; see [cramer_v()] for the formula and full references.
#'
#' @references
#' Liebetrau, A. M. (1983). *Measures of Association*. Sage.
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$sex)
#' phi(tab)
#' phi(tab, detail = TRUE)
#'
#' @seealso [cramer_v()], [yule_q()], [assoc_measures()]
#' @family association measures
#' @export
phi <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x, min_dim = c(2L, 2L))
  .validate_conf_level(conf_level)
  if (nrow(x) != 2L || ncol(x) != 2L) {
    spicy_abort(
      "`x` must be a 2x2 table for the phi coefficient.",
      class = "spicy_unsupported"
    )
  }
  n <- sum(x)
  chi <- suppressWarnings(stats::chisq.test(x, correct = FALSE))
  chi2 <- as.numeric(chi$statistic)
  # Zero-margin guard; see the twin comment in `cramer_v()`.
  if (!is.finite(chi2)) {
    spicy_warn(
      "The chi-squared statistic is NaN on this table (zero row or column margin); returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }
  ph <- sqrt(chi2 / n)

  if (!detail) {
    return(ph)
  }

  p_value <- as.numeric(chi$p.value)

  ci_lower <- NULL
  ci_upper <- NULL
  if (!is.null(conf_level) && !is.na(conf_level) && n > 3 && ph > 0) {
    z_alpha <- stats::qnorm(1 - (1 - conf_level) / 2)
    ci_lower <- max(0, tanh(atanh(ph) - z_alpha / sqrt(n - 3)))
    ci_upper <- min(1, tanh(atanh(ph) + z_alpha / sqrt(n - 3)))
  }

  .assoc_result(
    ph,
    conf_level = conf_level,
    p_value = p_value,
    ci_lower = ci_lower,
    ci_upper = ci_upper,
    digits = digits
  )
}


#' Pearson's contingency coefficient
#'
#' `contingency_coef()` computes Pearson's contingency coefficient C
#' for a two-way contingency table.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests the null hypothesis of no association
#'   (Pearson chi-squared test). CI values are `NA` because no
#'   standard asymptotic SE exists for C.
#'
#' @details
#' The contingency coefficient is
#' \eqn{C = \sqrt{\chi^2 / (\chi^2 + n)}}.
#' It ranges from 0 (independence) to a maximum that depends on
#' the table dimensions. No standard asymptotic standard error exists,
#' so the confidence interval is not computed.
#'
#' @references
#' Liebetrau, A. M. (1983). *Measures of Association*. Sage.
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' contingency_coef(tab)
#'
#' @seealso [cramer_v()], [assoc_measures()]
#' @family association measures
#' @export
contingency_coef <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  n <- sum(x)
  chi <- suppressWarnings(stats::chisq.test(x, correct = FALSE))
  chi2 <- as.numeric(chi$statistic)
  # Zero-margin guard; see the twin comment in `cramer_v()`.
  if (!is.finite(chi2)) {
    spicy_warn(
      "The chi-squared statistic is NaN on this table (zero row or column margin); returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }
  C_val <- sqrt(chi2 / (chi2 + n))

  if (!detail) {
    return(C_val)
  }

  p_value <- as.numeric(chi$p.value)

  .assoc_result(
    C_val,
    conf_level = conf_level,
    p_value = p_value,
    ci_lower = NA_real_,
    ci_upper = NA_real_,
    digits = digits
  )
}


#' Yule's Q
#'
#' `yule_q()` computes Yule's Q coefficient of association for a 2x2
#' contingency table.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: Q = 0 (Wald z-test).
#'
#' @details
#' For a 2x2 table with cells \eqn{a, b, c, d}, Yule's Q is
#' \eqn{Q = (ad - bc) / (ad + bc)}. It is equivalent to the
#' Goodman-Kruskal Gamma for 2x2 tables. The asymptotic standard
#' error is
#' \eqn{SE = 0.5 (1 - Q^2) \sqrt{1/a + 1/b + 1/c + 1/d}}.
#'
#' Edge cases: when `ad + bc = 0`, Q itself is undefined and the
#' function returns `NA` with a `spicy_undefined_stat` warning.
#' When any cell is zero (and `ad + bc > 0`), Q is well-defined
#' but the SE formula divides by zero -- the point estimate is
#' returned, and `se`, `ci_lower`, `ci_upper`, and `p_value` are
#' all `NA`.
#'
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024); see [cramer_v()] for full references.
#'
#' @references
#' Yule, G. U. (1900). On the association of attributes in
#' statistics. *Philosophical Transactions of the Royal Society of
#' London, Series A*, 194, 257-319. \doi{10.1098/rsta.1900.0019}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$sex)
#' yule_q(tab)
#'
#' @seealso [phi()], [gamma_gk()], [assoc_measures()]
#' @family association measures
#' @export
yule_q <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x, min_dim = c(2L, 2L))
  .validate_conf_level(conf_level)
  if (nrow(x) != 2L || ncol(x) != 2L) {
    spicy_abort(
      "`x` must be a 2x2 table for Yule's Q.",
      class = "spicy_unsupported"
    )
  }
  a <- x[1, 1]
  b <- x[1, 2]
  c_ <- x[2, 1]
  d <- x[2, 2]
  ad <- a * d
  bc <- b * c_

  if (ad + bc == 0) {
    spicy_warn(
      "Yule's Q is undefined when ad + bc = 0; returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  Q <- (ad - bc) / (ad + bc)

  if (!detail) {
    return(Q)
  }

  if (any(c(a, b, c_, d) == 0)) {
    se <- NA_real_
    p_value <- NA_real_
  } else {
    se <- 0.5 * (1 - Q^2) * sqrt(1 / a + 1 / b + 1 / c_ + 1 / d)
    p_value <- 2 * stats::pnorm(-abs(Q / se))
  }

  .assoc_result(
    Q,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = -1,
    upper_bound = 1,
    digits = digits
  )
}


#' Goodman-Kruskal's Lambda
#'
#' `lambda_gk()` computes Goodman-Kruskal's Lambda, a proportional
#' reduction in error (PRE) measure for nominal variables.
#'
#' @inheritParams cramer_v
#' @param direction Direction of prediction:
#'   `"symmetric"` (default), `"row"` (column predicts row),
#'   or `"column"` (row predicts column).
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: lambda = 0 (Wald z-test).
#'
#' @details
#' Lambda measures how much prediction error is reduced when
#' the independent variable is used to predict the dependent
#' variable. It ranges from 0 (no reduction) to 1 (perfect
#' prediction). Lambda can equal zero even when variables
#' are associated if the modal category dominates in every
#' column (or row).
#'
#' The default `direction = "symmetric"` follows the SPSS and
#' DescTools convention: symmetric lambda is a standard,
#' well-defined variant with its own asymptotic standard error.
#' [somers_d()] deliberately differs (its default is `"row"`)
#' because its symmetric form is a derived quantity without an
#' analytic SE; see its documentation.
#'
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024); see [cramer_v()] for full references.
#'
#' @references
#' Goodman, L. A., & Kruskal, W. H. (1954). Measures of association
#' for cross classifications. *Journal of the American Statistical
#' Association*, 49(268), 732-764. \doi{10.2307/2281536}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' lambda_gk(tab)
#' lambda_gk(tab, direction = "row")
#' lambda_gk(tab, direction = "column", detail = TRUE)
#'
#' @seealso [goodman_kruskal_tau()], [uncertainty_coef()],
#'   [assoc_measures()]
#' @family association measures
#' @export
lambda_gk <- function(
  x,
  direction = c("symmetric", "row", "column"),
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  direction <- spicy_match_arg(direction)
  n <- sum(x)

  nr <- nrow(x)
  nc <- ncol(x)
  rsum <- rowSums(x)
  csum <- colSums(x)
  rmax <- apply(x, 1, max)
  cmax <- apply(x, 2, max)
  max_rsum <- max(rsum)
  max_csum <- max(csum)

  # Defend the degenerate denominator zero case (a "rank-1" table
  # where every observation is in a single row -- max_rsum = n --
  # or in a single column -- max_csum = n -- or both for the
  # symmetric direction). Without this guard the estimate is
  # `0 / 0 = NaN`, the no-detail branch returns silent NaN, and
  # the detail branch errors at the unguarded `if (se > 0)` step
  # because `is.na(NaN) > 0` is itself NA. Mirrors the same
  # defensive pattern in `gamma_gk()` (`C + D == 0`),
  # `kendall_tau_b()` (`(n0 - n1)(n0 - n2) == 0`) and
  # `somers_d()` (denom == 0).
  denom <- switch(
    direction,
    symmetric = n - 0.5 * (max_csum + max_rsum),
    column = n - max_csum,
    row = n - max_rsum
  )
  if (denom == 0) {
    spicy_warn(
      sprintf(
        "Lambda is undefined for direction = \"%s\" on this table (one variable is constant); returning NA.",
        direction
      ),
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  est <- switch(
    direction,
    symmetric = {
      0.5 *
        (sum(rmax, cmax) - (max_csum + max_rsum)) /
        (n - 0.5 * (max_csum + max_rsum))
    },
    column = (sum(rmax) - max_csum) / (n - max_csum),
    row = (sum(cmax) - max_rsum) / (n - max_rsum)
  )

  if (!detail) {
    return(est)
  }

  # ASE (DescTools approach)
  sigma2 <- switch(
    direction,
    row = {
      L_row_max <- min(which(rsum == max_rsum))
      L_row <- integer(nc)
      for (i in seq_len(nc)) {
        if (x[L_row_max, i] == max_rsum) {
          L_row[i] <- L_row_max
        } else {
          L_row[i] <- min(which(x[, i] == cmax[i]))
        }
      }
      (n - sum(cmax)) *
        (sum(cmax) + max_rsum - 2 * sum(cmax[which(L_row == L_row_max)])) /
        (n - max_rsum)^3
    },
    column = {
      L_col_max <- min(which(csum == max_csum))
      L_col <- integer(nr)
      for (i in seq_len(nr)) {
        if (x[i, L_col_max] == max_csum) {
          L_col[i] <- L_col_max
        } else {
          L_col[i] <- min(which(x[i, ] == rmax[i]))
        }
      }
      (n - sum(rmax)) *
        (sum(rmax) + max_csum - 2 * sum(rmax[which(L_col == L_col_max)])) /
        (n - max_csum)^3
    },
    symmetric = {
      l <- min(which(csum == max_csum))
      k <- min(which(rsum == max_rsum))
      li <- apply(x, 1, which.max)
      ki <- apply(x, 2, which.max)
      w <- 2 * n - max_csum - max_rsum
      v <- 2 * n - sum(rmax, cmax)
      xx <- sum(rmax[li == l], cmax[ki == k], rmax[k], cmax[l])
      y <- 8 * n - w - v - 2 * xx
      t_vec <- vapply(
        seq_along(li),
        \(i) {
          ki[li[i]] == i && li[ki[li[i]]] == li[i]
        },
        logical(1)
      )
      (w * v * y - 2 * w^2 * (n - sum(rmax[t_vec])) - 2 * v^2 * (n - x[k, l])) /
        w^4
    }
  )

  se <- sqrt(max(0, sigma2))
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(est / se))
  } else {
    NA_real_
  }

  .assoc_result(
    est,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = 0,
    upper_bound = 1,
    digits = digits
  )
}


#' Goodman-Kruskal's Tau
#'
#' `goodman_kruskal_tau()` computes Goodman-Kruskal's Tau, a
#' proportional reduction in error (PRE) measure for nominal
#' variables.
#'
#' @inheritParams cramer_v
#' @param direction Direction of prediction:
#'   `"row"` (default, column predicts row) or
#'   `"column"` (row predicts column).
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: tau = 0 (Wald z-test).
#'
#' @details
#' Unlike [lambda_gk()], Goodman-Kruskal's Tau uses all cell
#' frequencies rather than only the modal categories, making it
#' more sensitive to association patterns where lambda may be
#' zero. Goodman-Kruskal's Tau is intrinsically directional and
#' has no canonical symmetric form (unlike [lambda_gk()] or
#' [uncertainty_coef()]); only `"row"` and `"column"` are
#' supported.
#'
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024); see [cramer_v()] for full references.
#'
#' @references
#' Goodman, L. A., & Kruskal, W. H. (1954). Measures of association
#' for cross classifications. *Journal of the American Statistical
#' Association*, 49(268), 732-764. \doi{10.2307/2281536}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' goodman_kruskal_tau(tab)
#' goodman_kruskal_tau(tab, direction = "column", detail = TRUE)
#'
#' @seealso [lambda_gk()], [uncertainty_coef()], [assoc_measures()]
#' @family association measures
#' @export
goodman_kruskal_tau <- function(
  x,
  direction = c("row", "column"),
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  direction <- spicy_match_arg(direction)
  n <- sum(x)
  rsum <- rowSums(x)
  csum <- colSums(x)

  # Defend the degenerate denominator zero case (a "rank-1" table
  # where every observation falls in a single row, for `direction
  # = "row"`, or in a single column, for `direction = "column"`).
  # Without this guard `(n - v) = 0` yields silent `NaN`. Mirrors
  # the same defensive pattern in `gamma_gk()` and `lambda_gk()`.
  v <- if (direction == "row") {
    sum(rsum^2) / n
  } else {
    sum(csum^2) / n
  }
  if (n - v == 0) {
    spicy_warn(
      sprintf(
        "Goodman-Kruskal Tau is undefined for direction = \"%s\" on this table (the predicted variable is constant); returning NA.",
        direction
      ),
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  if (direction == "row") {
    # Column predicts row
    d <- 0
    for (j in seq_len(ncol(x))) {
      if (csum[j] > 0) {
        d <- d + sum(x[, j]^2) / csum[j]
      }
    }
    tau <- (d - v) / (n - v)
  } else {
    # Row predicts column
    d <- 0
    for (i in seq_len(nrow(x))) {
      if (rsum[i] > 0) {
        d <- d + sum(x[i, ]^2) / rsum[i]
      }
    }
    tau <- (d - v) / (n - v)
  }

  if (!detail) {
    return(unname(tau))
  }

  # ASE (DescTools gradient approach)
  se <- .ase_gk_tau(x, direction)
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(tau / se))
  } else {
    NA_real_
  }

  .assoc_result(
    unname(tau),
    se,
    conf_level = conf_level,
    p_value = unname(p_value),
    lower_bound = 0,
    upper_bound = 1,
    digits = digits
  )
}


.ase_gk_tau <- function(x, direction) {
  n <- sum(x)
  rsum <- rowSums(x)
  csum <- colSums(x)
  r <- nrow(x)
  k <- ncol(x)

  # DescTools formula exactly
  n_err_uncond <- n^2
  if (direction == "row") {
    for (j in seq_len(k)) {
      if (csum[j] > 0) {
        n_err_uncond <- n_err_uncond - n * sum(x[, j]^2 / csum[j])
      }
    }
    n_err_cond <- n^2 - sum(rsum^2)
    v <- n_err_uncond / n^2
    d <- n_err_cond / n^2
    f <- d * (v + 1) - 2 * v
    var_tau <- 0
    for (i in seq_len(r)) {
      for (j in seq_len(k)) {
        if (csum[j] > 0) {
          term <- -2 *
            v *
            (rsum[i] / n) +
            d *
              ((2 * x[i, j] / csum[j]) -
                sum((x[, j] / csum[j])^2)) -
            f
          var_tau <- var_tau + x[i, j] * term^2 / (n^2 * d^4)
        }
      }
    }
  } else {
    for (i in seq_len(r)) {
      if (rsum[i] > 0) {
        n_err_uncond <- n_err_uncond - n * sum(x[i, ]^2 / rsum[i])
      }
    }
    n_err_cond <- n^2 - sum(csum^2)
    v <- n_err_uncond / n^2
    d <- n_err_cond / n^2
    f <- d * (v + 1) - 2 * v
    var_tau <- 0
    for (i in seq_len(r)) {
      for (j in seq_len(k)) {
        if (rsum[i] > 0) {
          term <- -2 *
            v *
            (csum[j] / n) +
            d *
              ((2 * x[i, j] / rsum[i]) -
                sum((x[i, ] / rsum[i])^2)) -
            f
          var_tau <- var_tau + x[i, j] * term^2 / (n^2 * d^4)
        }
      }
    }
  }
  sqrt(max(0, var_tau))
}


#' Uncertainty coefficient
#'
#' `uncertainty_coef()` computes the Uncertainty Coefficient
#' (Theil's U) for a two-way contingency table, based on
#' information entropy.
#'
#' @inheritParams cramer_v
#' @param direction Direction of prediction:
#'   `"symmetric"` (default), `"row"` (column predicts row),
#'   or `"column"` (row predicts column).
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: U = 0 (Wald z-test).
#'
#' @details
#' The uncertainty coefficient measures association using Shannon
#' entropy. Let \eqn{H_X} and \eqn{H_Y} be the marginal entropies
#' of the **row** and **column** variables respectively, and
#' \eqn{H_{XY}} the joint entropy.
#' \itemize{
#'   \item `direction = "row"` (column predicts row):
#'     \eqn{U = (H_X + H_Y - H_{XY}) / H_X}.
#'   \item `direction = "column"` (row predicts column):
#'     \eqn{U = (H_X + H_Y - H_{XY}) / H_Y}.
#'   \item `direction = "symmetric"`:
#'     \eqn{U = 2 (H_X + H_Y - H_{XY}) / (H_X + H_Y)}.
#' }
#'
#' The default `direction = "symmetric"` follows the SPSS and
#' DescTools convention: the symmetric coefficient is a standard,
#' well-defined variant with its own asymptotic standard error.
#' [somers_d()] deliberately differs (its default is `"row"`)
#' because its symmetric form is a derived quantity without an
#' analytic SE; see its documentation.
#'
#' When the marginal entropy in the denominator is zero (the
#' predicted variable is constant, e.g. an unused factor level),
#' the coefficient is the undefined form \eqn{0/0}: the function
#' returns `NA` with a `spicy_undefined_stat` warning, like the
#' other measures in the family. For `direction = "symmetric"`
#' this happens only when both variables are constant; with a
#' single constant variable the symmetric coefficient is a
#' well-defined 0.
#'
#' The entropy terms use the standard mathematical convention
#' \eqn{0 \log 0 = 0}, matching SPSS / PSPP `CROSSTABS` and the
#' definition in Cover & Thomas (2006). Note that
#' `DescTools::UncertCoef()` applies an additional Laplace
#' correction (replacing zero cells with \eqn{1/n^2}) before the
#' entropy computation, which produces slightly different point
#' estimates on tables with empty cells; that correction is
#' uncommon in the information-theory literature and is not used
#' here. The asymptotic standard errors follow the DescTools delta
#' method; see [cramer_v()] for full references.
#'
#' @references
#' Cover, T. M., & Thomas, J. A. (2006). *Elements of Information
#' Theory* (2nd ed.). Wiley. \doi{10.1002/047174882X}
#'
#' Theil, H. (1970). On the estimation of relationships involving
#' qualitative variables. *American Journal of Sociology*, 76(1),
#' 103-154. \doi{10.1086/224909}
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' uncertainty_coef(tab)
#' uncertainty_coef(tab, direction = "row", detail = TRUE)
#'
#' @seealso [lambda_gk()], [goodman_kruskal_tau()], [assoc_measures()]
#' @family association measures
#' @export
uncertainty_coef <- function(
  x,
  direction = c("symmetric", "row", "column"),
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  direction <- spicy_match_arg(direction)
  n <- sum(x)

  rsum <- rowSums(x)
  csum <- colSums(x)

  # DescTools uses natural log on counts/n. Filter zero margins to avoid
  # 0 * log(0) = NaN -- the `H_xy` line already guards on cells via x>0.
  rsum_pos <- rsum[rsum > 0]
  csum_pos <- csum[csum > 0]
  H_x <- -sum((rsum_pos * log(rsum_pos / n)) / n)
  H_y <- -sum((csum_pos * log(csum_pos / n)) / n)
  H_xy <- -sum(x[x > 0] * log(x[x > 0] / n) / n)

  mi <- H_x + H_y - H_xy # mutual information

  # Defend the degenerate zero-entropy denominator (a constant
  # variable has H = 0, making U the undefined form 0 / 0). Mirrors
  # the warn-and-NA pattern of `lambda_gk()` and
  # `goodman_kruskal_tau()`. When only ONE variable is constant, the
  # symmetric form is a genuine 0 (`2 * 0 / (0 + H)`), so the
  # symmetric guard triggers only when both variables are constant
  # (every observation in a single cell).
  h_denom <- switch(
    direction,
    row = H_x,
    column = H_y,
    symmetric = H_x + H_y
  )
  if (h_denom == 0) {
    spicy_warn(
      sprintf(
        "The uncertainty coefficient is undefined for direction = \"%s\" on this table (%s); returning NA.",
        direction,
        if (direction == "symmetric") {
          "both variables are constant"
        } else {
          "the predicted variable is constant"
        }
      ),
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  U <- switch(
    direction,
    row = mi / H_x,
    column = mi / H_y,
    symmetric = 2 * mi / (H_x + H_y)
  )

  if (!detail) {
    return(U)
  }

  # ASE (DescTools approach)
  se <- .ase_uncert_coef(x, direction, H_x, H_y, H_xy)
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(U / se))
  } else {
    NA_real_
  }

  .assoc_result(
    U,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = 0,
    upper_bound = 1,
    digits = digits
  )
}


.ase_uncert_coef <- function(x, direction, H_x, H_y, H_xy) {
  n <- sum(x)
  rsum <- rowSums(x)
  csum <- colSums(x)
  r <- nrow(x)
  k <- ncol(x)

  # DescTools formula exactly
  if (direction == "symmetric") {
    log_outer <- log(rsum %o% csum / n^2)
    log_xn <- matrix(0, r, k)
    nz <- x > 0
    log_xn[nz] <- log(x[nz] / n)
    terms <- x * (H_xy * log_outer - (H_x + H_y) * log_xn)^2
    terms[!nz] <- 0
    sigma2 <- 4 * sum(terms) / (n^2 * (H_x + H_y)^4)
  } else {
    var_rc <- 0
    var_cr <- 0
    for (i in seq_len(r)) {
      for (j in seq_len(k)) {
        if (x[i, j] > 0) {
          var_rc <- var_rc +
            x[i, j] *
              (H_x *
                log(x[i, j] / csum[j]) +
                (H_y - H_xy) * log(rsum[i] / n))^2 /
              (n^2 * H_x^4)
          var_cr <- var_cr +
            x[i, j] *
              (H_y *
                log(x[i, j] / rsum[i]) +
                (H_x - H_xy) * log(csum[j] / n))^2 /
              (n^2 * H_y^4)
        }
      }
    }
    sigma2 <- if (direction == "row") var_rc else var_cr
  }
  sqrt(max(0, sigma2))
}


# -- Ordinal measures ---------------------------------------------------------

#' Goodman-Kruskal Gamma
#'
#' `gamma_gk()` computes the Goodman-Kruskal Gamma statistic for a
#' two-way contingency table of ordinal variables.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: gamma = 0 (Wald z-test).
#'
#' @details
#' Gamma is computed as \eqn{\gamma = (C - D) / (C + D)}, where
#' \eqn{C} and \eqn{D} are the numbers of concordant and
#' discordant pairs. It ignores tied pairs, making it appropriate
#' for ordinal variables with many ties.
#' When the asymptotic standard error is zero (e.g. a perfect
#' association), the Wald z-test is undefined and the p-value is
#' `NA`, matching the other measures in the family.
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024); see [cramer_v()] for full references.
#'
#' @references
#' Goodman, L. A., & Kruskal, W. H. (1954). Measures of association
#' for cross classifications. *Journal of the American Statistical
#' Association*, 49(268), 732-764. \doi{10.2307/2281536}
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$education, sochealth$self_rated_health)
#' gamma_gk(tab)
#' gamma_gk(tab, detail = TRUE)
#'
#' @seealso [kendall_tau_b()], [kendall_tau_c()], [somers_d()],
#'   [assoc_measures()]
#' @family association measures
#' @export
gamma_gk <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  cd <- .concordance_counts(x)
  C <- cd$C
  D <- cd$D

  if (C + D == 0) {
    spicy_warn(
      "No concordant or discordant pairs; returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  G <- (C - D) / (C + D)

  if (!detail) {
    return(G)
  }

  # ASE (Agresti, 2002)
  psi <- 2 * (D * cd$pi_c - C * cd$pi_d) / (C + D)^2
  se <- sqrt(sum(x * psi^2) - (sum(x * psi))^2)

  # A zero SE makes the Wald z-test undefined -- report NA rather
  # than 0 / NaN. Same gate as `lambda_gk()`, `goodman_kruskal_tau()`,
  # `uncertainty_coef()` and `somers_d()`.
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(G / se))
  } else {
    NA_real_
  }

  .assoc_result(
    G,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = -1,
    upper_bound = 1,
    digits = digits
  )
}


#' Kendall's Tau-b
#'
#' `kendall_tau_b()` computes Kendall's Tau-b for a two-way
#' contingency table of ordinal variables.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: tau-b = 0 (Wald z-test).
#'
#' @details
#' Kendall's Tau-b is computed as
#' \eqn{\tau_b = (C - D) / \sqrt{(n_0 - n_1)(n_0 - n_2)}},
#' where \eqn{n_0 = n(n-1)/2}, \eqn{n_1} is the number of
#' pairs tied on the row variable, and \eqn{n_2} is the number
#' tied on the column variable. Tau-b corrects for ties and is
#' appropriate for square tables.
#' When the asymptotic standard error is zero (e.g. a perfect
#' association), the Wald z-test is undefined and the p-value is
#' `NA`, matching the other measures in the family.
#'
#' The asymptotic standard error is the Brown and Benedetti (1977)
#' ASE1, as printed by SPSS / PSPP `CROSSTABS`. It deliberately
#' diverges from `DescTools::KendallTauB()`, whose implementation
#' mis-scales one margin term of the gradient; see [cramer_v()]
#' for full references.
#'
#' @references
#' Kendall, M. G. (1938). A new measure of rank correlation.
#' *Biometrika*, 30(1-2), 81-93. \doi{10.2307/2332226}
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' @examples
#' tab <- table(sochealth$education, sochealth$self_rated_health)
#' kendall_tau_b(tab)
#'
#' @seealso [kendall_tau_c()], [gamma_gk()], [somers_d()],
#'   [assoc_measures()]
#' @family association measures
#' @export
kendall_tau_b <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  n <- sum(x)
  cd <- .concordance_counts(x)
  C <- cd$C
  D <- cd$D

  rsum <- rowSums(x)
  csum <- colSums(x)

  n0 <- n * (n - 1) / 2
  n1 <- sum(rsum * (rsum - 1)) / 2 # row ties
  n2 <- sum(csum * (csum - 1)) / 2 # column ties

  denom <- sqrt((n0 - n1) * (n0 - n2))
  if (denom == 0) {
    spicy_warn(
      "Tau-b is undefined for this table; returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  tau_b <- (C - D) / denom

  if (!detail) {
    return(tau_b)
  }

  # ASE1 (Brown & Benedetti, 1977; SPSS Statistics Algorithms).
  # `tauphi` is (delta1 * delta2)^2 times the gradient of
  # tau_b = Pdiff / (delta1 * delta2) with respect to the cell
  # probabilities: the row-margin term carries delta2 / delta1 and
  # the column-margin term delta1 / delta2. This deliberately
  # diverges from `DescTools::KendallTauB()`, which multiplies the
  # column-margin term by delta1 * delta2 instead of dividing (a
  # transcription error in its gradient); the form below matches
  # PSPP 2.0 CROSSTABS ASE1, the SPSS Statistics Algorithms closed
  # form, and an independent numeric delta-method oracle to 7
  # decimals on every table validated (see tests).
  pi <- x / n
  rowsum <- rowSums(pi)
  colsum <- colSums(pi)
  pdiff <- (cd$pi_c - cd$pi_d) / n
  Pdiff <- 2 * (C - D) / n^2
  rowmat <- matrix(rep(rowsum, ncol(x)), ncol = ncol(x))
  colmat <- matrix(rep(colsum, nrow(x)), nrow = nrow(x), byrow = TRUE)
  delta1 <- sqrt(1 - sum(rowsum^2))
  delta2 <- sqrt(1 - sum(colsum^2))

  tauphi <- 2 *
    pdiff *
    delta1 *
    delta2 +
    Pdiff * (rowmat * delta2 / delta1 + colmat * delta1 / delta2)

  se_sq <- (sum(pi * tauphi^2) - sum(pi * tauphi)^2) /
    (delta1 * delta2)^4 /
    n
  if (se_sq < .Machine$double.eps * 10) {
    se_sq <- 0
  }
  se <- sqrt(se_sq)

  # Zero-SE gate: see the comment in `gamma_gk()`.
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(tau_b / se))
  } else {
    NA_real_
  }

  .assoc_result(
    tau_b,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = -1,
    upper_bound = 1,
    digits = digits
  )
}


#' Kendall's Tau-c (Stuart's Tau-c)
#'
#' `kendall_tau_c()` computes Stuart's Tau-c (also known as
#' Kendall's Tau-c) for a two-way contingency table of ordinal
#' variables.
#'
#' @inheritParams cramer_v
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: tau-c = 0 (Wald z-test).
#'
#' @details
#' Stuart's Tau-c is computed as
#' \eqn{\tau_c = 2m(C - D) / (n^2(m - 1))}, where
#' \eqn{m = \min(r, c)}. It is designed for rectangular tables;
#' the estimate is bounded by \eqn{[-1, 1]} only when the table is
#' square, and may fall outside that range otherwise.
#' When the asymptotic standard error is zero (e.g. a perfect
#' association), the Wald z-test is undefined and the p-value is
#' `NA`, matching the other measures in the family.
#' When one variable is constant (all observations in a single row
#' or column), there are no untied pairs and the statistic
#' degenerates to a meaningless 0: the function returns `NA` with a
#' `spicy_undefined_stat` warning, like its siblings, matching the
#' SPSS / PSPP behavior of reporting no value.
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024); see [cramer_v()] for full references.
#'
#' @references
#' Stuart, A. (1953). The estimation and comparison of strengths of
#' association in contingency tables. *Biometrika*, 40(1-2),
#' 105-110. \doi{10.2307/2333101}
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$education, sochealth$self_rated_health)
#' kendall_tau_c(tab)
#'
#' @seealso [kendall_tau_b()], [gamma_gk()], [somers_d()],
#'   [assoc_measures()]
#' @family association measures
#' @export
kendall_tau_c <- function(
  x,
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  n <- sum(x)
  # `.validate_table()` enforces nrow >= 2 and ncol >= 2, so `m >= 2`
  # and the `(m - 1)` denominator below is always positive.
  m <- min(nrow(x), ncol(x))
  cd <- .concordance_counts(x)
  C <- cd$C
  D <- cd$D

  # A constant variable (all observations in a single row or column)
  # leaves no untied pairs: C = D = 0 and the formula collapses to a
  # mechanical 0 with SE 0 and a zero-width CI, while SPSS / PSPP
  # report the statistic as missing. Warn-and-NA like the rest of
  # the ordinal family -- `kendall_tau_b()`'s denominator guard
  # fires on exactly these tables.
  rsum <- rowSums(x)
  csum <- colSums(x)
  n0 <- n * (n - 1) / 2
  n1 <- sum(rsum * (rsum - 1)) / 2 # row ties
  n2 <- sum(csum * (csum - 1)) / 2 # column ties
  if (n0 - n1 == 0 || n0 - n2 == 0) {
    spicy_warn(
      "Tau-c is undefined for this table (a constant variable); returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }

  tau_c <- 2 * m * (C - D) / (n^2 * (m - 1))

  if (!detail) {
    return(tau_c)
  }

  # ASE (DescTools approach)
  sigma2 <- 4 *
    m^2 /
    ((m - 1)^2 * n^4) *
    (sum(x * (cd$pi_c - cd$pi_d)^2) - 4 * (C - D)^2 / n)
  se <- sqrt(max(0, sigma2))

  # Zero-SE gate: see the comment in `gamma_gk()`.
  p_value <- if (!is.na(se) && se > 0) {
    2 * stats::pnorm(-abs(tau_c / se))
  } else {
    NA_real_
  }

  .assoc_result(
    tau_c,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = -1,
    upper_bound = 1,
    digits = digits
  )
}


#' Somers' D
#'
#' `somers_d()` computes Somers' D for a two-way contingency
#' table of ordinal variables.
#'
#' @inheritParams cramer_v
#' @param direction Direction of prediction:
#'   `"row"` (default, column predicts row),
#'   `"column"` (row predicts column),
#'   or `"symmetric"` (harmonic mean of both directions).
#'
#' @return Same structure as [cramer_v()]: a scalar when
#'   `detail = FALSE`, a named vector when `detail = TRUE`.
#'   The p-value tests H0: D = 0 (Wald z-test).
#'
#' @details
#' Somers' D is an asymmetric ordinal measure defined as
#' \eqn{d = (C - D) / (C + D + T)}, where \eqn{T} is the
#' number of pairs tied on the independent variable. The
#' symmetric version (`direction = "symmetric"`) is the
#' *harmonic* mean of the two asymmetric values, matching the
#' SPSS / PSPP convention; this is **not** identical to
#' Kendall's Tau-b (which is the *geometric* mean of the same
#' two quantities), although the two often agree to two
#' decimals. It is computed via the equivalent closed form
#' \eqn{2(C - D)} divided by the sum of the two asymmetric
#' denominators, so a table with exactly as many concordant as
#' discordant pairs (e.g. an independence pattern) yields the
#' well-defined value 0 -- the harmonic-mean form is 0/0 there --
#' as printed by SPSS / PSPP. The symmetric estimate
#' is `NA` only when one of the asymmetric directions is itself
#' undefined (with the same `spicy_undefined_stat` warning). No
#' analytic SE / CI is reported for the symmetric form: its `se`
#' is always `NA`, matching PSPP, which prints no ASE for it
#' (DescTools offers no symmetric form at all).
#'
#' The default `direction = "row"` differs deliberately from
#' [lambda_gk()] and [uncertainty_coef()] (which default to
#' `"symmetric"`): Somers' D is intrinsically asymmetric, its
#' symmetric form is a derived convention without inference, and
#' the reference implementation (`DescTools::SomersDelta()`)
#' offers only the two asymmetric directions, defaulting to
#' `"row"`.
#'
#' Standard error formulas for the asymmetric directions follow
#' the DescTools implementations (Signorell et al., 2024); see
#' [cramer_v()] for full references.
#'
#' @references
#' Somers, R. H. (1962). A new asymmetric measure of association
#' for ordinal variables. *American Sociological Review*, 27(6),
#' 799-811. \doi{10.2307/2090408}
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package. \doi{10.32614/CRAN.package.DescTools}
#'
#' @examples
#' tab <- table(sochealth$education, sochealth$self_rated_health)
#' somers_d(tab, direction = "row")
#' somers_d(tab, direction = "column", detail = TRUE)
#'
#' @seealso [kendall_tau_b()], [gamma_gk()], [assoc_measures()]
#' @family association measures
#' @export
somers_d <- function(
  x,
  direction = c("row", "column", "symmetric"),
  detail = FALSE,
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  direction <- spicy_match_arg(direction)
  n <- sum(x)
  cd <- .concordance_counts(x)
  C <- cd$C
  D <- cd$D

  rsum <- rowSums(x)
  csum <- colSums(x)

  n0 <- n * (n - 1) / 2
  n1 <- sum(rsum * (rsum - 1)) / 2 # row ties
  n2 <- sum(csum * (csum - 1)) / 2 # column ties

  # DescTools: ni. = colSums for "row", rowSums for "column"
  ni <- switch(direction, row = csum, column = rsum, symmetric = NULL)

  if (direction == "symmetric") {
    # SPSS/PSPP definition: symmetric Somers' D is the harmonic mean of
    # the two asymmetric values d(R|C) and d(C|R). It is NOT identical
    # to Kendall's tau-b (which is the geometric mean of the same two
    # quantities), although they often agree to two decimals.
    d_r <- somers_d(x, "row", detail = FALSE)
    d_c <- somers_d(x, "column", detail = FALSE)
    if (is.na(d_r) || is.na(d_c)) {
      # A degenerate direction already raised its classed
      # `spicy_undefined_stat` warning through the recursive call.
      d_sym <- NA_real_
    } else {
      # Algebraically identical to the harmonic mean
      # 2 * d_r * d_c / (d_r + d_c) whenever C != D, but stays
      # defined -- a plain 0 -- when C == D (both asymmetric d are
      # 0 and the harmonic-mean form is the 0/0 trap). This is the
      # SAS / SPSS closed form 2(P - Q) / (Dr + Dc); PSPP prints
      # .000 on such independence-pattern tables. Both denominators
      # are positive here (a zero one returns NA above).
      d_sym <- 2 * (C - D) / ((n0 - n1) + (n0 - n2))
    }
    if (!detail) {
      return(d_sym)
    }
    # SE for the symmetric form is not implemented in DescTools either;
    # we report the estimate without an analytic CI / p-value.
    return(.assoc_result(
      d_sym,
      NA_real_,
      conf_level = conf_level,
      p_value = NA_real_,
      ci_lower = NA_real_,
      ci_upper = NA_real_,
      digits = digits
    ))
  }

  denom <- n0 - switch(direction, row = n2, column = n1)
  if (denom == 0) {
    spicy_warn(
      "Somers' d is undefined for this table; returning NA.",
      class = "spicy_undefined_stat"
    )
    return(.na_assoc_result(detail, conf_level, digits))
  }
  d_val <- (C - D) / denom

  if (!detail) {
    return(d_val)
  }

  # ASE (DescTools formula)
  wt <- n^2 - sum(ni^2)
  if (direction == "row") {
    n_minus_ni <- matrix(
      rep(n - csum, each = nrow(x)),
      nrow = nrow(x),
      ncol = ncol(x)
    )
  } else {
    n_minus_ni <- matrix(rep(n - rsum, ncol(x)), nrow = nrow(x), ncol = ncol(x))
  }
  sigma2 <- 4 /
    wt^4 *
    sum(x * (wt * (cd$pi_c - cd$pi_d) - 2 * (C - D) * n_minus_ni)^2)
  se <- sqrt(max(0, sigma2))

  p_value <- if (se > 0) {
    2 * stats::pnorm(-abs(d_val / se))
  } else {
    NA_real_
  }

  .assoc_result(
    d_val,
    se,
    conf_level = conf_level,
    p_value = p_value,
    lower_bound = -1,
    upper_bound = 1,
    digits = digits
  )
}


# -- Summary table ------------------------------------------------------------

#' Association measures summary table
#'
#' `assoc_measures()` computes a range of association measures for a
#' two-way contingency table and returns them in a tidy data frame.
#'
#' @param x A contingency table (of class `table`).
#' @param type Which family of measures to compute:
#'   `"all"` (default), `"nominal"`, or `"ordinal"`.
#' @param conf_level A single number strictly between 0 and 1 giving
#'   the confidence level (default `0.95`). Set to `NULL` to omit
#'   the confidence interval. Any other value -- including
#'   percentages such as `95` -- raises a classed error
#'   (`spicy_invalid_input`).
#' @param digits Number of decimal places used when printing the
#'   result (default `3`).
#'
#' @return A data frame with columns `measure`, `estimate`, `se`,
#'   `ci_lower`, `ci_upper`, and `p_value`. The `p_value` comes
#'   from two test families:
#'   \itemize{
#'     \item **Pearson chi-squared test of independence** for
#'       Cram&eacute;r's V, Phi, and the Contingency Coefficient (the
#'       three chi-squared-derived nominal measures). All three
#'       carry the same chi-squared *p*-value on a given table.
#'     \item **Wald z-test of H0: measure = 0** for every other
#'       measure: Yule's Q, Lambda, Goodman-Kruskal's Tau, the
#'       Uncertainty Coefficient, and all ordinal measures
#'       (Gamma, Tau-b, Tau-c, Somers' D).
#'   }
#'   Direction-dependent measures (`lambda_gk()`,
#'   `goodman_kruskal_tau()`, `uncertainty_coef()`, `somers_d()`)
#'   contribute one row per direction (`symmetric` / `R|C` / `C|R`
#'   where applicable), so the output has more rows than the
#'   number of helper functions.
#'
#' @details
#' `type = "all"` (the default) returns all nominal and ordinal
#' measures. Use `type = "nominal"` or `type = "ordinal"` to
#' restrict the output to a single family.
#'
#' The nominal family includes [cramer_v()], [contingency_coef()],
#' [lambda_gk()], [goodman_kruskal_tau()], [uncertainty_coef()],
#' and (for 2x2 tables) [phi()] and [yule_q()].
#'
#' The ordinal family includes [gamma_gk()], [kendall_tau_b()],
#' [kendall_tau_c()], and [somers_d()].
#'
#' Measures that are undefined on the given table appear as `NA`
#' rows (printed as an en dash). The classed warnings the individual
#' functions raise (e.g. `spicy_undefined_stat`) are re-emitted
#' once per distinct message after the table is assembled, so
#' condition handlers and `suppressWarnings()` behave as they do
#' for the individual functions.
#'
#' Standard error formulas follow the DescTools implementations
#' (Signorell et al., 2024), except for Kendall's Tau-b, whose
#' ASE follows Brown and Benedetti (1977) as printed by SPSS /
#' PSPP `CROSSTABS`; see [kendall_tau_b()].
#'
#' @examples
#' tab <- table(sochealth$smoking, sochealth$education)
#' assoc_measures(tab)
#' assoc_measures(tab, type = "nominal")
#' assoc_measures(tab, type = "ordinal")
#'
#' @references
#' Agresti, A. (2002). *Categorical Data Analysis* (2nd ed.). Wiley.
#'
#' Brown, M. B., & Benedetti, J. K. (1977). Sampling behavior of
#' tests for correlation in two-way contingency tables. *Journal of
#' the American Statistical Association*, 72(358), 309-315.
#' \doi{10.1080/01621459.1977.10480995}
#'
#' Liebetrau, A. M. (1983). *Measures of Association*. Sage.
#'
#' Signorell, A. et al. (2024). *DescTools: Tools for Descriptive
#' Statistics*. R package.
#'
#' @seealso [cramer_v()], [gamma_gk()], [kendall_tau_b()]
#' @family association measures
#' @export
assoc_measures <- function(
  x,
  type = c("all", "nominal", "ordinal"),
  conf_level = 0.95,
  digits = 3L
) {
  .validate_table(x)
  .validate_conf_level(conf_level)
  type <- spicy_match_arg(type)
  is_2x2 <- nrow(x) == 2L && ncol(x) == 2L

  nominal_fns <- list()
  if (is_2x2) {
    nominal_fns[["Phi"]] <- \(t) {
      phi(t, detail = TRUE, conf_level = conf_level)
    }
    nominal_fns[["Yule's Q"]] <- \(t) {
      yule_q(t, detail = TRUE, conf_level = conf_level)
    }
  }
  nominal_fns[["Cram\u00E9r's V"]] <- \(t) {
    cramer_v(t, detail = TRUE, conf_level = conf_level)
  }
  nominal_fns[["Contingency Coefficient"]] <- \(t) {
    contingency_coef(
      t,
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Lambda symmetric"]] <- \(t) {
    lambda_gk(
      t,
      "symmetric",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Lambda R|C"]] <- \(t) {
    lambda_gk(
      t,
      "row",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Lambda C|R"]] <- \(t) {
    lambda_gk(
      t,
      "column",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Goodman-Kruskal's Tau R|C"]] <- \(t) {
    goodman_kruskal_tau(
      t,
      "row",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Goodman-Kruskal's Tau C|R"]] <- \(t) {
    goodman_kruskal_tau(
      t,
      "column",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Uncertainty Coefficient symmetric"]] <- \(t) {
    uncertainty_coef(
      t,
      "symmetric",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Uncertainty Coefficient R|C"]] <- \(t) {
    uncertainty_coef(
      t,
      "row",
      detail = TRUE,
      conf_level = conf_level
    )
  }
  nominal_fns[["Uncertainty Coefficient C|R"]] <- \(t) {
    uncertainty_coef(
      t,
      "column",
      detail = TRUE,
      conf_level = conf_level
    )
  }

  ordinal_fns <- list(
    "Goodman-Kruskal Gamma" = \(t) {
      gamma_gk(t, detail = TRUE, conf_level = conf_level)
    },
    "Kendall's Tau-b" = \(t) {
      kendall_tau_b(
        t,
        detail = TRUE,
        conf_level = conf_level
      )
    },
    # "Stuart's Tau-c" is the SAS PROC FREQ label (honoring Stuart,
    # 1953); SPSS and PSPP print "Kendall's tau-c" for the same
    # statistic. Shared with the cross_tab() note and the
    # table_categorical() column header.
    "Stuart's Tau-c" = \(t) {
      kendall_tau_c(
        t,
        detail = TRUE,
        conf_level = conf_level
      )
    },
    "Somers' D R|C" = \(t) {
      somers_d(
        t,
        "row",
        detail = TRUE,
        conf_level = conf_level
      )
    },
    "Somers' D C|R" = \(t) {
      somers_d(
        t,
        "column",
        detail = TRUE,
        conf_level = conf_level
      )
    }
  )

  fns <- switch(
    type,
    nominal = nominal_fns,
    ordinal = ordinal_fns,
    all = c(nominal_fns, ordinal_fns)
  )

  .extract <- function(res, field) {
    if (field %in% names(res)) unname(res[[field]]) else NA_real_
  }

  # Muffle warnings during computation (so a degenerate table does not
  # spray one warning per direction), collect them, and re-emit each
  # distinct message ONCE after the loop -- as the ORIGINAL condition
  # object, so classed warnings (`spicy_undefined_stat`, ...) keep
  # their classes and callers / tests can still catch or suppress
  # them. Deduplication is by message: e.g. both Somers' D directions
  # raise the same condition on an all-in-one-cell table.
  collected <- list()
  rows <- lapply(names(fns), \(nm) {
    res <- tryCatch(
      withCallingHandlers(
        fns[[nm]](x),
        warning = function(w) {
          msg <- conditionMessage(w)
          if (is.null(collected[[msg]])) {
            collected[[msg]] <<- w
          }
          invokeRestart("muffleWarning")
        }
      ),
      error = \(e) c(estimate = NA_real_, p_value = NA_real_)
    )
    data.frame(
      measure = nm,
      estimate = .extract(res, "estimate"),
      se = .extract(res, "se"),
      ci_lower = .extract(res, "ci_lower"),
      ci_upper = .extract(res, "ci_upper"),
      p_value = .extract(res, "p_value"),
      stringsAsFactors = FALSE
    )
  })
  out <- do.call(rbind, rows)
  class(out) <- c("spicy_assoc_table", "data.frame")
  attr(out, "digits") <- digits
  for (w in collected) {
    rlang::cnd_signal(w)
  }
  out
}


#' Print an association measures summary table
#'
#' Formats a `spicy_assoc_table` data frame (returned by
#' [assoc_measures()]) with fixed decimal places, aligned columns,
#' and APA-style `<.001` notation for small p-values (same helper as
#' `cross_tab()` and the `table_*()` family).
#'
#' @param x A `spicy_assoc_table` object.
#' @param digits Number of decimal places for estimates, SE, and
#'   confidence intervals. Defaults to 3. The p-value is always
#'   formatted separately using APA notation (`<.001` or three
#'   decimal places, no leading zero), via the shared
#'   `format_p_value()` helper used by `cross_tab()` and the
#'   `table_*()` family.
#' @param ... Ignored.
#' @return `x`, invisibly.
#'
#' @seealso [assoc_measures()]
#'
#' @keywords internal
#' @export
print.spicy_assoc_table <- function(
  x,
  digits = attr(x, "digits") %||% 3L,
  ...
) {
  # `signed_zero = TRUE` for a bound, which keeps the sign of a zero.
  fmt_num <- function(v, signed_zero = FALSE) {
    s <- .group_digits(
      formatC(v, format = "f", digits = digits, decimal.mark = ".")
    )
    ifelse(
      is.na(v),
      spicy_str("cell_undefined"),
      if (signed_zero) s else .unsign_zero(s)
    )
  }
  # APA-style p-value via the shared `format_p_value()` helper:
  # `<.001` / `.045`, no leading zero. `vapply` rather than `ifelse`
  # because `format_p_value()` is scalar-only.
  fmt_p <- function(v) {
    vapply(
      v,
      function(p) {
        if (is.na(p)) {
          spicy_str("cell_undefined")
        } else {
          format_p_value(p, decimal_mark = ".", digits = 3L)
        }
      },
      character(1)
    )
  }
  cols <- list(
    Measure = format(x$measure, justify = "left"),
    Estimate = fmt_num(x$estimate),
    SE = fmt_num(x$se),
    `CI lower` = fmt_num(x$ci_lower, signed_zero = TRUE),
    `CI upper` = fmt_num(x$ci_upper, signed_zero = TRUE),
    p = fmt_p(x$p_value)
  )
  widths <- vapply(
    names(cols),
    \(nm) max(nchar(nm), max(nchar(cols[[nm]]))),
    integer(1)
  )
  hdr <- paste(
    mapply(
      \(nm, w) formatC(nm, width = w, flag = if (nm == "Measure") "-" else ""),
      names(cols),
      widths
    ),
    collapse = "  "
  )
  cat(hdr, "\n")
  for (i in seq_len(nrow(x))) {
    row_str <- paste(
      mapply(
        \(nm, w) {
          v <- cols[[nm]][i]
          formatC(v, width = w, flag = if (nm == "Measure") "-" else "")
        },
        names(cols),
        widths
      ),
      collapse = "  "
    )
    cat(row_str, "\n")
  }
  invisible(x)
}
