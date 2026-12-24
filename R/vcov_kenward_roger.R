# ---------------------------------------------------------------------------
# The Kenward-Roger variance of an lmer() fit: `vcov = "kenward-roger"`.
#
# Kenward & Roger (1997) correct the variance of the fixed effects for the
# estimation of the variance parameters, and give the denominator df of a
# contrast from the same quantities. pbkrtest computes both (Halekoh &
# Hojsgaard 2014): vcovAdj() the matrix, Lb_ddf() the df, KRmodcomp() the
# scaled F of several contrasts. The estimates do not change.
#
# The computation is the one of a REML fit whose random terms have an
# unstructured covariance and whose residuals share one variance. pbkrtest
# 0.5.5 gives a value for the other fits without a word: a fit by ML is
# refitted by REML, prior weights are left out of the covariance of the
# data (weights all equal to 2 moved the df of a slope from 123 to 491,
# where they change nothing in the model), and a diag(), cs() or ar1()
# term of lme4 >= 2.0 is taken as unstructured, with the wrong number of
# variance parameters. These fits are refused (2026-12-24).
# ---------------------------------------------------------------------------

.KR_VCOV <- "kenward-roger"

# Whether a random term of a merMod fit has a structured covariance: the
# class of its VarCorr() block, "vcmat_us" when it is unstructured
# (lme4 >= 2.0; earlier versions have no other).
.kr_structured <- function(fit) {
  any(vapply(
    lme4::VarCorr(fit),
    function(v) {
      ncol(v) > 1L && any(grepl("^vcmat_(?!us$)", class(v), perl = TRUE))
    },
    logical(1)
  ))
}

# Why a fit has no Kenward-Roger variance, as the lines of its refusal;
# NULL when it has one.
.kr_refusal_reason <- function(fit) {
  default <- paste0(
    "Use the default `vcov`, with Satterthwaite df for a fit of ",
    "`lmerTest::lmer()`."
  )
  if (!inherits(fit, "lmerMod")) {
    c("i" = .kr_lmer_only)
  } else if (!lme4::isREML(fit)) {
    c(
      "i" = "The Kenward-Roger method is defined for a fit by REML, and this one is by maximum likelihood.",
      "i" = "Refit with `REML = TRUE`, the default of `lmer()`."
    )
  } else if (any(stats::weights(fit) != 1, na.rm = TRUE)) {
    c(
      "i" = "The Kenward-Roger computation leaves out the prior weights of the fit: its variance and its df would be those of another model.",
      "i" = default
    )
  } else if (.kr_structured(fit)) {
    c(
      "i" = "The Kenward-Roger computation takes the covariance of each random term as unstructured, and this fit has a structured one (`diag()`, `cs()`, `ar1()`).",
      "i" = default
    )
  }
}
.kr_lmer_only <- paste0(
  "The Kenward-Roger method is available for the linear mixed models of ",
  "`lme4::lmer()` and `lmerTest::lmer()`, fitted by REML."
)

# The refusal, shared by the public gate and the computation; `call` is the
# function the user called, so that the error names it.
.kr_refuse_vcov <- function(fit, call = rlang::caller_env()) {
  why <- .kr_refusal_reason(fit)
  if (is.null(why)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for this `%s` fit.",
        .KR_VCOV,
        .fit_class(fit)
      ),
      why
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# The adjusted variance of the fixed effects. The two attributes `P` and
# `W` of pbkrtest are what .kr_ddf() reads.
.kr_vcov <- function(fit) {
  .kr_refuse_vcov(fit)
  .spicy_require("pbkrtest", "`vcov = \"kenward-roger\"`")
  adj <- tryCatch(
    pbkrtest::vcovAdj(fit),
    error = function(e) {
      .abort_vcov_failed(.KR_VCOV, e, "pbkrtest::vcovAdj()")
    }
  )
  V <- as.matrix(adj)
  attr(V, "P") <- attr(adj, "P")
  attr(V, "W") <- attr(adj, "W")
  V
}

# The Kenward-Roger df of the contrast `l` of the fixed effects, `V` the
# matrix of .kr_vcov().
.kr_ddf <- function(l, fit, V) {
  as.numeric(pbkrtest::Lb_ddf(unname(l), .merMod_vcov(fit), V))
}

# The Kenward-Roger F of the hypothesis `L b = 0`, one contrast per row of
# `L`, in the shape of nested_wald_change(). One contrast is the t test of
# its row (F = t^2, a scale factor of 1), read from `V`; KRmodcomp()
# computes the adjusted matrix again for several, and NA when it fails.
.kr_f_test <- function(fit, L, V) {
  L <- unname(L)
  res <- if (nrow(L) == 1L) {
    f <- sum(L * lme4::fixef(fit))^2 / drop(L %*% V %*% t(L))
    list(f = f, df1 = 1, df2 = .kr_ddf(L, fit, V))
  } else {
    kt <- tryCatch(
      pbkrtest::KRmodcomp(fit, L)$test["Ftest", ],
      error = function(e) list(stat = NA_real_, ndf = nrow(L), ddf = NA_real_)
    )
    list(f = kt$stat, df1 = as.numeric(kt$ndf), df2 = kt$ddf)
  }
  list(
    f = res$f,
    chi2 = NA_real_,
    df1 = res$df1,
    df2 = res$df2,
    p = stats::pf(res$f, res$df1, res$df2, lower.tail = FALSE)
  )
}
