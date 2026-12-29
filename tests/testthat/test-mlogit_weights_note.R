# A weighted mlogit fit says in its note what its weights are (decision of
# 2026-12-18, point 8; dev/decisions/2026-12-18-mblogit-mlogit-pondere.md).
# mlogit() 2.0-0 divides the weights by their mean (R/mlogit.R, line 412)
# and does not weight its Hessian (R/lnl.mlogit.R, lines 26-27): with
# weights 1 to 3 on mlogit::Fishing its standard errors are 1.1 % below to
# 1.4 % above those of the weighted information, computed by hand below.

.mlogit_fishing_w <- function() {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  Fi <- Fishing
  Fi$w <- rep(c(1, 2, 3), length.out = nrow(Fi))
  Fi$w2 <- 2
  Fi$w1 <- 1
  list(
    Fi = Fi,
    Fd = mlogit::dfidx(Fi, varying = 2:9, shape = "wide", choice = "mode")
  )
}

# The Fisher information of the weighted log-likelihood of a conditional
# logit, at the estimates, with the weights mlogit() uses (mean 1): the sum
# over choice situations of w_i sum_j p_ij (x_ij - xbar_i)(x_ij - xbar_i)'.
.mlogit_weighted_info <- function(fit, w) {
  X <- stats::model.matrix(fit)
  ix <- mlogit::idx(fit$model)
  chid <- ix[[1L]]
  alt <- as.character(ix[[2L]])
  P <- fit$probabilities
  wt <- w / mean(w)
  ids <- unique(chid)
  H <- matrix(0, ncol(X), ncol(X))
  for (i in seq_along(ids)) {
    r <- which(chid == ids[[i]])
    p <- P[i, alt[r]]
    D <- sweep(X[r, , drop = FALSE], 2L, colSums(X[r, , drop = FALSE] * p))
    H <- H + wt[[i]] * crossprod(D * sqrt(p))
  }
  H
}

test_that("weights that vary: rescaled, and approximate standard errors", {
  skip_on_cran()
  d <- .mlogit_fishing_w()
  fw <- mlogit::mlogit(mode ~ price + catch, data = d$Fd, weights = w)
  se_exact <- sqrt(diag(solve(.mlogit_weighted_info(fw, d$Fi$w))))
  ratio <- sqrt(diag(stats::vcov(fw))) / se_exact
  if (max(abs(ratio - 1)) < 1e-6) {
    skip(paste0(
      "mlogit now weights its Hessian: drop the sentence ",
      "note_choice_weights_unweighted_info (.mlogit_weights_note())."
    ))
  }
  # Measured with mlogit 2.0-0: 0.9948 0.9982 0.9886 0.9887 1.0139, a gap
  # of 1.4e-2, a hundred times the threshold.
  expect_gt(max(abs(ratio - 1)), 1e-4)
  note <- attr(table_regression(fw), "note")
  expect_match(
    note,
    "Weights: w. The weights are rescaled to a mean of 1.",
    fixed = TRUE
  )
  expect_match(
    note,
    "The standard errors use the unweighted Fisher information and are approximate.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  note_fr <- attr(table_regression(fw), "note")
  expect_match(note_fr, "ramen\u00E9s \u00E0 une moyenne de 1", fixed = TRUE)
  expect_match(
    note_fr,
    "information de Fisher non pond\u00E9r\u00E9e",
    fixed = TRUE
  )
})

test_that("constant weights: rescaled only; weights of 1 or none: no sentence", {
  skip_on_cran()
  d <- .mlogit_fishing_w()
  f2 <- mlogit::mlogit(mode ~ price + catch, data = d$Fd, weights = w2)
  f1 <- mlogit::mlogit(mode ~ price + catch, data = d$Fd, weights = w1)
  f0 <- mlogit::mlogit(mode ~ price + catch, data = d$Fd)
  # Constant weights of 2 are rescaled to 1: the fit, its log-likelihood
  # and its standard errors are those without weights, where frequency
  # weights would double the information.
  if (
    !isTRUE(all.equal(
      as.numeric(stats::logLik(f2)),
      as.numeric(stats::logLik(f0))
    ))
  ) {
    skip(paste0(
      "mlogit no longer rescales its weights: review ",
      "note_choice_weights_rescaled (.mlogit_weights_note())."
    ))
  }
  # Two optimizer fits: measured 0 apart (Windows), inference at 1e-3.
  expect_equal(stats::vcov(f2), stats::vcov(f0), tolerance = 1e-3)
  note2 <- attr(table_regression(f2), "note")
  expect_match(note2, "The weights are rescaled to a mean of 1.", fixed = TRUE)
  expect_no_match(note2, "approximate", fixed = TRUE)
  for (f in list(f1, f0)) {
    expect_no_match(attr(table_regression(f), "note"), "rescaled", fixed = TRUE)
  }
  # Two models: the sentence names the weighted one.
  fw <- mlogit::mlogit(mode ~ price + catch, data = d$Fd, weights = w)
  note <- attr(table_regression(list(fw, f0)), "note")
  expect_match(note, "Model 1: the weights are rescaled", fixed = TRUE)
})

test_that("the weight of a situation is read on the rows it has", {
  skip_on_cran()
  d <- .mlogit_fishing_w()
  # The first alternative is absent from a fifth of the situations: its row
  # has no weight in the model frame.
  i <- as.integer(mlogit::idx(d$Fd, 1))
  beach <- mlogit::idx(d$Fd, 2) == "beach"
  gone <- beach & i %% 5L == 0L & !d$Fd$mode
  expect_gt(sum(gone), 100L)
  part <- d$Fd[!gone, ]
  fw <- mlogit::mlogit(mode ~ price, data = part, weights = w)
  expect_equal(.fit_prior_weights(fw), d$Fi$w)
  # Constant weights stay constant.
  f2 <- mlogit::mlogit(mode ~ price, data = part, weights = w2)
  note <- attr(table_regression(f2), "note")
  expect_match(note, "The weights are rescaled to a mean of 1.", fixed = TRUE)
  expect_no_match(note, "approximate", fixed = TRUE)
  f1 <- mlogit::mlogit(mode ~ price, data = part, weights = w1)
  expect_no_match(attr(table_regression(f1), "note"), "rescaled", fixed = TRUE)
})
