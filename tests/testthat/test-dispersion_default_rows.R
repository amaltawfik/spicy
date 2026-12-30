# The dispersion or precision parameter a model estimates is a row of the
# default table, right after the counts: theta (NB2), delta (NB1), phi
# (beta, constant precision), nu (extended-support beta) and the sigma of a
# Gaussian tobit. alpha and every other sigma stay on request.

dd_rows <- function(m) {
  df <- suppressWarnings(suppressMessages(
    table_regression(m, output = "data.frame")
  ))
  unique(df$variable[df$.row_role == "fit_stat"])
}

test_that("each class that estimates the parameter shows it by default", {
  skip_on_cran()
  expected <- list(
    glm.nb = c("nobs", "theta", "pseudo_r2_mcfadden", "aic"),
    glmer_nb = c(
      "nobs",
      "n_groups",
      "theta",
      "r2_marginal",
      "r2_conditional",
      "aic",
      "bic"
    ),
    glmmTMB_nbinom2 = "theta",
    glmmTMB_nbinom1 = "delta",
    glmmTMB_beta = "phi",
    zeroinfl_negbin = c("nobs", "theta", "aic"),
    hurdle_negbin = c("nobs", "theta", "aic"),
    gam_nb = "theta",
    gam_betar = "phi",
    betareg = c("nobs", "phi", "aic"),
    betareg_extended = c("nobs", "phi", "nu", "aic"),
    tobit = c("nobs", "sigma", "aic")
  )
  for (id in names(expected)) {
    rows <- dd_rows(.class_fixture(id))
    exp_id <- expected[[id]]
    if (length(exp_id) == 1L) {
      # The parameter comes right after the counts.
      at <- match(exp_id, rows)
      expect_false(is.na(at), label = id)
      expect_true(
        all(rows[seq_len(at - 1L)] %in% c("nobs", "n_groups")),
        label = id
      )
      expect_false("alpha" %in% rows, label = id)
    } else {
      expect_identical(rows, exp_id, label = id)
    }
  }
})

test_that("the classes without such a parameter keep their default", {
  skip_on_cran()
  for (id in c("glm_poisson", "glm_gamma", "zeroinfl", "hurdle", "survreg")) {
    rows <- dd_rows(.class_fixture(id))
    expect_false(
      any(c("theta", "alpha", "delta", "phi", "nu", "sigma") %in% rows),
      label = id
    )
  }
})

test_that("a logistic tobit keeps sigma on request", {
  skip_if_not_installed("AER")
  d <- .class_fixture_data()
  fit <- AER::tobit(cens ~ x, left = 0.5, data = d, dist = "logistic")
  expect_false("sigma" %in% dd_rows(fit))
  expect_true(
    "sigma" %in% dd_rows(list(fit, .class_fixture("tobit")))
  )
})

test_that("the Gaussian tobit's sigma is the fit's scale", {
  skip_if_not_installed("AER")
  fit <- .class_fixture("tobit")
  df <- as.data.frame(table_regression(fit))
  expect_equal(
    df[["B"]][df$variable == "sigma" & df$.row_role == "fit_stat"],
    unname(fit$scale),
    tolerance = 1e-12
  )
})

test_that("a fenegbin fit shows the theta fixest estimates, after n", {
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  set.seed(4)
  d <- data.frame(x = rnorm(200), g = factor(sample(letters[1:6], 200, TRUE)))
  d$y <- MASS::rnegbin(200, mu = exp(0.5 + 0.3 * d$x), theta = 2)
  fit <- fixest::fenegbin(y ~ x | g, data = d)
  expect_identical(
    dd_rows(fit),
    c("nobs", "theta", "pseudo_r2_mcfadden", "aic")
  )
  df <- as.data.frame(table_regression(fit))
  expect_equal(
    df[["B"]][df$variable == "theta" & df$.row_role == "fit_stat"],
    unname(fit$theta),
    tolerance = 1e-12
  )
})

test_that("mgcv nb(theta) at a fixed theta has no default row", {
  skip_if_not_installed("mgcv")
  d <- .class_fixture_data()
  fit <- mgcv::gam(cnb ~ x, family = mgcv::nb(theta = 2), data = d)
  expect_false("theta" %in% dd_rows(fit))
})

test_that("a dispersion formula beside an NB2 fit keeps theta out, no error", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  d <- .class_fixture_data()
  disp <- glmmTMB::glmmTMB(
    cnb ~ x + (1 | g),
    d,
    family = glmmTMB::nbinom2(),
    dispformula = ~z
  )
  pair <- list(.class_fixture("glm.nb"), disp)
  expect_no_error(rows <- dd_rows(pair))
  expect_false("theta" %in% rows)
  # Named in the call, theta keeps its refusal.
  expect_error(
    table_regression(pair, show_fit_stats = c("nobs", "theta")),
    class = "spicy_invalid_input"
  )
})

test_that("the LR test of a negative-binomial glmer keeps its theta", {
  skip_on_cran()
  fit <- .class_fixture("glmer_nb")
  out <- paste(
    utils::capture.output(print(table_regression(fit))),
    collapse = "\n"
  )
  theta <- sprintf("%.2f", lme4::getME(fit, "glmer.nb.theta"))
  expect_match(out, "θ (dispersion)", fixed = TRUE)
  expect_match(
    out,
    paste0("negative-binomial regression (", nb("θ = "), theta, ")"),
    fixed = TRUE
  )
})
