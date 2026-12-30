# lme4 keeps the random effects of a fit in reference objects. Its deviance
# function and the profile of a glmer fit write in them (lme4 2.1.0): after a
# table that evaluated them, ranef() and the predictions on new data of the
# model in the workspace were those of the last point evaluated.
test_that("a table leaves an lme4 fit as it was", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("numDeriv")
  set.seed(1)
  d <- data.frame(g = factor(rep(1:25, length.out = 500)), x = rnorm(500))
  d$y <- rbinom(500, 1, plogis(0.5 + 0.8 * d$x + rnorm(25)[d$g]))
  d$z <- d$x + rnorm(25)[d$g] + rnorm(500)
  state <- function(fit) {
    c(
      unlist(lme4::ranef(fit, condVar = FALSE)),
      stats::predict(fit, newdata = d),
      stats::fitted(fit)
    )
  }
  glmm <- function(...) {
    lme4::glmer(y ~ x + (1 | g), data = d, family = stats::binomial, ...)
  }
  fits <- list(
    glmer = glmm(),
    quick = glmm(nAGQ = 0),
    lmer = lme4::lmer(z ~ x + (1 | g), data = d),
    again = glmm()
  )
  # Second derivatives that do not hold: a table takes them again.
  H <- fits$again@optinfo$derivs$Hessian
  fits$again@optinfo$derivs$Hessian <- 2 * H
  again <- .fit_with_hessian(fits$again)@optinfo$derivs$Hessian
  expect_lt(max(abs(solve(H, again) - diag(nrow(H)))), 1e-3)
  calls <- list(
    list(),
    list(show_columns = c("b", "ame")),
    list(show_columns = c("b", "ame"), ame_re = "conditional"),
    list(show_columns = c("b", "ci"), re_ci = "profile")
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    before <- state(fit)
    # The default AME of a fit with `nAGQ = 0` is refused.
    for (args in switch(nm, quick = calls[-2L], again = calls[-4L], calls)) {
      run <- function() {
        suppressMessages(do.call(table_regression, c(list(fit), args)))
      }
      # lme4 2.1.0 does not profile a fit with `nAGQ = 0`: the table says so.
      if (nm == "quick" && identical(args[["re_ci"]], "profile")) {
        expect_warning(tab <- run(), class = "spicy_caveat")
      } else {
        tab <- run()
      }
      expect_equal(state(fit), before, tolerance = 1e-10, info = nm)
    }
    expect_match(tab$Variable, "\u03C3 g", all = FALSE, info = nm)
  }
  # The profile of the copy is that of the fit.
  long <- table_regression(
    fits$glmer,
    show_columns = c("b", "ci"),
    re_ci = "profile",
    output = "long"
  )
  own <- suppressMessages(stats::confint(
    glmm(),
    parm = "theta_",
    method = "profile",
    quiet = TRUE
  ))
  sd <- long[long$term == "re::g::(Intercept)", ]
  expect_equal(
    c(sd$conf.low, sd$conf.high),
    unname(own[1L, ]),
    tolerance = 1e-6
  )
})
