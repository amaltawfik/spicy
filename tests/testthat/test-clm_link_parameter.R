# A clm with the Aranda-Ordaz or the log-gamma link estimates the parameter
# lambda of the link with its coefficients. The rows of the table do not show
# it: the note does.

lp_links <- c("Aranda-Ordaz", "log-gamma")

# clm() has nlminb() for these links, which stops at a gradient of 1e-4: more
# than the default tolerance.
lp_control <- function(tol = 1e-3) {
  list(method = "nlminb", gradTol = tol, convergence = "silent")
}

lp_fit <- function(link, d = .class_fixture_data(), ...) {
  ordinal::clm(ord ~ x + z, data = d, link = link, control = lp_control(...))
}

lp_note <- function(tab) {
  gsub("[[:space:]\u00A0]+", " ", paste(attr(tab, "note"), collapse = " "))
}

lp_num <- function(x) formatC(x, format = "f", digits = 2L)

test_that("the note gives the parameter of the link and its standard error", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  for (link in lp_links) {
    fit <- lp_fit(link)
    lambda <- summary(fit)$coefficients["lambda", ]
    note <- lp_note(table_regression(fit))
    expect_match(
      note,
      sprintf(
        "Link: %s, estimated parameter \u03BB = %s (SE = %s).",
        link,
        lp_num(lambda[["Estimate"]]),
        lp_num(lambda[["Std. Error"]])
      ),
      fixed = TRUE
    )
  }
  # The other links have no parameter.
  logit <- lp_fit("logit")
  expect_no_match(lp_note(table_regression(logit)), "Link:", fixed = TRUE)
  # Beside another model, the line says whose link it is.
  expect_match(
    lp_note(table_regression(list(logit, fit))),
    "Model 2: link: log-gamma, estimated parameter",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    lp_note(table_regression(fit, decimal_mark = ",")),
    sprintf(
      "Lien : log-gamma, param\u00E8tre estim\u00E9 \u03BB = %s (erreur standard = %s).",
      sub(".", ",", lp_num(lambda[["Estimate"]]), fixed = TRUE),
      sub(".", ",", lp_num(lambda[["Std. Error"]]), fixed = TRUE)
    ),
    fixed = TRUE
  )
})

test_that("the advice on a gradient that is not 0 is that of the link", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  for (link in c(lp_links, "logit")) {
    w <- expect_warning(
      table_regression(lp_fit(link, tol = 1e-30)),
      class = "spicy_nonconvergence"
    )
    expect_match(
      conditionMessage(w),
      if (link == "logit") "Raise `maxIter`" else "Raise `gradTol`",
      fixed = TRUE
    )
  }
})

test_that("a parameter without a standard error is given alone", {
  skip_on_cran()
  frame <- list(
    info = list(
      family = list(link = "log-gamma"),
      extras = list(
        link_parameter = data.frame(estimate = 0.2, std_error = NA_real_)
      )
    )
  )
  expect_identical(
    build_link_parameter_footer_block_from_frames(list(frame)),
    "Link: log-gamma, estimated parameter \u03BB\u00A0=\u00A00.20."
  )
})

test_that("the standard error of the AME counts the parameter of the link", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("marginaleffects")
  d <- .class_fixture_data()
  for (link in lp_links) {
    fit <- lp_fit(link, d)
    theta <- stats::coef(fit)
    # The AME of `x` on each probability, at the coefficients `b`.
    ame <- function(b) {
      at <- replace(fit, "coefficients", list(b))
      p <- function(shift) {
        nd <- transform(d[c("x", "z")], x = x + shift)
        stats::predict(at, nd, type = "prob")$fit
      }
      colMeans(p(5e-5) - p(-5e-5)) / 1e-4
    }
    slopes <- vapply(
      names(theta),
      function(k) {
        at <- function(h) ame(replace(theta, k, theta[[k]] + h))
        (at(1e-4) - at(-1e-4)) / 2e-4
      },
      numeric(3)
    )
    se <- function(G) sqrt(diag(G %*% stats::vcov(fit) %*% t(G)))
    tab <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long"
    ))
    got <- tab[tab$estimate_type == "ame" & tab$term == "x", ]
    expect_identical(got$outcome_level, names(ame(theta)))
    expect_equal(got$estimate, unname(ame(theta)), tolerance = 1e-5)
    expect_equal(got$std.error, unname(se(slopes)), tolerance = 1e-3)
    # Held at its estimate, the parameter would leave another one.
    slopes[, "lambda"] <- 0
    expect_gt(max(abs(got$std.error / unname(se(slopes)) - 1)), 0.01)
  }
})

test_that("a link with a parameter has no exponentiated coefficient", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  for (link in lp_links) {
    expect_error(
      table_regression(lp_fit(link), exponentiate = TRUE),
      "an odds ratio or a hazard ratio for single values of the parameter",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
})

# confint() gives the Wald intervals of such a model, with a message: the note
# said that they were profile intervals.
test_that("a link with a parameter keeps the Wald intervals under profile", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  for (link in lp_links) {
    fit <- lp_fit(link)
    expect_warning(
      tab <- table_regression(fit, ci_method = "profile"),
      sprintf("No profile-likelihood CI for a `clm` with the %s link", link),
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_match(lp_note(tab), "95% CIs: Wald", fixed = TRUE)
    expect_no_match(lp_note(tab), "profile", ignore.case = TRUE)
  }
})

test_that("the parameter of the link is pooled over imputed data sets", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("mice")
  fits <- pool_fits(bquote(
    ordinal::clm(o ~ x + g, link = "log-gamma", control = .(lp_control()))
  ))
  lambda <- vapply(
    fits$analyses,
    function(f) summary(f)$coefficients["lambda", 1:2],
    numeric(2)
  )
  m <- ncol(lambda)
  total <- mean(lambda[2L, ]^2) + (1 + 1 / m) * stats::var(lambda[1L, ])
  expect_match(
    lp_note(table_regression(fits)),
    sprintf(
      "Link: log-gamma, estimated parameter \u03BB = %s (SE = %s).",
      lp_num(mean(lambda[1L, ])),
      lp_num(sqrt(total))
    ),
    fixed = TRUE
  )
})
