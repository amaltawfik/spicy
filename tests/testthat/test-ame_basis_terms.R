# ---------------------------------------------------------------------------
# The AME of a variable that enters through a basis: bs(age), ns(age, 3),
# poly(age, 2), s(age). A basis of several columns has no coefficient of its
# own: the AME keeps the name of the variable, however the call is written,
# and is shown on the header of the block. A term of one column, log(age),
# shares the row of its coefficient. One that reads two variables,
# log(age) - log(w), has the coefficient of neither: a row for each AME.
# ---------------------------------------------------------------------------

ab_data <- function() {
  set.seed(3)
  d <- data.frame(age = runif(300, 20, 70), z = rnorm(300))
  eta <- 0.5 + sin(d$age / 10) / 2 + 0.2 * d$z
  d$y <- exp(eta) + rnorm(300)
  d$n <- rpois(300, exp(eta))
  d$w <- runif(300, 1, 5)
  d
}
# The name of a data set no workspace holds: the oracle looks for it there.
ab_basis_data <- ab_data()

ab_fit <- function(class, term) {
  bs <- splines::bs
  ns <- splines::ns
  s <- mgcv::s
  f <- stats::as.formula(sprintf(
    "%s ~ %s + z",
    if (class == "lm") "y" else "n",
    term
  ))
  fit <- switch(
    class,
    lm = eval(bquote(lm(.(f), ab_basis_data))),
    glm = eval(bquote(glm(.(f), poisson, ab_basis_data))),
    gam = eval(bquote(mgcv::gam(.(f), poisson, ab_basis_data)))
  )
  if (class == "gam") {
    fit <- marginaleffects::set_modeldata(fit, ab_basis_data)
  }
  fit
}

ab_several <- c("bs(age)", "bs(age, df = 4)", "ns(age, 3)", "poly(age, 2)")
ab_one <- c("ns(age)", "poly(age)", "log(age)")

skip_if_no_ab <- function(...) {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (p in c(...)) {
    skip_if_not_installed(p)
  }
}

test_that("the AME of a basis is named after its variable, its value intact", {
  skip_if_no_ab("mgcv", "broom")
  cases <- rbind(
    expand.grid(
      class = c("lm", "glm"),
      term = c(ab_several, ab_one),
      stringsAsFactors = FALSE
    ),
    data.frame(class = "gam", term = "s(age)")
  )
  for (i in seq_len(nrow(cases))) {
    k <- cases[i, ]
    id <- paste(k$class, k$term)
    fit <- ab_fit(k$class, k$term)
    td <- broom::tidy(table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se")
    ))
    a <- td[td$estimate_type == "ame" & td$term != "z", ]
    expect_identical(
      a$term,
      if (k$term %in% ab_one) k$term else "age",
      label = id
    )
    or <- marginaleffects::avg_slopes(fit, variables = "age")
    expect_equal(a$estimate, or$estimate, tolerance = 1e-5, label = id)
    expect_equal(a$std.error, or$std.error, tolerance = 1e-3, label = id)
  }
})

test_that("two variables that share a term have a row each", {
  skip_if_no_ab("broom", "clubSandwich", "survival")
  rows <- function(fit, ...) {
    td <- broom::tidy(table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      ...
    ))
    td[td$estimate_type == "ame", ]
  }
  shared <- c("I(age * w)", "I(log(age) - log(w))", "I(log(age) * w)")
  for (term in c(shared, paste(shared, "+ age"))) {
    for (class in c("lm", "glm")) {
      id <- paste(class, term)
      fit <- ab_fit(class, term)
      a <- rows(fit)
      expect_identical(sort(a$term), c("age", "w", "z"), label = id)
      or <- as.data.frame(marginaleffects::avg_slopes(fit))
      or <- or[match(a$term, or$term), ]
      expect_equal(a$estimate, or$estimate, tolerance = 1e-5, label = id)
      expect_equal(a$std.error, or$std.error, tolerance = 1e-3, label = id)
      if (class == "lm") {
        # The route of a clustered lm(), its own contrasts.
        cr <- rows(fit, vcov = "CR2", cluster = rep(1:60, 5))
        expect_identical(cr$term, a$term, label = id)
        expect_equal(cr$estimate, a$estimate, tolerance = 1e-5, label = id)
      }
    }
  }
  # The survival estimands take the rows of the AME.
  fit <- survival::survreg(
    survival::Surv(time, status) ~ I(log(age) - log(wt.loss + 30)),
    survival::lung
  )
  cf <- expect_no_warning(as_regression_frame(
    fit,
    show_columns = c("b", "rmst"),
    tau = 365,
    boot_n = 2
  ))$coefs
  expect_identical(cf$term[cf$estimate_type == "rmst"], c("age", "wt.loss"))
})

test_that("every output shows the AME of a basis on the header of its block", {
  skip_if_no_ab("tinytable", "gt", "flextable", "openxlsx2")
  for (term in ab_several) {
    tab <- function(...) {
      table_regression(
        ab_fit("lm", term),
        show_columns = c("b", "ame"),
        show_fit_stats = FALSE,
        digits = 5,
        ...
      )
    }
    out <- tab(output = "data.frame")
    at <- which(out$variable == term & out$.row_role == "factor_header")
    expect_length(at, 1L)
    ame <- out$AME[[at]]
    expect_true(is.finite(ame), label = term)
    # No second row for it: the block and z hold every AME.
    expect_identical(sum(!is.na(out$AME)), 2L, label = term)
    shown <- formatC(abs(ame), format = "f", digits = 5)
    cells <- function(html) {
      rows <- strsplit(gsub("\n", "", html), "<tr", fixed = TRUE)[[1L]]
      rows <- gsub("<[^>]*>", " ", rows)
      rows[
        grepl(paste0(term, ":"), rows, fixed = TRUE) &
          !grepl("Note", rows, fixed = TRUE)
      ]
    }
    tt <- cells(tinytable::save_tt(tab(output = "tinytable"), "html"))
    expect_length(tt, 1L)
    expect_match(tt, shown, fixed = TRUE)
    gt <- cells(gt::as_raw_html(tab(output = "gt")))
    expect_length(gt, 1L)
    expect_match(gt, shown, fixed = TRUE)
    # A merged header would show its first cell alone.
    ft <- tab(output = "flextable")$body
    row <- which(ft$dataset[[1L]] == paste0(term, ":"))
    expect_length(row, 1L)
    expect_true(all(ft$spans$rows[row, ] == 1L), label = term)
    file <- withr::local_tempfile(fileext = ".xlsx")
    tab(output = "excel", excel_path = file)
    wb <- openxlsx2::wb_load(file)
    merged <- unlist(wb$worksheets[[1L]]$mergeCells)
    xl <- openxlsx2::wb_to_df(wb, col_names = FALSE)
    row <- which(xl[[1L]] == paste0(term, ":"))
    expect_length(row, 1L)
    expect_true(
      any(
        abs(suppressWarnings(as.numeric(unlist(xl[row, ]))) - ame) < 1e-9,
        na.rm = TRUE
      ),
      label = term
    )
    line <- rownames(xl)[[row]]
    expect_false(any(grepl(paste0("[A-Z]", line, "\\b"), merged)))
  }
})

test_that("keep, drop, order and labels find the AME at the head of a basis", {
  skip_if_no_ab()
  for (term in c("bs(age)", "bs(age, df = 4)")) {
    fit <- ab_fit("lm", term)
    rows <- function(...) {
      out <- table_regression(
        fit,
        show_columns = c("b", "ame"),
        show_fit_stats = FALSE,
        output = "data.frame",
        ...
      )
      # One entry per row, "bs(age)" for a header, "bs(age) 1" for a level.
      row <- ifelse(is.na(out$level), out$label, paste(out$label, out$level))
      list(all = row, ame = row[!is.na(out$AME)])
    }
    basis <- setdiff(rows()$all, c("(Intercept)", "z"))
    # By the name of the term: the block and its AME, together.
    kept <- rows(keep = "^bs\\(")
    expect_setequal(kept$all, c("(Intercept)", basis))
    expect_identical(kept$ame, term)
    dropped <- rows(drop = "^bs\\(")
    expect_identical(dropped$all, c("(Intercept)", "z"))
    # By the name of the variable: its AME alone, or left out alone.
    expect_identical(rows(keep = "^age$")$ame, term)
    alone <- rows(drop = "^age$")
    expect_true(all(basis %in% alone$all))
    expect_identical(alone$ame, "z")
    # The block moves with its AME.
    expect_identical(
      rows(order = c("^z$", "^bs\\("))$all,
      c("(Intercept)", "z", basis)
    )
    for (p in c("^age$", "^bs\\(")) {
      expect_identical(
        rows(order = p)$all,
        c("(Intercept)", basis, "z"),
        label = p
      )
    }
    # A label of the variable or of the term names the header.
    for (nm in c("age", term)) {
      lab <- rows(labels = stats::setNames("Years", nm))
      expect_identical(lab$ame, c("Years", "z"), label = nm)
    }
  }
})

test_that("inline(), the plot and p_adjust read the AME of a basis", {
  skip_if_no_ab("ggplot2")
  p_of <- function(...) {
    td <- as.data.frame(table_regression(
      ab_fit("lm", "bs(age)"),
      show_columns = c("b", "ame", "ame_p"),
      output = "long",
      ...
    ))
    td <- td[td$estimate_type == "ame", ]
    stats::setNames(td$p.value, td$term)
  }
  raw <- p_of()
  expect_setequal(names(raw), c("age", "z"))
  expect_equal(
    p_of(p_adjust = "holm")[names(raw)],
    stats::setNames(stats::p.adjust(raw, "holm"), names(raw)),
    tolerance = 1e-10
  )
  for (term in c("bs(age)", "bs(age, df = 4)")) {
    tab <- table_regression(
      ab_fit("lm", term),
      show_columns = c("b", "ame", "ame_ci"),
      digits = 5
    )
    long <- broom::tidy(tab)
    ame <- long$estimate[long$estimate_type == "ame" & long$term == "age"]
    cell <- eval(bquote(inline(tab, .(term), column = "ame")))
    expect_equal(
      as.numeric(sub("\u2212", "-", cell)),
      ame,
      tolerance = 1e-2,
      label = term
    )
    x <- attr(tab, "spicy_plot")
    drawn <- .reg_plot_rows(x, "ame", FALSE, TRUE)$estimates
    expect_equal(
      sort(drawn$estimate),
      sort(c(
        ame,
        long$estimate[long$estimate_type == "ame" & long$term == "z"]
      )),
      tolerance = 1e-10
    )
    expect_identical(
      sort(trimws(x$rows$label[drawn$row])),
      sort(c(paste0(term, ":"), "z")),
      label = term
    )
    expect_s3_class(ggplot2::autoplot(tab, estimate = "ame"), "ggplot")
  }
})

test_that("inline() cites the AME of a basis under both names", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", "1.0.0")
  set.seed(2)
  d <- data.frame(age = runif(300, 20, 70), z = rnorm(300))
  d$y <- sin(d$age / 9) + rnorm(300)
  bs <- splines::bs
  ns <- splines::ns
  basis <- lm(y ~ bs(age) + z, data = d)
  tab <- table_regression(basis, show_columns = c("b", "ame", "ame_ci"))
  shown <- trimws(tab$AME[trimws(tab$Variable) == "bs(age):"])
  expect_match(shown, "[0-9]")
  expect_identical(inline(tab, "bs(age)", column = "ame"), shown)
  expect_identical(inline(tab, age, column = "ame"), shown)
  expect_identical(
    inline(tab, age, column = "{ame} ({ci_label} {ame_ci})"),
    inline(tab, "bs(age)", column = "{ame} ({ci_label} {ame_ci})")
  )
  # The term has several coefficients, and none is that of the variable.
  expect_error(inline(tab, age, column = "b"), class = "spicy_invalid_input")
  expect_error(inline(tab, age), class = "spicy_invalid_input")
  # Each model by the way it enters the variable.
  models <- list(basis, lm(y ~ age, data = d), lm(y ~ ns(age, 3), data = d))
  tab <- table_regression(models, show_columns = c("b", "ame"))
  for (k in seq_along(models)) {
    one <- table_regression(models[[k]], show_columns = c("b", "ame"))
    expect_identical(
      inline(tab, age, column = "ame", model = k),
      inline(one, age, column = "ame")
    )
  }
  expect_identical(
    inline(tab, age, column = "b", model = 2),
    inline(table_regression(models[[2L]]), age, column = "b")
  )
  expect_error(
    inline(tab, age, column = "ame", model = 9),
    class = "spicy_invalid_input"
  )
})

test_that("inline() asks for the model whose basis it is to cite", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", "1.0.0")
  set.seed(2)
  d <- data.frame(age = runif(300, 20, 70), z = rnorm(300))
  d$y <- sin(d$age / 9) + rnorm(300)
  bs <- splines::bs
  models <- list(lm(y ~ bs(age), data = d), lm(y ~ log(age), data = d))
  tab <- table_regression(models, show_columns = c("b", "ame", "ame_ci"))
  # Each term has the AME of one model, on its own row.
  for (v in c("age", "bs(age)", "log(age)")) {
    for (column in c("ame", "ame_ci", "{ame} ({ame_ci})")) {
      expect_error(
        inline(tab, !!v, column = column),
        "with `model`|pick a `model`",
        class = "spicy_invalid_input"
      )
    }
  }
  expect_match(inline(tab, age, column = "ame", model = 1), "[0-9]")
  expect_match(inline(tab, age, column = "ame", model = 2), "[0-9]")
  # Without the AME in any model, no model is the answer.
  expect_error(
    inline(tab, "bs(age)", column = "ame", model = 2),
    "cell is empty",
    fixed = TRUE
  )
})

test_that("inline() cites the AME of a transformed variable under both names", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", "1.0.0")
  set.seed(2)
  d <- data.frame(age = runif(300, 20, 70), z = rnorm(300))
  d$y <- log(d$age) + rnorm(300)
  one <- table_regression(
    lm(y ~ log(age) + z, data = d),
    show_columns = c("b", "ame")
  )
  expect_match(inline(one, age, column = "ame"), "[0-9]")
  expect_identical(
    inline(one, age, column = "ame"),
    inline(one, "log(age)", column = "ame")
  )
  # The variable has a row of its own, which carries its AME.
  own <- table_regression(
    lm(y ~ I(age^2) + age, data = d),
    show_columns = c("b", "ame")
  )
  expect_identical(
    inline(own, age, column = "ame"),
    trimws(own$AME[trimws(own$Variable) == "age"])
  )
  expect_error(
    inline(one, nothing, column = "ame"),
    "No variable \"nothing\"",
    class = "spicy_invalid_input"
  )
})

test_that("inline() cites the RMST and risk differences of a basis under both names", {
  skip_on_cran()
  skip_if_not_installed("survival")
  set.seed(5)
  d <- data.frame(age = runif(200, 20, 70))
  d$time <- rexp(200, exp(d$age / 40 - 2))
  d$event <- rbinom(200, 1, 0.8)
  ns <- splines::ns
  fits <- list(
    survival::coxph(survival::Surv(time, event) ~ ns(age, 2), data = d),
    survival::survreg(survival::Surv(time, event) ~ ns(age, 2), data = d)
  )
  for (fit in fits) {
    tab <- table_regression(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 1,
      at_time = 1,
      boot_n = 25
    )
    for (tk in c("rmst", "risk_diff")) {
      shown <- inline(tab, "ns(age, 2)", column = tk)
      expect_match(shown, "[0-9]")
      expect_identical(inline(tab, age, column = tk), shown)
      # `keep` finds the row under both names too.
      for (nm in c("^age$", "^ns\\(age, 2\\)$")) {
        kept <- table_regression(
          fit,
          show_columns = c("rmst", "risk_diff"),
          tau = 1,
          at_time = 1,
          boot_n = 25,
          keep = nm
        )
        expect_match(inline(kept, age, column = tk), "[0-9]")
      }
    }
  }
})
