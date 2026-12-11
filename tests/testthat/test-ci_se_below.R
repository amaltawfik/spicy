# ci_layout = "below" and se_layout = "below": the statistics on rows of
# their own under their estimate, in its column, in every output.

fit_bl <- function() lm(mpg ~ wt + factor(cyl), data = mtcars)

norm_cells <- function(z) {
  z <- unlist(lapply(z, as.character))
  z <- gsub("\u2007", " ", z, fixed = TRUE)
  gsub("\u2212", "-", z, fixed = TRUE)
}

# The column of the first decimal mark of each cell of `x`.
mark_at <- function(x) regexpr(".", x, fixed = TRUE)

test_that("the console sets the SE, then the interval, under the estimate", {
  skip_on_cran()
  x <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  out <- capture.output(print(x))
  i <- grep("^ wt ", out)
  expect_length(i, 1L)
  expect_match(out[[i]], "-3.21", fixed = TRUE)
  expect_match(out[[i + 1L]], "(0.75)", fixed = TRUE)
  expect_match(out[[i + 2L]], "[-4.75, -1.66]", fixed = TRUE)
  # Each statistic row has a blank label.
  expect_match(out[[i + 1L]], "^ +\u2502")
  # The decimal marks line up down the column.
  cells <- out[i + 0:2]
  cells <- sub("^[^\u2502]*\u2502", "", cells)
  expect_length(unique(mark_at(cells)), 1L)
  expect_false(any(grepl("SE|95% CI", out[1:4])))
})

test_that("no statistic row under a header, a reference or a fit statistic", {
  skip_on_cran()
  x <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  role <- attr(x, "structured")$body$.row_role
  kids <- which(role %in% c("below_se", "below_ci"))
  parent <- vapply(kids, function(i) max(which(!role[seq_len(i)] %in% c("below_se", "below_ci"))), 1L)
  expect_true(all(role[parent] %in% c("coef", "level")))
  expect_identical(sum(role == "below_se"), sum(role %in% c("coef", "level")))
  expect_identical(nrow(x), length(role))
})

test_that("the twelve layouts build in the console and the data frame", {
  skip_on_cran()
  m <- fit_bl()
  for (se in c("column", "inline", "below")) {
    for (ci in c("split", "joined", "inline", "below")) {
      x <- table_regression(m, se_layout = se, ci_layout = ci)
      out <- capture.output(print(x))
      expect_true(any(grepl("-3.21", out, fixed = TRUE)), info = paste(se, ci))
      df <- as.data.frame(x)
      role <- attr(x, "structured")$body$.row_role
      expect_identical(nrow(df), length(role), info = paste(se, ci))
      expect_identical(
        sum(role == "below_se"),
        if (se == "below") 4L else 0L,
        info = paste(se, ci)
      )
      expect_identical(
        sum(role == "below_ci"),
        if (ci == "below") 4L else 0L,
        info = paste(se, ci)
      )
      # The SE row comes first.
      if (se == "below" && ci == "below") {
        expect_identical(role[which(role == "below_se") + 1L][[1L]], "below_ci")
      }
    }
  }
})

test_that("the data frame keeps the term on each statistic row", {
  skip_on_cran()
  df <- table_regression(
    fit_bl(),
    se_layout = "below",
    ci_layout = "below",
    output = "data.frame"
  )
  bl <- df$.row_role %in% c("below_se", "below_ci")
  expect_true(all(df$label[bl] == ""))
  wt <- df[df$variable %in% "wt", , drop = FALSE]
  expect_identical(wt$.row_role, c("coef", "below_se", "below_ci"))
  expect_identical(wt$B, c("-3.21", "(0.75)", "[-4.75, -1.66]"))
  expect_false(any(c("SE", "95% CI LL", "95% CI UL") %in% names(df)))
  # Nothing changes for a call that sets nothing below.
  df0 <- table_regression(fit_bl(), output = "data.frame")
  expect_false(any(df0$.row_role %in% c("below_se", "below_ci")))
  expect_true(is.numeric(df0$B))
})

test_that("tidy() and the long output do not change", {
  skip_on_cran()
  a <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  b <- table_regression(fit_bl())
  skip_if_not_installed("broom")
  expect_identical(broom::tidy(a), broom::tidy(b))
  expect_identical(broom::glance(a), broom::glance(b))
  long <- function(...) {
    table_regression(fit_bl(), output = "long", ...)
  }
  expect_identical(
    unclass(long(se_layout = "below", ci_layout = "below")),
    unclass(long())[names(long())]
  )
})

test_that("inline() reads the estimate's row, not the rows below it", {
  skip_on_cran()
  a <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  b <- table_regression(fit_bl())
  expect_identical(inline(a, "wt"), inline(b, "wt"))
  expect_identical(inline(a, "cyl", level = "6"), inline(b, "cyl", level = "6"))
})

test_that("an AME heading its block takes its rows below the header", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  g <- glm(am ~ wt + poly(hp, 2), data = mtcars, family = binomial)
  x <- suppressWarnings(table_regression(
    g,
    show_columns = c("b", "se", "ame", "ame_se"),
    se_layout = "below"
  ))
  body <- attr(x, "structured")$body
  h <- which(body$.row_role == "factor_header")
  expect_length(h, 1L)
  expect_identical(body$.row_role[[h + 1L]], "below_se")
})

test_that("stars stay on the estimate", {
  skip_on_cran()
  x <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below", stars = TRUE)
  out <- capture.output(print(x))
  i <- grep("^ wt ", out)
  expect_match(out[[i]], "-3.21***", fixed = TRUE)
  expect_false(grepl("*", out[[i + 1L]], fixed = TRUE))
  expect_false(grepl("*", out[[i + 2L]], fixed = TRUE))
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  bl <- v$body$.row_role %in% c("below_se", "below_ci")
  expect_false(any(grepl("*", v$col_meta[["B"]]$display_cells[bl], fixed = TRUE)))
})

test_that("a model without the term leaves its cell blank", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- lm(mpg ~ wt + hp, data = mtcars)
  x <- table_regression(list(m1, m2), se_layout = "below")
  s <- attr(x, "structured")
  v <- spicy:::.reg_engine_view(s)
  hp <- which(v$body$.variable == "hp" & v$body$.row_role == "below_se")
  expect_length(hp, 1L)
  cols <- spicy:::.struct_value_cols(v$body)
  b1 <- cols[startsWith(cols, "Model 1")][[1L]]
  b2 <- cols[startsWith(cols, "Model 2")][[1L]]
  expect_true(is.na(v$col_meta[[b1]]$display_cells[[hp]]))
  expect_match(v$col_meta[[b2]]$display_cells[[hp]], "^\\(")
})

test_that("the typed view records the rows and the cells", {
  skip_on_cran()
  x <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  s <- attr(x, "structured")
  expect_identical(s$version, 5L)
  g <- s$col_meta[["B"]]$below
  expect_identical(g$se, "SE")
  expect_length(g$ci, 2L)
  expect_true(is.numeric(s$body[["SE"]]))
  bl <- s$body$.row_role %in% c("below_se", "below_ci")
  expect_true(all(is.na(s$body[["B"]][bl])))
  expect_true(all(s$body$Variable[bl] == ""))
  expect_identical(s$ci_pairs[[1L]]$layout, "below")
})

test_that("the engines align the statistics on the decimal mark", {
  skip_on_cran()
  x <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )
  rows <- v$body$.row_role %in% c("coef", "level", "below_se", "below_ci")
  b <- p[["B"]][rows]
  expect_length(unique(mark_at(b)), 1L)
  ci <- p[["B"]][v$body$.row_role == "below_ci"]
  expect_length(unique(regexpr("[", ci, fixed = TRUE)), 1L)
  expect_length(unique(regexpr("]", ci, fixed = TRUE)), 1L)
})

test_that("three layouts in each rich engine", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  skip_if_not_installed("gt")
  skip_if_not_installed("flextable")
  skip_if_not_installed("openxlsx2")
  cases <- list(
    c(se = "below", ci = "below"),
    c(se = "below", ci = "inline"),
    c(se = "inline", ci = "below")
  )
  want <- list(
    c("(0.75)", "[-4.75, -1.66]"),
    c("-3.21 [-4.75, -1.66]", "(0.75)"),
    c("-3.21 (0.75)", "[-4.75, -1.66]")
  )
  for (k in seq_along(cases)) {
    a <- list(se_layout = cases[[k]][["se"]], ci_layout = cases[[k]][["ci"]])
    tt <- do.call(table_regression, c(list(fit_bl(), output = "tinytable"), a))
    gtt <- do.call(table_regression, c(list(fit_bl(), output = "gt"), a))
    ft <- do.call(table_regression, c(list(fit_bl(), output = "flextable"), a))
    f <- withr::local_tempfile(fileext = ".xlsx")
    do.call(
      table_regression,
      c(list(fit_bl(), output = "excel", excel_path = f), a)
    )
    sheet <- unlist(openxlsx2::wb_to_df(openxlsx2::wb_load(f), col_names = FALSE))
    d <- flextable::information_data_chunk(ft)
    texts <- list(
      tinytable = norm_cells(tt@data),
      gt = norm_cells(gtt[["_data"]]),
      flextable = norm_cells(d$txt[d$.part == "body"]),
      excel = norm_cells(sheet)
    )
    for (e in names(texts)) {
      for (w in want[[k]]) {
        expect_true(
          any(grepl(w, texts[[e]], fixed = TRUE)),
          info = paste(e, k, w)
        )
      }
    }
  }
})

test_that("the note names the sign of each statistic", {
  skip_on_cran()
  note <- function(...) attr(table_regression(fit_bl(), ...), "note")
  expect_match(note(se_layout = "below"), "Standard errors in parentheses.", fixed = TRUE)
  expect_match(note(ci_layout = "below"), "95% CIs in brackets.", fixed = TRUE)
  both <- note(se_layout = "below", ci_layout = "below")
  expect_match(both, "Standard errors in parentheses. 95% CIs in brackets.", fixed = TRUE)
  expect_false(grepl("in parentheses", note(), fixed = TRUE))
  paren <- withr::with_options(
    list(spicy.style = spicy_style(ci_brackets = c("(", ")"))),
    note(se_layout = "below", ci_layout = "below")
  )
  expect_match(paren, "Standard errors, then 95% CIs, in parentheses.", fixed = TRUE)
  fr <- withr::with_options(
    list(spicy.language = "fr"),
    note(se_layout = "below", ci_layout = "below")
  )
  expect_match(fr, "Erreurs standards entre parenth\u00E8ses.", fixed = TRUE)
})

test_that("an SE without its estimate keeps its column, with a warning", {
  skip_on_cran()
  expect_warning(
    x <- table_regression(
      fit_bl(),
      show_columns = c("se", "p"),
      se_layout = "below"
    ),
    class = "spicy_ignored_arg"
  )
  expect_true("SE" %in% names(x))
  expect_false(any(attr(x, "structured")$body$.row_role == "below_se"))
  w <- tryCatch(
    table_regression(fit_bl(), show_columns = c("se", "p"), se_layout = "below"),
    warning = function(w) w
  )
  expect_match(conditionMessage(w), "se_layout = \"below\"", fixed = TRUE)
  expect_match(conditionMessage(w), "to stand under", fixed = TRUE)
})

test_that("a mixed model sets its statistics under its components", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  x <- table_regression(m, se_layout = "below", ci_layout = "below")
  role <- attr(x, "structured")$body$.row_role
  expect_true(all(c("below_se", "below_ci") %in% role))
  out <- capture.output(print(x))
  expect_true(any(grepl("(", out, fixed = TRUE)))
})

test_that("a multinomial and a stack set their rows", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- mtcars
  d$g <- factor(d$gear)
  m <- nnet::multinom(g ~ wt, data = d, trace = FALSE)
  x <- table_regression(m, se_layout = "below")
  expect_true(any(attr(x, "structured")$body$.row_role == "below_se"))
  s <- table_stack(
    table_regression(lm(mpg ~ wt, data = mtcars), se_layout = "below"),
    table_regression(lm(qsec ~ wt, data = mtcars), se_layout = "below")
  )
  out <- capture.output(print(s))
  par <- out[grepl("^ +\u2502 *\\(", out)]
  expect_gte(length(par), 4L)
})

test_that("the intervals of stacked panels line up", {
  skip_on_cran()
  s <- table_stack(
    table_regression(lm(mpg ~ wt, data = mtcars), ci_layout = "below"),
    table_regression(lm(mpg ~ wt + hp, data = mtcars), ci_layout = "below")
  )
  out <- capture.output(print(s))
  cells <- sub("^[^\u2502]*\u2502", "", out)
  ci <- cells[grepl("^ *\\[", cells)]
  expect_gte(length(ci), 5L)
  expect_length(unique(regexpr("[", ci, fixed = TRUE)), 1L)
  expect_length(unique(regexpr("]", ci, fixed = TRUE)), 1L)
  est <- cells[grepl("^ (\\(Intercept\\)|wt|hp) ", out)]
  expect_length(unique(c(mark_at(est), mark_at(ci))), 1L)
})

test_that("French sets the marks and the note in its terms", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  x <- table_regression(
    fit_bl(),
    se_layout = "below",
    ci_layout = "below",
    decimal_mark = ","
  )
  out <- capture.output(print(x))
  i <- grep("^ wt ", out)
  expect_match(out[[i + 1L]], "(0,75)", fixed = TRUE)
  expect_match(out[[i + 2L]], "[-4,75; -1,66]", fixed = TRUE)
  expect_match(
    attr(x, "note"),
    "Erreurs standards entre parenth\u00E8ses\\. IC \u00E0 95.% entre crochets\\."
  )
})

test_that("each statistic sits under its own estimate", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  x <- table_regression(
    g,
    show_columns = c("b", "se", "ci", "ame", "ame_se", "ame_ci"),
    se_layout = "below",
    ci_layout = "below"
  )
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  i <- which(v$body$.variable == "wt" & v$body$.row_role == "below_se")
  expect_length(i, 1L)
  b <- v$col_meta[["B"]]$display_cells[[i]]
  ame <- v$col_meta[["AME"]]$display_cells[[i]]
  expect_match(b, "^\\(")
  expect_match(ame, "^\\(")
  expect_false(identical(b, ame))
})
