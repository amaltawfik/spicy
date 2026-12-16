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
  parent <- vapply(
    kids,
    function(i) max(which(!role[seq_len(i)] %in% c("below_se", "below_ci"))),
    1L
  )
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
  expect_equal(broom::tidy(a), broom::tidy(b))
  expect_equal(broom::glance(a), broom::glance(b))
  long <- function(...) {
    table_regression(fit_bl(), output = "long", ...)
  }
  # The note of the long output names the rows below; nothing else moves.
  a_long <- long(se_layout = "below", ci_layout = "below")
  b_long <- long()
  attr(a_long, "note") <- NULL
  attr(b_long, "note") <- NULL
  expect_identical(a_long, b_long)
})

test_that("inline() reads the estimate's row, not the rows below it", {
  skip_on_cran()
  a <- table_regression(fit_bl(), se_layout = "below", ci_layout = "below")
  b <- table_regression(fit_bl())
  expect_identical(inline(a, "wt"), inline(b, "wt"))
  expect_identical(
    inline(a, "factor(cyl)", level = "6"),
    inline(b, "factor(cyl)", level = "6")
  )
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
  x <- table_regression(
    fit_bl(),
    se_layout = "below",
    ci_layout = "below",
    stars = TRUE
  )
  out <- capture.output(print(x))
  i <- grep("^ wt ", out)
  expect_match(out[[i]], "-3.21***", fixed = TRUE)
  expect_false(grepl("*", out[[i + 1L]], fixed = TRUE))
  expect_false(grepl("*", out[[i + 2L]], fixed = TRUE))
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  bl <- v$body$.row_role %in% c("below_se", "below_ci")
  expect_false(any(grepl(
    "*",
    v$col_meta[["B"]]$display_cells[bl],
    fixed = TRUE
  )))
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
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("openxlsx2")
  # The cells of an engine as a grid: minus signs and figure spaces made
  # plain, spaces squeezed, a number at two decimals (Excel's).
  grid <- function(df) {
    g <- as.matrix(as.data.frame(lapply(df, function(z) {
      # The phantoms of the rich engines (R/cells_rich.R) as blanks.
      z <- spicy:::.cell_marks_flat(as.character(z))
      z[is.na(z)] <- ""
      z
    })))
    g[] <- gsub(" +", " ", trimws(norm_cells(g)))
    num <- suppressWarnings(as.numeric(g))
    g[!is.na(num)] <- sprintf("%.2f", num[!is.na(num)])
    g
  }
  cases <- list(
    list(
      se = "below",
      ci = "below",
      est = "-3.21",
      under = c("(0.75)", "[-4.75, -1.66]")
    ),
    list(
      se = "below",
      ci = "inline",
      est = "-3.21 [-4.75, -1.66]",
      under = "(0.75)"
    ),
    list(
      se = "inline",
      ci = "below",
      est = "-3.21 (0.75)",
      under = "[-4.75, -1.66]"
    )
  )
  for (k in seq_along(cases)) {
    cs <- cases[[k]]
    mk <- function(...) {
      table_regression(fit_bl(), se_layout = cs$se, ci_layout = cs$ci, ...)
    }
    tt <- mk(output = "tinytable")
    gtt <- mk(output = "gt")
    ft <- mk(output = "flextable")
    f <- withr::local_tempfile(fileext = ".xlsx")
    mk(output = "excel", excel_path = f)
    d <- flextable::information_data_chunk(ft)
    d <- d[d$.part == "body", , drop = FALSE]
    fl <- tapply(d$txt, list(d$.row_id, d$.col_id), paste, collapse = "")
    fl[is.na(fl)] <- ""
    grids <- list(
      tinytable = grid(tt@data),
      gt = grid(gtt[["_data"]]),
      flextable = grid(as.data.frame(fl)),
      excel = grid(openxlsx2::wb_to_df(
        openxlsx2::wb_load(f),
        col_names = FALSE
      ))
    )
    # The estimate once, and each statistic in its column, on the rows
    # right under it.
    for (e in names(grids)) {
      g <- grids[[e]]
      at <- which(g == cs$est, arr.ind = TRUE)
      expect_identical(nrow(at), 1L, info = paste(e, k))
      if (nrow(at) == 1L) {
        for (j in seq_along(cs$under)) {
          expect_identical(
            unname(g[at[1L, 1L] + j, at[1L, 2L]]),
            cs$under[[j]],
            info = paste(e, k, j)
          )
        }
      }
    }
  }
})

test_that("the note names the sign of each statistic", {
  skip_on_cran()
  note <- function(...) attr(table_regression(fit_bl(), ...), "note")
  expect_match(
    note(se_layout = "below"),
    "Standard errors in parentheses.",
    fixed = TRUE
  )
  expect_match(note(ci_layout = "below"), "95% CIs in brackets.", fixed = TRUE)
  both <- note(se_layout = "below", ci_layout = "below")
  expect_match(
    both,
    "Standard errors in parentheses. 95% CIs in brackets.",
    fixed = TRUE
  )
  expect_false(grepl("in parentheses", note(), fixed = TRUE))
  paren <- withr::with_options(
    list(spicy.style = spicy_style(ci_brackets = c("(", ")"))),
    note(se_layout = "below", ci_layout = "below")
  )
  expect_match(
    paren,
    "Standard errors, then 95% CIs, in parentheses.",
    fixed = TRUE
  )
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
    table_regression(
      fit_bl(),
      show_columns = c("se", "p"),
      se_layout = "below"
    ),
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

# ---- Phase 2 ---------------------------------------------------------------

below_roles <- c("below_se", "below_ci")

# The rows of `bel` (`se_layout` / `ci_layout = "below"`) recomposed from
# the columns of `spl`, the same table with each statistic in a column:
# each row of `spl` is a row of `bel`, its estimate unchanged; under it,
# its SE between the parentheses and its interval between the brackets of
# the style, a part blank or reduced to a dash left blank.
recompose_below <- function(spl, bel) {
  txt <- function(x) {
    v <- spicy:::.reg_engine_view(attr(x, "structured"))
    list(
      body = spicy:::.format_structured_to_string_body(v),
      role = v$body$.row_role
    )
  }
  a <- txt(spl)
  b <- txt(bel)
  meta <- attr(bel, "structured")$col_meta
  anchors <- Filter(function(nm) !is.null(meta[[nm]]$below), names(meta))
  expect_gt(length(anchors), 0L)
  own <- which(!b$role %in% below_roles)
  expect_identical(length(own), length(a$role))
  expect_gt(sum(b$role %in% below_roles), 0L)
  dash <- "\u2013"
  ok <- function(z) nzchar(z) & z != dash
  sq <- function(z) {
    gsub(" +", " ", trimws(gsub("\u2007", " ", z, fixed = TRUE)))
  }
  for (nm in anchors) {
    g <- meta[[nm]]$below
    est <- a$body[[nm]]
    got <- sq(b$body[[nm]])
    expect_identical(got[own], sq(est), info = nm)
    se <- if (!is.null(g$se)) a$body[[g$se]]
    lo <- if (!is.null(g$ci)) a$body[[g$ci[[1L]]]]
    hi <- if (!is.null(g$ci)) a$body[[g$ci[[2L]]]]
    for (k in seq_along(own)) {
      r <- own[[k]]
      kids <- integer(0)
      j <- r + 1L
      while (j <= length(b$role) && b$role[[j]] %in% below_roles) {
        kids <- c(kids, j)
        j <- j + 1L
      }
      num <- ok(est[[k]])
      want <- character(0)
      if (!is.null(se) && any(b$role[kids] == "below_se")) {
        want <- c(
          want,
          if (num && ok(se[[k]])) {
            paste0(g$se_brackets[[1L]], se[[k]], g$se_brackets[[2L]])
          } else {
            ""
          }
        )
      }
      if (!is.null(lo) && any(b$role[kids] == "below_ci")) {
        want <- c(
          want,
          if (num && ok(lo[[k]]) && ok(hi[[k]])) {
            paste0(g$brackets[[1L]], lo[[k]], g$sep, hi[[k]], g$brackets[[2L]])
          } else {
            ""
          }
        )
      }
      expect_identical(sq(got[kids]), sq(want), info = paste(nm, k))
      # A number with its SE has a row for it.
      if (num && !is.null(se) && ok(se[[k]])) {
        expect_true(any(b$role[kids] == "below_se"), info = paste(nm, k))
      }
    }
  }
}

test_that("each row below is its separate column, set under the estimate", {
  skip_on_cran()
  both <- function(f) {
    recompose_below(f(), f(ci_layout = "below", se_layout = "below"))
  }
  both(function(...) table_regression(fit_bl(), stars = TRUE, ...))
  g <- glm(am ~ wt + hp, data = mtcars, family = binomial)
  both(function(...) table_regression(g, exponentiate = TRUE, ...))
  if (requireNamespace("marginaleffects", quietly = TRUE)) {
    cols <- c("b", "se", "ci", "p", "ame", "ame_se", "ame_ci", "ame_p")
    both(function(...) table_regression(g, show_columns = cols, ...))
  }
  if (requireNamespace("survival", quietly = TRUE)) {
    cox <- survival::coxph(
      survival::Surv(time, status) ~ age + factor(sex),
      data = survival::lung
    )
    both(function(...) table_regression(cox, ...))
  }
  if (requireNamespace("MASS", quietly = TRUE)) {
    pol <- MASS::polr(factor(gear) ~ wt + hp, data = mtcars, Hess = TRUE)
    both(function(...) table_regression(pol, ...))
  }
  if (requireNamespace("lme4", quietly = TRUE)) {
    mm <- suppressMessages(lme4::lmer(
      Reaction ~ Days + (1 | Subject),
      data = lme4::sleepstudy
    ))
    both(function(...) suppressMessages(table_regression(mm, ...)))
  }
})

test_that("the screening tables set their rows below", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  d$am <- factor(d$am)
  cols <- c("b", "se", "ci", "p")
  u <- table_regression_uv(
    d,
    mpg,
    c(wt, cyl),
    show_columns = cols,
    se_layout = "below",
    ci_layout = "below"
  )
  role <- attr(u, "structured")$body$.row_role
  expect_identical(sum(role == "below_se"), 3L)
  expect_identical(sum(role == "below_ci"), 3L)
  out <- capture.output(print(u))
  expect_true(any(grepl("(0.56)", out, fixed = TRUE)))
  a <- table_regression_outcomes(
    d,
    c(mpg, qsec),
    am,
    covariates = wt,
    show_columns = cols,
    se_layout = "below",
    ci_layout = "below"
  )
  ms <- list(mpg = lm(mpg ~ am + wt, d), qsec = lm(qsec ~ am + wt, d))
  b <- table_regression_outcomes(
    outcomes = ms,
    exposure = am,
    show_columns = cols,
    se_layout = "below",
    ci_layout = "below"
  )
  for (x in list(a, b)) {
    role <- attr(x, "structured")$body$.row_role
    expect_identical(sum(role == "below_se"), 2L)
    expect_identical(sum(role == "below_ci"), 2L)
  }
  expect_identical(capture.output(print(a)), capture.output(print(b)))
  expect_true(any(grepl("(0.79)", capture.output(print(a)), fixed = TRUE)))
})

test_that("stacked models, added rows and test rows take no row below", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mtcars)
  m2 <- fit_bl()
  s <- table_regression(
    list(m1, m2),
    layout = "stacked",
    se_layout = "below",
    ci_layout = "below"
  )
  role <- attr(s, "structured")$body$.row_role
  expect_identical(sum(role == "below_se"), 6L)
  nest <- table_regression(list(m1, m2), nested = TRUE, se_layout = "below")
  ad <- table_regression(
    m2,
    se_layout = "below",
    add_rows = data.frame(Variable = "FE", B = "Yes")
  )
  for (x in list(s, nest, ad)) {
    role <- attr(x, "structured")$body$.row_role
    kids <- which(role %in% below_roles)
    expect_gt(length(kids), 0L)
    parent <- vapply(
      kids,
      function(i) max(which(!role[seq_len(i)] %in% below_roles)),
      1L
    )
    expect_true(all(role[parent] %in% c("coef", "level", "vc")))
    after <- which(role %in% c("added", "fit_stat")) + 1L
    expect_false(any(role[after[after <= length(role)]] %in% below_roles))
  }
  out <- capture.output(print(nest))
  i <- grep("F-change", out, fixed = TRUE)
  expect_length(i, 1L)
  expect_match(out[[i + 1L]], "^ p ")
})

test_that("a partial eta squared sets its interval under its factor", {
  skip_on_cran()
  x <- table_regression(
    fit_bl(),
    show_columns = c("b", "se", "partial_eta2", "partial_eta2_ci"),
    se_layout = "below",
    ci_layout = "below"
  )
  body <- attr(x, "structured")$body
  h <- which(body$.row_role == "factor_header")
  expect_length(h, 1L)
  expect_identical(body$.row_role[[h + 1L]], "below_ci")
  meta <- attr(x, "structured")$col_meta
  eta <- Filter(function(nm) !is.null(meta[[nm]]$below$ci), names(meta))
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  expect_length(eta, 1L)
  expect_match(v$col_meta[[eta]]$display_cells[[h + 1L]], "^\\[0\\.")
})

test_that("digits = 0 sets the units of a statistic under the estimate's", {
  skip_on_cran()
  m <- lm(disp ~ wt + factor(cyl), data = mtcars)
  x <- table_regression(
    m,
    digits = 0,
    se_layout = "below",
    ci_layout = "below",
    stars = TRUE
  )
  out <- capture.output(print(x))
  cells <- sub("^[^\u2502]*\u2502", "", out)
  i <- grep("^ \\(Intercept\\) ", out)
  expect_length(i, 1L)
  # The last digit of each part: "-30", "(27)", "[-85,".
  units <- function(z, pat) {
    m <- regexpr(pat, z)
    as.integer(m) + attr(m, "match.length") - 1L
  }
  expect_identical(units(cells[[i]], "-30"), units(cells[[i + 1L]], "\\(27"))
  expect_identical(units(cells[[i]], "-30"), units(cells[[i + 2L]], "\\[-85"))
  w <- grep("^ wt ", out)
  expect_match(out[[w]], "59***", fixed = TRUE)
  expect_identical(units(cells[[w]], "59"), units(cells[[w + 1L]], "\\(11"))
  # The engines.
  y <- table_regression(m, digits = 0, se_layout = "below", ci_layout = "below")
  v <- spicy:::.reg_engine_view(attr(y, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )[["B"]]
  rows <- v$body$.row_role %in% c("coef", "level", "below_se", "below_ci")
  b <- gsub("\u2007", " ", p[rows], fixed = TRUE)
  b <- b[nzchar(trimws(b)) & trimws(b) != "\u2013"]
  expect_gt(length(b), 6L)
  first <- regexpr("[0-9]+", b)
  expect_length(unique(first + attr(first, "match.length")), 1L)
  # Nothing moves under digits = 2.
  z <- table_regression(m, se_layout = "below")
  zo <- capture.output(print(z))
  zc <- sub("^[^\u2502]*\u2502", "", zo)
  j <- grep("^ wt ", zo)
  expect_identical(mark_at(zc[[j]]), mark_at(zc[[j + 1L]]))
})

test_that("the note names each statistic as its header does", {
  skip_on_cran()
  m <- lm(mpg ~ wt, data = mtcars)
  note <- function(...) {
    attr(
      table_regression(m, se_layout = "below", ci_layout = "below", ...),
      "note"
    )
  }
  expect_match(note(ci_level = 0.90), "90% CIs in brackets.", fixed = TRUE)
  expect_match(
    note(column_labels = c(se = "Robust SE")),
    "Robust SE in parentheses.",
    fixed = TRUE
  )
  # A Bayesian table, from its groups: the interval named by its label.
  struct <- list(
    col_meta = list(
      B = list(
        token = "b",
        below = list(
          se = "SE",
          ci = c("LL", "UL"),
          se_brackets = c("(", ")"),
          brackets = c("[", "]")
        )
      ),
      SE = list(token = "se"),
      LL = list(token = "ci")
    ),
    body = list(.row_role = c("term", "below_se", "below_ci"))
  )
  expect_identical(
    spicy:::build_below_footer_block(
      struct,
      "95% CrI",
      column_labels = c(se = "MAD SD")
    ),
    c("MAD SD in parentheses.", "95% CrIs in brackets.")
  )
})

# ---- Corrections of the audit of step 3 ------------------------------------

test_that("the note names only the statistics a row below holds", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  m <- lm(mpg ~ wt + cyl, data = d)
  # The SE of B stays in its column beside beta alone: no sentence.
  x <- suppressWarnings(table_regression(
    m,
    show_columns = c("beta", "se", "p"),
    standardized = "refit",
    se_layout = "below"
  ))
  expect_true("SE" %in% names(x))
  expect_false(grepl("in parentheses", attr(x, "note"), fixed = TRUE))
  # Beside B, it stands under B only.
  y <- table_regression(
    m,
    show_columns = c("b", "beta", "se", "p"),
    standardized = "refit",
    se_layout = "below"
  )
  expect_match(attr(y, "note"), "Standard errors in parentheses.", fixed = TRUE)
  meta <- attr(y, "structured")$col_meta
  under <- Filter(function(nm) !is.null(meta[[nm]]$below), names(meta))
  expect_identical(under, "B")
  # A sign other than parentheses and brackets.
  z <- withr::with_options(
    list(spicy.style = spicy_style(ci_brackets = c("{", "}"))),
    table_regression(m, se_layout = "below", ci_layout = "below")
  )
  expect_match(
    attr(z, "note"),
    "Standard errors in parentheses. 95% CIs in braces.",
    fixed = TRUE
  )
  expect_true(any(grepl(
    "{-4.75, -1.66}",
    capture.output(print(z)),
    fixed = TRUE
  )))
})

test_that("a stack names the rows below of each panel", {
  skip_on_cran()
  s <- table_stack(
    table_regression(lm(mpg ~ wt, data = mtcars), se_layout = "below"),
    table_regression(lm(qsec ~ wt, data = mtcars), ci_layout = "below")
  )
  expect_match(
    attr(s, "note"),
    "\nmpg: standard errors in parentheses.\nqsec: 95% CIs in brackets.",
    fixed = TRUE
  )
})

test_that("the warning of orphans gives each argument its verb", {
  skip_on_cran()
  catch <- function(...) {
    ws <- list()
    withCallingHandlers(
      table_regression(
        lm(mpg ~ wt, data = mtcars),
        show_columns = c("se", "ci", "p"),
        ...
      ),
      warning = function(w) {
        ws[[length(ws) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    Filter(function(w) inherits(w, "spicy_ignored_arg"), ws)
  }
  w <- catch(se_layout = "inline", ci_layout = "below")
  expect_length(w, 1L)
  msg <- conditionMessage(w[[1L]])
  expect_match(
    msg,
    "`se_layout = \"inline\"`: the table shows no estimate for `SE` to join.",
    fixed = TRUE
  )
  expect_match(
    msg,
    paste(
      "`ci_layout = \"below\"`: the table shows no estimate for",
      "`95% CI` to stand under."
    ),
    fixed = TRUE
  )
  w <- catch(se_layout = "below", ci_layout = "below")
  expect_length(w, 1L)
  expect_match(
    conditionMessage(w[[1L]]),
    paste(
      "`se_layout = \"below\"` and `ci_layout = \"below\"`: the table",
      "shows no estimate for `SE`, `95% CI` to stand under."
    ),
    fixed = TRUE
  )
})

test_that("a starred estimate of three digits keeps its units in line", {
  skip_on_cran()
  m <- lm(disp ~ wt + factor(cyl), data = mtcars)
  bar <- intToUtf8(0x2502)
  fig <- intToUtf8(0x2007)
  units <- function(z) {
    at <- regexpr("[0-9]+", z)
    as.integer(at) + attr(at, "match.length") - 1L
  }
  for (se in c("column", "inline", "below")) {
    x <- table_regression(
      m,
      digits = 0,
      stars = TRUE,
      show_columns = c("b", "se", "ci", "p"),
      ci_layout = "below",
      se_layout = se
    )
    out <- capture.output(print(x))
    cells <- sub(paste0("^[^", bar, "]*", bar), "", out)
    rows <- grep("^ (\\(Intercept\\)|wt|  +6|  +8) ", out)
    expect_length(rows, 4L)
    expect_match(out[[rows[[4L]]]], "147***", fixed = TRUE)
    at <- sort(c(rows, rows + 1L, if (se == "below") rows + 2L))
    expect_length(unique(units(cells[at])), 1L)
    v <- spicy:::.reg_engine_view(attr(x, "structured"))
    p <- spicy:::.pad_for_decimal_align(
      spicy:::.format_structured_to_string_body(v),
      v
    )[[2L]]
    keep <- v$body$.row_role %in% c("coef", "level", "below_se", "below_ci")
    b <- gsub(fig, " ", p[keep], fixed = TRUE)
    b <- b[grepl("[0-9]", b)]
    expect_gt(length(b), 7L)
    expect_length(unique(units(b)), 1L)
  }
})

test_that("the rows below keep their units with thousands separators", {
  skip_on_cran()
  m <- lm(I(disp * 100) ~ wt + factor(cyl), data = mtcars)
  withr::local_options(spicy.style = spicy_style(big_mark = ","))
  x <- table_regression(
    m,
    digits = 0,
    stars = TRUE,
    show_columns = c("b", "se", "ci", "p"),
    se_layout = "below",
    ci_layout = "below"
  )
  units <- function(z) {
    at <- regexpr("[0-9]+(,[0-9]{3})*", z)
    as.integer(at) + attr(at, "match.length") - 1L
  }
  bar <- intToUtf8(0x2502)
  out <- capture.output(print(x))
  i <- grep("^   8 ", out)
  expect_length(i, 1L)
  expect_match(out[[i]], "14,691***", fixed = TRUE)
  cells <- sub(paste0("^[^", bar, "]*", bar), "", out[i + 0:2])
  expect_match(cells[[2L]], "(2,358)", fixed = TRUE)
  expect_length(unique(units(cells)), 1L)
  v <- spicy:::.reg_engine_view(attr(x, "structured"))
  p <- spicy:::.pad_for_decimal_align(
    spicy:::.format_structured_to_string_body(v),
    v
  )[["B"]]
  b <- p[v$body$.row_role %in% c("coef", "level", "below_se", "below_ci")]
  b <- b[grepl("[0-9]", b)]
  expect_gt(length(b), 10L)
  expect_length(unique(units(b)), 1L)
})

test_that("a separator without a space keeps the interval under its estimate", {
  skip_on_cran()
  m <- lm(disp ~ wt + hp, data = mtcars)
  # The column of the units of the first number of each integer cell.
  units <- function(z) {
    at <- regexpr("[0-9]+", z)
    ifelse(
      grepl("[0-9]", z) & !grepl(".", z, fixed = TRUE),
      as.integer(at) + attr(at, "match.length") - 1L,
      NA
    )
  }
  build <- function(sep) {
    table_regression(
      m,
      digits = 0,
      ci_layout = "below",
      style = spicy_style(ci_sep = sep)
    )
  }
  engine <- function(x) {
    v <- spicy:::.reg_engine_view(attr(x, "structured"))
    spicy:::.pad_for_decimal_align(
      spicy:::.format_structured_to_string_body(v),
      v
    )[["B"]]
  }
  spaced <- build(", ")
  tight <- build(",")
  expect_match(tight[["B"]], "[  58,106]", fixed = TRUE, all = FALSE)
  expect_length(unique(stats::na.omit(units(tight[["B"]]))), 1L)
  expect_identical(units(tight[["B"]]), units(spaced[["B"]]))
  # The column is no wider than the interval it holds.
  expect_identical(max(nchar(tight[["B"]])), nchar("[-190,-70]"))
  e <- engine(tight)
  expect_length(unique(stats::na.omit(units(e))), 1L)
  expect_identical(units(e), units(engine(spaced)))
})

test_that("the sentence of the rows below takes its case after a label", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  m2 <- lm(qsec ~ hp + factor(gear), data = mtcars)
  bl <- function(m) {
    table_regression(m, se_layout = "below", ci_layout = "below")
  }
  stack_note <- function(both) {
    attr(
      table_stack(
        bl(m1),
        if (both) bl(m2) else table_regression(m2),
        panel_labels = c("A", "B")
      ),
      "note"
    )
  }
  withr::with_options(list(spicy.language = "en"), {
    # A fragment after the label of its panel: lower case. The next
    # sentence of the panel's line starts a sentence.
    expect_match(
      stack_note(FALSE),
      "\nA: standard errors in parentheses. 95% CIs in brackets.",
      fixed = TRUE
    )
    # Shared by the panels: once, without a label, with its capital.
    both <- stack_note(TRUE)
    expect_match(
      both,
      "(OLS). Standard errors in parentheses. 95% CIs in brackets.",
      fixed = TRUE
    )
    expect_false(grepl("A: ", both, fixed = TRUE))
    # Side by side, one sentence for the models, after no label.
    side <- attr(
      table_regression(
        list(m1, m2),
        show_columns = c("b", "se", "ci", "p"),
        se_layout = "below",
        ci_layout = "below"
      ),
      "note"
    )
    expect_match(
      side,
      "(OLS). Standard errors in parentheses. 95% CIs in brackets.",
      fixed = TRUE
    )
    expect_false(grepl("Model 1: ", side, fixed = TRUE))
  })
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      stack_note(FALSE),
      paste0(
        "\nA[\u00A0\u202F ]: erreurs standards entre parenth\u00E8ses\\. ",
        "IC \u00E0 95.% entre crochets\\."
      )
    )
    both <- stack_note(TRUE)
    expect_match(
      both,
      "Erreurs standards entre parenth\u00E8ses\\. IC \u00E0 95.% entre crochets\\."
    )
    expect_false(grepl("A[\u00A0\u202F ]: ", both))
  })
})

test_that("a typed header keeps its case after the label of a panel", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + factor(cyl), data = mtcars)
  m2 <- lm(qsec ~ hp + factor(gear), data = mtcars)
  stack_note <- function() {
    attr(
      table_stack(
        table_regression(
          m1,
          se_layout = "below",
          column_labels = c(se = "Std. Error")
        ),
        table_regression(m2),
        panel_labels = c("A", "B")
      ),
      "note"
    )
  }
  withr::with_options(list(spicy.language = "en"), {
    expect_match(stack_note(), "A: Std. Error in parentheses.", fixed = TRUE)
  })
  withr::with_options(list(spicy.language = "fr"), {
    expect_match(
      stack_note(),
      "A[\u00A0\u202F ]: Std\\. Error entre parenth\u00E8ses\\."
    )
  })
})
