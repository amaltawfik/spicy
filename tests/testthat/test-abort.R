# ---- .spicy_require(): the guard of a suggested package -----------------

test_that("the floors of .SPICY_MIN_VERSIONS are those of DESCRIPTION", {
  skip_on_cran()
  # R checks no floor of Suggests at install time: the table is what
  # enforces them. Changing one side without the other fails here.
  path <- system.file("DESCRIPTION", package = "spicy")
  expect_true(nzchar(path))
  dcf <- read.dcf(path, fields = c("Imports", "Suggests"))
  deps <- trimws(unlist(strsplit(dcf[!is.na(dcf)], ",")))
  pattern <- "^([A-Za-z0-9.]+)\\s*\\(>=\\s*([^)]+)\\)$"
  floored <- grep(pattern, deps, value = TRUE)
  expect_gt(length(floored), 0L)
  declared <- stats::setNames(
    sub(pattern, "\\2", floored),
    sub(pattern, "\\1", floored)
  )
  norm <- function(v) {
    v <- vapply(v, function(x) format(package_version(trimws(x))), "")
    v[order(names(v))]
  }
  expect_identical(norm(.SPICY_MIN_VERSIONS), norm(declared))
})

test_that("an absent package names what needs it and how to install it", {
  skip_on_cran()
  err <- with_mocked_bindings(
    expect_error(
      .spicy_require("lme4", "A mixed-effects fit"),
      class = "spicy_missing_pkg"
    ),
    spicy_pkg_available = function(pkg) FALSE,
    .package = "spicy"
  )
  expect_false(inherits(err, "spicy_outdated_pkg"))
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "A mixed-effects fit requires the 'lme4' package.",
    fixed = TRUE
  )
  expect_match(
    msg,
    "Install it with `install.packages(\"lme4\")` (>= 1.1-35).",
    fixed = TRUE
  )
  # Without a floor, the install line carries no version.
  err2 <- with_mocked_bindings(
    expect_error(
      .spicy_require("gt", "`output = \"gt\"`"),
      class = "spicy_missing_pkg"
    ),
    spicy_pkg_available = function(pkg) FALSE,
    .package = "spicy"
  )
  expect_match(
    conditionMessage(err2),
    "Install it with `install.packages(\"gt\")`.",
    fixed = TRUE
  )
})

test_that("a package older than its floor names both versions", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  err <- with_mocked_bindings(
    expect_error(
      .spicy_require("lme4", "A mixed-effects fit"),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = function(pkg) package_version("1.0"),
    .package = "spicy"
  )
  expect_s3_class(err, "spicy_missing_pkg")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "A mixed-effects fit requires lme4 >= 1.1-35; 1.0 is installed.",
    fixed = TRUE
  )
  expect_match(msg, "Update with `install.packages(\"lme4\")`.", fixed = TRUE)
  # A package without a floor is not version-checked.
  expect_null(
    with_mocked_bindings(
      .spicy_require("stats", "Anything"),
      spicy_pkg_version = function(pkg) package_version("0.0.1"),
      .package = "spicy"
    )
  )
})

test_that("a floor given at the call overrides the table", {
  skip_on_cran()
  err <- expect_error(
    .spicy_require(
      "stats",
      "A feature",
      min = "999.0",
      info = "Why it needs that version.",
      class = "spicy_unsupported_vcov"
    ),
    class = "spicy_outdated_pkg"
  )
  expect_s3_class(err, "spicy_unsupported_vcov")
  msg <- conditionMessage(err)
  expect_match(msg, "A feature requires stats >= 999.0;", fixed = TRUE)
  expect_match(msg, "Why it needs that version.", fixed = TRUE)
  expect_null(.spicy_require("stats", "A feature", min = "1.0"))
})

test_that("the version read is that of the loaded namespace", {
  skip_on_cran()
  expect_identical(
    spicy_pkg_version("rlang"),
    package_version(getNamespaceVersion("rlang"))
  )
})

test_that("table_regression() refuses an AME under a too-old marginaleffects", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  fit <- glm(am ~ wt, data = mtcars, family = binomial)
  old <- function(pkg) {
    if (identical(pkg, "marginaleffects")) {
      package_version("0.20.0")
    } else {
      package_version(getNamespaceVersion(pkg))
    }
  }
  err <- with_mocked_bindings(
    expect_error(
      table_regression(fit, show_columns = c("b", "ame")),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = old,
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "marginaleffects >= 0.29.0", fixed = TRUE)
})

test_that("a mixed-model frame checks lme4, and lmerTest for its fits", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  fit <- suppressMessages(
    lmerTest::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  )
  for (pkg in c("lme4", "lmerTest")) {
    old <- function(p) {
      if (identical(p, pkg)) {
        package_version("1.0")
      } else {
        package_version(getNamespaceVersion(p))
      }
    }
    err <- with_mocked_bindings(
      expect_error(as_regression_frame(fit), class = "spicy_outdated_pkg"),
      spicy_pkg_version = old,
      .package = "spicy"
    )
    expect_match(conditionMessage(err), paste0(pkg, " >= "), fixed = TRUE)
  }
})

test_that("the Nakagawa R2 via performance checks its floor", {
  skip_on_cran()
  skip_if_not_installed("performance")
  err <- with_mocked_bindings(
    expect_error(
      .nakagawa_r2_via_performance(stats::lm(mpg ~ wt, data = mtcars)),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = function(pkg) package_version("0.1"),
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "performance >= 0.12.1", fixed = TRUE)
})

test_that("an optional reader of insight refuses a version under 1.8.0", {
  skip_on_cran()
  skip_if_not_installed("insight")
  skip_if_not_installed("lme4")
  at <- function(v) {
    function(pkg) {
      if (identical(pkg, "insight")) {
        package_version(v)
      } else {
        package_version(getNamespaceVersion(pkg))
      }
    }
  }
  refused <- function(expr) {
    err <- with_mocked_bindings(
      expect_error(expr, class = "spicy_outdated_pkg"),
      spicy_pkg_version = at("1.7.0"),
      .package = "spicy"
    )
    expect_match(
      conditionMessage(err),
      "requires insight >= 1.8.0; 1.7.0 is installed.",
      fixed = TRUE
    )
  }
  fit <- stats::lm(mpg ~ wt, data = mtcars)
  mixed <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  # Too old is not absent: an error, where a missing insight falls back.
  refused(.spicy_optional("insight", "A reader"))
  refused(.reg_insight_data(fit))
  refused(.ame_re_has_re(mixed))
  # At the floor the readers answer.
  with_mocked_bindings(
    {
      expect_true(.spicy_optional("insight", "A reader"))
      expect_s3_class(.reg_insight_data(fit), "data.frame")
      expect_true(.ame_re_has_re(mixed))
    },
    spicy_pkg_version = at("1.8.0"),
    .package = "spicy"
  )
  # Without insight they fall back.
  with_mocked_bindings(
    {
      expect_false(.spicy_optional("insight", "A reader"))
      expect_null(.reg_insight_data(fit))
      expect_false(.ame_re_has_re(mixed))
    },
    spicy_pkg_available = function(pkg) !identical(pkg, "insight"),
    .package = "spicy"
  )
})

test_that("the AME column and the delegated Nakagawa R2 ask for insight 1.8.0", {
  skip_on_cran()
  skip_if_not_installed("insight")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("performance")
  old <- function(pkg) {
    if (identical(pkg, "insight")) {
      package_version("1.7.0")
    } else {
      package_version(getNamespaceVersion(pkg))
    }
  }
  fit <- glm(am ~ wt, data = mtcars, family = binomial)
  err <- with_mocked_bindings(
    expect_error(
      table_regression(fit, show_columns = c("b", "ame")),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = old,
    .package = "spicy"
  )
  expect_match(
    conditionMessage(err),
    "AME extraction requires insight >= 1.8.0; 1.7.0 is installed.",
    fixed = TRUE
  )
  # The table without the AME column reads no insight: it prints.
  expect_no_error(
    with_mocked_bindings(
      table_regression(fit, output = "data.frame"),
      spicy_pkg_version = old,
      .package = "spicy"
    )
  )
  err <- with_mocked_bindings(
    expect_error(
      .nakagawa_r2_via_performance(fit),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = old,
    .package = "spicy"
  )
  expect_match(
    conditionMessage(err),
    "of this mixed model requires insight >= 1.8.0; 1.7.0 is installed.",
    fixed = TRUE
  )
})

test_that("floors set at their call: word_append, paginate(), fp_text_lite()", {
  skip_on_cran()
  skip_if_not_installed("officer")
  skip_if_not_installed("flextable", "0.9.10")
  at <- function(target, v) {
    function(pkg) {
      if (identical(pkg, target)) {
        package_version(v)
      } else {
        package_version(getNamespaceVersion(pkg))
      }
    }
  }
  docx <- withr::local_tempfile(fileext = ".docx")
  writeLines("x", docx)
  err <- with_mocked_bindings(
    expect_error(
      .spicy_word_doc(word_path = docx, word_append = TRUE),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = at("officer", "0.7.6"),
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "officer >= 0.7.7", fixed = TRUE)
  expect_match(conditionMessage(err), "headers and footers", fixed = TRUE)
  # A new file is not reopened: no floor.
  expect_s3_class(
    with_mocked_bindings(
      .spicy_word_doc(word_path = tempfile(fileext = ".docx")),
      spicy_pkg_version = at("officer", "0.7.6"),
      .package = "spicy"
    ),
    "rdocx"
  )
  err <- with_mocked_bindings(
    expect_error(
      output_word(NULL, word_path = docx),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = at("flextable", "0.9.0"),
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "flextable >= 0.9.10", fixed = TRUE)
  # The same floor on every flextable route, descriptive tables included.
  err <- with_mocked_bindings(
    expect_error(
      table_continuous(mtcars, select = mpg, output = "flextable"),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = at("flextable", "0.9.9"),
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "flextable >= 0.9.10", fixed = TRUE)
  args <- list(
    display_df = data.frame(Variable = "x", M = "1"),
    output = "flextable",
    ci_level = 0.95,
    excel_path = NULL,
    excel_sheet = "Sheet1",
    clipboard_delim = "\t",
    word_path = NULL
  )
  err <- with_mocked_bindings(
    expect_error(
      do.call(export_continuous_lm_table, args),
      class = "spicy_outdated_pkg"
    ),
    spicy_pkg_version = at("officer", "0.3.0"),
    .package = "spicy"
  )
  expect_match(conditionMessage(err), "officer >= 0.4.0", fixed = TRUE)
})

test_that("openxlsx2: the NA argument follows the version, the codebook its floor", {
  skip_on_cran()
  skip_if_not_installed("openxlsx2")
  under <- function(v, expr) {
    with_mocked_bindings(
      expr,
      spicy_pkg_version = function(pkg) package_version(v),
      .package = "spicy"
    )
  }
  expect_identical(under("1.22", .xl_na_null()), list(na.strings = NULL))
  expect_identical(under("1.23", .xl_na_null()), list(na = NULL))
  expect_identical(under("1.31", .xl_na_null()), list(na = NULL))
  err <- under(
    "1.0",
    expect_error(
      code_book_output_format(tempfile(fileext = ".xlsx")),
      class = "spicy_outdated_pkg"
    )
  )
  expect_match(conditionMessage(err), "openxlsx2 >= 1.1", fixed = TRUE)
  expect_identical(
    under("1.1", code_book_output_format(tempfile(fileext = ".xlsx"))),
    "xlsx"
  )
})
