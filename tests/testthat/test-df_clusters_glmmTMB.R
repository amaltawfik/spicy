# `df = "clusters"` on a glmmTMB fit under CR0 or CR1 without `cluster`
# (decision of 2026-12-18): with one grouping factor, G is its number of
# groups, the default cluster of the sandwich, counted on the rows that
# hold an observation; with several (crossed, nested, or in the
# zero-inflation or dispersion part), `cluster` is asked for by a message
# that names them.
# dev/decisions/2026-12-18-ddl-ame-mixtes-grappes-glmmTMB.md.

dcg_df <- function(...) {
  td <- broom::tidy(table_regression(...))
  td <- td[td$estimate_type %in% "B" & is.finite(td$std.error), ]
  unique(unname(td$df))
}
dcg_tidy <- function(...) {
  td <- as.data.frame(broom::tidy(table_regression(...)))
  td[, c("term", "estimate", "std.error", "df", "p.value", "conf.low")]
}

test_that("one grouping factor: G is its number of groups, as with `cluster`", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.15")
  skip_if_not_installed("lme4")
  skip_if_not_installed("broom")
  ss <- lme4::sleepstudy
  f1 <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = ss)
  # 18 subjects in sleepstudy: G - 1 = 17.
  g1 <- length(unique(ss$Subject)) - 1
  expect_equal(g1, 17)
  for (ty in c("CR0", "CR1")) {
    expect_equal(dcg_df(f1, vcov = ty, df = "clusters"), g1)
    expect_equal(
      dcg_tidy(f1, vcov = ty, df = "clusters"),
      dcg_tidy(f1, vcov = ty, cluster = ss$Subject, df = "clusters"),
      tolerance = 1e-10
    )
  }
  # A random slope keeps one grouping factor.
  f2 <- glmmTMB::glmmTMB(Reaction ~ Days + (Days | Subject), data = ss)
  expect_equal(
    dcg_tidy(f2, vcov = "CR1", df = "clusters"),
    dcg_tidy(f2, vcov = "CR1", cluster = ~Subject, df = "clusters"),
    tolerance = 1e-10
  )
  # A zero-inflation part without random effects too: 23 sites.
  sal <- glmmTMB::Salamanders
  f3 <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    family = poisson,
    data = sal
  )
  expect_equal(
    dcg_df(f3, vcov = "CR1", df = "clusters"),
    length(unique(sal$site)) - 1
  )
})

test_that("G counts the groups that hold an observation", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.15")
  skip_if_not_installed("lme4")
  skip_if_not_installed("broom")
  ss <- lme4::sleepstudy
  # A subject whose rows all weigh 0: 17 subjects hold an observation.
  sw <- ss
  sw$w <- ifelse(sw$Subject == "308", 0, 1)
  f0 <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = sw,
    weights = w
  )
  expect_equal(
    dcg_df(f0, vcov = "CR1", df = "clusters"),
    length(unique(sw$Subject[sw$w > 0])) - 1
  )
  expect_equal(
    dcg_tidy(f0, vcov = "CR1", df = "clusters"),
    dcg_tidy(f0, vcov = "CR1", cluster = ~Subject, df = "clusters"),
    tolerance = 1e-10
  )
  # An empty level and a subject whose outcome is missing throughout:
  # neither is a group of the fit.
  se <- ss
  se$Subject <- factor(se$Subject, levels = c(levels(se$Subject), "999"))
  se$Reaction[se$Subject == "309"] <- NA
  f1 <- glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = se)
  expect_equal(
    dcg_df(f1, vcov = "CR1", df = "clusters"),
    length(unique(se$Subject[!is.na(se$Reaction)])) - 1
  )
})

test_that("several grouping factors ask for `cluster` and name them", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.15")
  skip_if_not_installed("lme4")
  skip_if_not_installed("broom")
  crossed <- glmmTMB::glmmTMB(
    diameter ~ 1 + (1 | plate) + (1 | sample),
    data = lme4::Penicillin
  )
  msg <- conditionMessage(expect_error(
    table_regression(crossed, vcov = "CR1", df = "clusters"),
    class = "spicy_unsupported"
  ))
  expect_match(
    msg,
    "several grouping factors: `plate` and `sample`.",
    fixed = TRUE
  )
  expect_match(msg, "Pass `cluster` with a variable within which", fixed = TRUE)
  # Nested: following the advice works, on the 10 batches.
  pa <- lme4::Pastes
  nested <- glmmTMB::glmmTMB(strength ~ 1 + (1 | batch / cask), data = pa)
  msg <- conditionMessage(expect_error(
    table_regression(nested, vcov = "CR0", df = "clusters"),
    class = "spicy_unsupported"
  ))
  expect_match(msg, "`cask:batch` and `batch`", fixed = TRUE)
  expect_equal(
    dcg_df(nested, vcov = "CR1", cluster = ~batch, df = "clusters"),
    length(unique(pa$batch)) - 1
  )
  # Another factor in the zero-inflation or the dispersion part.
  sal <- glmmTMB::Salamanders
  zi <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~ (1 | spp),
    family = poisson,
    data = sal
  )
  expect_error(
    table_regression(zi, vcov = "CR1", df = "clusters"),
    "`site` and `spp`",
    class = "spicy_unsupported"
  )
  disp <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    dispformula = ~ (1 | spp),
    family = glmmTMB::nbinom2,
    data = sal
  )
  expect_error(
    table_regression(disp, vcov = "CR1", df = "clusters"),
    "`site` and `spp`",
    class = "spicy_unsupported"
  )
})

test_that("a glmmTMB fit without random effects still needs `cluster`", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", minimum_version = "1.1.15")
  skip_if_not_installed("broom")
  sal <- glmmTMB::Salamanders
  f <- glmmTMB::glmmTMB(count ~ mined, family = poisson, data = sal)
  # The cause, then a remedy that works.
  msg <- conditionMessage(expect_error(
    table_regression(f, vcov = "CR1", df = "clusters"),
    class = "spicy_unsupported"
  ))
  expect_match(
    msg,
    "without random effects, `vcov = \"CR1\"` has no grouping factor to count.",
    fixed = TRUE
  )
  expect_match(msg, "Pass `cluster`, or give the df as a number.", fixed = TRUE)
  expect_equal(
    dcg_df(f, vcov = "CR1", cluster = ~site, df = "clusters"),
    length(unique(sal$site)) - 1
  )
})
