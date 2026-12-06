# R package development

## Design principles

These two principles override convenience when they conflict.
Reach for them first when reviewing any change to user-facing
input or output.

* **Verbatim user identifiers.** Never silently mutate
  user-supplied filenames, column names, labels, or titles.
  Convention follows Stata `label variable` and SPSS
  `VARIABLE LABELS`: input is preserved exactly as the user
  typed it. The only sanctioned exception is whitespace
  stripping on R column names (where leading or trailing
  whitespace would force backtick quoting throughout downstream
  user code). Labels, titles, and filenames are kept verbatim.
* **Loud signals over silent mutations.** Silent mutation is
  forbidden -- the user must always be able to see what the
  package did to their input. The visible signal scales with
  the response, in this order of preference:

    1. **Succeed silently** when the request is fulfilled
       exactly as stated, with no compromise (e.g.
       `label_from_names()` preserves labels verbatim).
    2. **Succeed with a `spicy_warning`** when there is a
       small unambiguous adjustment that lets the function
       continue (e.g. `cross_tab()` auto-renames a margin
       column that would collide with a y-level named "N" or
       "Total", and emits `spicy_renamed_column` pointing at
       the rename). Prefer this over option 3 whenever the
       adjustment is mechanical and reversible by the user.
    3. **Fail with `spicy_abort()`** when there is no clean
       adjustment -- the user must correct the input. Use a
       classed condition (the `spicy_error` parent plus a
       leaf class) so downstream code can dispatch
       (e.g. `code_book()` refuses an `output` path whose
       extension it does not write, rather than guessing a
       format; the user names an `.xlsx` file).

  Tests that observe these signals must dispatch on **class**,
  not on regex over the message string. `sQuote()`, `cli`
  formatting, and locale settings vary across platforms; a
  test that asserts `'N'` will fail under Windows fancy-quote
  output where the same test using
  `class = "spicy_renamed_column"` passes.

## Key commands

```sh
# To run code
Rscript -e "devtools::load_all(); code"

# To run all tests. For a FULL-SUITE gate (before commit/push),
# use the canonical runner instead -- it writes the verdict and
# the per-test table to files, so no console piping can lose it:
#   Rscript tools/run_suite.R
Rscript -e "devtools::test()"

# To run tests matching a function or file prefix
Rscript -e "devtools::test(filter = '^cross_tab')"

# To run a single test file
Rscript -e "testthat::test_file('tests/testthat/test-cross_tab.R')"

# To redocument the package
Rscript -e "devtools::document()"

# To rebuild the README after editing README.Rmd
Rscript -e "devtools::build_readme()"

# To check pkgdown documentation
Rscript -e "pkgdown::check_pkgdown()"

# To rebuild the pkgdown site locally
Rscript -e "pkgdown::build_site()"

# To check URLs in docs
Rscript -e "urlchecker::url_check()"

# To spell-check docs
Rscript -e "devtools::spell_check()"

# To check the package with R CMD check
Rscript -e "devtools::check()"

# To format code
air format (pinned: air 0.7.0; the whole tree was one-shot formatted -- see .git-blame-ignore-revs) .
```

## Coding

* Always run `air format .` after generating or editing R code.
* Use the base pipe operator (`|>`) not the magrittr pipe (`%>%`).
* Do not use `_$x` or `_$[["x"]]` because this package must work on R 4.1.
* Use `\(...) ...` for single-line anonymous functions. For all other cases, use `function(...) {}`.
* Preserve the package's console-first design: outputs should stay readable in plain ASCII and should not depend on color.
* Prefer minimal dependencies. Any feature backed by a suggested package must be guarded with `requireNamespace()` and fail with a clear, actionable error.
* Keep user-facing behavior stable for tabulation and printing helpers. Changes to table structure, attributes, or printed layout should be treated as behavioral changes, not cosmetic refactors.
* Follow existing file boundaries when possible: core user-facing functions live in `R/*.R`, print methods and ASCII table helpers live in the current printing-related files, and package-level globals stay in `R/globals.R`.

## Testing

* Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
* All new code should have an accompanying test.
* If there are existing tests, place new tests next to similar existing tests.
* Keep tests minimal and focused, with few comments.
* For tabulation and printing code, prefer testing returned objects, columns, and attributes with `styled = FALSE`; only assert printed output when the formatting itself is the feature under test.
* Cover optional dependency paths with either guarded tests or explicit expectations for the error message when the dependency is unavailable.
* When fixing a bug, add a regression test that would have failed before the fix.
* Every Stan fixture is local-only: the brms and the rstanarm fixtures of `test-regression_frame_stan.R`, `test-stan_bayes_gates_re.R` and `test-stan_scope_refusals.R` go through `.skip_unless_local_stan()`, which skips CI AND CRAN (CI since 2026-06-28, when Stan failed on the runners; CRAN since 2026-09-18). Only three inline rstanarm blocks without that guard run on CI (`test-regression_ame.R`, `test-cov-bayes-refusals.R`, `test-table_regression_models.R`). `skip_on_ci()` alone reads the `CI` variable, which CRAN does not set, and without the `dev/` cache every fixture would compile a Stan model on the check farm (measured 2026-09-18: 40 min of tests in a CRAN-faithful check, against 13 with the cache). Consequence (measured 2026-11-18): 455 of the 1023 lines of `R/regression_frame_stan.R` never run on CI, and `codecov.yml` leaves that file out of the dashboard. The full local suite is their only guard: run it before any push that touches the Bayesian frame or the code it shares. Do not add nocov to those lines (they are tested, just not where the dashboard looks). The 32 rstanarm-only blocks (about 128 s locally, precompiled models) could go back to CI behind `skip_on_cran()`; this was left undone on 2026-11-18 because MCMC results can differ across platforms. Any change to the Bayesian coefs schema or the stan frame internals still requires running both Stan test files locally before pushing — the brms half of the schema is otherwise untested until a local run. Watch transitive test dependencies too: marginaleffects' stanreg path needs `collapse` (Suggests), which a bare CI library lacked (2026-07-18 incident).
* `R CMD check` runs TWO test tiers, chosen in `tests/testthat.R` by `NOT_CRAN`: the full suite when it is `"true"` (`devtools::check()`, GitHub Actions), and otherwise an ALLOW-list of the main test file of each exported family, the `cran_tier` vector. Measured 2026-09-18: the full suite takes about 20 minutes inside a CRAN-faithful check, against a 0.12.0 footprint of 4 to 8.5 minutes of total check time on CRAN. The tier is an allow-list on purpose: the suite doubled during the 0.13 cycle without anyone seeing the CRAN check grow. A new exported function adds its main test file to `cran_tier`. Nothing else joins it without a fresh measurement. `test-cran_tier.R` fails if a listed file disappears or if the tier outgrows a quarter of the suite. `devtools::check()` always sets `NOT_CRAN = "true"` and overrides any outer value, so the CRAN-faithful mode is reached ONLY through `devtools::check(env_vars = c(NOT_CRAN = "false"))`. Run both modes, and the third one described below, before a submission (`dev/02_release_cran.R`).
* A THIRD check mode runs without the suggested packages: `devtools::check(env_vars = c(NOT_CRAN = "false", "_R_CHECK_DEPENDS_ONLY_" = "true"))`, mode (c) of `dev/02_release_cran.R`. It is what CRAN's noSuggests flavor and R-hub's `nosuggests` see, and neither of the other two modes can stand in for it on a machine that has every suggested package. Measured 2026-09-29, on a tree both other modes passed: one example and 14 blocks of the CRAN tier used a suggested package without a guard. The rule: every example and every test block that needs a suggested package guards it (`if (requireNamespace())` or `@examplesIf` in examples, `skip_if_not_installed()` in tests, with the minimum version when the code enforces one), and the guard comes BEFORE the first call that needs the package. Two traps met that day. A guard inside a function passed as an argument is a lazy promise: it fires only when the argument is forced, so the callee can reach the package first (`force()` the argument, or guard the test block itself). An error-path test whose expected error comes AFTER the package check (`word_path` validated after flextable) needs the package too. Run the three modes before a submission.
* A platform the CI matrix does not cover can be reached locally with Docker (Docker Desktop is installed on the maintainer's machine and must be STARTED first: the `docker` command is only a client). Use it whenever a report or a doubt is about a platform, a C library or a locale, before answering it or closing it. Verified 2026-10-02 on issue #8 (musl's `iconv` on Alpine Linux): the image `rhub/r-minimal` is Alpine with the current R, and from PowerShell `docker run --rm -e LANG=C.UTF-8 -v "C:/path/to/spicy:/pkg:ro" -v "C:/path/to/scratch:/scratch:ro" rhub/r-minimal Rscript /scratch/probe.R` runs a probe against the working tree, mounted read-only. That image has base R only: a probe sources the files it needs (`sys.source("/pkg/R/<file>.R")`), which is enough for code that depends on nothing but base R. Running the whole suite in a container means installing every dependency in it first and has not been set up. Two things that day's run taught. Reproduce the reported failure on the RELEASED code first (`git show vX.Y.Z:R/<file>.R`), then show the fix removing it: a fix that was never seen failing proves nothing. And run the probe in more than one locale (`Sys.setlocale("LC_CTYPE", "C")`): the container exposed a test of ours whose input had no declared encoding, so its meaning changed with the locale.
* Any `pkg::fun()` reference in tests or vignettes needs `pkg` in DESCRIPTION Suggests: `skip_if_not_installed()` guards runtime only, NOT R CMD check's static dependency scan (`'::' import not declared` is a WARNING and the as-cran workflow errors on warnings). Caught twice: collapse (2026-07-18), modelsummary (2026-07-21).
* The full local suite's warning baseline is ~73: the deliberately short Bayesian fixtures trip the convergence guard by design (~70), plus quantreg's sparsity warnings (`<k> non-positive fis`) propagated on purpose by the rq vcov tests (never swallowed). Treat a JUMP in the WARN count as a signal to investigate; do not blanket-suppress warnings in test files — that would hide real regressions exactly where the guard machinery lives.
* While a full suite or an `R CMD check` is running, the working tree is a BARRIER: do not edit `R/` or `tests/`.
* The barrier has a second half, and it costs a run to learn: **do not install or update any package either**, in any library the running R process can see. R reads installed RESOURCES from disk during the session, not only at load, so a session holding a package's code in memory while its files change underneath becomes a two-version hybrid. Measured (2026-08-20): updating tinytable mid-run left the 0.17.0 code reading the 0.18.0 Typst template, every later typst build raised inside its test block, and the resulting `suite_results.csv` reported as GREEN a file that is red on a stable library. Throw such a run away rather than patch it — its verdict proves nothing in either direction, in either colour.

## Documentation

* Every user-facing function should be exported and have roxygen2 documentation.
* Internal functions should not have standalone roxygen2 documentation topics unless there is a clear package-level reason.
* Wrap roxygen comments at 80 characters.
* Always run `devtools::document()` after changing a roxygen comment.
* Whenever you add a new user-facing documentation topic, also add it to `_pkgdown.yml`.
* Use `pkgdown::check_pkgdown()` to verify that all topics are included in the reference index.
* If you edit `README.Rmd`, rebuild `README.md` with `devtools::build_readme()`.
* Examples that need interactivity, the clipboard, the Viewer pane, or optional packages should be guarded appropriately with `\donttest{}`, `\dontrun{}`, and `requireNamespace()` checks.

## NEWS.md

* Every user-facing change should get a bullet in `NEWS.md`. Do not add bullets for small documentation changes or internal refactors.
* Each bullet should describe the end-user impact and mention the affected function early when relevant.
* Keep each bullet to a single paragraph, hard-wrapped at the width the file uses (72 columns, 73 at most, as in the released sections), with one blank line between bullets.
* When several changes belong to one family of models, or one bullet lists what a function now refuses, group them as nested items under a bullet that names the family, without blank lines between the items.
* Order the bullets of "Breaking changes" by their impact on users: first the label collisions that now raise an error, then the machine outputs (`output = "long"`, `tidy()`, `glance()`) and the shape of `output = "data.frame"`, the renamed arguments and spellings, the order of groups, the `inline()` rules, the notes under the tables, and then the rest.
* In the other sections, order bullets alphabetically by the function they name, a `tidy()` or `glance()` bullet under the table function it applies to. Put general bullets that do not name a function first.

## Repository workflow

* The `dev/` scripts are the reference workflow for local development, release preparation, and post-release cleanup. Keep them aligned if the package workflow changes.
* CI already covers `R CMD check`, `rhub`, `pkgdown`, and test coverage. Local changes should not assume CI will catch avoidable documentation or test regressions.
* Session notes in `dev/` that match the ignored patterns (`*_spec.md`, `*_finding.md`, `*_plan.md`, ...) are scratch and stay local. Before a session ends, promote anything durable: a confirmed bug becomes a GitHub issue with a reproduction (ideally also a skipped regression test that references the issue), and a design question or decision becomes an ADR in `dev/decisions/` (one file per decision, named `YYYY-MM-DD-slug.md`, status proposed / accepted / rejected, updated in place when decided). A bug report sent upstream moves from its ignored `*_draft.md` to `dev/upstream/` on the day it is sent, with the standard header and a row in `dev/upstream/README.md`; generated review views (`dev/*_review_table.md`) stay local and are regenerated from their source.

## Writing

* Use sentence case for headings.
* Use US English.
* Keep error messages, warnings, and documentation direct and practical.

## Proofreading

If the user asks you to proofread a file, act as an expert proofreader and
editor with a deep understanding of clear, engaging, and well-structured
writing.

Work paragraph by paragraph, always starting by making a TODO list that
includes individual items for each top-level heading.

Fix spelling, grammar, and other minor problems without asking the user.
Label any unclear, confusing, or ambiguous sentences with a FIXME comment.

Only report what you have changed.
