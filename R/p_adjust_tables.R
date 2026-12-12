#' Adjust p-values across several tables
#'
#' Adjusts the p-values of several tables as one family of tests. Each
#' table function of spicy adjusts its own p-values with `p_adjust`; a
#' report that asks one question in six tables has one family that runs
#' through them, which `p_adjust_tables()` adjusts in one go.
#'
#' @param ... The calls that build the tables, each named:
#'   `t1 = table_categorical(...)`, `t2 = table_regression(...)`. The calls
#'   are captured, not evaluated: pass the call, not a table already
#'   built. Accepted: [table_categorical()], [table_continuous()],
#'   [table_continuous_lm()], [table_outcome()], [table_battery()],
#'   [table_multiresponse()], their survey twins
#'   ([table_categorical_svy()], [table_continuous_svy()],
#'   [table_outcome_svy()], [table_battery_svy()]), [table_regression()],
#'   [table_regression_uv()] and [table_regression_outcomes()]. A call
#'   that sets `p_adjust` itself is refused: its own adjustment and the
#'   family's would contradict each other. The functions whose default
#'   adjusts (`p_adjust = "holm"`) take the family's instead. The calls
#'   can be prefixed (`spicy::table_categorical()`), written with the
#'   native pipe `|>`, or injected with `!!!`. The pipe `%>%` hides
#'   the call and is refused. A table that the code of a
#'   call builds within it (in an argument, in a function of the user)
#'   keeps its own adjustment and stays out of the family.
#' @param method The adjustment: one of `"holm"` (default), `"hochberg"`,
#'   `"hommel"`, `"bonferroni"`, `"BH"` / `"fdr"` or `"BY"`, delegated to
#'   [stats::p.adjust()].
#'
#' @return A named list of the tables, in the order of the calls, each
#'   what its call returns (for `output = "excel"`, `"word"` or `file`,
#'   the path of the file written). [table_stack()] binds tables of one
#'   kind, descriptive or regression, not both: pass it those of `res`,
#'   in the example `table_stack(!!!res["cars"])`.
#'
#' @section The family:
#' A table enters the family with the p-values it shows, as its own
#' `p_adjust` adjusts them, type by type:
#' \itemize{
#'   \item the p-values of the tests of the descriptive tables (one per
#'     variable, or per block, or per outcome) and those of the
#'     coefficients of the regression tables (the `"p"` or `"p_adj"`
#'     columns) form the main family;
#'   \item the p-values of the AMEs (`"ame_p"`) form a family of their
#'     own over the regression tables, since they test the hypotheses of
#'     the coefficients again on another scale; so do the p-values of
#'     the dRMST (`"rmst_p"`) and of the dRisk (`"risk_diff_p"`) of the
#'     survival models, and those of the term-level tests (`"partial_p"`,
#'     the partial F and chi-square tests together, one test per term).
#' }
#' As within a table, a regression table's family holds every coefficient
#' of its models before `keep` and `drop` choose the rows, the intercepts,
#' the reference levels and the cut-points of an ordinal model left out.
#' A p-value the table does not show (`"ame"` without `"ame_p"`, the test
#' of a `"partial_f"` column without `"partial_p"`) stays out of the
#' family, and is adjusted within its table.
#'
#' Each note says the family of the p-values its table shows: the number
#' of tests, the number of tables it spans and the method, "P-values
#' adjusted for 114 tests across 6 tables (Holm method).". A family that
#' only one table enters (the AMEs of the one table that shows them) is
#' worded as that table's own adjustment, "AME p-values adjusted for 4
#' tests (Holm method).". The raw
#' p-values stay where `p_adjust` keeps them: `p_unadjusted` in the long
#' outputs and in [as_structured()], whose `p_adjust_m` is the size of
#' the whole family.
#'
#' @section How it works, and what it costs:
#' Each call is evaluated twice. The first evaluation collects the raw
#' p-values of every table; the families are adjusted by
#' [stats::p.adjust()]; the second evaluation builds each table with its
#' adjusted values, through the same code as its own `p_adjust`, so the
#' table, its note and every output are those the function builds. A
#' table therefore takes twice its time: fit the models first and pass
#' them to [table_regression()], rather than fitting them inside the call.
#'
#' Nothing is written twice. A call with `output = "excel"`, `"word"` or
#' `"clipboard"`, or with `file`, writes its file once, at the second
#' evaluation; a warning or a message is given once.
#'
#' A table that draws random numbers (the bootstrap of `vcov =
#' "bootstrap"`, of the survival estimands, a simulated p-value) draws the
#' same numbers at both evaluations: the state of the random number
#' generator is restored in between, and left where the calls made one
#' after the other would leave it. Set a seed with [set.seed()] before the
#' call, as for one table. If the raw p-values of a table still differ
#' between the two evaluations (data read from a source that changes, a
#' generator other than R's), the call is an error rather than a family
#' adjusted on numbers the table does not show.
#'
#' @section Errors:
#' Each refusal has its class, under `spicy_error` and, for the first six,
#' `spicy_invalid_input`:
#' \itemize{
#'   \item `spicy_p_adjust_tables_method`: `method` is not a method of
#'     [stats::p.adjust()], or is `"none"`;
#'   \item `spicy_p_adjust_tables_names`: a table has no name, or two
#'     share one;
#'   \item `spicy_p_adjust_tables_too_few`: fewer than two tables;
#'   \item `spicy_p_adjust_tables_not_table`: an argument is not a call
#'     to one of the functions above;
#'   \item `spicy_p_adjust_tables_has_p_adjust`: a call sets `p_adjust`;
#'   \item `spicy_p_adjust_tables_no_p`: a table shows no p-value (no
#'     `by`, `p_value = FALSE`, no p column; a `"partial_f"` column without
#'     `"partial_p"` shows none);
#'   \item `spicy_p_adjust_tables_failed`: a call failed; the error it
#'     raised is the parent;
#'   \item `spicy_p_adjust_tables_mismatch`: the raw p-values of a table
#'     differ between the two evaluations;
#'   \item `spicy_p_adjust_tables_nested`: `p_adjust_tables()` was called
#'     while another call of it was building its tables.
#' }
#'
#' @seealso The `p_adjust` argument of each table function, for a family
#'   within one table; [table_stack()] to bind the tables.
#' @export
#'
#' @examples
#' res <- p_adjust_tables(
#'   cars = table_continuous(mtcars, select = c(mpg, hp), by = am),
#'   fit = table_regression(lm(mpg ~ wt + qsec, data = mtcars))
#' )
#' res$fit
p_adjust_tables <- function(..., method = "holm") {
  # One family at a time: a call made while another builds its tables
  # would take over the state of the other.
  if (!is.null(.p_family$state)) {
    spicy_abort(
      c(
        "`p_adjust_tables()` cannot be called while another call of it builds its tables.",
        "i" = "Build each family in a call of its own."
      ),
      class = "spicy_p_adjust_tables_nested"
    )
  }
  .p_family_check_method(method)
  quos <- rlang::enquos(..., .ignore_empty = "all")
  nms <- names(quos) %||% rep("", length(quos))
  .p_family_check_names(nms, lapply(quos, rlang::quo_get_expr))
  if (length(quos) < 2L) {
    spicy_abort(
      c(
        "`p_adjust_tables()` adjusts a family that spans several tables: it needs two at least.",
        "i" = "For one table, set its own `p_adjust`."
      ),
      class = "spicy_p_adjust_tables_too_few"
    )
  }
  here <- rlang::current_env()
  calls <- stats::setNames(vector("list", length(quos)), nms)
  for (i in seq_along(quos)) {
    calls[[i]] <- .p_family_prepare(quos[[i]], nms[[i]], method, call = here)
  }

  # The state is cleared however the call ends: a value, an error in
  # either evaluation, an interrupt.
  on.exit(.p_family$state <- NULL, add = TRUE)
  rng <- .p_family_rng_save()

  # First evaluation: the raw p-values of every table, in the order its
  # adjustment sites meet them.
  .p_family$state <- list(mode = "collect", records = list())
  seen <- list()
  for (nm in nms) {
    .p_family$state$table <- nm
    .p_family$state$depth <- 0L
    seen[[nm]] <- .p_family_eval(calls[[nm]], nm, collect = TRUE)
  }
  state <- .p_family_families(.p_family$state$records, nms, method)

  # Second evaluation: each table with its adjusted p-values, from the
  # state of the generator the first one started from.
  .p_family_rng_restore(rng)
  .p_family$state <- state
  out <- stats::setNames(vector("list", length(nms)), nms)
  for (nm in nms) {
    .p_family$state$table <- nm
    .p_family$state$cursor <- 0L
    .p_family$state$depth <- 0L
    value <- .p_family_eval(calls[[nm]], nm, collect = FALSE, seen = seen[[nm]])
    if (.p_family$state$cursor != length(state$by_table[[nm]])) {
      .p_family_abort_mismatch(nm)
    }
    out[nm] <- list(value)
  }
  .p_family_rng_finish(rng)
  out
}

# ---- the state of a call -------------------------------------------------
#
# NULL outside `p_adjust_tables()`. Inside, `mode` is "collect" during the
# first evaluation, where `records` gathers the raw p-values each
# adjustment site meets (`table`, `family`, `p`), and "apply" during the
# second, where each site takes back its record in the same order
# (`cursor`, within the records of `table`), checks it, and returns the
# adjusted values. `families` holds the size of each family and the
# number of tables it spans, `method` the method.
.p_family <- new.env(parent = emptyenv())
.p_family$state <- NULL

# The table functions whose calls `p_adjust_tables()` takes: those with
# `p_adjust`, and `table_regression_uv()`, which passes it on.
.P_FAMILY_FUNS <- c(
  "table_categorical",
  "table_categorical_svy",
  "table_continuous",
  "table_continuous_svy",
  "table_continuous_lm",
  "table_outcome",
  "table_outcome_svy",
  "table_battery",
  "table_battery_svy",
  "table_multiresponse",
  "table_regression",
  "table_regression_uv",
  "table_regression_outcomes"
)

# The level of the table being built, called first by each function of
# `.P_FAMILY_FUNS` with the frame its call came from (`parent.frame()`).
# Inside `p_adjust_tables()`, the table of the call is level 1, and only
# it joins the family. A table that spicy's code builds for it
# (`table_regression()` inside `table_regression_uv()`) is part of it and
# stays at its level. A table that the user's code builds meanwhile, in an
# argument or in a function the user wrote, is one level down: it keeps
# its own adjustment and its own note. Who wrote the call decides: the
# promise of an argument is forced with the user's frame as the caller
# of the table, and a call written in spicy has spicy's namespace as
# `topenv()`. The level goes back up when the table function returns.
.p_family_enter <- function(caller) {
  st <- .p_family$state
  if (is.null(st)) {
    return(invisible(NULL))
  }
  depth <- st$depth %||% 0L
  if (depth >= 1L && identical(topenv(caller), topenv())) {
    return(invisible(NULL))
  }
  .p_family$state$depth <- depth + 1L
  do.call(
    on.exit,
    list(quote(.p_family_leave()), add = TRUE),
    envir = parent.frame()
  )
  invisible(NULL)
}

.p_family_leave <- function() {
  if (!is.null(.p_family$state$depth)) {
    .p_family$state$depth <- .p_family$state$depth - 1L
  }
  invisible(NULL)
}

# Whether the table being built is the one of the call, the only one the
# family serves.
.p_family_served <- function() {
  identical(.p_family$state$depth, 1L)
}

# Whether a table may write its file or the clipboard: not during the
# first evaluation of `p_adjust_tables()`, whose tables are thrown away.
# Every writer of the table functions asks before writing.
.spicy_writes <- function() {
  !identical(.p_family$state$mode, "collect")
}

# ---- the adjustment sites ------------------------------------------------

# The adjusted values of the raw p-values `p` that a site adjusts
# together, of the family `family` ("B" for the tests of a descriptive
# table and the coefficients, else the estimate type: "ame", "rmst",
# "risk_diff", "partial_f", ...). Outside `p_adjust_tables()`,
# `stats::p.adjust()`. During the first evaluation the values are
# recorded, and adjusted within the table meanwhile (that table is not
# kept); during the second, the record is taken back, checked against
# `p`, and its values adjusted over the whole family are returned.
.p_family_adjust <- function(p, family, method) {
  st <- .p_family$state
  if (is.null(st) || !.p_family_served()) {
    return(stats::p.adjust(p, method = method))
  }
  if (identical(st$mode, "collect")) {
    .p_family$state$records[[length(st$records) + 1L]] <- list(
      table = st$table,
      family = family,
      p = unname(p)
    )
    return(stats::p.adjust(p, method = method))
  }
  i <- st$cursor + 1L
  recs <- st$by_table[[st$table]]
  if (i > length(recs)) {
    .p_family_abort_mismatch(st$table)
  }
  rec <- recs[[i]]
  .p_family$state$cursor <- i
  p <- unname(p)
  same <- identical(rec$family, family) &&
    length(rec$p) == length(p) &&
    identical(is.na(rec$p), is.na(p)) &&
    isTRUE(all.equal(rec$p, p, tolerance = 1e-10))
  if (!same) {
    .p_family_abort_mismatch(st$table)
  }
  rec$adjusted
}

# The record `.p_family_adjust()` has just served in the second
# evaluation, NULL elsewhere: the family of a lead writing, whose twin
# `.p_family_twin()` adjusts in its place.
.p_family_record <- function() {
  st <- .p_family$state
  if (!identical(st$mode, "apply") || !.p_family_served() || st$cursor < 1L) {
    return(NULL)
  }
  st$by_table[[st$table]][[st$cursor]]
}

# The twin writing of a lead's tests (`at`, positions within the lead's
# record), adjusted in the lead's place: the family's raw p-values, the
# twin's `p` substituted for the lead's, adjusted together, read at the
# lead's positions. Equal raw p-values give the lead's adjusted values.
.p_family_twin <- function(rec, at, p, method) {
  raw <- rec$family_raw
  raw[rec$pos[at]] <- p
  stats::p.adjust(raw, method = method)[rec$pos[at]]
}

# The families of the table being built in the second evaluation, for
# its note: the method and, for each family the table enters with one
# test at least, its size `m` and the number of tables it spans. NULL
# outside it, and for a table the user's code builds within a call.
.p_family_current <- function() {
  st <- .p_family$state
  if (!identical(st$mode, "apply") || !.p_family_served()) {
    return(NULL)
  }
  fams <- unique(vapply(
    st$by_table[[st$table]],
    function(r) if (length(r$p)) r$family else NA_character_,
    character(1)
  ))
  fams <- fams[!is.na(fams)]
  list(method = st$method, families = st$families[fams])
}

# The sentence of one family that spans several tables, `key` taking the
# number of tests, the number of tables and the method: "P-values
# adjusted for 114 tests across 6 tables (Holm method).". The two counts
# are phrases of their own; a family of two tables holds two tests at
# least, so neither needs a singular. A family of one table is worded by
# the callers as that table's own adjustment.
.p_family_sentence <- function(key, fam, method) {
  spicy_fmt(
    key,
    spicy_fmt("note_p_family_tests", as.character(fam$m)),
    spicy_fmt("note_p_family_tables", as.character(fam$tables)),
    .p_adjust_method_name(method)
  )
}

# The families of the p-values a regression table shows, the keys of
# `.p_family_adjust()`: the coefficients' ("B") under `p` or `p_adj` or
# stars, the AME's under `ame_p` or stars, each estimand's under its p
# column, the term tests' (`.TERM_TEST_FAMILY`) under `partial_p`. The
# p-value of a term-level test that only `partial_f` or `partial_chi2`
# prints stays out.
#
# The one predicate of "the table shows these p-values": the note of a
# table alone words the families it names, and `p_adjust_tables()` takes
# them into its families. Stars on a shown estimate are a reading of its
# adjusted p-value (`starred`, the stars of `format_cell_value()`: on B,
# on beta, on the AME), so they show the family as a p column does.
.reg_p_families_shown <- function(show_columns, starred = FALSE) {
  starred <- isTRUE(starred)
  c(
    if (
      any(c("p", "p_adj") %in% show_columns) ||
        (starred && any(c("b", "beta") %in% show_columns))
    ) {
      "B"
    },
    if ("ame_p" %in% show_columns || (starred && "ame" %in% show_columns)) {
      "ame"
    },
    if ("rmst_p" %in% show_columns) "rmst",
    if ("risk_diff_p" %in% show_columns) "risk_diff",
    if ("partial_p" %in% show_columns) .TERM_TEST_FAMILY
  )
}

# The writing of the coefficients' tests that enters the family: "beta"
# when the table shows their p-values only by stars on beta, else "B".
.reg_p_lead <- function(show_columns, starred = FALSE) {
  only_beta <- isTRUE(starred) &&
    "beta" %in% show_columns &&
    !any(c("p", "p_adj", "b") %in% show_columns)
  if (only_beta) "beta" else "B"
}

# The note of a regression table built by `p_adjust_tables()`, from its
# families (`.p_family_current()`): the sentence of the coefficients'
# family, opened by the header of `p_adj` when the table shows it, then
# one sentence for each other family it shows, opened by the header
# `column_labels` gives its p column.
.p_family_reg_note <- function(
  fam,
  show_columns,
  labels = NULL,
  starred = FALSE
) {
  shown <- .reg_p_families_shown(show_columns, starred)
  sentence <- function(kind) {
    f <- fam$families[[if (kind == "coef") "B" else kind]]
    if (f$tables > 1L) {
      .p_family_sentence(
        .P_ADJUST_SENTENCE_KEYS[[kind]][["family"]],
        f,
        fam$method
      )
    } else {
      .p_adjust_sentence(fam$method, f$m, kind = kind)
    }
  }
  out <- NULL
  if ("B" %in% shown && "B" %in% names(fam$families)) {
    out <- .p_adjust_name_columns(sentence("coef"), show_columns, labels)
  }
  for (kind in c("ame", "rmst", "risk_diff")) {
    if (!kind %in% shown || !kind %in% names(fam$families)) {
      next
    }
    out <- paste(
      c(out, .p_adjust_own_column(sentence(kind), kind, labels)),
      collapse = " "
    )
  }
  out
}

# ---- the steps of `p_adjust_tables()` -------------------------------------

.p_family_check_method <- function(method, call = rlang::caller_env()) {
  methods <- setdiff(.spicy_p_adjust_methods, "none")
  if (
    !is.character(method) ||
      length(method) != 1L ||
      is.na(method) ||
      !method %in% methods
  ) {
    spicy_abort(
      c(
        "`method` must be one method of `stats::p.adjust()`.",
        "i" = sprintf(
          "Choose one of %s.",
          paste(.quote_val(methods), collapse = ", ")
        )
      ),
      class = "spicy_p_adjust_tables_method",
      call = call
    )
  }
  invisible(method)
}

# Every table named, each name once: the names index the result, and the
# errors name the table they are about.
.p_family_check_names <- function(
  nms,
  exprs = list(),
  call = rlang::caller_env()
) {
  empty <- which(!nzchar(nms))
  if (length(empty) > 0L) {
    # An unnamed method ("BH") is read as a table: say where it goes.
    method <- Filter(
      function(e) {
        is.character(e) && length(e) == 1L && e %in% stats::p.adjust.methods
      },
      exprs[empty]
    )
    spicy_abort(
      c(
        sprintf(
          "Every table needs a name: argument %s has none.",
          .join_and(as.character(empty))
        ),
        "i" = "Name each call: `p_adjust_tables(t1 = table_categorical(...), t2 = ...)`.",
        "i" = if (length(method)) {
          sprintf(
            "To set the method, name it: `method = \"%s\"`.",
            method[[1L]]
          )
        }
      ),
      class = "spicy_p_adjust_tables_names",
      call = call
    )
  }
  dup <- unique(nms[duplicated(nms)])
  if (length(dup) > 0L) {
    spicy_abort(
      c(
        sprintf(
          "Each table needs its own name: %s is given twice.",
          .join_and(.quote_val(dup))
        ),
        "i" = "Rename the tables so that no two share a name."
      ),
      class = "spicy_p_adjust_tables_names",
      call = call
    )
  }
  invisible(nms)
}

# The quosure of one table, checked and given the family's method: a
# call to one of `.P_FAMILY_FUNS` (prefixed, injected or piped), which
# does not set `p_adjust` itself. The arguments the call writes are read
# by `match.call()`, partial names and `...` included; the call itself is
# kept as written, `p_adjust` added.
.p_family_prepare <- function(q, nm, method, call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(q)
  env <- rlang::quo_get_env(q)
  # The pipe of magrittr hides the call of the table in its right-hand
  # side; R rewrites the native pipe `|>` when it reads the code.
  if (is.call(expr) && identical(expr[[1L]], as.name("%>%"))) {
    spicy_abort(
      c(
        sprintf(
          "Table %s is written with the pipe `%%>%%`, which hides the call of the table function.",
          .quote_val(nm)
        ),
        "i" = "Write it with the native pipe `|>`, or pass the data as the first argument."
      ),
      class = "spicy_p_adjust_tables_not_table",
      call = call
    )
  }
  fn <- if (is.call(expr)) {
    tryCatch(eval(expr[[1L]], env), error = function(e) NULL)
  }
  ns <- asNamespace("spicy")
  hit <- Filter(
    function(f) identical(fn, get(f, envir = ns)),
    .P_FAMILY_FUNS
  )
  if (!length(hit)) {
    spicy_abort(
      c(
        sprintf(
          "Table %s is not a call to a table function of spicy that tests.",
          .quote_val(nm)
        ),
        "i" = if (is.call(expr)) {
          sprintf(
            "Pass the call of one of %s.",
            paste0("`", .P_FAMILY_FUNS, "()`", collapse = ", ")
          )
        } else {
          "Pass the call that builds the table, not a table built already."
        },
        # A function of the user, or `do.call()`, hides the call.
        "i" = if (is.call(expr)) {
          "Write the call of the table function itself in `p_adjust_tables()`, not a call that builds the table within it."
        }
      ),
      class = "spicy_p_adjust_tables_not_table",
      call = call
    )
  }
  written <- tryCatch(
    names(match.call(fn, expr, expand.dots = TRUE, envir = env)),
    error = function(e) names(expr)
  )
  if ("p_adjust" %in% written) {
    spicy_abort(
      c(
        sprintf(
          "Table %s sets `p_adjust`: its own adjustment would contradict the family's.",
          .quote_val(nm)
        ),
        "i" = "Drop `p_adjust` from the call: `p_adjust_tables()` adjusts its p-values with the others."
      ),
      class = "spicy_p_adjust_tables_has_p_adjust",
      call = call
    )
  }
  expr$p_adjust <- method
  rlang::quo_set_expr(q, expr)
}

# Evaluate the quosure of table `nm`. The first evaluation (`collect`)
# lets its warnings and messages through and records them, and throws its
# printed output away; the second gives only those the first did not
# (one recorded condition silences one identical condition), so the user
# sees each once. An error names the table, the error it caught as
# parent; a table that shows no p-value gets the class that says so.
.p_family_eval <- function(q, nm, collect, seen = list()) {
  key <- function(cnd) {
    paste(c(class(cnd), conditionMessage(cnd)), collapse = "\r")
  }
  log <- character(0)
  relay <- function(restart) {
    function(cnd) {
      k <- key(cnd)
      if (collect) {
        log <<- c(log, k)
        return(invisible(NULL))
      }
      i <- match(k, seen)
      if (!is.na(i)) {
        seen <<- seen[-i]
        invokeRestart(restart)
      }
    }
  }
  value <- NULL
  withCallingHandlers(
    {
      if (collect) {
        utils::capture.output(value <- rlang::eval_tidy(q))
      } else {
        value <- rlang::eval_tidy(q)
      }
    },
    warning = relay("muffleWarning"),
    message = relay("muffleMessage"),
    error = function(e) {
      if (
        inherits(e, "spicy_p_adjust_tables_mismatch") ||
          inherits(e, "spicy_p_adjust_tables_nested")
      ) {
        return(invisible(NULL))
      }
      # The refusal of `p_adjust` by a table without a test
      # (`.check_desc_p_adjust()`), which the call did not write.
      if (inherits(e, "spicy_p_adjust_tables_no_p")) {
        .p_family_abort_no_p(nm)
      }
      spicy_abort(
        sprintf("Table %s could not be built.", .quote_val(nm)),
        class = "spicy_p_adjust_tables_failed",
        parent = e,
        call = rlang::call2("p_adjust_tables")
      )
    }
  )
  if (collect) {
    return(log)
  }
  value
}

# The families from the records of the first evaluation: each family's
# raw p-values bound in the order of the tables, adjusted together, then
# given back to each record. A table that entered no p-value is refused.
.p_family_families <- function(records, nms, method) {
  tables <- vapply(records, `[[`, character(1), "table")
  fam <- vapply(records, `[[`, character(1), "family")
  n <- vapply(records, function(r) length(r$p), integer(1))
  for (nm in nms) {
    if (!any(n[tables == nm] > 0L)) {
      .p_family_abort_no_p(nm)
    }
  }
  families <- list()
  for (f in unique(fam[n > 0L])) {
    idx <- which(fam == f)
    raw <- unlist(lapply(records[idx], `[[`, "p"))
    adjusted <- stats::p.adjust(raw, method = method)
    ends <- cumsum(n[idx])
    for (j in seq_along(idx)) {
      pos <- seq_len(n[idx[j]]) + ends[j] - n[idx[j]]
      records[[idx[j]]]$adjusted <- adjusted[pos]
      # The family's raw p-values and the record's place among them, for
      # a twin writing (`.p_family_twin()`).
      records[[idx[j]]]$family_raw <- raw
      records[[idx[j]]]$pos <- pos
    }
    families[[f]] <- list(
      m = length(adjusted),
      tables = length(unique(tables[idx][n[idx] > 0L]))
    )
  }
  # A record of no p-value (a model whose family is empty) is taken back
  # in its place all the same.
  for (i in which(n == 0L)) {
    # Defensive: no site records an empty set today (a regression frame
    # skips a family without p-value, a descriptive table records once
    # and is refused when empty).
    records[[i]]$adjusted <- numeric(0) # nocov
  }
  list(
    mode = "apply",
    method = method,
    families = families,
    by_table = split(records, factor(tables, levels = nms)),
    table = NULL,
    cursor = 0L
  )
}

.p_family_abort_no_p <- function(nm) {
  spicy_abort(
    c(
      sprintf(
        "Table %s shows no p-value: there is nothing of it to adjust.",
        .quote_val(nm)
      ),
      "i" = paste(
        "Show its p-values (`by` and `p_value` in a descriptive table, a p",
        "column in `show_columns`), or leave the table out."
      )
    ),
    class = "spicy_p_adjust_tables_no_p",
    call = rlang::call2("p_adjust_tables")
  )
}

.p_family_abort_mismatch <- function(nm) {
  spicy_abort(
    c(
      sprintf(
        "The p-values of table %s changed between its two evaluations.",
        .quote_val(nm)
      ),
      "i" = paste(
        "`p_adjust_tables()` builds each table twice and needs the same",
        "p-values both times: data that change between two reads, or",
        "random numbers drawn outside R's generator, prevent it."
      )
    ),
    class = "spicy_p_adjust_tables_mismatch",
    call = rlang::call2("p_adjust_tables")
  )
}

# ---- the random number generator -----------------------------------------
#
# The second evaluation starts from the state the first started from, so
# a table that draws random numbers draws the same ones, and ends where
# the first ended, where the calls made one after the other would leave
# the generator. With no seed yet, one is set from the clock first, as
# the first draw would set it, and removed again if no table drew.

.p_family_rng_save <- function() {
  genv <- globalenv()
  had <- exists(".Random.seed", envir = genv, inherits = FALSE)
  if (!had) {
    set.seed(NULL)
  }
  list(had = had, seed = get(".Random.seed", envir = genv, inherits = FALSE))
}

.p_family_rng_restore <- function(rng) {
  assign(".Random.seed", rng$seed, envir = globalenv())
}

.p_family_rng_finish <- function(rng) {
  genv <- globalenv()
  now <- get0(".Random.seed", envir = genv, inherits = FALSE)
  if (!rng$had && identical(now, rng$seed)) {
    rm(".Random.seed", envir = genv)
  }
  invisible(NULL)
}
