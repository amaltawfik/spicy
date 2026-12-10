# The checks of code_book()'s arguments. Each takes the `call` its error
# names, code_book() by default: the frame that calls it.
validate_code_book_title <- function(
  title,
  arg = "title",
  call = rlang::caller_env()
) {
  if (is.null(title)) {
    return(invisible(title))
  }

  if (
    !is.character(title) ||
      length(title) != 1L ||
      is.na(title) ||
      !nzchar(trimws(title))
  ) {
    spicy_abort(
      paste0(
        "`",
        arg,
        "` must be NULL or a single non-empty character string."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }

  invisible(title)
}


validate_code_book_control_dots <- function(dots, call = rlang::caller_env()) {
  # `rlang::enquos()` names every dot, with "" for the unnamed ones.
  dot_names <- names(dots) %||% character()

  # Arguments of the former widget. They now reach `...`, where tidyselect
  # would read them as a renamed selection; name the replacement instead.
  removed <- c(
    filename = paste(
      "`filename` was removed: `code_book()` writes the file itself,",
      "with `output = \"<path>.xlsx\"`."
    ),
    include_na = paste(
      "`include_na` was removed: missing values are always counted, in",
      "the `n_missing` column of `variables`, and `values` gives an NA",
      "row to each variable it lists that has missing values."
    )
  )
  hit <- intersect(dot_names, names(removed))
  if (length(hit) > 0L) {
    spicy_abort(
      removed[[hit[[1L]]]],
      class = c("spicy_defunct", "spicy_invalid_input"),
      call = call
    )
  }

  named_idx <- which(nzchar(dot_names))

  if (length(named_idx) == 0L) {
    return(invisible(dots))
  }

  # Derived from `formals(code_book)` rather than hardcoded, so that a new
  # control argument of `code_book()` is picked up here automatically.
  # Excludes `x` (positional data argument) and `...` (the tidyselect dots
  # whose contents we are validating).
  controls <- setdiff(names(formals(code_book)), c("x", "..."))
  named_dots <- dot_names[named_idx]
  partial_controls <- vapply(
    named_dots,
    function(nm) any(startsWith(controls, nm)) && !nm %in% controls,
    logical(1)
  )
  literal_values <- vapply(
    dots[named_idx],
    function(quo) {
      expr <- rlang::quo_get_expr(quo)
      is.null(expr) || (is.atomic(expr) && length(expr) == 1L)
    },
    logical(1)
  )
  suspect_idx <- which(partial_controls & literal_values)

  if (length(suspect_idx) > 0L) {
    arg <- named_dots[[suspect_idx[[1L]]]]
    option <- controls[startsWith(controls, arg)][[1L]]
    spicy_abort(
      paste0(
        "`",
        arg,
        "` was supplied through `...`. ",
        "Use `",
        option,
        " = ...` exactly for this `code_book()` option; ",
        "`...` is reserved for tidyselect column selectors."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }

  invisible(dots)
}


# `authors`, on the contract of lssdoc's argument of the same name: NULL, a
# character vector (names are the authors, values their affiliations; an
# unnamed element is a name alone), or a list of lists with `name` and the
# optional `affiliation` and `orcid`. Returns one row per author, with ""
# for a field that was not supplied.
code_book_authors <- function(authors, call = rlang::caller_env()) {
  fail <- function() {
    spicy_abort(
      c(
        "`authors` must be NULL, a character vector, or a list of lists with a `name`.",
        "i" = paste(
          "Use `c(\"Jane Doe\" = \"Affiliation\")`, or",
          "`list(list(name = \"Jane Doe\", affiliation = \"...\", orcid = \"...\"))`."
        )
      ),
      class = c("spicy_bad_authors", "spicy_invalid_input"),
      call = call
    )
  }
  # The character form becomes the list form, checked by the same code.
  if (is.character(authors)) {
    nm <- names(authors) %||% rep("", length(authors))
    authors <- Map(
      function(n, v) {
        if (is.na(n) || !nzchar(n)) {
          list(name = v)
        } else {
          list(name = n, affiliation = v)
        }
      },
      nm,
      unname(authors)
    )
  }
  if (!is.null(authors) && !is.list(authors)) {
    fail()
  }
  field <- function(a, f) {
    v <- a[[f]]
    if (is.null(v)) {
      return("")
    }
    if (length(v) != 1L || is.na(v)) {
      fail()
    }
    # A blank field is an empty one, and a padded ORCID a clean link.
    trimws(as.character(v))
  }
  rows <- lapply(authors, function(a) {
    if (!is.list(a) || !nzchar(trimws(field(a, "name")))) {
      fail()
    }
    out <- vapply(c("name", "affiliation", "orcid"), field, character(1), a = a)
    # An ORCID given as its address is kept as the identifier alone: the
    # PDF writes the address from it.
    out[["orcid"]] <- sub(
      "^https?://(www[.])?orcid[.]org/",
      "",
      out[["orcid"]],
      ignore.case = TRUE
    )
    out
  })
  rows <- unname(rows)
  tibble::tibble(
    name = vapply(rows, `[[`, character(1), "name"),
    affiliation = vapply(rows, `[[`, character(1), "affiliation"),
    orcid = vapply(rows, `[[`, character(1), "orcid")
  )
}


validate_code_book_notes <- function(notes, call = rlang::caller_env()) {
  if (!is.null(notes) && (!is.character(notes) || anyNA(notes))) {
    spicy_abort(
      "`notes` must be NULL or a character vector, one note per element.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  # A heading, "### " then its text, must have text.
  empty <- which(
    code_book_note_heading(notes) & !nzchar(trimws(substring(notes, 5L)))
  )
  if (length(empty) > 0L) {
    spicy_abort(
      c(
        "`notes` holds a heading without text: \"### \" must be followed by the words of the heading.",
        "x" = paste0(
          "Empty heading at element ",
          paste(empty, collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(notes)
}


# Which notes are headings: those that start with three hashes and a
# space. "###" without the space and "#### " are paragraphs.
code_book_note_heading <- function(notes) {
  startsWith(notes %||% character(), "### ")
}


# The columns of `id`, which identify a row of `x`: a tidyselect selection
# of one column, or of several that make a composite key. Every row must
# have a value in each of them, and no two rows the same combination. A
# value declared missing (`na_values`, `na_range`) counts as missing
# whatever `user_na`: a row whose identifier is declared missing is not
# identified. The check reads `x`, not the columns the codebook describes.
code_book_id <- function(quo, x, call = rlang::caller_env()) {
  if (rlang::quo_is_null(quo)) {
    return(character())
  }
  id <- resolve_multi_column_selection(quo, x, "id", "`x`", call)
  if (!length(id)) {
    .abort_empty_selection("id", call = call)
  }
  cols <- lapply(id, function(nm) {
    col <- .subset2(x, nm)
    if (inherits(col, "POSIXlt")) as.POSIXct(col) else col
  })
  names(cols) <- id
  first <- function(rows) {
    shown <- paste(utils::head(rows, 5L), collapse = ", ")
    if (length(rows) > 5L) paste0(shown, ", ...") else shown
  }

  lack <- lapply(cols, function(col) {
    which(is.na(col) | .user_na_mask(col))
  })
  n_lack <- lengths(lack)
  if (any(n_lack > 0L)) {
    rows <- sort(unique(unlist(lack)))
    hit <- which(n_lack > 0L)
    spicy_abort(
      c(
        paste0(
          "`id` must have a value on every row, neither missing nor ",
          "declared missing: ",
          length(rows),
          if (length(rows) == 1L) " row lacks one." else " rows lack one."
        ),
        stats::setNames(
          vapply(
            hit,
            function(i) {
              paste0(
                "`",
                id[[i]],
                "`: ",
                if (n_lack[[i]] == 1L) "row " else "rows ",
                first(lack[[i]]),
                "."
              )
            },
            character(1)
          ),
          rep("x", length(hit))
        )
      ),
      class = c("spicy_id_missing", "spicy_invalid_data"),
      call = call
    )
  }

  # The values as stored: a labelled vector by its codes, a factor by its
  # levels.
  keys <- lapply(cols, function(col) {
    if (is.factor(col)) as.character(col) else as.vector(unclass(col))
  })
  # A data frame of the keys, with one column, or several: duplicated()
  # and unique() compare whole rows.
  frame <- structure(
    keys,
    names = id,
    class = "data.frame",
    row.names = c(NA_integer_, -nrow(x))
  )
  dup <- duplicated(frame)
  if (any(dup)) {
    # Each repeated value once, in the order of its first repeat; the
    # first five written out, "a = 1, b = 2" for a composite key. Text in
    # quotes, numbers and codes in full, dates as dates.
    at <- which(dup)
    at <- at[!duplicated(frame[at, , drop = FALSE])]
    n_rep <- length(at)
    top <- utils::head(at, 5L)
    parts <- vapply(
      cols,
      function(col) {
        v <- col[top]
        if (is.character(v) || is.factor(v)) {
          .quote_val(v)
        } else if (is.numeric(v)) {
          .format_code(as.vector(unclass(v)))
        } else {
          format(v)
        }
      },
      character(length(top))
    )
    parts <- matrix(parts, nrow = length(top))
    combo <- if (length(id) == 1L) {
      parts[, 1L]
    } else {
      apply(parts, 1L, function(p) paste(paste(id, "=", p), collapse = ", "))
    }
    listed <- paste(combo, collapse = "; ")
    if (n_rep > 5L) {
      listed <- paste0(listed, "; and ", n_rep - 5L, " more")
    }
    n_dup <- sum(dup)
    spicy_abort(
      c(
        paste0(
          "`id` must identify each row once: ",
          n_dup,
          if (n_dup == 1L) " row repeats" else " rows repeat",
          " the ",
          if (length(id) == 1L) {
            paste0("`", id, "`")
          } else {
            paste0("`", paste(id, collapse = "` + `"), "`")
          },
          " of an earlier row."
        ),
        "x" = paste0("Repeated: ", listed, ".")
      ),
      class = c("spicy_id_duplicated", "spicy_invalid_data"),
      call = call
    )
  }
  id
}


# The groups of variables: a named list of tidyselect selections, read on
# the columns the codebook describes (`data`). Returns `group`, the group
# of each column of `data` (NA for a column in no group), and `order`, the
# columns of `data` in the order of the codebook: the groups in their
# order, each in the order its selection gives, then the columns in no
# group, in their order.
code_book_groups <- function(quo, data, call = rlang::caller_env()) {
  if (rlang::quo_is_null(quo)) {
    return(list(
      group = rep(NA_character_, ncol(data)),
      order = seq_along(data)
    ))
  }
  fail <- function(...) {
    spicy_abort(
      c(...),
      class = c("spicy_bad_groups", "spicy_invalid_input"),
      call = call
    )
  }
  usage <- c(
    "i" = "Use `groups = list(\"Health\" = c(bmi, starts_with(\"h_\")), \"Work\" = job:income)`."
  )
  # Captured unevaluated: `list(Health = c(bmi, starts_with("h_")))` holds
  # selections of columns, which only tidyselect reads. A list built
  # beforehand holds what tidyselect takes as values: names or positions.
  expr <- rlang::quo_get_expr(quo)
  env <- rlang::quo_get_env(quo)
  if (rlang::is_call(expr, "list", ns = c("", "base"))) {
    items <- lapply(rlang::call_args(expr), rlang::new_quosure, env = env)
  } else {
    value <- tryCatch(rlang::eval_tidy(quo), error = function(e) NULL)
    if (!is.list(value) || is.data.frame(value)) {
      fail("`groups` must be a named list of column selections.", usage)
    }
    items <- lapply(value, rlang::new_quosure, env = env)
  }
  if (!length(items)) {
    fail("`groups` must hold at least one group: use `NULL` for none.")
  }
  nms <- names(items) %||% rep("", length(items))
  nms[is.na(nms)] <- ""
  unnamed <- which(!nzchar(trimws(nms)))
  if (length(unnamed)) {
    fail(
      "`groups` must be a named list: every group needs a name.",
      "x" = paste0(
        "No name for group ",
        paste(unnamed, collapse = ", "),
        "."
      ),
      usage
    )
  }
  twice <- unique(nms[duplicated(nms)])
  if (length(twice)) {
    fail(
      "`groups` must name each group once.",
      "x" = paste0(
        "Named twice: ",
        paste(.quote_val(twice), collapse = ", "),
        "."
      )
    )
  }
  # The heading of the variables in no group cannot also be a group.
  other <- spicy_str("title_codebook_other_variables")
  clash <- nms[tolower(trimws(nms)) == tolower(other)]
  if (length(clash)) {
    fail(
      paste0(
        "`groups` cannot name a group ",
        .quote_val(clash[[1L]]),
        ": the codebook lists the variables in no group under that heading."
      )
    )
  }
  sel <- lapply(seq_along(items), function(i) {
    nm <- nms[[i]]
    arg <- paste0(
      "groups$",
      if (identical(make.names(nm), nm)) nm else paste0("`", nm, "`")
    )
    s <- resolve_multi_column_selection(
      items[[i]],
      data,
      arg,
      "the codebook",
      call
    )
    if (!length(s)) {
      fail(paste0(
        "Group ",
        .quote_val(nm),
        " of `groups` selects no variable of the codebook."
      ))
    }
    s
  })
  picked <- unlist(sel)
  owner <- rep(nms, lengths(sel))
  twice <- unique(picked[duplicated(picked)])
  if (length(twice)) {
    fail(
      "`groups` must place each variable in one group at most.",
      stats::setNames(
        vapply(
          utils::head(twice, 5L),
          function(v) {
            paste0(
              "`",
              v,
              "` is in ",
              .fmt_and(.quote_val(unique(owner[picked == v]))),
              "."
            )
          },
          character(1)
        ),
        rep("x", min(5L, length(twice)))
      )
    )
  }
  group <- owner[match(names(data), picked)]
  list(
    group = group,
    order = c(match(picked, names(data)), which(is.na(group)))
  )
}


# The sentence on the unweighted counts, in the language of the codebook:
# the default under TRUE, NA under FALSE, or the text given in its place.
code_book_unweighted_note <- function(x, call = rlang::caller_env()) {
  if (isTRUE(x)) {
    return(spicy_str("note_codebook_unweighted"))
  }
  if (isFALSE(x)) {
    return(NA_character_)
  }
  if (!is.character(x) || length(x) != 1L || is.na(x) || !nzchar(trimws(x))) {
    spicy_abort(
      "`unweighted_note` must be TRUE, FALSE, or a single non-empty character string.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  x
}


# The data files the codebook describes, written before it: one row each,
# with the name without its directory, which would show the user's tree,
# the format read off the extension, the size in bytes and, under
# `checksum`, the checksum of the file and its algorithm.
code_book_data_files <- function(
  data_files,
  checksum,
  call = rlang::caller_env()
) {
  validate_varlist_logical(checksum, "checksum", call = call)
  if (is.null(data_files)) {
    if (checksum) {
      spicy_abort(
        c(
          "`checksum = TRUE` needs `data_files`.",
          "i" = "The checksum is the one of each file of `data_files`."
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    return(tibble::tibble(
      name = character(),
      format = character(),
      size = numeric(),
      algorithm = character(),
      checksum = character()
    ))
  }
  if (
    !is.character(data_files) ||
      !length(data_files) ||
      anyNA(data_files) ||
      !all(nzchar(trimws(data_files)))
  ) {
    spicy_abort(
      "`data_files` must be NULL or a character vector of file paths.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  absent <- data_files[!file.exists(data_files) | dir.exists(data_files)]
  if (length(absent) > 0L) {
    spicy_abort(
      c(
        "`data_files` must name files that exist: write them before the codebook.",
        "x" = paste0(
          "No such file: ",
          paste(.quote_val(absent), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  name <- basename(data_files)
  twice <- unique(name[duplicated(name)])
  if (length(twice) > 0L) {
    spicy_abort(
      c(
        "`data_files` must not hold two files of the same name: the codebook shows names without their directory.",
        "x" = paste0(
          "Named twice: ",
          paste(.quote_val(twice), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  hash <- if (checksum) code_book_checksum(data_files)
  tibble::tibble(
    name = name,
    format = code_book_file_format(name),
    size = as.numeric(file.size(data_files)),
    algorithm = hash$algorithm %||% NA_character_,
    checksum = hash$checksum %||% NA_character_
  )
}


# The format of a data file, read off its extension; NA for an extension
# the table does not hold. Names of formats, not translated.
code_book_file_format <- function(name) {
  formats <- c(
    rds = "R",
    rda = "R",
    rdata = "R",
    csv = "CSV",
    csv.gz = "CSV",
    tsv = "TSV",
    sav = "SPSS",
    zsav = "SPSS",
    por = "SPSS",
    dta = "Stata",
    sas7bdat = "SAS",
    xpt = "SAS",
    xlsx = "Excel",
    xls = "Excel",
    ods = "ODS",
    parquet = "Parquet",
    feather = "Feather"
  )
  name <- tolower(name)
  ext <- ifelse(
    grepl("[.]csv[.]gz$", name),
    "csv.gz",
    tools::file_ext(name)
  )
  unname(formats[ext])
}


# Whether this R has tools::sha256sum(), which R 4.5.0 added. Apart so that
# a test can stand in for an older R.
code_book_has_sha256 <- function() {
  exists("sha256sum", envir = asNamespace("tools"), inherits = FALSE)
}


# The checksums of the files: SHA-256, or MD5 before R 4.5.0, by name.
code_book_checksum <- function(paths) {
  if (code_book_has_sha256()) {
    # Fetched by name: R CMD check on an R before 4.5.0 would report
    # `tools::sha256sum` as missing.
    hash <- getExportedValue("tools", "sha256sum")
    algorithm <- "SHA-256"
  } else {
    hash <- tools::md5sum
    algorithm <- "MD5"
  }
  list(algorithm = algorithm, checksum = unname(hash(paths)))
}


validate_code_book_values <- function(values, call = rlang::caller_env()) {
  # The released `values = TRUE / FALSE` switched the list of values on
  # and off; a logical would otherwise read as the count 1 or 0.
  if (isTRUE(values) || isFALSE(values)) {
    spicy_abort(
      c(
        "`values` is now a count: the maximum number of categories listed per variable.",
        "i" = "`values = Inf` lists every category, and the default lists up to 100."
      ),
      class = c("spicy_defunct", "spicy_invalid_input"),
      call = call
    )
  }
  if (
    !is.numeric(values) ||
      length(values) != 1L ||
      is.na(values) ||
      values < 0 ||
      (is.finite(values) && values != round(values))
  ) {
    spicy_abort(
      c(
        "`values` must be a single non-negative whole number: the maximum number of categories listed per variable.",
        "i" = "`values = Inf` lists every category."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(values)
}


# `source` maps current column names to the codes they had in the source
# file: the vector `dplyr::rename(all_of())` takes.
validate_code_book_source <- function(
  source,
  columns,
  call = rlang::caller_env()
) {
  if (is.null(source)) {
    return(invisible(source))
  }
  nms <- names(source)
  if (
    !is.character(source) ||
      is.null(nms) ||
      anyNA(nms) ||
      !all(nzchar(nms)) ||
      anyDuplicated(nms) > 0L
  ) {
    spicy_abort(
      "`source` must be a named character vector: `c(<column> = \"<code in the source file>\")`.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  blank <- nms[!nzchar(trimws(source))]
  if (length(blank) > 0L) {
    spicy_abort(
      c(
        "`source` must give each column a non-empty code.",
        "x" = paste0(
          "No code for: ",
          paste(.quote_val(blank), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  unknown <- setdiff(nms, columns)
  if (length(unknown) > 0L) {
    spicy_abort(
      c(
        "`source` names columns that are not in the codebook.",
        "x" = paste0(
          "Not selected: ",
          paste(.quote_val(unknown), collapse = ", "),
          "."
        )
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(source)
}


# An argument you type > a style (`options(spicy.style)`, code_book() has
# no `style` argument) > the language's locale > ".". Any single
# character, as in the table families and in `spicy_style()`, so the
# mark a style stores is one the argument accepts too.
code_book_decimal_mark <- function(decimal_mark, call = rlang::caller_env()) {
  if (is.null(decimal_mark)) {
    style <- .style_resolve(NULL)
    return(
      style$decimal_mark %||% .style_locale_defaults()$decimal_mark %||% "."
    )
  }
  if (!.is_single_char(decimal_mark)) {
    spicy_abort(
      "`decimal_mark` must be a single character (e.g. \".\" or \",\").",
      class = "spicy_invalid_input",
      call = call
    )
  }
  decimal_mark
}


# The look of the PDF: the fonts, the palette of lssdoc with `colors`
# merged over it, and the paper. Typst embeds the two default fonts; a
# font the user names is checked by code_book_quarto(), for the PDF only.
code_book_appearance <- function(
  font,
  font_code,
  colors,
  paper,
  index_columns = NULL,
  font_size = 10,
  call = rlang::caller_env()
) {
  if (
    !(is.numeric(font_size) &&
      length(font_size) == 1L &&
      is.finite(font_size) &&
      font_size >= 6 &&
      font_size <= 24)
  ) {
    spicy_abort(
      "`font_size` must be a single number of points, from 6 to 24.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  fonts <- list(font = font, font_code = font_code)
  for (arg in names(fonts)) {
    f <- fonts[[arg]]
    if (!is.null(f) && !(rlang::is_string(f) && nzchar(f))) {
      spicy_abort(
        paste0("`", arg, "` must be NULL or a single font name."),
        class = "spicy_invalid_input",
        call = call
      )
    }
  }
  palette <- c(
    primary = "#133B52",
    accent = "#3A7C8C",
    band = "#E9F2F6",
    band_dark = "#1F4E5F",
    zebra = "#F4F8FA",
    grid = "#D3DCE2",
    text = "#222222",
    muted = "#6E6E6E"
  )
  if (!is.null(colors)) {
    nms <- names(colors)
    if (
      !is.character(colors) ||
        is.null(nms) ||
        !all(nms %in% names(palette)) ||
        anyDuplicated(nms) > 0L ||
        !all(grepl("^#[0-9A-Fa-f]{6}$", colors))
    ) {
      spicy_abort(
        c(
          "`colors` must be a named character vector of \"#RRGGBB\" colors.",
          "i" = paste0("Names: ", paste(names(palette), collapse = ", "), ".")
        ),
        class = "spicy_invalid_input",
        call = call
      )
    }
    palette[nms] <- colors
    # A custom band or band_dark brings its own zebra and grid, unless
    # those are given too: zebra is band halfway to white, grid band_dark
    # a fifth of the way from white. The default palette gives back
    # #F4F8FA and #D2DCDF.
    mix <- function(col, w) {
      v <- strtoi(substring(col, c(2L, 4L, 6L), c(3L, 5L, 7L)), 16L)
      rgb <- as.integer(round(w * v + (1 - w) * 255))
      paste0("#", paste(sprintf("%02X", rgb), collapse = ""))
    }
    if ("band" %in% nms && !"zebra" %in% nms) {
      palette[["zebra"]] <- mix(palette[["band"]], 0.5)
    }
    if ("band_dark" %in% nms && !"grid" %in% nms) {
      palette[["grid"]] <- mix(palette[["band_dark"]], 0.2)
    }
  }
  paper <- tryCatch(
    match.arg(paper, c("a4", "letter")),
    error = function(e) {
      spicy_abort(
        "`paper` must be \"a4\" or \"letter\".",
        class = "spicy_invalid_input",
        call = call
      )
    }
  )
  if (
    !is.null(index_columns) &&
      !(is.numeric(index_columns) &&
        length(index_columns) == 1L &&
        !is.na(index_columns) &&
        index_columns %in% c(1, 2))
  ) {
    spicy_abort(
      "`index_columns` must be `NULL`, `1`, or `2`.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  list(
    font = font %||% "New Computer Modern",
    font_code = font_code %||% "DejaVu Sans Mono",
    font_size = as.numeric(font_size),
    colors = palette,
    paper = paper,
    index_columns = if (!is.null(index_columns)) as.integer(index_columns)
  )
}


# The file format `output` asks for, read off its extension.
code_book_output_format <- function(output, call = rlang::caller_env()) {
  if (is.null(output)) {
    return(NULL)
  }
  if (
    !is.character(output) ||
      length(output) != 1L ||
      is.na(output) ||
      !nzchar(trimws(output))
  ) {
    spicy_abort(
      "`output` must be NULL or a single file path.",
      class = "spicy_invalid_input",
      call = call
    )
  }
  ext <- tolower(tools::file_ext(output))
  if (!ext %in% c("xlsx", "pdf", "typ")) {
    spicy_abort(
      c(
        "`output` must be a path ending in \".xlsx\", \".pdf\", or \".typ\".",
        "x" = paste0("Got ", .quote_val(output), "."),
        "i" = "For a CSV, write `cb$variables` or `cb$values` with `utils::write.csv()`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (!dir.exists(dirname(output))) {
    spicy_abort(
      paste0(
        "The directory of `output` does not exist: ",
        .quote_val(dirname(output)),
        "."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (dir.exists(output)) {
    spicy_abort(
      paste0(
        "`output` names a directory, not a file: ",
        .quote_val(output),
        "."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (ext == "xlsx" && !spicy_pkg_available("openxlsx2")) {
    spicy_abort(
      c(
        "Writing a codebook to \".xlsx\" requires the 'openxlsx2' package.",
        "i" = "Install it with `install.packages(\"openxlsx2\")`."
      ),
      class = "spicy_missing_pkg",
      call = call
    )
  }
  ext
}


# Quarto, found by the quarto package, compiles the PDF with the Typst it
# bundles, which must be Typst 0.12 or later (sticky blocks, paragraph
# spacing): Quarto 1.7. A font the user names must be one Typst finds,
# spelled as `quarto typst fonts` lists it: Typst would otherwise
# substitute another, silently.
code_book_quarto <- function(fonts, call = rlang::caller_env()) {
  alt <- paste(
    "Or write the Typst source with `output = \"<path>.typ\"`",
    "and compile it with `typst compile`."
  )
  if (!spicy_pkg_available("quarto")) {
    spicy_abort(
      c(
        "Writing a codebook to \".pdf\" requires the 'quarto' package.",
        "i" = "Install it with `install.packages(\"quarto\")`.",
        "i" = alt
      ),
      class = "spicy_missing_pkg",
      call = call
    )
  }
  quarto <- quarto::quarto_path()
  # A stale QUARTO_PATH names a file that is gone.
  found <- !is.null(quarto) && nzchar(quarto) && file.exists(quarto)
  version <- if (found) quarto::quarto_version()
  if (!found || version < "1.7") {
    spicy_abort(
      c(
        "Writing a codebook to \".pdf\" requires Quarto 1.7 or later.",
        "x" = if (found) {
          paste0("Found Quarto ", version, ".")
        } else {
          "Quarto was not found."
        },
        "i" = "Install it from <https://quarto.org>.",
        "i" = alt
      ),
      class = "spicy_missing_quarto",
      call = call
    )
  }
  unknown <- setdiff(fonts, if (length(fonts)) code_book_typst_fonts(quarto))
  if (length(unknown)) {
    spicy_abort(
      c(
        paste0("Typst finds no font named ", .quote_val(unknown[[1L]]), "."),
        "i" = "`quarto typst fonts` lists the fonts it finds: give the name exactly as listed."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  quarto
}
