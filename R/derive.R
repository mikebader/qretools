# Derive Constructed Variables
#
# Compute the generated (constructed) variables that a survey uses from the
# collected data. Each generated variable names, in `derivation_fun`, a
# function defined in the project's derivations file(s) (`paths: derivations:`
# in _qretools.yml; default `derivations.R` in the project root). The function
# takes the data frame and returns the new values. Computing is kept separate
# from documenting: qt_codebook() documents whatever generated variables are in
# the data, whether qt_derive() or the user's own script made them.

#' Derive Constructed Variables
#'
#' Compute the generated variables a survey uses by calling the derivation
#' functions named in the generated-variable bank.
#'
#' @param qre A `qt_qre` or a processed survey (`qt_qreconfig`). Used only for
#'   its survey ID.
#' @param data A data frame of collected data, with raw codes (run before
#'   [qt_apply_codings()]).
#' @param genbank A generated-variable bank from [qt_genbank()]. `NULL` reads it
#'   from the project.
#' @param overwrite If `FALSE` (default), error when a variable to be derived is
#'   already a column of `data`. If `TRUE`, replace it.
#' @param value_labels A value-label object from [qt_read_value_labels()], used
#'   to check that derived factor codes have labels. `NULL` reads them from the
#'   project; `FALSE` skips the check.
#' @param survey_id Survey ID whose generated variables are derived. Defaults to
#'   the ID of `qre`.
#' @inheritParams qt_apply_codings
#'
#' @return `data` with the derived variables added as columns, holding raw
#'   codes. A data frame of problems found in the derived values is attached as
#'   `attr(, "qt_derive_report")`, with columns `variable_id`, `issue` and
#'   `detail`; each kind of problem is also signalled by one warning.
#'
#' @details
#' A generated variable is derived when its `surveys_used` includes the survey
#' and it has a `derivation_fun`. Generated variables without a
#' `derivation_fun` are left to the user's own script; `qt_derive()` lists them
#' in a message.
#'
#' **Derivation functions.** Each function takes the whole data frame and
#' returns either a vector of length `nrow(data)`, or, when several generated
#' variables name the same function, a data frame with one column per variable
#' (named by `variable_id`). The function sets its own missing codes (e.g. `-6`
#' when a value cannot be constructed) and reads any lookup files it needs.
#' The derivations file(s) are sourced into a private environment, so they do
#' not change the global environment.
#'
#' **Order.** Variables are derived in dependency order: a generated variable
#' whose `derived_from` lists another generated variable is derived after it.
#' Every `derived_from` variable must be in `data` (or derived earlier).
#'
#' **Checks.** For factor variables, codes with no label in the label set and
#' not among the missing codes are reported (`unlabeled_values`). For integer
#' and numeric variables, non-numeric values (`non_numeric_values`), non-whole
#' integers (`non_integer_values`) and negative values not among the missing
#' codes (`negative_not_in_codes`) are reported.
#'
#' @seealso [qt_genbank()], [qt_apply_codings()]
#'
#' @examples
#' \dontrun{
#' # derivations.R in the project root:
#' # construct_age <- function(data) {
#' #   ifelse(data$dem_yearborn < 0, -6, 2026 - data$dem_yearborn)
#' # }
#'
#' bas <- qt_derive(qre, raw)
#' attr(bas, "qt_derive_report")
#' }
#'
#' @export
qt_derive <- function(qre, data, genbank = NULL, overwrite = FALSE,
                      value_labels = NULL, missing_codes = NULL,
                      survey_id = NULL, config = NULL) {
  if (!is.data.frame(data))
    stop("'data' must be a data frame", call. = FALSE)
  if (!inherits(qre, c("qt_qre", "qt_qreconfig")))
    stop("'qre' must be a qt_qre or a processed survey (class 'qt_qreconfig')",
         call. = FALSE)

  survey_id <- survey_id %||% qre$meta$id
  if (is.null(survey_id) || !nzchar(survey_id))
    stop("Cannot determine survey_id; supply 'survey_id'", call. = FALSE)

  cfg <- config
  get_cfg <- function() {
    if (is.null(cfg)) cfg <<- qt_config()
    cfg
  }

  if (is.null(genbank)) genbank <- qt_genbank(get_cfg())
  if (!inherits(genbank, "qt_genbank"))
    stop("'genbank' must be a generated-variable bank from qt_genbank()",
         call. = FALSE)

  # 1. Generated variables used in this survey
  used <- Filter(function(v) survey_id %in% unlist(v$surveys_used),
                 genbank$variables)
  has_fun  <- vapply(used, function(v) !is.null(v$derivation_fun), logical(1))
  no_fun   <- names(used)[!has_fun]
  derive   <- used[has_fun]

  if (length(no_fun) > 0)
    message(sprintf(
      "Generated variable(s) with no derivation_fun, not derived: %s",
      paste(no_fun, collapse = ", ")))
  if (length(derive) == 0) {
    message("No generated variables to derive for survey '", survey_id, "'")
    attr(data, "qt_derive_report") <- .qt_empty_report()
    return(data)
  }

  # 2. Existing columns
  clash <- intersect(names(derive), names(data))
  if (length(clash) > 0 && !overwrite)
    stop(sprintf(
      "Variable(s) to derive already in 'data': %s. Use overwrite = TRUE to replace them.",
      paste(clash, collapse = ", ")), call. = FALSE)

  # 3. Units (one per function) in dependency order
  units <- .qt_derive_units(derive)
  units <- units[.qt_derive_order(units)]

  # 4. Derivation functions
  env <- .qt_source_derivations(get_cfg())

  # 5. Missing codes and value labels for the checks
  mc <- .qt_resolve_missing_codes(missing_codes, cfg)
  any_factor <- any(vapply(derive, function(v) identical(v$storage_type, "factor"),
                           logical(1)))
  if (is.null(value_labels) && any_factor) {
    value_labels <- qt_read_value_labels(get_cfg())
  } else if (isFALSE(value_labels)) {
    value_labels <- NULL
  }

  # 6. Derive
  issues <- list()
  for (u in units) {
    absent <- setdiff(u$inputs, names(data))
    if (length(absent) > 0)
      stop(sprintf(
        "Cannot derive %s: source variable(s) not in data: %s",
        paste(u$outputs, collapse = ", "), paste(absent, collapse = ", ")),
        call. = FALSE)

    fn <- get0(u$fun, envir = env, inherits = FALSE)
    if (!is.function(fn))
      stop(sprintf("Derivation function '%s' (for %s) not found in the derivations file(s)",
                   u$fun, paste(u$outputs, collapse = ", ")), call. = FALSE)

    out <- tryCatch(fn(data), error = function(e)
      stop(sprintf("Derivation function '%s' failed: %s",
                   u$fun, conditionMessage(e)), call. = FALSE))
    out <- .qt_derive_shape(out, u, nrow(data))

    for (vid in u$outputs) {
      data[[vid]] <- out[[vid]]
      issues <- c(issues, .qt_derive_check(out[[vid]], derive[[vid]],
                                           value_labels, mc))
    }
  }

  report <- if (length(issues) > 0) do.call(rbind, issues) else
    .qt_empty_report()

  labels <- c(
    non_numeric_values    = "derived variable(s) with non-numeric values",
    non_integer_values    = "derived integer variable(s) with non-whole values",
    negative_not_in_codes = "derived variable(s) with negative values not in missing codes",
    unlabeled_values      = "derived factor variable(s) with values lacking labels",
    no_label_set          = "derived factor variable(s) with no label set"
  )
  for (k in unique(report$issue)) {
    v <- report$variable_id[report$issue == k]
    warning(sprintf("%s: %d (%s)", labels[[k]], length(v),
                    paste(v, collapse = ", ")), call. = FALSE)
  }

  attr(data, "qt_derive_report") <- report
  data
}


# Internal: empty issue report ------------------------------------------------
.qt_empty_report <- function() {
  data.frame(variable_id = character(), issue = character(),
             detail = character(), stringsAsFactors = FALSE)
}


# Internal: group generated variables by derivation function ------------------
#
# Returns a named list (by function name) of units, each with `fun`, `outputs`
# (variable IDs the function returns) and `inputs` (derived_from of all its
# outputs, excluding the outputs themselves).
.qt_derive_units <- function(vars) {
  funs  <- vapply(vars, function(v) as.character(v$derivation_fun)[1],
                  character(1))
  units <- list()
  for (f in unique(funs)) {
    outs   <- names(vars)[funs == f]
    inputs <- unique(unlist(lapply(vars[outs], function(v) v$derived_from)))
    units[[f]] <- list(fun = f, outputs = outs,
                       inputs = setdiff(as.character(inputs), outs))
  }
  units
}


# Internal: topological order of units by their inputs and outputs ------------
.qt_derive_order <- function(units) {
  producer <- list()
  for (u in units) for (o in u$outputs) producer[[o]] <- u$fun

  deps <- lapply(units, function(u) {
    p <- unlist(producer[intersect(u$inputs, names(producer))])
    setdiff(unique(p), u$fun)
  })

  ordered <- character()
  remaining <- names(units)
  while (length(remaining) > 0) {
    ready <- remaining[vapply(remaining, function(f)
      all(deps[[f]] %in% ordered), logical(1))]
    if (length(ready) == 0)
      stop(sprintf("Circular derived_from among derivation functions: %s",
                   paste(remaining, collapse = ", ")), call. = FALSE)
    ordered   <- c(ordered, ready)
    remaining <- setdiff(remaining, ready)
  }
  ordered
}


# Internal: source derivation file(s) into a private environment -------------
#
# `paths: derivations:` may name a file or a directory of .R files. Relative
# paths resolve against the project root.
.qt_source_derivations <- function(config) {
  rel  <- config$paths$derivations %||% .qt_defaults()$paths$derivations
  path <- if (grepl("^(/|~|[A-Za-z]:)", rel)) rel else
    file.path(config$meta$project_root, rel)

  files <- if (dir.exists(path)) {
    sort(list.files(path, pattern = "\\.[Rr]$", full.names = TRUE))
  } else if (file.exists(path)) {
    path
  } else {
    stop("Derivations file not found: ", path,
         ". Set 'paths: derivations:' in _qretools.yml.", call. = FALSE)
  }
  if (length(files) == 0)
    stop("No .R files in derivations directory: ", path, call. = FALSE)

  env <- new.env(parent = globalenv())
  for (f in files) sys.source(f, envir = env, keep.source = FALSE)
  env
}


# Internal: check what a derivation function returned; return a named list ----
.qt_derive_shape <- function(out, unit, n) {
  outs <- unit$outputs
  where <- sprintf("Derivation function '%s'", unit$fun)

  if (is.data.frame(out)) {
    if (nrow(out) != n)
      stop(sprintf("%s returned %d rows; data has %d", where, nrow(out), n),
           call. = FALSE)
    missing_cols <- setdiff(outs, names(out))
    extra_cols   <- setdiff(names(out), outs)
    if (length(missing_cols) > 0 || length(extra_cols) > 0)
      stop(sprintf(
        "%s must return columns named exactly: %s%s%s", where,
        paste(outs, collapse = ", "),
        if (length(missing_cols) > 0)
          paste0(". Missing: ", paste(missing_cols, collapse = ", ")) else "",
        if (length(extra_cols) > 0)
          paste0(". Not in the genbank for this function: ",
                 paste(extra_cols, collapse = ", ")) else ""),
        call. = FALSE)
    return(as.list(out)[outs])
  }

  if (length(outs) > 1)
    stop(sprintf("%s is named by %d variables (%s), so it must return a data frame with those columns",
                 where, length(outs), paste(outs, collapse = ", ")), call. = FALSE)
  if (!is.atomic(out) || !is.null(dim(out)) && length(dim(out)) > 1)
    stop(sprintf("%s must return a vector or a data frame", where), call. = FALSE)
  if (length(out) != n)
    stop(sprintf("%s returned %d values; data has %d rows", where, length(out), n),
         call. = FALSE)
  stats::setNames(list(out), outs)
}


# Internal: check derived values against the declared type, labels, codes ----
#
# Returns a list of one-row data frames (possibly empty).
.qt_derive_check <- function(x, def, value_labels, mc) {
  vid <- def$variable_id
  st  <- def$storage_type
  out <- list()
  add <- function(issue, detail = "") {
    out[[length(out) + 1]] <<- data.frame(
      variable_id = vid, issue = issue, detail = detail,
      stringsAsFactors = FALSE)
  }

  mc_values <- if (!is.null(mc) && nrow(mc) > 0) mc$value else character()

  if (st %in% c("integer", "numeric", "factor")) {
    num <- if (is.numeric(x)) as.numeric(x) else
      suppressWarnings(as.numeric(as.character(x)))
    bad <- sum(!is.na(x) & is.na(num))
    if (bad > 0) add("non_numeric_values", paste(bad, "value(s)"))
  }

  if (st %in% c("integer", "numeric")) {
    if (st == "integer" && any(!is.na(num) & num != round(num)))
      add("non_integer_values")
    neg <- sort(unique(num[!is.na(num) & num < 0]))
    neg <- neg[!as.character(neg) %in% mc_values]
    if (length(neg) > 0) add("negative_not_in_codes", paste(neg, collapse = ", "))
  }

  if (st == "factor" && !is.null(value_labels)) {
    vl_id <- def$value_label_id %||% def$value_labels_name
    set   <- if (!is.null(vl_id)) value_labels$labels[[vl_id]] else NULL
    if (is.null(set)) {
      add("no_label_set", vl_id %||% "")
    } else {
      codes <- unique(as.character(x[!is.na(x)]))
      unlab <- sort(setdiff(codes, c(as.character(set$values), mc_values)))
      if (length(unlab) > 0) add("unlabeled_values", paste(unlab, collapse = ", "))
    }
  }

  out
}
