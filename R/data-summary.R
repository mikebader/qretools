# Data Summary Functions
#
# Join a processed survey (qt_qreconfig) to a collected data frame and
# summarize each documented variable according to its storage type. The
# question definition used for each variable is the version that applies to
# the survey (see .qt_effective_version_id() / .qt_resolve_version()).

#' Summarize Collected Data Against a Processed Survey
#'
#' Builds a lookup of the questions in a processed survey, resolves the
#' question version used by the survey, reconciles the lookup with the columns
#' of `data`, and summarizes each variable by storage type.
#'
#' @param qre A `qt_qre` object, or an already processed survey (the
#'   `qt_qreconfig` returned by `qt_process()` or `qt_read_survey_config()`).
#'   It is the first argument so the function works in a pipe. A `qt_qre` is
#'   passed through `qt_process()`, which also writes the survey YAML to its
#'   default path; pass a processed object to avoid that.
#' @param data A data frame of collected responses. Column names must equal
#'   instrument variable IDs; factor columns hold numeric codes.
#' @param value_labels A `qt_vlabs` object (see `qt_read_value_labels()`), or
#'   `NULL`. Required to label factor codes; without it factor tables show
#'   observed codes only.
#' @param missing_codes Codes recorded in the data for responses missing for a
#'   stated reason. `NULL` (default) reads them from the project with
#'   [qt_read_missing_codes()] (no file means no codes); `FALSE` uses none;
#'   or supply the result of `qt_read_missing_codes()`, or a data frame with
#'   columns `type`, `value` and `label`. Coded values are counted separately,
#'   by type, from substantive responses; they are not flagged as unlabeled and
#'   are excluded from numeric summaries.
#' @param survey_id Character string. Survey ID used to pick each question's
#'   version. Defaults to `qre$meta$id`.
#' @param strict Logical. If `TRUE`, stop when the data and instrument do not
#'   reconcile (questions missing from the data, or data columns not accounted
#'   for). If `FALSE` (default), warn and report the problems in the result.
#' @param restricted Logical. If `FALSE` (default), variables marked
#'   `restricted_access: true` (and the options or parts of one) are left out
#'   of the summary. `TRUE` includes them.
#' @param generate_vars Logical. If `TRUE` (default), the survey's generated
#'   variables (`qre$generated`) are summarized too, as rows with `source`
#'   `"generated"`. Ones not in the data are reported. See [qt_derive()].
#' @param warn_names Logical. If `TRUE`, the warning about variables that do
#'   not reconcile lists every variable name, grouped by problem, instead of
#'   counts only. Default: `getOption("qretools.warn_names", FALSE)`.
#' @param config A `qt_config` object or `NULL`; used only when `qre` is a
#'   `qt_qre` that needs processing.
#'
#' @return An object of class `qt_data_summary`: a data frame with one row per
#'   variable and columns `variable_id`, `parent_id`, `section_id`, `source`,
#'   `storage_type`, `version_id`, `version_status`, `value_label_id`,
#'   `status`, `n`, `n_coded`, `n_na`, `flags`, and the list-column `summary`.
#'   `n` counts substantive responses (not `NA`, not a missing code),
#'   `n_coded` counts values that are missing codes, and `n_na` counts `NA`.
#'
#'   Two attributes record what did not reconcile, whether or not a warning
#'   was shown: `qt_unmatched` (a data frame) and `qt_messages` (the warning
#'   text). Read them with [qt_unmatched()].
#'
#' @details
#' Each element of `summary` is a list with up to three parts: `values` (a
#' data frame of `value`, `label`, `n` for factor and multiple-response
#' variables), `stats` (named numeric `min`, `max`, `mean`, `sd` for numeric
#' variables), and `missing` (a data frame of `type`, `value`, `label`, `n` for
#' the missing codes present in the data, one row per type). Parts that do not
#' apply are `NULL`.
#'
#' `status` is one of:
#' \describe{
#'   \item{ok}{in the instrument and the data; summarized (character
#'     variables are recorded as character and not documented)}
#'   \item{container}{parent of a `multiple_response` question; its options
#'     are the child rows}
#'   \item{missing_from_data}{in the instrument but not in the data}
#'   \item{needs_compilation}{`composite` variables and their children,
#'     control parameters, and data columns not in the instrument}
#' }
#'
#' `version_status` is `"unversioned"`, `"matched"` (a version lists
#' `survey_id` in `surveys_used`), or `"fallback_last"` (no version matched, so
#' the last version was used; check the question bank).
#'
#' Multiple-response options are the child variables listed in the parent's
#' `creates_variables`; each is summarized as its own column.
#'
#' @seealso [qt_unmatched()], [qt_read_missing_codes()], [qt_process()],
#'   [qt_codebook()]
#'
#' @examples
#' \dontrun{
#' vl  <- qt_read_value_labels()
#' dat <- read.csv("bas-2026.csv")
#'
#' # missing codes come from the project's _missing_codes.yml, if it has one
#' ds <- my_qre |> qt_data_summary(dat, value_labels = vl)
#' ds
#' ds[ds$status != "ok", ]
#' }
#'
#' @export
qt_data_summary <- function(qre, data, value_labels = NULL, missing_codes = NULL,
                            survey_id = NULL, strict = FALSE,
                            generate_vars = TRUE, restricted = FALSE,
                            config = NULL,
                            warn_names = getOption("qretools.warn_names", FALSE)) {
  if (!is.data.frame(data))
    stop("'data' must be a data frame", call. = FALSE)

  # A raw qt_qre is processed first (same call as qt_process(qre), which also
  # writes the survey YAML to its default path).
  if (inherits(qre, "qt_qre")) {
    qre <- qt_process(qre, config = config)
  }
  if (!inherits(qre, "qt_qreconfig"))
    stop("'qre' must be a qt_qre or a processed survey (class 'qt_qreconfig')",
         call. = FALSE)

  survey_id <- survey_id %||% qre$meta$id
  if (is.null(survey_id) || !nzchar(survey_id))
    stop("Cannot determine survey_id; supply 'survey_id'", call. = FALSE)

  mc <- .qt_resolve_missing_codes(missing_codes, config)

  # 1. Lookup of instrument variables (version-resolved) ----------------------
  lookup <- .qt_ds_lookup(qre, survey_id, generated = generate_vars,
                          restricted = restricted)

  # 2. Summarize / reconcile each lookup row ----------------------------------
  recs <- lapply(lookup, .qt_ds_record, data = data,
                 value_labels = value_labels, mc = mc)

  # 3. Data columns not accounted for by the instrument -----------------------
  # Restricted variables left out are not reported as unaccounted columns
  known    <- c(vapply(lookup, function(r) r$variable_id, character(1)),
                attr(lookup, "restricted_ids"))
  controls <- qre$indices$controls %||% character()
  extra    <- setdiff(names(data), known)
  for (nm in extra) {
    is_ctrl <- nm %in% controls
    recs[[length(recs) + 1]] <- .qt_ds_blank(
      variable_id = nm,
      status      = "needs_compilation",
      flags       = if (is_ctrl) "control parameter" else "in data, not in instrument",
      n           = sum(!is.na(data[[nm]])),
      n_na        = sum(is.na(data[[nm]]))
    )
  }

  out <- .qt_ds_assemble(recs)

  # 4. Report problems ---------------------------------------------------------
  unmatched <- .qt_ds_unmatched(out)
  msgs      <- .qt_ds_unmatched_msgs(unmatched, warn_names = isTRUE(warn_names))
  n_fallback <- sum(out$version_status == "fallback_last", na.rm = TRUE)
  if (length(msgs) > 0) {
    if (strict) stop(paste(msgs, collapse = "; "), call. = FALSE)
    warning(paste(msgs, collapse = "; "), call. = FALSE)
  }
  if (n_fallback > 0)
    message(n_fallback, " variable(s) matched no version for '", survey_id,
            "' and used the last version (see version_status)")

  attr(out, "qt_unmatched") <- unmatched
  attr(out, "qt_messages")  <- msgs
  attr(out, "survey_id") <- survey_id
  # Version-resolved definitions, kept for qt_codebook()
  attr(out, "resolved") <- stats::setNames(
    lapply(lookup, function(r) r$resolved),
    vapply(lookup, function(r) r$variable_id, character(1))
  )
  class(out) <- c("qt_data_summary", "data.frame")
  out
}


# Internal: variables that do not reconcile between instrument and data ----
#
# One row per variable; `problem` is "instrument, not in data",
# "generated, not in data", "in data, not in instrument" or
# "control parameter" (a data column that is a control parameter; listed, but
# not warned about).
.qt_ds_unmatched <- function(out) {
  is_gen  <- out$source %in% "generated"
  missing <- out$status %in% "missing_from_data"
  problem <- rep(NA_character_, nrow(out))
  problem[missing & !is_gen] <- "instrument, not in data"
  problem[missing &  is_gen] <- "generated, not in data"
  problem[out$flags %in% "in data, not in instrument"] <- "in data, not in instrument"
  problem[out$flags %in% "control parameter"]          <- "control parameter"
  idx <- which(!is.na(problem))
  data.frame(variable_id = out$variable_id[idx],
             problem     = problem[idx],
             source      = as.character(out$source[idx]),
             stringsAsFactors = FALSE)
}

# Internal: warning text for the unmatched table. Counts only by default
# (generated variables are always named); every name with warn_names = TRUE.
.qt_ds_unmatched_msgs <- function(unmatched, warn_names = FALSE) {
  one <- function(problem, label, always_names = FALSE) {
    ids <- unmatched$variable_id[unmatched$problem == problem]
    if (length(ids) == 0) return(character())
    txt <- sprintf("%d %s", length(ids), label)
    if (warn_names || always_names)
      txt <- paste0(txt, ": ", paste(ids, collapse = ", "))
    txt
  }
  c(one("instrument, not in data", "instrument variable(s) not in data"),
    one("generated, not in data",
        "generated variable(s) not in data (run qt_derive()?)",
        always_names = TRUE),
    one("in data, not in instrument", "data column(s) not in instrument"))
}

#' Variables That Do Not Reconcile Between Instrument and Data
#'
#' Returns the variables that [qt_data_summary()] or [qt_codebook()] found in
#' the instrument but not the data, or in the data but not the instrument,
#' without recomputing them. Use it to get the full lists behind the
#' warnings.
#'
#' @param x The result of [qt_data_summary()] or of [qt_codebook()].
#' @param what `"table"` (default) returns the data frame of variables;
#'   `"messages"` returns the text of the warning(s) that were issued, as a
#'   character vector (empty if there were none).
#'
#' @return For `what = "table"`, a data frame with columns `variable_id`,
#'   `problem` and `source`. `problem` is `"instrument, not in data"`,
#'   `"generated, not in data"`, `"in data, not in instrument"` or
#'   `"control parameter"` (a data column that is a control parameter;
#'   listed, but not warned about). For `what = "messages"`, a character
#'   vector.
#'
#' @examples
#' \dontrun{
#' cb <- qt_codebook(qre, dat, value_labels = vl, output_file = "cb.txt")
#' qt_unmatched(cb)
#' qt_unmatched(cb, "messages")
#'
#' # name every variable in the warnings
#' options(qretools.warn_names = TRUE)
#' }
#'
#' @seealso [qt_data_summary()], [qt_codebook()]
#' @export
qt_unmatched <- function(x, what = c("table", "messages")) {
  what <- match.arg(what)
  attr_name <- if (what == "table") "qt_unmatched" else "qt_messages"
  res <- attr(x, attr_name, exact = TRUE)
  if (is.null(res))
    stop("'x' has no unmatched-variable record; use the result of ",
         "qt_data_summary() or qt_codebook()", call. = FALSE)
  res
}

# Internal: build version-resolved lookup rows from a qt_qreconfig -------------
#
# One row per question variable (first occurrence). Children created by
# `creates_variables` get their own rows. Each row keeps the version-resolved
# definition in `resolved`. Control-bank variables (qre$control_vars) are
# placed where they enter the instrument -- preload variables first, compute
# items' control variables at the compute item -- with source "control". With
# `generated = TRUE`, the survey's generated variables (qre$generated) follow,
# with source "generated". With `restricted = FALSE`, variables marked
# `restricted_access: true` (and the options/parts of one) are left out; their
# IDs are in attr(, "restricted_ids").
.qt_ds_lookup <- function(qre, survey_id, generated = TRUE, restricted = TRUE) {
  rows <- list()
  seen <- character()

  ctrl <- qre$control_vars %||% list()
  add_controls <- function(ids, section_id) {
    for (cid in intersect(as.character(unlist(ids)), names(ctrl))) {
      if (cid %in% seen) next
      seen <<- c(seen, cid)
      rows[[length(rows) + 1]] <<- .qt_ds_bank_row(ctrl[[cid]], cid, survey_id,
                                                   source = "control",
                                                   section_id = section_id)
    }
  }
  for (pi in qre$preload %||% list()) {
    if (identical(pi$item_type, "preload_source")) {
      add_controls(lapply(pi$items %||% list(), function(v) v$variable_id),
                   "preload")
    } else if (identical(pi$item_type, "compute")) {
      add_controls(pi$provides, "preload")
    }
  }

  for (it in qre$items) {
    if (identical(it$item_type, "compute")) {
      add_controls(it$provides, it$section_id %||% NA_character_)
      next
    }
    if (!inherits(it, "qt_qitem")) next
    vid <- it$variable_id
    if (vid %in% seen) next
    seen <- c(seen, vid)

    def      <- it$definition
    versions <- def$versions
    if (is.null(versions) || length(versions) == 0) {
      version_id     <- NA_character_
      version_status <- "unversioned"
      eff            <- NULL
    } else {
      eff <- .qt_effective_version_id(def, survey_id)
      if (is.null(eff)) {
        version_status <- "fallback_last"
        version_id     <- versions[[length(versions)]]$version_id %||% NA_character_
      } else {
        version_status <- "matched"
        version_id     <- eff
      }
    }

    res     <- .qt_resolve_version(def, eff)
    storage <- res$storage_type %||% NA_character_
    vl_id   <- res$value_label_id %||% res$value_labels_name %||% NA_character_
    kids    <- .qt_ds_children(res)
    others  <- Filter(function(p) !is.null(p$id), .qt_other_specify_parts(res, vid))
    own_os  <- Filter(function(p) is.na(p$option_id), others)
    opt_os  <- stats::setNames(
      Filter(function(p) !is.na(p$option_id), others),
      vapply(Filter(function(p) !is.na(p$option_id), others),
             function(p) p$option_id, character(1)))

    rows[[length(rows) + 1]] <- list(
      variable_id    = vid,
      parent_id      = NA_character_,
      section_id     = it$section_id %||% NA_character_,
      source         = it$source %||% NA_character_,
      storage_type   = storage,
      version_id     = version_id,
      version_status = version_status,
      value_label_id = vl_id,
      role           = if (identical(storage, "multiple_response")) "container"
                       else if (identical(storage, "composite")) "composite"
                       else "variable",
      resolved       = res
    )

    # The question's own other_specify (an "Other (specify)" choice): the
    # companion text variable has its own data column, so it is documented as
    # its own variable, right after the question
    for (p in own_os) {
      rows[[length(rows) + 1]] <- .qt_ds_other_row(p, res, it, version_id,
                                                  version_status)
    }

    # Children of multiple_response / composite parents
    for (kid in names(kids)) {
      kd <- kids[[kid]]
      rows[[length(rows) + 1]] <- list(
        variable_id    = kid,
        parent_id      = vid,
        section_id     = it$section_id %||% NA_character_,
        source         = it$source %||% NA_character_,
        storage_type   = if (identical(storage, "multiple_response"))
                           "multiple_response"
                         else (kd$storage_type %||% NA_character_),
        version_id     = version_id,
        version_status = version_status,
        value_label_id = .qt_child_label_id(kd, res) %||% NA_character_,
        role           = if (identical(storage, "composite")) "composite_child"
                         else "option",
        resolved       = kd
      )

      # An option's companion text variable follows the option
      if (!is.null(opt_os[[kid]])) {
        rows[[length(rows) + 1]] <- .qt_ds_other_row(opt_os[[kid]], res, it,
                                                    version_id, version_status)
      }
    }
  }

  if (generated) {
    for (vid in setdiff(names(qre$generated %||% list()), seen)) {
      rows[[length(rows) + 1]] <- .qt_ds_bank_row(qre$generated[[vid]],
                                                  vid, survey_id)
    }
  }

  restricted_ids <- character()
  if (!restricted && length(rows) > 0) {
    is_restr <- vapply(rows, function(r) isTRUE(r$resolved$restricted_access),
                       logical(1))
    parents  <- vapply(rows[is_restr], function(r) r$variable_id, character(1))
    is_restr <- is_restr | vapply(rows, function(r) r$parent_id %in% parents,
                                  logical(1))
    restricted_ids <- vapply(rows[is_restr], function(r) r$variable_id,
                             character(1))
    rows <- rows[!is_restr]
  }
  attr(rows, "restricted_ids") <- restricted_ids
  rows
}

# Internal: lookup row for an other_specify companion text variable
.qt_ds_other_row <- function(p, res, it, version_id, version_status) {
  list(
    variable_id    = p$id,
    parent_id      = NA_character_,
    section_id     = it$section_id %||% NA_character_,
    source         = it$source %||% NA_character_,
    storage_type   = "character",
    version_id     = version_id,
    version_status = version_status,
    value_label_id = NA_character_,
    role           = "variable",
    resolved       = .qt_other_specify_def(p, res)
  )
}

# Internal: lookup row for a bank variable (generated or control) ------------
.qt_ds_bank_row <- function(def, vid, survey_id, source = "generated",
                            section_id = NA_character_) {
  versions <- def$versions
  if (is.null(versions) || length(versions) == 0) {
    version_id <- NA_character_; version_status <- "unversioned"; eff <- NULL
  } else {
    eff <- .qt_effective_version_id(def, survey_id)
    if (is.null(eff)) {
      version_status <- "fallback_last"
      version_id     <- versions[[length(versions)]]$version_id %||% NA_character_
    } else {
      version_status <- "matched"; version_id <- eff
    }
  }
  res <- .qt_resolve_version(def, eff)
  list(
    variable_id    = vid,
    parent_id      = NA_character_,
    section_id     = section_id,
    source         = source,
    storage_type   = res$storage_type %||% NA_character_,
    version_id     = version_id,
    version_status = version_status,
    value_label_id = res$value_label_id %||% res$value_labels_name %||% NA_character_,
    role           = "variable",
    resolved       = res
  )
}

# Internal: child variable definitions from creates_variables (inline or split)
.qt_ds_children <- function(res) {
  cv <- res$creates_variables
  if (is.null(cv) || length(cv) == 0) return(list())

  if (is.list(cv) && !is.null(names(cv))) {          # inline: named mapping
    return(lapply(cv, function(x) if (is.list(x)) x else list()))
  }

  ids   <- as.character(unlist(cv))                   # split: IDs + variable_parts
  parts <- res$variable_parts %||% list()
  stats::setNames(lapply(ids, function(id) {
    p <- parts[[id]]
    if (is.list(p)) p else list()
  }), ids)
}

# Internal: summarize one lookup row against the data --------------------------
.qt_ds_record <- function(r, data, value_labels, mc = NULL) {
  rec <- .qt_ds_blank(
    variable_id = r$variable_id, parent_id = r$parent_id,
    section_id = r$section_id, source = r$source,
    storage_type = r$storage_type, version_id = r$version_id,
    version_status = r$version_status, value_label_id = r$value_label_id
  )

  if (r$role == "container") {
    rec$status <- "container"
    return(rec)
  }
  if (r$role %in% c("composite", "composite_child")) {
    rec$status <- "needs_compilation"
    rec$flags  <- "composite variable"
    if (r$variable_id %in% names(data)) {
      rec$n <- sum(!is.na(data[[r$variable_id]]))
      rec$n_na <- sum(is.na(data[[r$variable_id]]))
    }
    return(rec)
  }

  if (!r$variable_id %in% names(data)) {
    rec$status <- "missing_from_data"
    return(rec)
  }

  x <- data[[r$variable_id]]
  s <- .qt_ds_summarize(x, r$storage_type, r$value_label_id, value_labels, mc)
  rec$status  <- "ok"
  rec$n       <- s$n_valid
  rec$n_coded <- s$n_coded
  rec$n_na    <- sum(is.na(x))
  rec$flags   <- s$flags
  rec$summary <- s$summary
  rec
}

# Internal: type-specific summary ---------------------------------------------
#
# Returns list(summary, flags, n_valid, n_coded). `summary` is a list with
# parts `values`, `stats`, `missing` (each possibly NULL).
.qt_ds_summarize <- function(x, storage, vl_id, value_labels, mc = NULL) {
  flags <- character()
  obs   <- x[!is.na(x)]

  result <- function(values = NULL, stats = NULL, missing = NULL, flags = "",
                     n_valid, n_coded = 0L) {
    list(summary = list(values = values, stats = stats, missing = missing),
         flags = flags, n_valid = as.integer(n_valid),
         n_coded = as.integer(n_coded))
  }

  if (is.na(storage)) {
    return(result(flags = "no storage_type in question definition",
                  n_valid = length(obs)))
  }

  if (storage == "character") {
    return(result(flags = "character variable (not documented)",
                  n_valid = length(obs)))
  }

  # Split off missing codes: counted separately, by type, from substantive
  # responses
  miss   <- NULL
  n_skip <- 0L
  if (!is.null(mc) && nrow(mc) > 0 && length(obs) > 0) {
    obs_chr <- as.character(obs)
    is_code <- obs_chr %in% mc$value
    if (any(is_code)) {
      mc_present <- mc[mc$value %in% unique(obs_chr[is_code]), , drop = FALSE]
      miss <- data.frame(
        type  = mc_present$type,
        value = mc_present$value,
        label = mc_present$label,
        n     = unname(vapply(mc_present$value, function(cd) sum(obs_chr == cd),
                              integer(1))),
        row.names = NULL, stringsAsFactors = FALSE
      )
      n_skip <- sum(is_code)
      obs    <- obs[!is_code]
    }
  }

  if (storage %in% c("integer", "numeric")) {
    num <- if (is.numeric(obs)) obs else suppressWarnings(as.numeric(as.character(obs)))
    if (any(is.na(num)))
      flags <- c(flags, "non-numeric values in numeric variable")
    num <- num[!is.na(num)]
    sm <- if (length(num) == 0) {
      c(min = NA_real_, max = NA_real_, mean = NA_real_, sd = NA_real_)
    } else {
      c(min = min(num), max = max(num), mean = mean(num),
        sd = if (length(num) > 1) stats::sd(num) else NA_real_)
    }
    return(result(stats = sm, missing = miss, flags = paste(flags, collapse = "; "),
                  n_valid = length(obs), n_coded = n_skip))
  }

  if (storage == "factor") {
    codes <- as.character(obs)
    set   <- if (!is.na(vl_id) && !is.null(value_labels))
               value_labels$labels[[vl_id]] else NULL
    if (is.null(set)) {
      flags <- c(flags, if (is.na(vl_id)) "no value label set"
                        else "value label set not found")
      lab_codes <- character(); lab_text <- character()
    } else {
      lab_codes <- as.character(set$values)
      lab_text  <- as.character(unname(set$labels))
    }
    all_codes <- c(lab_codes, setdiff(sort(unique(codes)), lab_codes))
    tab <- data.frame(
      value = all_codes,
      label = c(lab_text, rep(NA_character_, length(all_codes) - length(lab_codes))),
      n     = unname(vapply(all_codes, function(cd) sum(codes == cd), integer(1))),
      row.names = NULL, stringsAsFactors = FALSE
    )
    unlabeled <- setdiff(unique(codes), lab_codes)
    if (!is.null(set) && length(unlabeled) > 0)
      flags <- c(flags, paste0("values without labels: ",
                               paste(sort(unlabeled), collapse = ", ")))
    return(result(values = tab, missing = miss, flags = paste(flags, collapse = "; "),
                  n_valid = length(obs), n_coded = n_skip))
  }

  if (storage == "multiple_response") {
    obs_chr <- as.character(obs)
    vals    <- sort(unique(obs_chr))
    tab <- data.frame(
      value = vals,
      n     = unname(vapply(vals, function(v) sum(obs_chr == v), integer(1))),
      row.names = NULL, stringsAsFactors = FALSE
    )
    return(result(values = tab, missing = miss,
                  n_valid = length(obs), n_coded = n_skip))
  }

  result(flags = paste0("unrecognized storage_type '", storage, "'"),
         n_valid = length(obs), n_coded = n_skip)
}

# Internal: empty record ---------------------------------------------------------
.qt_ds_blank <- function(variable_id, parent_id = NA_character_,
                         section_id = NA_character_, source = NA_character_,
                         storage_type = NA_character_, version_id = NA_character_,
                         version_status = NA_character_,
                         value_label_id = NA_character_,
                         status = NA_character_, flags = "",
                         n = NA_integer_, n_coded = NA_integer_,
                         n_na = NA_integer_) {
  list(variable_id = variable_id, parent_id = parent_id, section_id = section_id,
       source = source, storage_type = storage_type, version_id = version_id,
       version_status = version_status, value_label_id = value_label_id,
       status = status, n = as.integer(n), n_coded = as.integer(n_coded),
       n_na = as.integer(n_na), flags = flags, summary = NULL)
}

# Internal: records -> data frame with summary list-column ----------------------
.qt_ds_assemble <- function(recs) {
  chr <- function(f) vapply(recs, function(r) as.character(r[[f]] %||% NA_character_), character(1))
  int <- function(f) vapply(recs, function(r) as.integer(r[[f]] %||% NA_integer_), integer(1))
  out <- data.frame(
    variable_id    = chr("variable_id"),
    parent_id      = chr("parent_id"),
    section_id     = chr("section_id"),
    source         = chr("source"),
    storage_type   = chr("storage_type"),
    version_id     = chr("version_id"),
    version_status = chr("version_status"),
    value_label_id = chr("value_label_id"),
    status         = chr("status"),
    n              = int("n"),
    n_coded        = int("n_coded"),
    n_na           = int("n_na"),
    flags          = chr("flags"),
    stringsAsFactors = FALSE
  )
  out$flags[is.na(out$flags)] <- ""
  out$summary <- lapply(recs, function(r) r$summary)
  out
}

#' @export
print.qt_data_summary <- function(x, ...) {
  cat("Data summary: ", attr(x, "survey_id") %||% "", "\n", sep = "")
  cat(strrep("=", 50), "\n\n", sep = "")
  st <- table(x$status)
  for (nm in names(st)) cat(sprintf("  %-18s %d\n", nm, st[[nm]]))
  fb <- sum(x$version_status == "fallback_last", na.rm = TRUE)
  if (fb > 0) cat(sprintf("  %-18s %d\n", "version fallback", fb))

  mt <- do.call(rbind, lapply(x$summary, function(s) s[["missing"]]))
  if (!is.null(mt) && nrow(mt) > 0) {
    tot <- stats::aggregate(n ~ type + value + label, data = mt, FUN = sum)
    tot <- tot[order(tot$value), , drop = FALSE]
    cat("\nCoded missing values by type:\n")
    for (i in seq_len(nrow(tot))) {
      cat(sprintf("  %-18s %-6s %8d\n", tot$type[i], tot$value[i], tot$n[i]))
    }
  }

  flagged <- x[x$flags != "" | x$status %in% c("missing_from_data", "needs_compilation"), ,
               drop = FALSE]
  if (nrow(flagged) > 0) {
    cat("\nFlagged variables:\n")
    for (i in seq_len(nrow(flagged))) {
      cat(sprintf("  %-24s %-18s %s\n", flagged$variable_id[i], flagged$status[i],
                  flagged$flags[i]))
    }
  }
  invisible(x)
}
