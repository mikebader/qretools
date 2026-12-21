# Internal Utility Functions for qretools
#
# These are helper functions used across multiple qretools functions.
# They are not exported and are prefixed with . to indicate internal use.

# Null-coalescing operator: return lhs if not NULL, otherwise rhs
#
# @keywords internal
# @noRd
`%||%` <- function(lhs, rhs) if (!is.null(lhs)) lhs else rhs

#' Parse YAML File with User-Friendly Error Messages
#'
#' Internal helper to read YAML files and provide clear error messages
#' for common YAML syntax issues.
#'
#' @param path Character string. Full path to YAML file.
#' @param file_description Character string. Description for error messages
#'   (e.g., "project-config.yml", "_qretools.yml")
#'
#' @return Parsed YAML as a list, or NULL if file doesn't exist
#'
#' @keywords internal
#' @noRd
.read_yaml_safe <- function(path, file_description = basename(path)) {
  if (!file.exists(path)) {
    return(NULL)
  }

  tryCatch(
    yaml::yaml.load_file(path),
    error = function(e) {
      stop("Error reading ", file_description, ":\n",
           "  File may have invalid YAML syntax.\n",
           "  Common issues: incorrect indentation, missing colons, unmatched quotes\n",
           "  Technical details: ", e$message,
           call. = FALSE)
    }
  )
}

# Resolve path from config or explicit path argument
#
# @param config_path_name Character string naming the path in config$paths
# @param path Character string or NULL - explicit path override
# @param config qt_config object
# @return Character string - resolved full path
.qt_resolve_path <- function(config_path_name, path, config) {
  # If explicit path provided, use it
  if (!is.null(path)) {
    return(path)
  }

  # Otherwise get from config
  if (is.null(config$paths[[config_path_name]])) {
    stop("No ", config_path_name, " path found in configuration", call. = FALSE)
  }

  # Construct full path from project root
  file.path(config$meta$project_root, config$paths[[config_path_name]])
}

# Read YAML file(s) from path (file or directory)
#
# Handles both single file and directory of YAML files.
# Adds source_file and file_position metadata to each item.
#
# @param source_path Character string - path to file (without .yml) or directory
# @param item_type Character string - type name for error messages (e.g., "questions", "value labels")
# @return List with components:
#   - items: Named list of items read from YAML
#   - source_files: Character vector of file paths read
#   - source_type: "file" or "directory"
#   - source_path: Original path provided
.qt_read_yaml_files <- function(source_path, item_type = "items") {
  # Check if it's a file or directory
  is_file <- file.exists(paste0(source_path, ".yml"))
  is_dir <- dir.exists(source_path)

  if (!is_file && !is_dir) {
    stop(item_type, " not found at: ", source_path,
         "\nLooked for: ", source_path, ".yml (file) or ",
         source_path, "/ (directory)", call. = FALSE)
  }

  all_items <- list()
  source_files <- character()

  # Helper to add metadata to items
  .add_metadata <- function(content, file_path) {
    for (i in seq_along(content)) {
      content[[i]]$source_file <- file_path
      content[[i]]$file_position <- i
    }
    content
  }

  if (is_file) {
    # Single file
    file_path <- paste0(source_path, ".yml")
    content <- .read_yaml_safe(file_path, basename(file_path))

    if (!is.null(content) && length(content) > 0) {
      all_items <- .add_metadata(content, file_path)
    }
    source_files <- file_path
    source_type <- "file"

  } else {
    # Directory - read all .yml files in alphabetical order
    yml_files <- list.files(source_path, pattern = "\\.yml$", full.names = TRUE)
    yml_files <- sort(yml_files)

    if (length(yml_files) == 0) {
      stop("No .yml files found in directory: ", source_path, call. = FALSE)
    }

    for (file_path in yml_files) {
      content <- .read_yaml_safe(file_path, basename(file_path))

      if (!is.null(content) && length(content) > 0) {
        content <- .add_metadata(content, file_path)
        all_items <- c(all_items, content)
      }
    }
    source_files <- yml_files
    source_type <- "directory"
  }

  # Validate: Check for empty result
  if (length(all_items) == 0) {
    stop("No ", item_type, " found in: ", source_path, call. = FALSE)
  }

  list(
    items = all_items,
    source_files = source_files,
    source_type = source_type,
    source_path = source_path
  )
}

# Find the version_id corresponding to survey_id in a bank entry's versions list.
# Returns the version_id of the first version whose surveys_used contains
# survey_id, or NULL when no version matches or the entry has no versions.
# NULL maps to .qt_resolve_version()'s "use last" behaviour.
#
# @keywords internal
# @noRd
.qt_effective_version_id <- function(entry, survey_id) {
  versions <- entry$versions
  if (is.null(versions) || length(versions) == 0) return(NULL)
  for (v in versions) {
    if (survey_id %in% (v$surveys_used %||% character()))
      return(v$version_id)
  }
  NULL  # no match → caller should use last version
}


# Resolve a versioned bank entry to a specific version
#
# Traverses the versions list from oldest (first) to newest (last), applying
# field changes cumulatively up to the requested version. Fields named
# version_id and surveys_used in each version entry are version metadata and
# are never merged into the resolved output.
#
# @param entry Named list. A single bank entry (e.g., one variable from the
#   question bank), possibly containing a `versions` element.
# @param version_id Character string or NULL.
#   NULL  -> use the last (most recent) version.
#   "base" -> return only the base entry, ignoring all versions.
#   other  -> apply all versions up to and including the one with that id.
# @return Named list of resolved fields. Internal metadata (versions,
#   source_file, file_position) is excluded from the return value.
#
# @keywords internal
# @noRd
.qt_resolve_version <- function(entry, version_id = NULL) {
  internal_fields    <- c("versions", "source_file", "file_position")
  version_meta_fields <- c("version_id", "surveys_used")

  base     <- entry[setdiff(names(entry), internal_fields)]
  versions <- entry$versions

  if (is.null(versions) || length(versions) == 0 || identical(version_id, "base")) {
    return(base)
  }

  if (is.null(version_id)) {
    target_idx <- length(versions)
  } else {
    ids        <- vapply(versions, function(v) v$version_id %||% "", character(1))
    target_idx <- match(version_id, ids)
    if (is.na(target_idx))
      stop("version_id '", version_id, "' not found in versions list",
           call. = FALSE)
  }

  result <- base
  for (i in seq_len(target_idx)) {
    v              <- versions[[i]]
    changed_fields <- setdiff(names(v), version_meta_fields)
    for (field in changed_fields) {
      result[[field]] <- v[[field]]
    }
    # The bank normalizer converts value_labels_name → value_label_id for base
    # entries, but version entries are stored raw and may use either name.
    # When a version uses the legacy alias without an explicit value_label_id,
    # keep the canonical field in sync so downstream lookups always find it.
    if (!is.null(v$value_labels_name) && is.null(v$value_label_id)) {
      result$value_label_id <- v$value_labels_name
    }
  }
  result
}


# Internal helper: value-label set ID declared by a child variable
#
# Resolution order (no hard-coded default; NULL when nothing is declared):
#   1. the child's own value_label_id / value_labels_name (legacy alias)
#   2. the parent question's value_label_id / value_labels_name
.qt_child_label_id <- function(child, parent = NULL) {
  pick <- function(x) {
    if (is.list(x)) x$value_label_id %||% x$value_labels_name else NULL
  }
  pick(child) %||% pick(parent)
}

# Internal helper: resolved label-set ID for each child a question creates
#
# Named character vector (one element per child, in order); NA where neither
# the child nor its parent declares a label set.
.qt_child_label_ids <- function(var) {
  kids <- .qt_ds_children(var)
  if (length(kids) == 0) return(stats::setNames(character(), character()))
  vapply(kids, function(k) .qt_child_label_id(k, var) %||% NA_character_,
         character(1))
}

# Internal helper: ID of the companion text variable of an other_specify
#
# `other_specify: {id: ...}`. There is no default: NULL when `id` is absent
# (the bank validator reports that as an error).
.qt_other_specify_id <- function(os) {
  id <- if (is.list(os)) os$id else NULL
  if (is.character(id) && length(id) == 1 && !is.na(id) && nzchar(id)) id else NULL
}

# Internal helper: the other_specify declarations of a question
#
# One element per declaration, in document order: first the question's own
# `other_specify` (a question with an "Other (specify)" choice), then those of
# its options (`creates_variables` / `variable_parts`). Each is
# list(owner_id, option_id, id, option, other): `option_id` is NA for the
# question's own; `id` is the companion variable's ID (NULL if not given).
.qt_other_specify_parts <- function(var, var_id = var$variable_id) {
  out <- list()
  add <- function(owner, option_id, option, os) {
    if (isTRUE(os)) os <- list()
    if (!is.list(os)) return(invisible())
    out[[length(out) + 1]] <<- list(owner_id  = owner,
                                    option_id = option_id,
                                    id        = .qt_other_specify_id(os),
                                    option    = option,
                                    other     = os)
  }
  add(var_id, NA_character_, var, var$other_specify)
  kids <- .qt_ds_children(var)
  for (kid in names(kids)) add(var_id, kid, kids[[kid]], kids[[kid]]$other_specify)
  out
}

# Internal helper: documentation definition of a companion text variable
#
# The companion is documented as its own (character) variable. Its title is
# `other_title` as given; otherwise `other_label` (or "Specify") after the
# question's title, since a bare "Please specify" does not say what it
# specifies.
.qt_other_specify_def <- function(part, res) {
  os   <- part$other
  opt  <- part$option
  len  <- os$character_length
  q_title <- res$title
  fallback <- os$other_label %||% "Specify"
  title <- os$other_title %||%
    if (!is.null(q_title) && nzchar(q_title)) paste0(q_title, ": ", fallback)
    else fallback
  len_txt <- if (!is.null(len)) sprintf("; maximum length %s characters", len) else ""
  note <- if (is.na(part$option_id)) {
    sprintf("Text specifying the response to %s%s.", part$owner_id, len_txt)
  } else {
    sprintf("Text entered by respondents who select \"%s\" (%s)%s.",
            opt$option_title %||% opt$option_text %||% part$option_id,
            part$option_id, len_txt)
  }
  list(
    title            = title,
    storage_type     = "character",
    question_text    = os$other_label %||% (if (is.na(part$option_id)) NULL else opt$option_text),
    character_length = len,
    surveys_used     = res$surveys_used,
    vargroup         = res$vargroup,
    universe         = res$universe,
    restricted_access = isTRUE(res$restricted_access) ||
                        (!is.na(part$option_id) && isTRUE(opt$restricted_access)),
    other_specify_of = if (is.na(part$option_id)) part$owner_id else part$option_id,
    note             = note
  )
}

# Internal helper: is this (raw or constructed) variable a multiple_response?
.qt_is_multiple_response <- function(var) {
  type_val <- var$storage_type %||% var$variable_type
  if (is.null(type_val) && !is.null(var$response_type)) {
    type_val <- tryCatch(.qt_response_to_storage(var$response_type),
                         error = function(e) NULL)
  }
  identical(type_val, "multiple_response")
}

# Internal helper: Validate question/variable structure
#
# Performs comprehensive validation of variables read from YAML.
# Checks required fields, types, conditional requirements, and cross-references.
#
# @param variables Named list of variables (from YAML)
# @param value_labels qt_vlabs object or NULL - for validating label references
# @param validate_value_labels Logical - whether to check value label references exist
# @param bank_type Character string - type of bank being validated; one of
#   "questions", "generated variables", "control parameters"
# @return Invisible TRUE on success, stops with error on validation failure
.qt_validate_variables <- function(variables, value_labels = NULL, validate_value_labels = TRUE,
                                   bank_type = "questions") {
  errors <- character()

  # 1. Check required fields (common to all bank types)
  required_fields <- c("variable_id", "title", "surveys_used")

  # Determine the required text field by bank type
  requires_question_text <- bank_type == "questions"

  for (variable_id in names(variables)) {
    var <- variables[[variable_id]]
    missing <- setdiff(required_fields, names(var))

    # Check for required text field
    if (requires_question_text) {
      if (is.null(var$question_text)) {
        missing <- c(missing, "question_text")
      }
    } else {
      # Generated variables and control parameters use 'description'
      # (but also accept 'question_text' for backward compatibility)
      if (is.null(var$description) && is.null(var$question_text)) {
        missing <- c(missing, "description")
      }
    }

    if (length(missing) > 0) {
      errors <- c(errors,
                  sprintf("Variable '%s': Missing required fields: %s",
                          variable_id, paste(missing, collapse = ", ")))
    }
  }

  # 2. Check valid types (storage_type, variable_type, or response_type)
  valid_types <- c("integer", "numeric", "factor", "character", "composite",
                   "multiple_response", "logical", "boolean")

  for (variable_id in names(variables)) {
    var <- variables[[variable_id]]
    # Resolve effective storage type: storage_type is canonical; variable_type
    # is the alias used in control/generated banks; response_type is the legacy
    # alias used in question banks and is mapped to storage_type values.
    type_val <- var$storage_type %||% var$variable_type
    if (is.null(type_val) && !is.null(var$response_type)) {
      type_val <- tryCatch(
        .qt_response_to_storage(var$response_type),
        error = function(e) var$response_type  # keep raw value so invalid-type check fires
      )
    }
    if (!is.null(type_val) && !type_val %in% valid_types) {
      errors <- c(errors,
                  sprintf("Variable '%s': Invalid type '%s'. Must be one of: %s",
                          variable_id, type_val, paste(valid_types, collapse = ", ")))
    }
  }

  # 3. Conditional requirements
  for (variable_id in names(variables)) {
    var <- variables[[variable_id]]

    # Factor must have value_label_id OR value_labels_name (legacy)
    type_val <- var$storage_type %||% var$variable_type
    if (is.null(type_val) && !is.null(var$response_type)) {
      type_val <- tryCatch(.qt_response_to_storage(var$response_type), error = function(e) NULL)
    }
    has_value_labels <- !is.null(var$value_label_id) || !is.null(var$value_labels_name)
    if (!is.null(type_val) && type_val == "factor" && !has_value_labels) {
      errors <- c(errors,
                  sprintf("Variable '%s': type='factor' requires value_label_id",
                          variable_id))
    }

    # Restricted must have reason
    if (isTRUE(var$restricted_access) && is.null(var$restriction_reason)) {
      errors <- c(errors,
                  sprintf("Variable '%s': restricted_access=true requires restriction_reason", variable_id))
    }

    # creates_variables: accept inline (named list) and split (char vector + variable_parts)
    # Inline:  creates_variables is a named mapping  { var_id: {option_title: ..., option_text: ..., ...}, ... }
    # Split:   creates_variables is a char vector of IDs; variable_parts holds definitions
    if (!is.null(var$creates_variables)) {
      cv <- var$creates_variables
      if (is.list(cv) && !is.null(names(cv)) && length(cv) > 0) {
        # Inline format: definitions are embedded; variable_parts not required
      } else {
        # Split format: variable_parts must be present and cover all IDs
        if (is.null(var$variable_parts)) {
          errors <- c(errors,
                      sprintf("Variable '%s': creates_variables specified but variable_parts missing",
                              variable_id))
        } else {
          created <- unlist(cv)
          defined <- names(var$variable_parts)
          missing_parts <- setdiff(created, defined)
          if (length(missing_parts) > 0) {
            errors <- c(errors,
                        sprintf(
                          "Variable '%s': Variables in creates_variables not defined in variable_parts: %s",
                          variable_id, paste(missing_parts, collapse = ", ")))
          }
        }
      }

      # Multiple-response options need an explicit label set: their own, or
      # the question-level value_label_id. There is no default.
      if (.qt_is_multiple_response(var)) {
        ids <- .qt_child_label_ids(var)
        no_label <- names(ids)[is.na(ids)]
        if (length(no_label) > 0) {
          errors <- c(errors,
                      sprintf(
                        "Variable '%s': option variable(s) without a value_label_id (set one on each option or on the question): %s",
                        variable_id, paste(no_label, collapse = ", ")))
        }
      }
    }
  }

  # 4. Check for duplicate variable_ids (should already be caught, but double-check)
  if (any(duplicated(names(variables)))) {
    dups <- names(variables)[duplicated(names(variables))]
    errors <- c(errors,
                sprintf("Duplicate variable names found: %s", paste(unique(dups), collapse = ", ")))
  }

  # 4b. other_specify companion variables: every declaration needs an `id`,
  # which must be unique and not another variable
  comp_ids <- character()
  comp_by  <- character()
  for (variable_id in names(variables)) {
    for (p in .qt_other_specify_parts(variables[[variable_id]], variable_id)) {
      where <- if (is.na(p$option_id)) variable_id
               else sprintf("%s (option '%s')", variable_id, p$option_id)
      if (is.null(p$id)) {
        errors <- c(errors,
                    sprintf("Variable %s: other_specify requires an 'id' (the companion text variable)",
                            where))
      } else {
        comp_ids <- c(comp_ids, p$id)
        comp_by  <- c(comp_by, where)
      }
    }
  }
  if (length(comp_ids) > 0) {
    all_ids <- c(names(variables),
                 unlist(lapply(variables, function(v) names(.qt_ds_children(v)))))
    clash <- unique(comp_ids[duplicated(comp_ids) | comp_ids %in% all_ids])
    for (cid in clash) {
      errors <- c(errors,
                  sprintf("other_specify id '%s' (%s) is not unique or is already a variable",
                          cid, comp_by[match(cid, comp_ids)]))
    }
  }

  # 5. Version consistency (if versions present)
  for (variable_id in names(variables)) {
    var <- variables[[variable_id]]

    if (!is.null(var$versions)) {
      version_years <- unlist(lapply(var$versions, function(v) v$years))

      # Check for overlapping years
      if (any(duplicated(version_years))) {
        errors <- c(errors,
                    sprintf("Variable '%s': Overlapping years in versions", variable_id))
      }

      # Check version years are subset of years_used
      if (!all(version_years %in% var$years_used)) {
        errors <- c(errors,
                    sprintf("Variable '%s': Version years must be subset of years_used", variable_id))
      }

      # Check all years_used are covered by versions
      if (!all(var$years_used %in% version_years)) {
        errors <- c(errors,
                    sprintf("Variable '%s': Not all years_used are covered by versions", variable_id))
      }
    }
  }

  # 6. Value labels exist (if provided)
  if (validate_value_labels && !is.null(value_labels)) {
    missing_labels <- character()

    for (variable_id in names(variables)) {
      var <- variables[[variable_id]]

      # Accept value_label_id or value_labels_name (legacy alias)
      label_name <- var$value_label_id %||% var$value_labels_name
      if (!is.null(label_name)) {
        if (!label_name %in% names(value_labels$labels)) {
          missing_labels <- c(missing_labels,
                              sprintf("  Variable '%s' references '%s'", variable_id, label_name))
        }
      }

      # Option variables of a multiple_response question
      if (.qt_is_multiple_response(var)) {
        ids <- .qt_child_label_ids(var)
        ids <- ids[!is.na(ids) & !ids %in% names(value_labels$labels)]
        for (kid in names(ids)) {
          missing_labels <- c(missing_labels,
                              sprintf("  Option '%s' (of '%s') references '%s'",
                                      kid, variable_id, ids[[kid]]))
        }
      }
    }

    if (length(missing_labels) > 0) {
      errors <- c(errors,
                  "Value label sets not found:",
                  missing_labels)
    }
  }

  # If any errors, stop with combined message
  if (length(errors) > 0) {
    stop("Validation errors:\n", paste(errors, collapse = "\n"), call. = FALSE)
  }

  invisible(TRUE)
}

# Internal helper: Build variable structure with indices
#
# Takes validated variables and builds the final structured object with metadata and indices.
# Creates indices for different sorting/access patterns.
#
# @param variables Named list of variables
# @param source_files Character vector of file paths read
# @param source_path Character string - original path
# @param source_type Character string - "file" or "directory"
# @param class_name Character vector - class names to assign
# @return Structured list with variables and metadata
.qt_build_variable_structure <- function(variables, source_files, source_path, source_type, class_name = "qt_variables") {
  # Build file order (basenames only)
  file_order <- basename(source_files)
  if (source_type == "directory") {
    file_order <- unique(file_order)  # Remove duplicates, keep order
  }

  # Build indices
  variable_ids <- names(variables)

  # by_variable_id: alphabetical
  by_variable_id <- sort(variable_ids)

  # by_file: group by source file
  by_file <- list()
  for (variable_id in variable_ids) {
    file <- basename(variables[[variable_id]]$source_file)
    if (is.null(by_file[[file]])) {
      by_file[[file]] <- character()
    }
    by_file[[file]] <- c(by_file[[file]], variable_id)
  }

  # by_file_position: sort by file order, then by position within file
  by_file_position <- character()
  for (file in file_order) {
    if (!is.null(by_file[[file]])) {
      # Sort by file_position within this file
      vars_in_file <- by_file[[file]]
      positions <- sapply(vars_in_file, function(v) variables[[v]]$file_position)
      vars_in_file <- vars_in_file[order(positions)]
      by_file_position <- c(by_file_position, vars_in_file)
    }
  }

  # by_survey: group variable IDs by survey wave
  by_survey <- list()
  for (var_id in variable_ids) {
    surveys <- variables[[var_id]]$surveys_used
    if (!is.null(surveys)) {
      for (s in surveys) {
        if (is.null(by_survey[[s]])) by_survey[[s]] <- character(0)
        by_survey[[s]] <- c(by_survey[[s]], var_id)
      }
    }
  }

  # Build final structure
  structure(
    list(
      variables = variables,
      meta = list(
        source_path = source_path,
        source_type = source_type,
        source_files = source_files,
        file_order = file_order,
        n_variables = length(variables),
        read_time = Sys.time(),
        indices = list(
          by_variable_id = by_variable_id,
          by_file = by_file,
          by_file_position = by_file_position,
          by_survey = by_survey
        )
      )
    ),
    class = class_name
  )
}
