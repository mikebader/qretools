# Survey Configuration Reading Functions
#
# Functions for reading and processing survey configuration files

#' Read Survey Configuration
#'
#' Read and parse a survey configuration YAML file, resolving all references
#' to questions, parameters, and modules, and returning a complete questionnaire
#' configuration object.
#'
#' @param survey_config_file Character string. Path to survey config YAML file.
#'   Example: "surveys/bas-2025/survey-config.yml"
#' @param config A qt_config object. If NULL (default), calls qt_config() to
#'   get/create configuration.
#'
#' @return S3 object of class \code{qt_qreconfig} containing:
#'   \describe{
#'     \item{meta}{Survey metadata from YAML}
#'     \item{items}{Ordered list of survey items (S3 objects)}
#'     \item{indices}{Lists and maps for quick lookups}
#'     \item{source_map}{Data frame tracking item provenance}
#'     \item{read_meta}{Metadata about the read operation}
#'   }
#'
#' @details
#' This function:
#' \itemize{
#'   \item Loads all necessary banks (questions, candidates, controls, modules)
#'   \item Processes sections and items recursively
#'   \item Expands modules and loops inline
#'   \item Creates typed S3 objects for each item
#'   \item Builds indices for efficient access
#'   \item Tracks provenance of all items
#' }
#'
#' @export
#'
#' @examples
#' \dontrun{
#' # Read survey config
#' qre <- qt_read_survey_config("surveys/bas-2025/survey-config.yml")
#'
#' # Access items
#' qre$items
#'
#' # Get all questions
#' qre$indices$questions
#'
#' # Questions by section
#' qre$indices$section_map
#' }
qt_read_survey_config <- function(survey_config_file, config = NULL) {

  # Step 1: Validate inputs
  if (!file.exists(survey_config_file)) {
    stop("Survey config file not found: ", survey_config_file, call. = FALSE)
  }

  if (is.null(config)) {
    config <- qt_config()
  }

  # Step 2: Load banks. Value labels are loaded once and passed to all bank
  # readers so that factor variable references are validated without
  # re-reading the same files on each call.
  vlabs    <- qt_read_value_labels(config)
  qbank    <- qt_read_question_bank(config, value_labels = vlabs)
  ctrlbank <- qt_read_control_parameters(config, value_labels = vlabs)
  modbank  <- qt_read_module_bank(config)

  # Candidates are optional: a per-survey question bank for questions that are
  # being considered for inclusion but are not yet in the main question bank.
  # The path defaults to a "candidates" subdirectory next to the survey config
  # file, but can be overridden via meta$candidates_path in the YAML.
  survey_yaml_temp <- .read_yaml_safe(survey_config_file, "survey config")
  candidates_rel   <- survey_yaml_temp$meta$candidates_path %||% "candidates"
  candidates_path  <- file.path(dirname(survey_config_file), candidates_rel)
  candidates       <- .qt_read_candidates_safe(candidates_path, config,
                                               value_labels = vlabs)

  # Step 3: Read and validate survey config YAML
  survey_yaml <- .read_yaml_safe(survey_config_file, "survey config")

  .qt_build_qreconfig(survey_yaml,
                       source_file = survey_config_file,
                       config      = config,
                       qbank       = qbank,
                       candidates  = candidates,
                       ctrlbank    = ctrlbank,
                       modbank     = modbank,
                       genbank     = .qt_read_genbank_safe(config, vlabs))
}


#' Build a qt_qreconfig from a Parsed Survey YAML List
#'
#' Shared internal helper used by both `qt_read_survey_config()` (YAML path)
#' and `qt_process.qt_qre()` (builder path). Accepts a plain list that
#' mirrors the parsed YAML structure, validates it, expands all containers,
#' and returns a `qt_qreconfig` object.
#'
#' @param survey_yaml Named list. Must have `$meta` and `$questionnaire$items`.
#' @param source_file Character string or NULL. Original file path (used in
#'   `read_meta`; NULL when processing a `qt_qre` object directly without
#'   writing a file).
#' @param config A `qt_config` object.
#' @param qbank,candidates,ctrlbank,modbank Bank objects.
#' @param genbank A `qt_genbank` or NULL. Generated variables whose
#'   `surveys_used` includes the survey are stored in `$generated`.
#'
#' @return A `qt_qreconfig` object.
#'
#' @keywords internal
#' @noRd
.qt_build_qreconfig <- function(survey_yaml, source_file, config,
                                  qbank, candidates, ctrlbank, modbank,
                                  genbank = NULL) {

  # Validate required top-level fields
  required_fields <- c("meta", "questionnaire")
  missing <- setdiff(required_fields, names(survey_yaml))
  if (length(missing) > 0) {
    stop("Survey config missing required fields: ",
         paste(missing, collapse = ", "), call. = FALSE)
  }

  if (is.null(survey_yaml$questionnaire$items)) {
    stop("Survey config 'questionnaire' must contain an 'items' array",
         call. = FALSE)
  }

  # Validate meta fields
  required_meta <- c("id", "title", "status")
  missing_meta <- setdiff(required_meta, names(survey_yaml$meta))
  if (length(missing_meta) > 0) {
    stop("Survey meta missing required fields: ",
         paste(missing_meta, collapse = ", "), call. = FALSE)
  }

  # Step 4a: Process preload items
  preload_items <- list()
  if (!is.null(survey_yaml$questionnaire$preload)) {
    for (item in survey_yaml$questionnaire$preload) {
      processed <- if (identical(item$item_type, "compute")) {
        .make_compute_item(item, section_id = "preload",
                           container_context = NULL)
      } else {
        item$section_id <- "preload"
        item
      }
      preload_items <- c(preload_items, list(processed))
    }
  }

  # Collect fill names provided by preload computes (always available in flow).
  preload_provides <- character()
  for (pi in preload_items) {
    preload_provides <- c(preload_provides, pi$provides %||% character())
  }
  preload_provides <- unique(preload_provides)

  # Step 4b: Process questionnaire items recursively
  all_items <- .process_items_recursive(
    survey_yaml$questionnaire$items,
    section_id = NULL,
    qbank = qbank,
    candidates = candidates,
    config = config,
    container_context = NULL,
    modbank = modbank
  )

  # Step 5: Build indices and references
  varnames <- character()
  section_map <- list()
  control_params <- character()
  modules_used <- character()
  fills_found <- character()
  fill_positions <- integer()
  inline_compute_provides <- list()  # named: fill name → item_idx
  item_idx <- 0L
  module_map <- list()
  loop_map <- list()
  logic_map <- list()
  split_map <- list()

  for (item in all_items) {
    item_idx <- item_idx + 1L

    if (item$item_type == "question") {
      varnames <- c(varnames, item$variable_id)

      # Add to section map (items without a section are grouped under NA)
      sid <- item$section_id %||% NA_character_
      if (is.null(section_map[[sid]])) {
        section_map[[sid]] <- character()
      }
      section_map[[sid]] <- c(section_map[[sid]], item$variable_id)

      # Extract fills from question text
      fills <- .extract_fills(item$definition$question_text)
      fills_found    <- c(fills_found, fills)
      fill_positions <- c(fill_positions, rep(item_idx, length(fills)))

      # Track module usage
      if (!is.null(item$module_id)) {
        modules_used <- c(modules_used, item$module_id)
        module_map[[item$module_id]] <- c(module_map[[item$module_id]],
                                          item$variable_id)
      }

      # Track loop usage
      if (!is.null(item$loop_id)) {
        loop_key <- paste0(item$loop_id, "_iter", item$loop_iteration)
        loop_map[[loop_key]] <- c(loop_map[[loop_key]], item$variable_id)
      }

      # Track logic usage
      if (!is.null(item$logic_condition)) {
        logic_key <- paste0(item$logic_condition, "_", item$logic_branch)
        logic_map[[logic_key]] <- c(logic_map[[logic_key]], item$variable_id)
      }

      # Track split usage
      if (!is.null(item$split_id)) {
        split_key <- paste0(item$split_id, "_", item$split_path)
        split_map[[split_key]] <- c(split_map[[split_key]], item$variable_id)
      }
    }

    # Extract fills from statement text
    if (item$item_type == "statement") {
      fills <- .extract_fills(item$text)
      fills_found    <- c(fills_found, fills)
      fill_positions <- c(fill_positions, rep(item_idx, length(fills)))
    }

    # Record what inline compute items provide and at which position.
    if (item$item_type == "compute") {
      for (pname in (item$provides %||% character())) {
        if (is.null(inline_compute_provides[[pname]])) {
          inline_compute_provides[[pname]] <- item_idx
        }
      }
    }
  }

  # Classify fills: check ctrlbank, qbank, preload computes, and inline computes.
  # Inline computes must appear before the fill in document order.
  computed_fills <- character()
  for (i in seq_along(fills_found)) {
    fill     <- fills_found[[i]]
    fill_pos <- fill_positions[[i]]

    if (!is.null(ctrlbank$variables[[fill]])) {
      control_params <- c(control_params, fill)
    } else if (!is.null(qbank$variables[[fill]])) {
      # Question bank variable — valid, no action needed
    } else if (fill %in% preload_provides) {
      computed_fills <- c(computed_fills, fill)
    } else if (!is.null(inline_compute_provides[[fill]])) {
      if (inline_compute_provides[[fill]] < fill_pos) {
        computed_fills <- c(computed_fills, fill)
      } else {
        warning("Fill '{{", fill, "}}' is provided by a compute item that ",
                "appears after the question or statement that uses it",
                call. = FALSE)
      }
    } else {
      warning("Fill '{{", fill, "}}' is not defined in the question bank, ",
              "control parameter bank, or any compute item", call. = FALSE)
    }
  }
  control_params <- unique(control_params)
  computed_fills <- unique(computed_fills)

  # Step 6: Build source map
  source_map <- data.frame(
    item_id = character(),
    item_type = character(),
    source = character(),
    source_file = character(),
    section_id = character(),
    stringsAsFactors = FALSE
  )

  for (item in all_items) {
    sf <- if (item$item_type == "question") item$definition$source_file else NA

    source_map <- rbind(source_map, data.frame(
      item_id    = item$id,
      item_type  = item$item_type,
      source     = item$source %||% NA_character_,
      source_file = sf %||% NA_character_,
      section_id = item$section_id %||% NA_character_,
      stringsAsFactors = FALSE
    ))
  }

  # Step 7: Build final structure
  structure(
    list(
      meta    = survey_yaml$meta,
      preload = preload_items,
      items   = all_items,
      generated = .qt_generated_for_survey(genbank, survey_yaml$meta$id),
      control_vars = .qt_control_vars(preload_items, all_items, ctrlbank),
      indices = list(
        questions   = unique(varnames),
        controls    = unique(control_params),
        computed    = computed_fills,
        modules     = unique(modules_used),
        fills       = unique(fills_found),
        items       = seq_along(all_items),
        section_map = section_map,
        module_map  = module_map,
        loop_map    = loop_map,
        logic_map   = logic_map,
        split_map   = split_map
      ),
      source_map = source_map,
      read_meta  = list(
        source_file = source_file,
        read_time   = Sys.time(),
        config_used = config$meta$project_root
      )
    ),
    class = "qt_qreconfig"
  )
}

# Internal: read the generated-variable bank, or NULL if the project has none
.qt_read_genbank_safe <- function(config, value_labels = NULL) {
  path <- .qt_resolve_path("generated_bank", NULL, config)
  if (!dir.exists(path) && !file.exists(paste0(path, ".yml"))) return(NULL)
  qt_read_generated_variables(config, value_labels = value_labels)
}

# Internal: control-bank variables that enter the data ---------------------
#
# Variables listed in preload_source blocks, and the `provides` of compute
# items (preload or inline) that name a control-bank variable. Returns their
# control-bank definitions as a named list. Preload variables missing from the
# control bank get a warning.
.qt_control_vars <- function(preload_items, items, ctrlbank) {
  bank <- ctrlbank$variables %||% list()
  ids  <- character()
  for (it in preload_items) {
    if (identical(it$item_type, "preload_source")) {
      pv <- vapply(it$items %||% list(), function(v) v$variable_id %||% "",
                   character(1))
      pv <- pv[nzchar(pv)]
      absent <- setdiff(pv, names(bank))
      if (length(absent) > 0)
        warning("Preload variable(s) not in the control bank, not documented: ",
                paste(absent, collapse = ", "), call. = FALSE)
      ids <- c(ids, pv)
    } else if (identical(it$item_type, "compute")) {
      ids <- c(ids, as.character(unlist(it$provides)))
    }
  }
  for (it in items) {
    if (identical(it$item_type, "compute"))
      ids <- c(ids, as.character(unlist(it$provides)))
  }
  ids <- unique(intersect(ids, names(bank)))
  bank[ids]
}

# Internal: generated variables used in a survey, as a named list ----------
.qt_generated_for_survey <- function(genbank, survey_id) {
  if (is.null(genbank) || is.null(survey_id)) return(list())
  Filter(function(v) survey_id %in% unlist(v$surveys_used), genbank$variables)
}

# Internal helper functions -----------------------------------------------

# Read candidate question bank, returning an empty qt_qbank if the path does
# not exist. Candidates are optional per-survey YAML files that hold questions
# under consideration but not yet committed to the main question bank.
#
# @param candidates_path Full path to the candidates file (without .yml) or
#   directory. May be NULL (treated as absent).
# @param config A qt_config object.
# @return A qt_qbank object (possibly empty).
#
# @keywords internal
# @noRd
.qt_read_candidates_safe <- function(candidates_path, config, value_labels = NULL) {
  if (is.null(candidates_path)) return(.qt_empty_qbank(candidates_path))

  has_file <- file.exists(paste0(candidates_path, ".yml"))
  has_dir  <- dir.exists(candidates_path)

  if (!has_file && !has_dir) return(.qt_empty_qbank(candidates_path))

  qt_read_question_bank(config = config, path = candidates_path,
                        value_labels = value_labels)
}

# Construct a zero-variable qt_qbank object. Used when candidates are absent.
#
# @param source_path Character string or NULL.
# @return An empty qt_qbank inheriting from qt_bank.
#
# @keywords internal
# @noRd
.qt_empty_qbank <- function(source_path = NULL) {
  structure(
    list(
      variables = list(),
      meta = list(
        source_path      = source_path %||% NA_character_,
        source_type      = "none",
        source_files     = character(),
        file_order       = character(),
        n_variables      = 0L,
        read_time        = Sys.time(),
        indices = list(
          by_variable_id   = character(),
          by_file          = list(),
          by_file_position = character(),
          by_survey        = list()
        )
      )
    ),
    class = c("qt_qbank", "qt_bank")
  )
}

#' Process Items Recursively
#'
#' Main dispatcher that processes survey items, handling both simple items
#' and containers (modules, loops, etc.)
#'
#' @keywords internal
#' @noRd
.process_items_recursive <- function(items, section_id, qbank, candidates, config,
                                     container_context = NULL, modbank) {
  result <- list()

  for (item in items) {
    item_type <- item$item_type

    processed <- switch(item_type,
                        # Simple items - return single item in list
                        "statement" = list(.make_statement_item(item, section_id, container_context)),
                        "question" = list(.make_question_item(item, section_id, qbank, candidates, container_context)),
                        "compute" = list(.make_compute_item(item, section_id, container_context)),

                        # Programmer notes are documentation only — not survey data items
                        "programmer_note" = list(),

                        # Section - set section_id, recurse into items
                        "section" = .process_items_recursive(
                          item$items, item$id, qbank, candidates, config,
                          container_context, modbank
                        ),

                        # Containers - return multiple items
                        "module" = .expand_module(item, section_id, qbank, candidates, config, container_context, modbank),
                        "loop" = .expand_loop(item, section_id, qbank, candidates, config, container_context, modbank),
                        "logic" = .process_logic_item(item, section_id, qbank, candidates, config, container_context, modbank),
                        "split" = .process_split(item, section_id, qbank, candidates, config, container_context, modbank),

                        # Simple containers - just tag items
                        "randomize" = .process_items_recursive(
                          item$items, section_id, qbank, candidates, config,
                          c(container_context, list(randomize_id = item$id)),
                          modbank
                        ),
                        "display_together" = .process_items_recursive(
                          item$items, section_id, qbank, candidates, config,
                          c(container_context, list(display_together_id = item$id)),
                          modbank
                        ),

                        stop("Unknown item_type: ", item_type, call. = FALSE)
    )

    result <- c(result, processed)
  }

  result
}

#' Create Question Item
#'
#' @keywords internal
#' @noRd
.make_question_item <- function(item, section_id, qbank, candidates, container_context) {
  varname <- item$variable_id
  source <- item$source %||% "qbank"

  # Resolve question definition
  q_def <- if (source == "qbank") {
    qbank$variables[[varname]]
  } else if (source == "candbank") {
    candidates$variables[[varname]]
  } else {
    stop("Unknown source: ", source, call. = FALSE)
  }

  # If not found in the specified source, try candidates as fallback
  if (is.null(q_def) && source == "qbank" && !is.null(candidates)) {
    q_def <- candidates$variables[[varname]]
    if (!is.null(q_def)) {
      source <- "candbank"  # Update source to reflect where we found it
    }
  }

  if (is.null(q_def)) {
    stop("Question '", varname, "' not found in ", source, call. = FALSE)
  }

  # Create item
  structure(
    list(
      id = item$variable_id,
      item_type = "question",
      variable_id = varname,
      source = source,
      section_id = section_id,

      # Container membership
      module_id = container_context$module_id,
      loop_id = container_context$loop_id,
      loop_iteration = container_context$loop_iteration,
      randomize_id = container_context$randomize_id,
      split_id = container_context$split_id,
      split_path = container_context$split_path,
      display_together_id = container_context$display_together_id,
      logic_condition = container_context$logic_condition,
      logic_branch = container_context$logic_branch,

      # Item-specific overrides
      hide_question = item$hide_question %||% FALSE,
      if_condition = item$if_condition,
      programmer_note = item$programmer_note,

      # Embedded definition (includes source_file)
      definition = q_def
    ),
    class = c("qt_qitem", "qt_item")
  )
}

#' Create Statement Item
#'
#' @keywords internal
#' @noRd
.make_statement_item <- function(item, section_id, container_context) {
  structure(
    list(
      id = item$id,
      item_type = "statement",
      text = item$text,
      section_id = section_id,

      # Container membership
      module_id = container_context$module_id,
      loop_id = container_context$loop_id,
      loop_iteration = container_context$loop_iteration,
      randomize_id = container_context$randomize_id,
      split_id = container_context$split_id,
      split_path = container_context$split_path,
      display_together_id = container_context$display_together_id,
      logic_condition = container_context$logic_condition,
      logic_branch = container_context$logic_branch,

      # Statement-specific fields
      keep_with_next = item$keep_with_next %||% FALSE,
      if_condition = item$if_condition,
      display_class = item$display_class,
      programmer_note = item$programmer_note,
      note = item$note
    ),
    class = c("qt_stmtitem", "qt_item")
  )
}

#' Create Compute Item
#'
#' @keywords internal
#' @noRd
.make_compute_item <- function(item, section_id, container_context) {
  structure(
    list(
      id = item$id,
      item_type = "compute",
      description = item$description,
      command = item$command,
      section_id = section_id,

      # Container membership
      module_id = container_context$module_id,
      loop_id = container_context$loop_id,
      loop_iteration = container_context$loop_iteration,
      randomize_id = container_context$randomize_id,
      split_id = container_context$split_id,
      split_path = container_context$split_path,
      display_together_id = container_context$display_together_id,
      logic_condition = container_context$logic_condition,
      logic_branch = container_context$logic_branch,

      # Compute-specific
      requires = item$requires,
      provides = item$provides,
      programmer_note = item$programmer_note,
      note = item$note
    ),
    class = c("qt_compitem", "qt_item")
  )
}

#' Expand Module into Items
#'
#' @keywords internal
#' @noRd
.expand_module <- function(item, section_id, qbank, candidates, config,
                           container_context, modbank) {
  module_id <- item$module_id

  # Look up module definition
  if (!module_id %in% names(modbank$modules)) {
    stop("Module '", module_id, "' not found in module bank", call. = FALSE)
  }

  mod_def <- modbank$modules[[module_id]]

  # Update container context
  mod_context <- container_context
  mod_context$module_id <- module_id

  result <- list()

  # Handle intro text - check for override first, then module default
  intro_text <- if (!is.null(item$intro_text)) {
    # Override provided in survey spec
    if (is.na(item$intro_text)) {
      NULL  # NA means suppress intro
    } else {
      item$intro_text
    }
  } else {
    # Use module's default intro_text
    mod_def$intro_text
  }

  if (!is.null(intro_text) && nzchar(intro_text)) {
    # Create intro statement
    intro_id <- paste0(module_id, "_intro")

    intro_item <- structure(
      list(
        id = intro_id,
        item_type = "statement",
        text = intro_text,
        section_id = section_id,
        module_id = module_id,

        # Container membership (inherited from container context)
        loop_id = container_context$loop_id,
        loop_iteration = container_context$loop_iteration,
        randomize_id = container_context$randomize_id,
        split_id = container_context$split_id,
        split_path = container_context$split_path,
        display_together_id = container_context$display_together_id,
        logic_condition = container_context$logic_condition,
        logic_branch = container_context$logic_branch
      ),
      class = c("qt_sitem", "qt_item")
    )

    result <- list(intro_item)
  }

  # Expand questions
  for (q_spec in mod_def$questions) {
    q_item <- list(
      variable_id = q_spec$variable_id,
      source = q_spec$source %||% "qbank"
    )

    # Pass through conditional logic
    if (!is.null(q_spec$if_condition)) {
      q_item$if_condition <- q_spec$if_condition
    }

    q_result <- .make_question_item(q_item, section_id, qbank, candidates,
                                    mod_context)
    result <- c(result, list(q_result))
  }

  result
}

#' Expand Loop
#'
#' Create multiple copies of loop items, substituting {i} with fill values
#'
#' @keywords internal
#' @noRd
.expand_loop <- function(item, section_id, qbank, candidates, config, container_context, modbank) {
  loop_id <- item$id
  id_fills <- item$id_fills
  title_fills <- item$title_fills %||% id_fills

  if (length(id_fills) != length(title_fills)) {
    stop("Loop '", loop_id, "': id_fills and title_fills must have same length", call. = FALSE)
  }

  result <- list()

  # Expand loop for each iteration
  for (i in seq_along(id_fills)) {
    # Update container context with loop info
    loop_context <- container_context
    loop_context$loop_id <- loop_id
    loop_context$loop_iteration <- i
    loop_context$loop_id_fill <- id_fills[i]
    loop_context$loop_title_fill <- title_fills[i]

    # Process items for this iteration
    iteration_items <- .process_items_recursive(
      item$items,
      section_id = section_id,
      qbank = qbank,
      candidates = candidates,
      config = config,
      container_context = loop_context,
      modbank = modbank
    )

    # Substitute {i} in appropriate fields for each item type
    iteration_items <- lapply(iteration_items, function(it) {
      if (it$item_type == "question") {
        it$variable_id <- gsub("\\{i\\}", id_fills[i], it$variable_id)
        it$id <- it$variable_id  # Keep id in sync
        it$definition$title <- gsub("\\{i\\}", title_fills[i], it$definition$title)
      } else if (it$item_type == "statement") {
        it$text <- gsub("\\{i\\}", title_fills[i], it$text)
      } else if (it$item_type == "compute") {
        it$command <- gsub("\\{i\\}", id_fills[i], it$command)
        it$description <- gsub("\\{i\\}", title_fills[i], it$description)
      }
      it
    })

    result <- c(result, iteration_items)
  }

  result
}

#' Process Logic Block
#'
#' Process conditional logic, tagging items with condition and branch
#'
#' @keywords internal
#' @noRd
.process_logic_item <- function(item, section_id, qbank, candidates, config, container_context, modbank) {
  # Process 'then' branch
  then_context <- container_context
  then_context$logic_condition <- item$condition
  then_context$logic_branch <- "then"
  then_items <- .process_items_recursive(
    item$then,
    section_id = section_id,
    qbank = qbank,
    candidates = candidates,
    config = config,
    container_context = then_context,
    modbank = modbank
  )

  # Process 'else' branch if present
  else_items <- if (!is.null(item[["else"]])) {
    else_context <- container_context
    else_context$logic_condition <- item$condition
    else_context$logic_branch <- "else"
    .process_items_recursive(
      item[["else"]],
      section_id = section_id,
      qbank = qbank,
      candidates = candidates,
      config = config,
      container_context = else_context,
      modbank = modbank
    )
  } else {
    list()
  }

  c(then_items, else_items)
}

#' Process Split Block
#'
#' Process split paths, tagging items with split_id and path
#'
#' @keywords internal
#' @noRd
.process_split <- function(item, section_id, qbank, candidates, config, container_context, modbank) {
  split_id <- item$id

  result <- list()

  # Process each path
  for (path in item$paths) {
    path_context <- container_context
    path_context$split_id <- split_id
    path_context$split_path <- path$id

    path_items <- .process_items_recursive(
      path$items,
      section_id = section_id,
      qbank = qbank,
      candidates = candidates,
      config = config,
      container_context = path_context,
      modbank = modbank
    )

    result <- c(result, path_items)
  }

  result
}

#' Extract Fill References
#'
#' Extract all {{...}} patterns from text
#'
#' @keywords internal
#' @noRd
.extract_fills <- function(text) {
  if (is.null(text) || length(text) == 0 || is.na(text)) {
    return(character())
  }

  # Find all {{...}} patterns
  matches <- gregexpr("\\{\\{([^}]+)\\}\\}", text, perl = TRUE)

  if (matches[[1]][1] == -1) {
    return(character())
  }

  fills <- character()
  for (match_pos in matches[[1]]) {
    match_len <- attr(matches[[1]], "match.length")[which(matches[[1]] == match_pos)]
    # Extract content between {{ and }}
    fill <- substr(text, match_pos + 2, match_pos + match_len - 3)
    fills <- c(fills, trimws(fill))
  }

  unique(fills)
}

# S3 Methods --------------------------------------------------------------

#' Print Questionnaire Configuration
#'
#' @param x A qt_qreconfig object
#' @param ... Additional arguments (ignored)
#'
#' @return Invisibly returns the original object
#'
#' @export
print.qt_qreconfig <- function(x, ...) {
  cat("Questionnaire Configuration\n")
  cat(strrep("=", 50), "\n\n", sep = "")

  cat("Survey:   ", x$meta$title, "\n")
  cat("Status:   ", x$meta$status, "\n")
  cat("Preload:  ", length(x$preload), " compute item(s)\n", sep = "")
  cat("Items:    ", length(x$items), "\n")
  cat("Questions:", length(x$indices$questions), "\n\n")

  invisible(x)
}

#' Summarize Questionnaire Configuration
#'
#' @param object A qt_qreconfig object
#' @param ... Additional arguments (ignored)
#'
#' @return Invisibly returns the original object
#'
#' @export
summary.qt_qreconfig <- function(object, ...) {
  cat("Questionnaire Configuration Summary\n")
  cat(strrep("=", 50), "\n\n")

  cat("Survey Information:\n")
  cat("  Title:    ", object$meta$title, "\n")
  cat("  ID:       ", object$meta$id, "\n")
  cat("  Status:   ", object$meta$status, "\n\n")

  cat("Content:\n")
  cat("  Preload items:   ", length(object$preload), "\n")
  cat("  Total items:     ", length(object$items), "\n")
  cat("  Questions:       ", length(object$indices$questions), "\n")
  cat("  Sections:        ", length(object$indices$section_map), "\n")
  cat("  Modules used:    ", length(object$indices$modules), "\n")
  cat("  Controls needed: ", length(object$indices$controls), "\n\n")

  cat("Source:\n")
  cat("  Config file: ", object$read_meta$source_file, "\n")
  cat("  Read at:     ", format(object$read_meta$read_time), "\n\n")

  invisible(object)
}
