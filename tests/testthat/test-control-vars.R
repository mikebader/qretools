# Tests for documenting control variables and leaving out restricted ones

qitem <- function(id, ...) {
  structure(list(variable_id = id, item_type = "question", section_id = "s1",
                 definition = list(storage_type = "integer", ...)),
            class = "qt_qitem")
}

ctrl_def <- function(id, ...) {
  list(variable_id = id, storage_type = "integer", vargroup = "svy",
       description = paste("Control", id), ...)
}

make_qre <- function(items, control_vars, preload = NULL) {
  preload <- preload %||% list(list(
    item_type = "preload_source", source = "Sample file",
    items = list(list(item_type = "preload_var", variable_id = "svy_cty"))))
  structure(list(meta = list(id = "s1"), preload = preload, items = items,
                 control_vars = control_vars),
            class = "qt_qreconfig")
}

ids_of <- function(rows) vapply(rows, function(r) r$variable_id, character(1))

test_that("control variables are placed where they enter the instrument", {
  qre <- make_qre(
    items = list(qitem("q1"),
                 list(item_type = "compute", id = "c1", section_id = "s1",
                      provides = "svy_mid"),
                 qitem("q2")),
    control_vars = list(svy_cty = ctrl_def("svy_cty"),
                        svy_mid = ctrl_def("svy_mid")))
  rows <- .qt_ds_lookup(qre, "s1", generated = FALSE)
  expect_equal(ids_of(rows), c("svy_cty", "q1", "svy_mid", "q2"))
  expect_equal(rows[[1]]$source, "control")
  expect_equal(rows[[1]]$section_id, "preload")
  expect_equal(rows[[3]]$section_id, "s1")
})

test_that("restricted variables are left out unless restricted = TRUE", {
  qre <- make_qre(
    items = list(qitem("q1", restricted_access = TRUE,
                       restriction_reason = "Disclosure")),
    control_vars = list(svy_cty = ctrl_def("svy_cty", restricted_access = TRUE,
                                           restriction_reason = "Access code")))
  rows <- .qt_ds_lookup(qre, "s1", generated = FALSE, restricted = FALSE)
  expect_length(rows, 0)
  expect_setequal(attr(rows, "restricted_ids"), c("svy_cty", "q1"))

  rows <- .qt_ds_lookup(qre, "s1", generated = FALSE, restricted = TRUE)
  expect_equal(ids_of(rows), c("svy_cty", "q1"))
})

test_that("options of a restricted question are left out too", {
  q <- qitem("mr", restricted_access = TRUE, restriction_reason = "x",
             creates_variables = list(mr_a = list(), mr_b = list()))
  q$definition$storage_type <- "multiple_response"
  rows <- .qt_ds_lookup(make_qre(list(q), list()), "s1", restricted = FALSE)
  expect_length(rows, 0)
  expect_setequal(attr(rows, "restricted_ids"), c("mr", "mr_a", "mr_b"))
})

test_that("control variables are taken from preload blocks and computes", {
  bank <- list(variables = list(svy_cty = ctrl_def("svy_cty"),
                                svy_mid = ctrl_def("svy_mid"),
                                unused  = ctrl_def("unused")))
  preload <- list(list(item_type = "preload_source", source = "Sample",
                       items = list(list(variable_id = "svy_cty"),
                                    list(variable_id = "not_in_bank"))))
  items <- list(list(item_type = "compute", provides = c("svy_mid", "fill_x")))
  expect_warning(cv <- .qt_control_vars(preload, items, bank), "not_in_bank")
  expect_equal(names(cv), c("svy_cty", "svy_mid"))
})

test_that("data summary leaves out restricted variables without error", {
  qre <- make_qre(
    items = list(qitem("q1"),
                 qitem("q2", restricted_access = TRUE, restriction_reason = "x")),
    control_vars = list(svy_cty = ctrl_def("svy_cty")))
  dat <- data.frame(svy_cty = 1:2, q1 = 1:2, q2 = 1:2)
  ds  <- qt_data_summary(qre, dat, value_labels = NULL, missing_codes = FALSE,
                         generate_vars = FALSE)
  expect_setequal(names(attr(ds, "resolved")), c("svy_cty", "q1"))
  expect_false("q2" %in% ds$variable_id)
})

test_that("data summary includes restricted variables when requested", {
  qre <- make_qre(
    items = list(qitem("q1"),
                 qitem("q2", restricted_access = TRUE, restriction_reason = "x")),
    control_vars = list(svy_cty = ctrl_def("svy_cty")))
  dat <- data.frame(svy_cty = 1:2, q1 = 1:2, q2 = 1:2)
  ds  <- qt_data_summary(qre, dat, value_labels = NULL, missing_codes = FALSE,
                         generate_vars = FALSE, restricted = TRUE)
  expect_setequal(names(attr(ds, "resolved")), c("svy_cty", "q1", "q2"))
  expect_true("q2" %in% ds$variable_id)

  entries <- .qt_codebook_entries(ds)
  q2 <- Filter(function(e) e$variable_id == "q2", entries)[[1]]
  expect_true(q2$restricted)
  expect_match(paste(.qt_entry_html(q2), collapse = "\n"), "qt-restricted",
               fixed = TRUE)
})

test_that("qt_apply_codings() drops restricted columns unless requested", {
  qre <- make_qre(
    items = list(qitem("q1"),
                 qitem("q2", restricted_access = TRUE, restriction_reason = "x")),
    control_vars = list())
  dat <- data.frame(q1 = 1:2, q2 = 1:2)
  vl  <- list(labels = list())

  expect_message(
    out <- qt_apply_codings(qre, dat, value_labels = vl, missing_codes = FALSE),
    "Dropped 1 restricted variable\\(s\\): q2")
  expect_false("q2" %in% names(out))

  out <- qt_apply_codings(qre, dat, value_labels = vl, missing_codes = FALSE,
                          restricted = TRUE)
  expect_true("q2" %in% names(out))
})
