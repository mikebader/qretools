# Tests for qt_derive() and its helpers

gv <- function(id, fun = NULL, from = NULL, st = "integer", surveys = "s1",
               vl = NULL) {
  v <- list(variable_id = id, storage_type = st, surveys_used = surveys,
            derived_from = from, derivation_fun = fun, value_label_id = vl)
  v[!vapply(v, is.null, logical(1))]
}

make_qre <- function(...) {
  vars <- list(...)
  names(vars) <- vapply(vars, function(v) v$variable_id, character(1))
  structure(list(meta = list(id = "s1"), generated = vars),
            class = "qt_qreconfig")
}

make_project <- function(code) {
  root <- tempfile("qtderive")
  dir.create(root)
  writeLines(code, file.path(root, "derivations.R"))
  list(paths = list(derivations = "derivations.R"),
       meta  = list(project_root = root))
}

mc  <- data.frame(type = "cannot_construct", value = "-6",
                  label = "Missing: Could not construct",
                  stringsAsFactors = FALSE)
vl  <- list(labels = list(yn = list(values = c(1, 2), labels = c("Yes", "No"))))

test_that("a single-output function adds the column", {
  cfg  <- make_project("dbl <- function(data) data$a * 2L")
  qre <- make_qre(gv("a2", "dbl", "a"))
  out  <- qt_derive(qre, data.frame(a = 1:3), missing_codes = mc,
                    value_labels = FALSE, config = cfg)
  expect_equal(out$a2, c(2L, 4L, 6L))
  expect_equal(nrow(attr(out, "qt_derive_report")), 0)
})

test_that("a shared function returns a data frame of several variables", {
  cfg  <- make_project(
    "both <- function(data) data.frame(p = data$a + 1L, q = data$a - 1L)")
  qre <- make_qre(gv("p", "both", "a"), gv("q", "both", "a"))
  out  <- qt_derive(qre, data.frame(a = 1:2), missing_codes = FALSE,
                    value_labels = FALSE, config = cfg)
  expect_equal(out$p, 2:3)
  expect_equal(out$q, 0:1)
})

test_that("variables are derived in dependency order", {
  cfg  <- make_project(c("f1 <- function(data) data$b + 1L",
                         "f2 <- function(data) data$a + 1L"))
  qre <- make_qre(gv("c", "f1", "b"), gv("b", "f2", "a"))
  out  <- qt_derive(qre, data.frame(a = 1L), missing_codes = FALSE,
                    value_labels = FALSE, config = cfg)
  expect_equal(out$c, 3L)
})

test_that("circular derived_from is an error", {
  units <- .qt_derive_units(list(x = gv("x", "fx", "y"), y = gv("y", "fy", "x")))
  expect_error(.qt_derive_order(units), "Circular")
})

test_that("existing columns error unless overwrite = TRUE", {
  cfg  <- make_project("dbl <- function(data) data$a * 2L")
  qre <- make_qre(gv("a2", "dbl", "a"))
  dat  <- data.frame(a = 1:2, a2 = 0L)
  expect_error(qt_derive(qre, dat, missing_codes = FALSE,
                         value_labels = FALSE, config = cfg), "overwrite")
  out <- qt_derive(qre, dat, overwrite = TRUE, missing_codes = FALSE,
                   value_labels = FALSE, config = cfg)
  expect_equal(out$a2, c(2L, 4L))
})

test_that("missing source variables are an error", {
  cfg  <- make_project("dbl <- function(data) data$a * 2L")
  qre <- make_qre(gv("a2", "dbl", "a"))
  expect_error(qt_derive(qre, data.frame(z = 1), missing_codes = FALSE,
                         value_labels = FALSE, config = cfg),
               "not in data: a")
})

test_that("variables from other surveys or without a function are skipped", {
  cfg  <- make_project("dbl <- function(data) data$a * 2L")
  qre <- make_qre(gv("a2", "dbl", "a", surveys = "s0"), gv("manual"))
  msgs <- character()
  out <- withCallingHandlers(
    qt_derive(qre, data.frame(a = 1), missing_codes = FALSE,
              value_labels = FALSE, config = cfg),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    })
  expect_match(msgs, "no derivation_fun", all = FALSE)
  expect_false("a2" %in% names(out))
})

test_that("wrong return shapes are errors", {
  u <- list(fun = "f", outputs = c("p", "q"))
  expect_error(.qt_derive_shape(1:2, u, 2), "data frame")
  expect_error(.qt_derive_shape(data.frame(p = 1:2), u, 2), "Missing: q")
  u1 <- list(fun = "f", outputs = "p")
  expect_error(.qt_derive_shape(1:3, u1, 2), "3 values")
})

test_that("checks report undeclared negatives and unlabeled factor codes", {
  iss <- .qt_derive_check(c(1, -3, -6), gv("x"), NULL, mc)
  expect_equal(iss[[1]]$issue, "negative_not_in_codes")
  expect_equal(iss[[1]]$detail, "-3")

  iss <- .qt_derive_check(c(1, 2, 9, -6), gv("f", st = "factor", vl = "yn"),
                          vl, mc)
  expect_equal(iss[[1]]$issue, "unlabeled_values")
  expect_equal(iss[[1]]$detail, "9")
})

test_that("a missing derivations file is an error", {
  cfg <- list(paths = list(derivations = "nope.R"),
              meta = list(project_root = tempdir()))
  expect_error(.qt_source_derivations(cfg), "not found")
})
