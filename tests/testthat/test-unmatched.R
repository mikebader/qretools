# Variables that do not reconcile between instrument and data.

fake_ds <- data.frame(
  variable_id = c("a", "b", "g1", "g2", "x", "ctl", "ok"),
  source      = c("bank", "bank", "generated", "generated", NA, NA, "bank"),
  status      = c("missing_from_data", "missing_from_data",
                  "missing_from_data", "ok",
                  "needs_compilation", "needs_compilation", "ok"),
  flags       = c("", "", "", "",
                  "in data, not in instrument", "control parameter", ""),
  stringsAsFactors = FALSE
)

test_that(".qt_ds_unmatched() classifies every kind of mismatch", {
  u <- .qt_ds_unmatched(fake_ds)
  expect_equal(u$variable_id, c("a", "b", "g1", "x", "ctl"))
  expect_equal(u$problem,
               c("instrument, not in data", "instrument, not in data",
                 "generated, not in data", "in data, not in instrument",
                 "control parameter"))
})

test_that(".qt_ds_unmatched() is empty when everything reconciles", {
  u <- .qt_ds_unmatched(fake_ds[fake_ds$variable_id == "ok", ])
  expect_equal(nrow(u), 0)
  expect_named(u, c("variable_id", "problem", "source"))
})

test_that("messages give counts by default and always name generated variables", {
  m <- .qt_ds_unmatched_msgs(.qt_ds_unmatched(fake_ds))
  expect_equal(m, c("2 instrument variable(s) not in data",
                    "1 generated variable(s) not in data (run qt_derive()?): g1",
                    "1 data column(s) not in instrument"))
})

test_that("warn_names = TRUE names every variable; control parameters never warn", {
  m <- .qt_ds_unmatched_msgs(.qt_ds_unmatched(fake_ds), warn_names = TRUE)
  expect_equal(m[1], "2 instrument variable(s) not in data: a, b")
  expect_equal(m[3], "1 data column(s) not in instrument: x")
  expect_false(any(grepl("ctl", m)))
})

test_that("qt_unmatched() reads the table and the messages from attributes", {
  x <- "codebook text"
  attr(x, "qt_unmatched") <- .qt_ds_unmatched(fake_ds)
  attr(x, "qt_messages")  <- c("one", "two")
  expect_equal(nrow(qt_unmatched(x)), 5)
  expect_equal(qt_unmatched(x, "messages"), c("one", "two"))
})

test_that("qt_unmatched() fails loudly on an object without the record", {
  expect_error(qt_unmatched("plain"), "no unmatched-variable record")
})
