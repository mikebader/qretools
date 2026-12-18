# Value-label resolution for the options of multiple_response questions.
# No default label set: option -> question -> error.

make_sa <- function(creates, ...) {
  c(list(
    variable_id   = "hlt_ediag",
    title         = "Ever Diagnosed:",
    response_type = "select_all",
    vargroup      = "hlt",
    question_text = "Ever told by a doctor?",
    surveys_used  = "bas-2025",
    creates_variables = creates
  ), list(...))
}

test_that("an option's own label set wins (value_label_id or legacy alias)", {
  expect_equal(.qt_child_label_id(list(value_label_id = "a"),
                                  list(value_label_id = "p")), "a")
  expect_equal(.qt_child_label_id(list(value_labels_name = "a"),
                                  list(value_label_id = "p")), "a")
})

test_that("an option inherits the question's label set when it has none", {
  expect_equal(.qt_child_label_id(list(option_text = "x"),
                                  list(value_label_id = "p")), "p")
  expect_equal(.qt_child_label_id(list(option_text = "x"),
                                  list(value_labels_name = "p")), "p")
})

test_that("no declaration anywhere resolves to NULL, never a default", {
  expect_null(.qt_child_label_id(list(option_text = "x"), list()))
})

test_that(".qt_child_label_ids() reports NA for unresolved options", {
  var <- list(creates_variables = list(
    a = list(value_labels_name = "yesno01"),
    b = list(option_text = "B")
  ))
  ids <- .qt_child_label_ids(var)
  expect_equal(ids[["a"]], "yesno01")
  expect_true(is.na(ids[["b"]]))
})

test_that("qt_make_qvar() accepts options that each declare a label set", {
  v <- make_sa(list(
    hlt_ediaganx = list(option_text = "Anxiety", value_labels_name = "yesno01"),
    hlt_ediagasm = list(option_text = "Asthma",  value_label_id   = "yesno01")
  ))
  expect_s3_class(qt_make_qvar(v), "qt_qvar")
})

test_that("qt_make_qvar() accepts options that inherit the question's set", {
  v <- make_sa(list(
    hlt_ediaganx = list(option_text = "Anxiety"),
    hlt_ediagasm = list(option_text = "Asthma")
  ), value_label_id = "yesno01")
  expect_s3_class(qt_make_qvar(v), "qt_qvar")
})

test_that("qt_make_qvar() fails loudly and names the unlabeled options", {
  v <- make_sa(list(
    hlt_ediaganx = list(option_text = "Anxiety", value_labels_name = "yesno01"),
    hlt_ediagasm = list(option_text = "Asthma")
  ))
  expect_error(qt_make_qvar(v), "hlt_ediagasm")
  expect_error(qt_make_qvar(v), "without a value_label_id")
})

test_that("the bank validator fails loudly on unlabeled options", {
  v <- make_sa(list(hlt_ediaganx = list(option_text = "Anxiety")),
               storage_type = "multiple_response")
  expect_error(
    .qt_validate_variables(list(hlt_ediag = v), validate_value_labels = FALSE),
    "hlt_ediaganx")
})

test_that("the bank validator checks option label sets exist", {
  v <- make_sa(list(
    hlt_ediaganx = list(option_text = "Anxiety", value_labels_name = "nope")
  ), storage_type = "multiple_response")
  vl <- list(labels = list(yesno01 = list(values = 0:1, labels = c("No", "Yes"))))
  expect_error(
    .qt_validate_variables(list(hlt_ediag = v), value_labels = vl),
    "nope")
})
