# other_specify companion variables are documented as their own variables.

race_q <- list(
  variable_id = "dem_race",
  title       = "Race",
  storage_type = "multiple_response",
  value_label_id = "yesno01",
  vargroup    = "dem",
  surveys_used = "bas-2025",
  creates_variables = list(
    dem_race_wh = list(option_text = "White", option_title = "Race selected -- White"),
    dem_race_ot = list(
      option_text  = "Some other race (please specify)",
      option_title = "Race selected -- other",
      other_specify = list(id = "dem_race_os",
                           other_title = "Race selected -- other (specify)",
                           character_length = 50)
    )
  )
)

gender_q <- list(
  variable_id = "dem_gender",
  title       = "Gender",
  storage_type = "factor",
  value_labels_name = "gender",
  vargroup    = "dem",
  surveys_used = "bas-2025",
  other_specify = list(id = "dem_gender_os", other_label = "Please specify",
                       character_length = 200)
)

qitem <- function(def, id = def$variable_id) {
  structure(list(item_type = "question", variable_id = id, definition = def,
                 section_id = "s1", source = "bank"), class = "qt_qitem")
}
qre_of <- function(...) {
  list(items = lapply(list(...), qitem), preload = list(), control_vars = list(),
       generated = list())
}

test_that("the companion ID is the declared id; there is no default", {
  expect_equal(.qt_other_specify_id(list(id = "dem_race_os")), "dem_race_os")
  expect_null(.qt_other_specify_id(list(other_label = "Please specify")))
  expect_null(.qt_other_specify_id(list()))
})

test_that(".qt_other_specify_parts() finds the question's and options' declarations", {
  p <- .qt_other_specify_parts(race_q)
  expect_length(p, 1)
  expect_equal(p[[1]]$option_id, "dem_race_ot")
  expect_equal(p[[1]]$id, "dem_race_os")

  g <- .qt_other_specify_parts(gender_q)
  expect_length(g, 1)
  expect_true(is.na(g[[1]]$option_id))
  expect_equal(g[[1]]$id, "dem_gender_os")
})

test_that("the companion definition is a character variable", {
  p   <- .qt_other_specify_parts(race_q)[[1]]
  def <- .qt_other_specify_def(p, race_q)
  expect_equal(def$storage_type, "character")
  expect_equal(def$title, "Race selected -- other (specify)")
  expect_equal(def$character_length, 50)
  expect_match(def$note, "maximum length 50")
  expect_match(def$note, "dem_race_ot")
})

test_that("without other_title the title follows the question's title", {
  p   <- .qt_other_specify_parts(gender_q)[[1]]
  def <- .qt_other_specify_def(p, gender_q)
  expect_equal(def$title, "Gender: Please specify")
  expect_match(def$note, "dem_gender")
  p$other$other_label <- NULL
  expect_equal(.qt_other_specify_def(p, gender_q)$title, "Gender: Specify")
})

test_that("an option's companion follows the option, as its own variable", {
  rows <- .qt_ds_lookup(qre_of(race_q), "bas-2025", generated = FALSE)
  ids  <- vapply(rows, function(r) r$variable_id, "")
  expect_equal(ids, c("dem_race", "dem_race_wh", "dem_race_ot", "dem_race_os"))
  os <- rows[[4]]
  expect_true(is.na(os$parent_id))
  expect_equal(os$storage_type, "character")
  expect_equal(os$role, "variable")
})

test_that("a question's own companion follows the question", {
  rows <- .qt_ds_lookup(qre_of(gender_q), "bas-2025", generated = FALSE)
  ids  <- vapply(rows, function(r) r$variable_id, "")
  expect_equal(ids, c("dem_gender", "dem_gender_os"))
  expect_equal(rows[[2]]$storage_type, "character")
  expect_true(is.na(rows[[2]]$parent_id))
})

test_that("a declaration without an id is not documented", {
  q <- gender_q
  q$other_specify$id <- NULL
  rows <- .qt_ds_lookup(qre_of(q), "bas-2025", generated = FALSE)
  expect_equal(vapply(rows, function(r) r$variable_id, ""), "dem_gender")
})

test_that("a restricted question's companion is left out when restricted = FALSE", {
  q <- race_q
  q$restricted_access <- TRUE
  rows <- .qt_ds_lookup(qre_of(q), "bas-2025", generated = FALSE, restricted = FALSE)
  expect_length(rows, 0)
  expect_true("dem_race_os" %in% attr(rows, "restricted_ids"))
})

test_that("the bank validator rejects a companion ID that is already a variable", {
  clash <- race_q
  clash$creates_variables$dem_race_ot$other_specify$id <- "dem_race_wh"
  expect_error(
    .qt_validate_variables(list(dem_race = clash), validate_value_labels = FALSE),
    "not unique or is already a variable")
})

test_that("the bank validator rejects other_specify without an id", {
  q <- gender_q
  q$other_specify$id <- NULL
  expect_error(
    .qt_validate_variables(list(dem_gender = q), validate_value_labels = FALSE),
    "other_specify requires an 'id'")
})

test_that("the bank validator rejects two companions with the same id", {
  a <- gender_q
  b <- gender_q; b$variable_id <- "dem_sexlty"
  expect_error(
    .qt_validate_variables(list(dem_gender = a, dem_sexlty = b),
                           validate_value_labels = FALSE),
    "not unique")
})
