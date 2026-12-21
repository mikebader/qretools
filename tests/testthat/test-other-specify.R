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
      other_specify = list(id = "dem_race_ot_os",
                           other_title = "Race selected -- other (specify)",
                           character_length = 50)
    )
  )
)

test_that("the companion ID is explicit, or defaults to <option>_text", {
  expect_equal(.qt_other_specify_id("dem_race_ot", list(id = "dem_race_ot_os")),
               "dem_race_ot_os")
  expect_equal(.qt_other_specify_id("dem_race_ot", list()), "dem_race_ot_text")
})

test_that(".qt_other_specify_parts() finds only options with other_specify", {
  p <- .qt_other_specify_parts(race_q)
  expect_length(p, 1)
  expect_equal(p[[1]]$option_id, "dem_race_ot")
  expect_equal(p[[1]]$id, "dem_race_ot_os")
})

test_that("the companion definition is a character variable with its own title", {
  p   <- .qt_other_specify_parts(race_q)[[1]]
  def <- .qt_other_specify_def(p, race_q)
  expect_equal(def$storage_type, "character")
  expect_equal(def$title, "Race selected -- other (specify)")
  expect_equal(def$character_length, 50)
  expect_match(def$note, "maximum length 50")
  expect_match(def$note, "dem_race_ot")
})

test_that("title falls back to other_label, then 'Specify'", {
  p <- list(option_id = "x", option = list(), other = list(other_label = "Please specify"))
  expect_equal(.qt_other_specify_def(p, list())$title, "Please specify")
  p$other <- list()
  expect_equal(.qt_other_specify_def(p, list())$title, "Specify")
})

test_that("the lookup puts the companion right after its option, as its own variable", {
  item <- structure(list(item_type = "question", variable_id = "dem_race",
                         definition = race_q, section_id = "s1", source = "bank"),
                    class = "qt_qitem")
  qre  <- list(items = list(item), preload = list(), control_vars = list(),
               generated = list())
  rows <- .qt_ds_lookup(qre, "bas-2025", generated = FALSE)
  ids  <- vapply(rows, function(r) r$variable_id, "")
  expect_equal(ids, c("dem_race", "dem_race_wh", "dem_race_ot", "dem_race_ot_os"))
  os <- rows[[4]]
  expect_true(is.na(os$parent_id))
  expect_equal(os$storage_type, "character")
  expect_equal(os$role, "variable")
})

test_that("a restricted question's companion is left out when restricted = FALSE", {
  q <- race_q
  q$restricted_access <- TRUE
  item <- structure(list(item_type = "question", variable_id = "dem_race",
                         definition = q, section_id = "s1", source = "bank"),
                    class = "qt_qitem")
  qre  <- list(items = list(item), preload = list(), control_vars = list(),
               generated = list())
  rows <- .qt_ds_lookup(qre, "bas-2025", generated = FALSE, restricted = FALSE)
  expect_length(rows, 0)
  expect_true("dem_race_ot_os" %in% attr(rows, "restricted_ids"))
})

test_that("the bank validator rejects a companion ID that is already a variable", {
  clash <- race_q
  clash$creates_variables$dem_race_ot$other_specify$id <- "dem_race_wh"
  expect_error(
    .qt_validate_variables(list(dem_race = clash), validate_value_labels = FALSE),
    "not unique or is already a variable")
})
