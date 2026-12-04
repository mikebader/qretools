# Tests for documenting generated (constructed) variables

ent <- function(id, generated = FALSE, from = NULL, vargroup = NULL) {
  list(variable_id = id, title = id, storage_type = "integer",
       vargroup = vargroup, generated = generated, derived_from = from)
}

test_that("generated variables link to sources and sources get See also", {
  e <- .qt_link_derivations(list(ent("a"), ent("b"),
                                 ent("g", TRUE, c("a", "z"))))
  expect_equal(e[[3]]$derived_from, c("a", "z"))
  expect_equal(e[[3]]$derived_from_link, c(TRUE, FALSE))
  expect_equal(e[[1]]$see_also, "g")
  expect_true(e[[1]]$see_also_link)
  expect_null(e[[2]]$see_also)
})

test_that("external sources give See also without links", {
  e <- .qt_link_derivations(list(ent("a")), sources = list(race = c("a", "b")))
  expect_equal(e[[1]]$see_also, "race")
  expect_false(e[[1]]$see_also_link)
})

test_that("instrument order puts generated variables in a final section", {
  g <- .qt_group_entries(list(ent("g", TRUE), ent("a"), ent("b")), "none")
  expect_length(g, 2)
  expect_null(g[[1]]$name)
  expect_equal(vapply(g[[1]]$entries, `[[`, "", "variable_id"), c("a", "b"))
  expect_equal(g[[2]]$name, "Constructed Variables")
  expect_equal(g[[2]]$entries[[1]]$variable_id, "g")
})

test_that("no generated variables means one unnamed section", {
  g <- .qt_group_entries(list(ent("a")), "none")
  expect_length(g, 1)
  expect_null(g[[1]]$name)
})

test_that("topical layout keeps generated variables in their vargroup", {
  g <- .qt_group_entries(list(ent("a", vargroup = "dem"),
                              ent("g", TRUE, vargroup = "dem")), "vargroup")
  expect_length(g, 1)
  expect_equal(g[[1]]$name, "dem")
  expect_length(g[[1]]$entries, 2)
})

test_that("ID links render as anchors only where linked", {
  expect_equal(.qt_html_id_links(c("a", "b"), c(TRUE, FALSE)),
               "<a href=\"#a\"><code>a</code></a>, <code>b</code>")
  expect_equal(.qt_md_id_links(c("a", "b"), c(TRUE, FALSE)),
               "[`a`](#a), `b`")
})

test_that("HTML and Markdown entries show derivation and See also", {
  e <- .qt_link_derivations(list(ent("a"),
                                 ent("g", TRUE, "a")))
  e[[2]]$derivation_method <- "Sum of a"
  html_g <- paste(.qt_entry_html(e[[2]]), collapse = "\n")
  expect_match(html_g, "qt-constructed", fixed = TRUE)
  expect_match(html_g, "Derived from:</strong> <a href=\"#a\">", fixed = TRUE)
  expect_match(html_g, "Sum of a", fixed = TRUE)
  html_a <- paste(.qt_entry_html(e[[1]]), collapse = "\n")
  expect_match(html_a, "See also:</strong> <a href=\"#g\">", fixed = TRUE)
  md_a <- paste(.qt_entry_md(e[[1]]), collapse = "\n")
  expect_match(md_a, "**See also:** [`g`](#g)", fixed = TRUE)
})

test_that("the lookup adds generated variables after instrument variables", {
  qre <- structure(list(
    items = list(),
    generated = list(g = list(variable_id = "g", storage_type = "integer",
                              description = "A constructed thing",
                              surveys_used = "s1"))),
    class = "qt_qreconfig")
  rows <- .qt_ds_lookup(qre, "s1")
  expect_length(rows, 1)
  expect_equal(rows[[1]]$source, "generated")
  expect_equal(rows[[1]]$resolved$description, "A constructed thing")
  expect_length(.qt_ds_lookup(qre, "s1", generated = FALSE), 0)
})

test_that("generated variables used in a survey are selected", {
  gb <- list(variables = list(
    x = list(surveys_used = list("s1", "s2")),
    y = list(surveys_used = "s0")))
  expect_equal(names(.qt_generated_for_survey(gb, "s1")), "x")
  expect_equal(.qt_generated_for_survey(NULL, "s1"), list())
})

test_that("note, description and derivation are passed through as Markdown", {
  e <- list(variable_id = "g", storage_type = "integer",
            text = "Age in *years*", text_markdown = TRUE,
            derivation_method = "Year minus `yearborn`",
            note = "See [the report](https://example.org)")
  html <- .qt_entry_html(e)
  expect_true(all(c("::: {.qt-question-text .qt-description}", "Age in *years*",
                    "**Derivation:** Year minus `yearborn`",
                    "::: {.qt-note}",
                    "**Note:** See [the report](https://example.org)") %in% html))
  # raw HTML block is closed before and reopened after each Markdown block
  expect_equal(sum(html == "```"), sum(html == "```{=html}"))

  md <- .qt_entry_md(e)
  expect_true("Age in *years*" %in% md)
  expect_true("**Note:** See [the report](https://example.org)" %in% md)
})

test_that("question text stays escaped", {
  e <- list(variable_id = "q", storage_type = "integer",
            text = "Rate <your> *home*", text_markdown = FALSE)
  html <- paste(.qt_entry_html(e), collapse = "\n")
  expect_match(html, "Rate &lt;your&gt; *home*", fixed = TRUE)
  expect_false(grepl(":::", html, fixed = TRUE))
  md <- .qt_entry_md(e)
  expect_true("Rate \\<your\\> \\*home\\*" %in% md)
})
