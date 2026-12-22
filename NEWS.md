# qretools (development version)

## Data documentation

* `qt_data_summary()` and `qt_codebook()` now document the companion text
  variable of an `other_specify` declaration as its own character variable,
  listed right after its question or option, with its title (`other_title`;
  otherwise the question's title and `other_label`), a note naming what it
  specifies, and its maximum length. `other_specify` works on a question
  (an "Other (specify)" choice) as well as on an option. `id` is required, with
  no default; the bank validator errors if it is missing, not unique, or already
  a variable. Previously these appeared only as data columns not in the
  instrument.
* `qt_codebook()` gains `suppress_not_in_data` (default `FALSE`): `TRUE`
  leaves the list of instrument variables not in the data out of the codebook
  header. `qt_unmatched()` still returns them.
* New `qt_unmatched()`: returns the variables that `qt_data_summary()` or
  `qt_codebook()` found in the instrument but not the data, or in the data
  but not the instrument (`what = "table"`), or the warning text that was
  issued (`what = "messages"`). Both functions keep this as attributes on
  their result. New `warn_names` argument (default
  `getOption("qretools.warn_names", FALSE)`) on both: list every variable
  name in the warning, not counts only.
* New `qt_apply_codings()`: applies declared storage types, value labels and
  missing codes to collected data. Missing codes stay in the data (factor
  levels, integer/numeric values, character strings) and are tagged for
  `qt_zap_missing()`; multiple-response options use their own `value_label_id`
  (or the question's). Problems are
  collected in `attr(, "qt_codings_report")`. Drops unused `purrr` from Imports.
* New `qt_zap_missing()`: turns the missing codes left by `qt_apply_codings()`
  into `NA`.

* New `qt_data_summary()`: joins a survey (`qt_qre`/`qt_qreconfig`) to collected
  data, resolves the question version used by the survey, reconciles
  instrument and data columns, and summarizes each variable by storage type
  (factor counts by code and label, numeric min/max/mean/sd, multiple-response
  options, coded missing values counted by type).
* New `qt_read_missing_codes()` and `paths: missing_codes:` setting. Project
  missing-value codes (skip, item non-response, breakoff, ...) are defined by
  type in `_missing_codes.yml` (the default; override the path in
  `_qretools.yml`). No file means no codes. `qt_data_summary()` and
  `qt_codebook()` read them through the `missing_codes` argument.
* New `qt_codebook(qre, data, ...)`: text/HTML/PDF codebook for one survey's
  data with response counts. Takes `qre` first so it works in a pipe.
* **Breaking:** the bank-based `qt_codebook(bank, ...)` is renamed
  `qt_dictionary(bank, ...)`. `qt_codebook()` now takes a survey and data.
* HTML codebooks and dictionaries now use semantic `qt-` CSS classes
  (`qt-variable`, `qt-question-text`, `qt-response-table`, `qt-missing-row`,
  ...) and ship a default stylesheet. Styles apply in this order: package
  default, `css/codebook.css` in the project (folder set by `paths: css:`), then
  files passed to the new `css` argument. `qt_copy_css()` copies the default
  into the project for editing.
* New `qt_read_variable_groups()` and `paths: variable_groups:` setting.
  `_variable_groups.yml` (or `.yaml`; project root by default) lists the
  `vargroup` codes with display names and section order, plus the label of the
  catch-all section. With it, `variable_groups = TRUE` in `qt_codebook()` and
  `qt_dictionary()` builds a topical codebook: sections named and ordered as in
  the file, with variables in instrument order inside each, and a final "Not
  classified" section for variables with no group or a group the file does not
  list (a warning names those). Without the file, `variable_groups = TRUE`
  groups by the raw `vargroup` codes in order of first appearance.
* `qt_codebook()` and `qt_dictionary()` gain `style` (`"gitbook"`, a
  `bookdown`-like page and the default, or `"document"`) and
  `variable_groups` (default `FALSE`; `TRUE` groups variables under `vargroup`
  headings in HTML, PDF and text). **Breaking** relative to the unreleased
  `group_by = "vargroup"` of the same development version: the argument is now
  the logical `variable_groups`. The R Markdown template `inst/templates/codebook.Rmd` is
  replaced by Markdown generated in R.

## version 0.0.1

* Completes entire pipeline for design and production of questionnaires
* Takes questions and control parameters from banks and produces question
* Allows modules
* Minimal level of version control
* Produces markdown questionnaire and formatted HTML questionnaire

## version 0.0.0.9000
* Initial CRAN submission.
