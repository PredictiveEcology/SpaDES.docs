test_that("wrapStrFun() breaks a long string into chunks of the given size", {
  expect_identical(
    wrapStrFun("abcdefgh", size = 3, breakChar = "|"),
    c(abcdefgh = "abc|def|gh")
  )
})

test_that("wrapStrFun() leaves a string no longer than size alone", {
  expect_identical(wrapStrFun("abc", size = 3), c(abc = "abc"))
  expect_identical(wrapStrFun("ab", size = 3), c(ab = "ab"))
})

test_that("wrapStrFun() passes NA through rather than breaking it", {
  ## a parameter table column with no description must not become "NA" text
  out <- wrapStrFun(c("abcdef", NA), size = 2, breakChar = "|")

  expect_identical(unname(out), c("ab|cd|ef", NA_character_))
})

test_that("wrapStrFun() handles a vector element by element", {
  out <- wrapStrFun(c("abcd", "ef"), size = 2, breakChar = "|")

  expect_identical(unname(out), c("ab|cd", "ef"))
  expect_named(out, c("abcd", "ef"))
})

test_that("addLabel() writes a bookdown label for HTML output", {
  localOptsKnit(out.format = "markdown")
  old <- knitr::opts_current$get()
  knitr::opts_current$set(label = "inputsTable")
  withr::defer(knitr::opts_current$restore(old))
  local_mocked_bindings(is_latex_output = function(...) FALSE)

  expect_identical(addLabel("A caption.", tag = "tab"),
                   "(\\#tab:inputsTable)A caption.")
})

test_that("addLabel() writes a LaTeX label when knitting to PDF", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(label = "inputsTable")
  withr::defer(knitr::opts_current$restore(old))
  ## the same chapter is rendered to both formats, and the label syntax differs
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  expect_identical(addLabel("A caption.", tag = "fig"),
                   "\\label{fig:inputsTable}A caption.")
})

test_that("addLabel() takes the label from the chunk it is called in", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(label = "suffLight")
  withr::defer(knitr::opts_current$restore(old))
  local_mocked_bindings(is_latex_output = function(...) FALSE)

  expect_match(addLabel(), "suffLight", fixed = TRUE)
})

test_that("panble() refuses a chunk that is not results = 'asis'", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(results = "markup")
  withr::defer(knitr::opts_current$restore(old))
  ## without it the markdown is printed as a quoted string and the table is lost
  expect_snapshot(error = TRUE, panble(data.frame(x = 1)))
})

test_that("panble() returns a kable for HTML output", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(results = "asis", label = "tbl")
  withr::defer(knitr::opts_current$restore(old))
  local_mocked_bindings(is_latex_output = function(...) FALSE)

  out <- panble(data.frame(species = "Pinus", biomass = 1L), caption = "A caption.")

  expect_s3_class(out, "knitr_kable")
  expect_match(paste(out, collapse = "\n"), "Pinus", fixed = TRUE)
  expect_match(paste(out, collapse = "\n"), "<table", fixed = TRUE)
})

test_that("panble() applies kable_styling and column_spec arguments", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(results = "asis", label = "tbl")
  withr::defer(knitr::opts_current$restore(old))
  local_mocked_bindings(is_latex_output = function(...) FALSE)

  styled <- panble(
    data.frame(species = "Picea", biomass = 2L),
    kable_stylingArgs = list(full_width = FALSE),
    column_specArgs = list(column = 1, width = "3cm")
  )

  expect_s3_class(styled, "kableExtra")
  expect_match(paste(styled, collapse = "\n"), "3cm", fixed = TRUE)
})

test_that("panble() writes a pander table when knitting to PDF", {
  old <- knitr::opts_current$get()
  knitr::opts_current$set(results = "asis", label = "tbl")
  withr::defer(knitr::opts_current$restore(old))
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  ## pander prints rather than returning, and the caption carries the label
  out <- capture.output(panble(data.frame(species = "Pinus"), caption = "A caption."))

  expect_match(paste(out, collapse = "\n"), "Pinus", fixed = TRUE)
  expect_match(paste(out, collapse = "\n"), "tab:tbl", fixed = TRUE)
})

## gregexpr() returns -1 when nothing matches, so count the positions, not its length
nMatches <- function(x, pattern) sum(gregexpr(pattern, x, fixed = TRUE)[[1]] > 0)

## the columns SpaDES.core::moduleParams(), moduleInputs() and moduleOutputs() return
paramsTable <- data.frame(
  paramName = "fireTimestep", paramClass = "numeric", default = "1", min = "1", max = "NA",
  paramDesc = "Time interval between burn events.", cacheKey = "TRUE"
)
inputsTable <- data.frame(
  objectName = "studyArea", objectClass = "SpatVector",
  desc = "Polygon of the area to simulate.", sourceURL = NA_character_
)
outputsTable <- data.frame(
  objectName = "fireSizes", objectClass = "data.table", desc = "Fire sizes, per year."
)

test_that("moduleTable() makes a PDF parameter table a landscape longtable with a repeated header", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  out <- paste(moduleTable(paramsTable, caption = "Parameters."), collapse = "\n")

  ## a float cannot break across pages: a long one was cut off, or stopped LaTeX outright
  expect_match(out, "\\begin{longtable}", fixed = TRUE)
  expect_match(out, "\\endhead", fixed = TRUE)
  expect_match(out, "\\begin{landscape}", fixed = TRUE)
  expect_match(out, "p{6.5cm}", fixed = TRUE)
  expect_match(out, "p{2.5cm}", fixed = TRUE)
  expect_match(out, "Parameters.", fixed = TRUE)
})

test_that("moduleTable() repeats a bookdown caption on later pages without its label", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)
  localOptsKnit(bookdown.internal.label = TRUE)
  old <- knitr::opts_current$get()
  knitr::opts_current$set(label = "moduleParams-x")
  withr::defer(knitr::opts_current$restore(old))

  out <- paste(moduleTable(paramsTable, caption = "Parameters."), collapse = "\n")

  ## bookdown makes each (\#tab:...) a \label, and the repeated header is set on every
  ## page: a label there was "multiply defined" once per page of the table
  expect_identical(nMatches(out, "(\\#tab:moduleParams-x)"), 1L)
  expect_match(out, "\\caption[]{Parameters. \\textit{(continued)}}", fixed = TRUE)
})

test_that("moduleTable() repeats the caption escaped for LaTeX, as on the first page", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  out <- paste(moduleTable(paramsTable, caption = "Biomass_core parameters, 100% of them."), collapse = "\n")

  ## a raw _ or % in the repeated header would stop LaTeX
  expect_identical(nMatches(out, "Biomass\\_core parameters, 100\\% of them."), 2L)
  expect_no_match(out, "Biomass_core", fixed = TRUE)
})

test_that("moduleTable() keeps a LaTeX \\label{} on the first page only", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)
  localOptsKnit(bookdown.internal.label = FALSE)
  old <- knitr::opts_current$get()
  knitr::opts_current$set(label = "moduleParams-x")
  withr::defer(knitr::opts_current$restore(old))

  out <- paste(moduleTable(paramsTable, caption = "Parameters."), collapse = "\n")

  ## outside bookdown the label is \label{}; it, too, stays on the first page only
  expect_identical(nMatches(out, "\\label{tab:moduleParams-x}"), 1L)
  expect_match(out, "\\caption[]{Parameters. \\textit{(continued)}}", fixed = TRUE)
})

test_that("moduleTable() marks later pages continued, with no caption text, when there is none", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  ## neither may leave a stray space or empty text before "(continued)"
  for (caption in list(NULL, "")) {
    out <- paste(moduleTable(inputsTable, caption = caption), collapse = "\n")

    expect_match(out, "{\\textit{(continued)}}", fixed = TRUE)
  }
})

test_that("moduleTable() keeps a PDF inputs or outputs table upright, with its text columns set", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  inputs <- paste(moduleTable(inputsTable), collapse = "\n")
  outputs <- paste(moduleTable(outputsTable), collapse = "\n")

  expect_match(inputs, "\\begin{longtable}", fixed = TRUE)
  expect_no_match(inputs, "landscape", fixed = TRUE)
  expect_match(inputs, "p{6cm}", fixed = TRUE)
  expect_match(inputs, "p{3.5cm}", fixed = TRUE)
  expect_match(outputs, "p{7cm}", fixed = TRUE)
  expect_no_match(outputs, "landscape", fixed = TRUE)
})

test_that("moduleTable() takes widths and landscape from its arguments", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  out <- paste(moduleTable(inputsTable, widths = c(desc = "5cm"), landscape = TRUE), collapse = "\n")

  expect_match(out, "p{5cm}", fixed = TRUE)
  expect_no_match(out, "p{6cm}", fixed = TRUE)
  expect_match(out, "p{3.5cm}", fixed = TRUE)
  expect_match(out, "\\begin{landscape}", fixed = TRUE)
})

test_that("moduleTable() sets no widths on a table of other columns", {
  local_mocked_bindings(is_latex_output = function(...) TRUE)

  out <- paste(moduleTable(data.frame(species = "Pinus", n = 2L)), collapse = "\n")

  expect_match(out, "\\begin{longtable}", fixed = TRUE)
  expect_no_match(out, "p\\{[0-9.]+cm\\}")
})

test_that("moduleTable() writes an HTML table for the website", {
  local_mocked_bindings(is_latex_output = function(...) FALSE)

  out <- moduleTable(paramsTable, caption = "Parameters.")

  expect_s3_class(out, "kableExtra")
  expect_match(paste(out, collapse = "\n"), "<table", fixed = TRUE)
  expect_match(paste(out, collapse = "\n"), "fireTimestep", fixed = TRUE)
  expect_no_match(paste(out, collapse = "\n"), "longtable", fixed = TRUE)
})
