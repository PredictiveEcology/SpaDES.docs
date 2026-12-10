## --------------------------------------------------
## Useful functions to deal with tables in manuals
## --------------------------------------------------

#' Wrap/break strings by size
#'
#' Unlike `strwrap` and `strsplit`, `wrapStrFun`
#'   "breaks" a string based on length creating chunks of a
#'   specified size that are collapsed into a single string but
#'   separated using a special character
#'
#' @param x the string, or a vector or list of strings to break
#'
#' @param size desired size of string chunks. Strings whose
#'   original size is less than or equal to `size` will not be cut.
#'
#' @param breakChar break symbol/character used to separate chunks
#'
#' @return the "broken" and collapsed strings, in the same class as `x`
#'
#' @export
#' @importFrom stringi stri_sub
wrapStrFun <- function(x, size, breakChar = "\n") {
  sapply(x, function(xx) {
    if (is.na(xx) | nchar(xx) <= size) {
      xx
    } else {
      paste(stri_sub(xx, seq(1, nchar(xx), by = size), length = size), collapse = breakChar)
    }
  })
}

#' Labels and captions using `bookdown` cross-referencing format
#'
#' Makes captions for tables and figures using the `bookdown`
#'   cross-referencing format. Meant to be used inside an Rmarkdown chunk.
#'
#' @param caption a string with the desired caption.
#'
#' @param tag the cross-reference tag used by `bookdown`. Recognised
#'   tagas are `"tab"`, `"fig"` and `"eq"`. See
#'   https://bookdown.org/yihui/bookdown
#'
#' @return the full caption with its label in a HTML or LaTeX compatible
#'   format
#'
#' @export
#' @importFrom knitr opts_current is_latex_output
addLabel <- function(caption = "", tag = "tab") {
  chunkLabel <- opts_current$get("label")
  pretag <- if (is_latex_output()) {
    paste0("\\label{", tag, ":", chunkLabel, "}")
  } else {
    paste0("(\\#", tag, ":", chunkLabel, ")")
  }
  paste0(pretag, caption)
}


#' Pander and kable wrapper function
#'
#' This function overcomes/works around a recent issue with
#' `kable(..., longtable = TRUE)` and `kable_styling(..., full_width = TRUE)`
#' which fail when knitting to PDF (see https://stackoverflow.com/questions/71651334/longtable-t-messes-up-with-scaled-down-table-in-r-markdown-pdf/72511243#72511243).
#' It uses `pander::pander.table` to automatically deal with long/wide tables when knitting to PDF
#' and `knitr::kable` when knitting to HTML.
#' Note that the chunk option `results` must be set to `"asis"`.
#'
#' @param tab table object compatible with `pander::pander` AND
#'   `knitr::kable`
#'
#' @param caption a caption. Make sure special LaTeX characters are escaped.
#'  `bookdown` text references can be useful when formatting text and using
#'  special characters (https://bookdown.org/yihui/bookdown/markdown-extensions-by-bookdown.html#text-references).
#'
#' @param landscape if TRUE panderOptions are changed so that the page can be
#'   put in landscape position. Note that this requires adding `\\newpage` and
#'   \code{\\begin{landscape}} before the chunk and \code{\\end{landscape}} after the chunk.
#'
#' @param panderArgs named list of additional arguments passed to `pander`.
#'   Do NOT pass the caption and input table arguments.
#'
#' @param kableArgs named list of additional arguments passed to `kable`.
#'   Do NOT pass the caption and input table arguments.
#'
#' @param kable_stylingArgs named list of additional arguments passed to
#'   `kable_styling`. Do NOT pass the input table argument.
#'
#' @param column_specArgs named list of additional arguments passed to
#'   `column_spec`. Do NOT pass the input table argument.
#'
#' @return a markdown table.
#'
#' @export
#' @importFrom knitr is_latex_output kable
#' @importFrom kableExtra kable_styling landscape column_spec
#' @importFrom pander pander panderOptions

panble <- function(
  tab,
  caption = "",
  landscape = FALSE,
  panderArgs = list(),
  kableArgs = list(),
  kable_stylingArgs = list(),
  column_specArgs = list()
) {
  ## check that chunk results must be 'asis'
  if (isFALSE(knitr::opts_current$get("results") == "asis")) {
    stop("Please use chunk option results = 'asis'")
  }

  if (is_latex_output()) {
    panderArgs$x <- tab
    panderArgs$caption <- addLabel(caption)
    if (landscape) {
      opts <- panderOptions("knitr.auto.asis", FALSE)
      on.exit(options(opts))
    }
    do.call(pander, panderArgs)
  } else {
    kableArgs$x <- tab
    kableArgs$caption <- caption
    kableArgs$format <- "html"
    outTable <- do.call(kable, kableArgs)

    ## TODO: there must be a smarter way to do this. The point is that
    ## returning the table before its finished doesn't seem to work
    if (length(kable_stylingArgs)) {
      kable_stylingArgs$kable_input <- outTable
      outTable <- do.call(kable_styling, kable_stylingArgs)
    }

    if (length(column_specArgs)) {
      column_specArgs$kable_input <- outTable
      outTable <- do.call(column_spec, column_specArgs)
    }
    ## this won't do anything in HTML but is left here for future reference
    # if (landscape) {
    # outTable <- landscape(outTable)
    # }
    # print(outTable)  ## this was working before?
    return(outTable)
  }
}

#' Table of a module's inputs, parameters or outputs for a manual
#'
#' Formats the table from `SpaDES.core::moduleInputs()`, `moduleParams()` or
#' `moduleOutputs()` so that it fits the page in both the website and the PDF of a
#' manual. When knitting to PDF it is a `longtable`, which continues across pages
#' and repeats its header on each: a floating table cannot break across pages, so
#' a long one was cut off at the bottom of the page, or stopped LaTeX with
#' "Dimension too large". It is set in small type, the description columns get
#' widths so that their text wraps, and a parameter table, which has the most
#' columns, goes on landscape pages.
#'
#' The kind of table is read from its columns: `paramName` makes a parameter
#' table, `sourceURL` an inputs table, `objectName` without `sourceURL` an outputs
#' table. The default widths are
#' - inputs: `desc` 6cm, `sourceURL` 3.5cm;
#' - parameters: `default` 2.5cm, `paramDesc` 6.5cm;
#' - outputs: `desc` 7cm.
#'
#' Columns without a width take their natural width.
#'
#' @param x a `data.frame` from `SpaDES.core::moduleInputs()`, `moduleParams()`
#'   or `moduleOutputs()`.
#'
#' @param caption the table caption, or `NULL` for none.
#'
#' @param widths named character vector of LaTeX widths (e.g. `c(desc = "5cm")`),
#'   by column name, replacing the defaults for the columns it names.
#'
#' @param landscape logical; put the PDF table on landscape pages. `NULL`, the
#'   default, does so for a parameter table only.
#'
#' @param font_size font size of the PDF table, in points.
#'
#' @return a `kableExtra` table: LaTeX when knitting to PDF, HTML otherwise.
#'
#' @export
#' @importFrom knitr is_latex_output kable
#' @importFrom kableExtra kable_styling landscape column_spec
#'
#' @examples
#' params <- data.frame(
#'   paramName = "fireTimestep", paramClass = "numeric", default = "1",
#'   min = "1", max = "NA", paramDesc = "Time interval between burn events."
#' )
#' moduleTable(params, caption = "Parameters.")
moduleTable <- function(x, caption = NULL, widths = NULL, landscape = NULL, font_size = 8) {
  type <- if ("paramName" %in% names(x)) {
    "params"
  } else if ("sourceURL" %in% names(x)) {
    "inputs"
  } else if ("objectName" %in% names(x)) {
    "outputs"
  } else {
    "other"
  }
  if (is.null(landscape)) {
    landscape <- identical(type, "params")
  }

  if (!is_latex_output()) {
    tab <- kable(x, format = "html", caption = caption, row.names = FALSE)
    return(kable_styling(tab, full_width = TRUE))
  }

  w <- switch(type,
    params = c(default = "2.5cm", paramDesc = "6.5cm"),
    inputs = c(desc = "6cm", sourceURL = "3.5cm"),
    outputs = c(desc = "7cm"),
    character(0)
  )
  w[names(widths)] <- widths
  w <- w[names(w) %in% names(x)]

  tab <- kable(x,
    format = "latex", caption = caption, row.names = FALSE,
    longtable = TRUE, booktabs = TRUE
  )
  ## The header repeated on each later page gets kable's caption without its label. kableExtra
  ## strips the label only in its \label{} form; in a bookdown book it is (\#tab:...), so every
  ## page of the table defined the label again. The caption is read back from the table, not
  ## taken from `caption`, because kable has escaped it for LaTeX.
  continued <- "\\textit{(continued)}"
  captionTex <- kableExtra::magic_mirror(tab)$caption
  if (length(captionTex) == 1L && !is.na(captionTex)) {
    captionTex <- trimws(gsub("\\\\label\\{[^}]*\\}|\\(\\\\#[^)]*\\)", "", captionTex))
    if (nzchar(captionTex)) {
      continued <- paste(captionTex, continued)
    }
  }
  tab <- kable_styling(tab,
    latex_options = "repeat_header", font_size = font_size,
    repeat_header_method = "replace", repeat_header_text = continued
  )
  for (nm in names(w)) {
    tab <- column_spec(tab, which(names(x) == nm), width = w[[nm]])
  }
  if (isTRUE(landscape)) {
    tab <- kableExtra::landscape(tab)
  }
  tab
}
