# Table of a module's inputs, parameters or outputs for a manual

Formats the table from
[`SpaDES.core::moduleInputs()`](https://spades-core.predictiveecology.org/reference/moduleParamsInputsOuputs.html),
`moduleParams()` or `moduleOutputs()` so that it fits the page in both
the website and the PDF of a manual. When knitting to PDF it is a
`longtable`, which continues across pages and repeats its header on
each: a floating table cannot break across pages, so a long one was cut
off at the bottom of the page, or stopped LaTeX with "Dimension too
large". It is set in small type, the description columns get widths so
that their text wraps, and a parameter table, which has the most
columns, goes on landscape pages.

## Usage

``` r
moduleTable(x, caption = NULL, widths = NULL, landscape = NULL, font_size = 8)
```

## Arguments

- x:

  a `data.frame` from
  [`SpaDES.core::moduleInputs()`](https://spades-core.predictiveecology.org/reference/moduleParamsInputsOuputs.html),
  `moduleParams()` or `moduleOutputs()`.

- caption:

  the table caption, or `NULL` for none.

- widths:

  named character vector of LaTeX widths (e.g. `c(desc = "5cm")`), by
  column name, replacing the defaults for the columns it names.

- landscape:

  logical; put the PDF table on landscape pages. `NULL`, the default,
  does so for a parameter table only.

- font_size:

  font size of the PDF table, in points.

## Value

a `kableExtra` table: LaTeX when knitting to PDF, HTML otherwise.

## Details

The kind of table is read from its columns: `paramName` makes a
parameter table, `sourceURL` an inputs table, `objectName` without
`sourceURL` an outputs table. The default widths are

- inputs: `desc` 6cm, `sourceURL` 3.5cm;

- parameters: `default` 2.5cm, `paramDesc` 6.5cm;

- outputs: `desc` 7cm.

Columns without a width take their natural width.

## Examples

``` r
params <- data.frame(
  paramName = "fireTimestep", paramClass = "numeric", default = "1",
  min = "1", max = "NA", paramDesc = "Time interval between burn events."
)
moduleTable(params, caption = "Parameters.")
#> <table class="table" style="margin-left: auto; margin-right: auto;">
#> <caption>Parameters.</caption>
#>  <thead>
#>   <tr>
#>    <th style="text-align:left;"> paramName </th>
#>    <th style="text-align:left;"> paramClass </th>
#>    <th style="text-align:left;"> default </th>
#>    <th style="text-align:left;"> min </th>
#>    <th style="text-align:left;"> max </th>
#>    <th style="text-align:left;"> paramDesc </th>
#>   </tr>
#>  </thead>
#> <tbody>
#>   <tr>
#>    <td style="text-align:left;"> fireTimestep </td>
#>    <td style="text-align:left;"> numeric </td>
#>    <td style="text-align:left;"> 1 </td>
#>    <td style="text-align:left;"> 1 </td>
#>    <td style="text-align:left;"> NA </td>
#>    <td style="text-align:left;"> Time interval between burn events. </td>
#>   </tr>
#> </tbody>
#> </table>
```
