# Write a report about saved runs

Every figure comes from the runs. An annex names the runs, who made them
and when, and the data and model behind them.

## Usage

``` r
write_report(
  runs,
  file,
  region,
  year,
  title = "Impact of the agreement",
  author = "",
  introduction = "",
  marking = "",
  prepared_for = ""
)
```

## Arguments

- runs:

  Named list of one to four runs that use the same dataset, from
  load_runs()

- file:

  Path to write. The ending sets the type: .docx, .pptx, .pdf or .xlsx.
  PDF needs Microsoft Edge or Google Chrome on this computer.

- region:

  Region code the report is about

- year:

  Year for the tables

- title, author:

  Shown on the cover

- introduction:

  Your own opening text. Leave a blank line between paragraphs.

- marking:

  Who may read the report, such as "Internal", shown on every page

- prepared_for:

  Who asked for the report, shown on the cover

## Value

The path of the file, invisibly

## Details

The packages 'officer', 'flextable' and 'ggplot2' are needed for .docx
and .pptx, 'htmltools', 'processx' and 'ggplot2' for .pdf, and 'writexl'
for .xlsx.

## Examples

``` r
# \donttest{
file <- tempfile(fileext = ".docx")
write_report(list(example_result()), file, "alba", 2030, title = "Free trade with Boreal")
# }
```
