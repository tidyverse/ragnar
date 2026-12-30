# Read a document as Markdown

**\[deprecated\]**

This function is deprecated in favor of
[`read_as_markdown()`](https://ragnar.tidyverse.org/dev/reference/read_as_markdown.md).

## Usage

``` r
ragnar_read(x, ..., split_by_tags = NULL, frame_by_tags = NULL)
```

## Arguments

- x:

  file path or url.

- ...:

  passed on `markitdown.convert`.

- split_by_tags:

  character vector of html tag names used to split the returned text

- frame_by_tags:

  character vector of html tag names used to create a dataframe of the
  returned content

## Value

Always returns a data frame with the columns:

- `origin`: the file path or url

- `hash`: a hash of the text content

- `text`: the markdown content

If `split_by_tags` is not `NULL`, then a `tag` column is also included
containing the corresponding tag for each text chunk. `""` is used for
text chunks that are not associated with a tag.

If `frame_by_tags` is not `NULL`, then additional columns are included
for each tag in `frame_by_tags`. The text chunks are associated with the
tags in the order they appear in the markdown content.

## Details

`ragnar_read()` uses
[markitdown](https://github.com/microsoft/markitdown) to convert a
document to markdown. If `frame_by_tags` or `split_by_tags` is provided,
the converted markdown content is then split and converted to a data
frame, otherwise, the markdown is returned as a string.

## Examples

``` r
file <- system.file("extdata", "vectors.html", package = "ragnar")

# with no arguments, returns a single row data frame.
# the markdown content is in the `text` column.
file |> ragnar_read() |> str()
#> Warning: `ragnar_read()` was deprecated in ragnar 0.2.0.
#> ℹ Please use `read_as_markdown()` instead.
#> tibble [1 × 3] (S3: tbl_df/tbl/data.frame)
#>  $ origin: chr "/home/runner/work/_temp/Library/ragnar/extdata/vectors.html"
#>  $ hash  : chr "29c6a46a112f96a2ac2cf961a1485cd8"
#>  $ text  : <ragnar::MarkdownDocument> chr "# Working with vectors\n\n## Summary statistics\n\n### Mean\n\nUse `mean()` to calculate the average.\n\n```\nm"| __truncated__
#>   ..@ origin: chr "/home/runner/work/_temp/Library/ragnar/extdata/vectors.html"

# use `split_by_tags` to get a data frame where the text is split by the
# specified tags (e.g., "h1", "h2", "h3")
file |>
  ragnar_read(split_by_tags = c("h1", "h2", "h3"))
#> # A tibble: 6 × 4
#>   origin                                              hash  tag   text 
#>   <chr>                                               <chr> <chr> <chr>
#> 1 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… "h1"  "# W…
#> 2 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… "h2"  "## …
#> 3 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… "h3"  "###…
#> 4 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… ""    "Use…
#> 5 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… "h3"  "###…
#> 6 /home/runner/work/_temp/Library/ragnar/extdata/vec… 29c6… ""    "Use…

# use `frame_by_tags` to get a dataframe where the
# headings associated with each text chunk are easily accessible
file |>
  ragnar_read(frame_by_tags = c("h1", "h2", "h3"))
#> # A tibble: 2 × 6
#>   origin                                  hash  h1    h2    h3    text 
#>   <chr>                                   <chr> <chr> <chr> <chr> <chr>
#> 1 /home/runner/work/_temp/Library/ragnar… 29c6… # Wo… ## S… ### … "Use…
#> 2 /home/runner/work/_temp/Library/ragnar… 29c6… # Wo… ## S… ### … "Use…

# use `split_by_tags` and `frame_by_tags` together to further break up `text`.
file |>
  ragnar_read(
    split_by_tags = c("p"),
    frame_by_tags = c("h1", "h2", "h3")
  )
#> # A tibble: 4 × 7
#>   origin                            hash  h1    h2    h3    tag   text 
#>   <chr>                             <chr> <chr> <chr> <chr> <chr> <chr>
#> 1 /home/runner/work/_temp/Library/… 29c6… # Wo… ## S… ### … "p"   "Use…
#> 2 /home/runner/work/_temp/Library/… 29c6… # Wo… ## S… ### … ""    "```…
#> 3 /home/runner/work/_temp/Library/… 29c6… # Wo… ## S… ### … "p"   "Use…
#> 4 /home/runner/work/_temp/Library/… 29c6… # Wo… ## S… ### … ""    "```…

# Add context to each chunk by including its Markdown headings
template <- r"(
  {h1}
  {h2}
  {h3}

  {text}
  )"
file |>
  ragnar_read(frame_by_tags = c("h1", "h2", "h3")) |>
  glue::glue_data(template) |>
  cat(sep = "\n~~~~~~~~~~~\n")
#> # Working with vectors
#> ## Summary statistics
#> ### Mean
#> 
#> Use `mean()` to calculate the average.
#> 
#> ```
#> mean(c(2, 4, 12))
#> ```
#> ~~~~~~~~~~~
#> # Working with vectors
#> ## Summary statistics
#> ### Median
#> 
#> Use `median()` to find the middle value.
#> 
#> ```
#> median(c(2, 4, 12))
#> ```

# Advanced example of postprocessing the output of ragnar_read()
# to add language to code blocks, markdown style
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(rvest)
library(xml2)
file |>
  ragnar_read(frame_by_tags = c("h1", "h2", "h3"),
              split_by_tags = c("p", "pre")) |>
  mutate(
    is_code = tag == "pre",
    text = ifelse(is_code, str_replace(text, "```", "```r"), text)
  ) |>
  group_by(h1, h2, h3) |>
  summarise(text = str_flatten(text, "\n\n"), .groups = "drop") |>
  glue::glue_data(template) |>
  cat(sep = "\n~~~~~~~~~~~\n")
#> # Working with vectors
#> ## Summary statistics
#> ### Mean
#> 
#> Use `mean()` to calculate the average.
#> 
#> ```r
#> mean(c(2, 4, 12))
#> ```
#> ~~~~~~~~~~~
#> # Working with vectors
#> ## Summary statistics
#> ### Median
#> 
#> Use `median()` to find the middle value.
#> 
#> ```r
#> median(c(2, 4, 12))
#> ```
```
