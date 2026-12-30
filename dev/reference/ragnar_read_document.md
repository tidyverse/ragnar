# Read an HTML document

Read an HTML document

## Usage

``` r
ragnar_read_document(
  x,
  ...,
  split_by_tags = frame_by_tags,
  frame_by_tags = NULL
)
```

## Arguments

- x:

  file path or url, passed on to
  [`rvest::read_html()`](http://xml2.r-lib.org/reference/read_xml.md),
  or an `xml_node`.

- ...:

  passed on to
  [`rvest::read_html()`](http://xml2.r-lib.org/reference/read_xml.md)

- split_by_tags:

  character vector of html tag names used to split the returned text

- frame_by_tags:

  character vector of html tag names used to create a dataframe of the
  returned content

## Value

If `frame_by_tags` is not `NULL`, then a data frame is returned, with
column names `c("frame_by_tags", "text")`.

If `frame_by_tags` is `NULL` but `split_by_tags` is not `NULL`, then a
named character vector is returned.

If both `frame_by_tags` and `split_by_tags` are `NULL`, then a string
(length-1 character vector) is returned.

## Examples

``` r
file <- system.file("extdata", "vectors.html", package = "ragnar")

# with no arguments, returns a single string of the text.
file |> ragnar_read_document() |> str()
#>  chr "Working with vectors\nSummary statistics\nMean\n\nUse mean() to calculate the average.\n\nmean(c(2, 4, 12))\nMe"| __truncated__

# use `split_by_tags` to get a named character vector of length > 1
file |>
  ragnar_read_document(split_by_tags = c("h1", "h2", "h3")) |>
  tibble::enframe("tag", "text")
#> # A tibble: 6 × 2
#>   tag   text                                                           
#>   <chr> <chr>                                                          
#> 1 "h1"  "Working with vectors"                                         
#> 2 "h2"  "Summary statistics"                                           
#> 3 "h3"  "Mean"                                                         
#> 4 ""    "Use mean() to calculate the average.\n\nmean(c(2, 4, 12))"    
#> 5 "h3"  "Median"                                                       
#> 6 ""    "Use median() to find the middle value.\n\nmedian(c(2, 4, 12))"

# use `frame_by_tags` to get a dataframe where the
# headings associated with each text chunk are easily accessible
file |>
  ragnar_read_document(frame_by_tags = c("h1", "h2", "h3"))
#> # A tibble: 2 × 4
#>   h1                   h2                 h3     text                  
#>   <chr>                <chr>              <chr>  <chr>                 
#> 1 Working with vectors Summary statistics Mean   "Use mean() to calcul…
#> 2 Working with vectors Summary statistics Median "Use median() to find…

# use `split_by_tags` and `frame_by_tags` together to further break up `text`.
file |>
  ragnar_read_document(
    split_by_tags = c("p"),
    frame_by_tags = c("h1", "h2", "h3")
  )
#> # A tibble: 4 × 5
#>   h1                   h2                 h3     tag   text            
#>   <chr>                <chr>              <chr>  <chr> <chr>           
#> 1 Working with vectors Summary statistics Mean   "p"   Use mean() to c…
#> 2 Working with vectors Summary statistics Mean   ""    mean(c(2, 4, 12…
#> 3 Working with vectors Summary statistics Median "p"   Use median() to…
#> 4 Working with vectors Summary statistics Median ""    median(c(2, 4, …

# Add context to each chunk by including its headings as Markdown
template <- r"(
  # {h1}
  ## {h2}
  ### {h3}

  {text}
  )"
file |>
  ragnar_read_document(frame_by_tags = c("h1", "h2", "h3")) |>
  glue::glue_data(template) |>
  cat(sep = "\n~~~~~~~~~~~\n")
#> # Working with vectors
#> ## Summary statistics
#> ### Mean
#> 
#> Use mean() to calculate the average.
#> 
#> mean(c(2, 4, 12))
#> ~~~~~~~~~~~
#> # Working with vectors
#> ## Summary statistics
#> ### Median
#> 
#> Use median() to find the middle value.
#> 
#> median(c(2, 4, 12))

# Advanced example of postprocessing the output of ragnar_read_document()
# to wrap code blocks in backticks, markdown style
library(dplyr, warn.conflicts = FALSE)
library(stringr)
library(rvest)
library(xml2)
file |>
  ragnar_read_document(frame_by_tags = c("h1", "h2", "h3"),
                       split_by_tags = c("p", "pre")) |>
  mutate(
    is_code = tag == "pre",
    text = ifelse(is_code,
                  str_c("```", text, "```", sep = "\n"),
                  text)) |>
  group_by(h1, h2, h3) |>
  summarise(text = str_flatten(text, "\n"), .groups = "drop") |>
  glue::glue_data(template) |>
  cat(sep = "\n~~~~~~~~~~~\n")
#> # Working with vectors
#> ## Summary statistics
#> ### Mean
#> 
#> Use mean() to calculate the average.
#> ```
#> mean(c(2, 4, 12))
#> ```
#> ~~~~~~~~~~~
#> # Working with vectors
#> ## Summary statistics
#> ### Median
#> 
#> Use median() to find the middle value.
#> ```
#> median(c(2, 4, 12))
#> ```

# Preprocess the HTML to wrap both code blocks and inline code in backticks
file |>
  read_html() |>
  (\(doc) {
    # fence preformatted code with triple backticks
    for (node in html_elements(doc, "pre")) {
      xml_add_child(node, "code", "```\n", .where = 0)
      xml_add_child(node, "code", "\n```")
    }
    # wrap inline code with single backticks
    for (node in html_elements(doc, "code")) {
      if (!"pre" %in% xml_name(xml_parents(node))) {
        xml_text(node) <- str_c("`", xml_text(node), "`")
      }
    }
    doc
  })() |>
  ragnar_read_document(frame_by_tags = c("h1", "h2", "h3")) |>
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
```
