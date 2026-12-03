# Notes and threads

``` r

library(stylish)
```

Each value can carry a note, like a comment on a spreadsheet cell. A
note can be a single string, or a thread of posts with authors and times
that others can reply to.

A note is free form. Give a character vector with one note per element
(`NA` for none), or a list that mixes `NULL`, strings and thread data
frames with `author`, `text` and `time` columns.

``` r

v <- new_style(
  1:3,
  note = list(
    NULL,
    "Estimated",
    data.frame(
      author = c("Ada", "Grace"),
      text = c("Is this right?", "Yes, checked."),
      time = as.POSIXct(c("2026-12-01 09:00", "2026-12-01 10:30"), tz = "UTC")
    )
  )
)
v
#> <stylish[int][3]>
#> [1] 1  2* 3*
#> # Notes:
#> #   [2] Estimated
#> #   [3] Ada: Is this right? (+1 reply)
```

`style(v)$note` holds each element’s thread as a tibble, or `NULL` where
there is none.

``` r

style(v)$note[[3]]
#> # A tibble: 2 × 3
#>   author text           time               
#>   <chr>  <chr>          <dttm>             
#> 1 Ada    Is this right? 2026-12-01 09:00:00
#> 2 Grace  Yes, checked.  2026-12-01 10:30:00
```

Add to a thread with
[`reply()`](https://krisanata.github.io/stylish/reference/reply.md),
giving the positions, the text and optionally the author. It starts a
thread where there is none, and turns a single note into a thread.

``` r

v <- reply(v, 2, "Who estimated it?", author = "Ada")
style(v)$note[[2]]
#> # A tibble: 2 × 3
#>   author text              time               
#>   <chr>  <chr>             <dttm>             
#> 1 NA     Estimated         NA                 
#> 2 Ada    Who estimated it? 2026-12-03 13:54:33
```
