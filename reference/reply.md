# Reply to a note

`reply()` adds a post to the note thread of elements of a styled vector,
starting a thread where there is no note yet. A single note becomes a
thread: the note, then the reply.

## Usage

``` r
reply(x, i, text, author = NA_character_, time = Sys.time())
```

## Arguments

- x:

  A
  [stylish](https://krisanata.github.io/stylish/reference/new_style.md)
  vector, or its notes (`style(x)$note`).

- i:

  The positions of the elements to reply to (integer or logical).

- text:

  The reply, recycled to the elements in `i`.

- author:

  Who wrote the reply (`NA` if unknown).

- time:

  When it was written (`NA` if unknown).

## Value

`x` with the replies added.

## Examples

``` r
x <- new_style(c(12.1, 13.4, 99), note = c(NA, NA, "Is this right?"))
x <- reply(x, 3, "Yes, a sensor fault", author = "Mitchell")
style(x)$note
#> <note[3]>
#> [1] <none>                    <none>                   
#> [3] Is this right? (+1 reply)
```
