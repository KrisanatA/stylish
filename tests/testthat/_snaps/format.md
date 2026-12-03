# snapshot: printing a vector

    Code
      x
    Output
      <stylish<dbl>[3]>
      [1] 12.1  13.4  99.0*
      # Notes:
      #   [3] Sensor fault?

---

    Code
      reply(x, 3, "Yes", author = "Mitchell", time = as.POSIXct(
        "2024-01-01", tz = "UTC"))
    Output
      <stylish<dbl>[3]>
      [1] 12.1  13.4  99.0*
      # Notes:
      #   [3] Sensor fault? (+1 reply)

# snapshot: printing a tibble

    Code
      print(tb)
    Output
      # A tibble: 3 x 3
           id x      d         
        <int> <dbl~> <date~>   
      1     1 12.1   2024-01-01
      2     2 13.4*  2024-01-02
      3     3 99.0   2024-01-03

# snapshot: error messages

    Code
      new_style(1:3, font = list(bold = c(TRUE, FALSE)))
    Condition
      Error in `new_style()`:
      ! `font$bold` must have length 1 or 3 (one per element), not 2.
    Code
      new_style(1, font = list(underline = "wavy"))
    Condition
      Error in `new_style()`:
      ! `font$underline` has unknown value "wavy".
      i Use "none", "single", "double", "single_accounting", or "double_accounting".
    Code
      new_style(1, font = list(foo = 1))
    Condition
      Error in `new_style()`:
      ! Unknown `font` style: foo.
      i Use family, size, bold, italic, underline, strike, vert_align, or color.
      i Put other styles in `other`.
    Code
      new_style(1, cell = list(fill = "notacolour"))
    Condition
      Error in `new_style()`:
      ! `cell$fill` has an unknown colour.
      Caused by error in `grDevices::col2rgb()`:
      ! invalid color name 'notacolour'
    Code
      new_style(1, note = list(1))
    Condition
      Error in `new_style()`:
      ! Element 1 of `note` must be a string, a data frame or `NULL`, not a number.
    Code
      reply(1:2, 1, "x")
    Condition
      Error in `reply()`:
      ! `x` must be a <stylish> vector or its notes.

