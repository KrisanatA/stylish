# Changelog

## stylish 0.1.0

- First CRAN release.
- [`new_style()`](https://krisanata.github.io/stylish/reference/new_style.md)
  attaches font, cell (alignment, fill, borders), note and other styles
  to any vector. A style is length 1, recycled to every element, or has
  one value per element, with `NA` for unset.
- [`style()`](https://krisanata.github.io/stylish/reference/style.md),
  `style<-` and the `$` shortcuts read and change the styles.
  [`add_style()`](https://krisanata.github.io/stylish/reference/add_style.md)
  changes some styles and keeps the rest.
  [`unstyle()`](https://krisanata.github.io/stylish/reference/style.md)
  returns the bare data, and
  [`is_stylish()`](https://krisanata.github.io/stylish/reference/style.md)
  tests for a styled vector.
- Notes are free-form threads, with
  [`reply()`](https://krisanata.github.io/stylish/reference/reply.md) to
  add to them.
- Styled vectors compute like their data and keep each element’s styles
  through subsetting, combining, sorting and dplyr verbs.
  [`combine_styles()`](https://krisanata.github.io/stylish/reference/combine_styles.md)
  sets how the styles of two vectors are combined, and S7 subclasses can
  change it.
- Printing shows the font colour, fill, bold, italic, underlines and
  strikethrough, and the horizontal alignment as padding. Borders are
  kept but not drawn. Elements with a note are marked with `*`, and the
  notes are listed below.
- In a tibble, a styled column is formatted by the data’s own pillar
  shaft and its type is shown as, for example, `<dbl~>`. The printed
  header names the type, for example `stylish[dbl]`.
