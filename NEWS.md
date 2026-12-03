# stylish 0.1.0

* First CRAN release.
* `new_style()` attaches font, cell (alignment, fill, borders), note and
  other styles to any vector. A style is length 1, recycled to every
  element, or has one value per element, with `NA` for unset.
* `style()`, `style<-` and the `$` shortcuts read and change the styles.
  `add_style()` changes some styles and keeps the rest. `unstyle()` returns
  the bare data, and `is_stylish()` tests for a styled vector.
* Notes are free-form threads, with `reply()` to add to them.
* Styled vectors compute like their data and keep each element's styles
  through subsetting, combining, sorting and dplyr verbs.
  `combine_styles()` sets how the styles of two vectors are combined, and
  S7 subclasses can change it.
* Printing shows the font colour, fill, bold, italic, underlines and
  strikethrough, and the horizontal alignment as padding. Borders are kept
  but not drawn. Elements with a note are marked with `*`, and the notes are
  listed below.
* In a tibble, a styled column is formatted by the data's own pillar shaft
  and its type is shown as, for example, `<dbl~>`. The printed header names
  the type, for example `stylish[dbl]`.
