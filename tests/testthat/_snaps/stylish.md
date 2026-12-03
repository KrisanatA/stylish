# errors from style<- and $<- don't print the whole style

    Code
      x$font <- 1
    Condition
      Error in `style<-`:
      ! `font` must be a named list, not a number.
    Code
      style(x)$cell$fill <- c("red", "blue")
    Condition
      Error in `style<-`:
      ! `cell$fill` must have length 1 or 3 (one per element), not 2.

