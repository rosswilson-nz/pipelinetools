#' CMOR branded colour palette
#'
#' Generate a colour palette based on University of Otago brand colours
#'
#' @param n Number of colours
#' @param rev Logical. Reverse the order of colours in the palette
#' @param grey Logical. Include a neutral grey as the last colour in the
#'     palette.
#'
#' @return A character vector of colours
#'
#' @export
palette.cmor <- function(n, rev = FALSE, grey = FALSE) {
  if (n == 0) {
    return(character())
  } else if (n == 1) {
    return("#060d87")
  }
  if (isTRUE(grey)) {
    n <- n - 1
  }
  pal <- if (n == 1) {
    "#060d87"
  } else if (n == 2) {
    c("#060d87", "#f4b142")
  } else {
    qualpalr::qualpal(
      n = n,
      list(h = c(0, 360), s = c(0.5, 1), l = c(0.3, 0.8)),
      bg = "#fbf9ed",
      extend = c("#060d87", "#f4b142")
    )$hex
  }

  if (isTRUE(rev)) {
    pal <- rev(pal)
  }
  if (isTRUE(grey)) {
    pal <- c(pal, "#aaaaaa")
  }

  pal
}
