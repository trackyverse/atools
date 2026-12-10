#' Round value to a reasonable number of decimal places
#'
#' @param value the value to be rounded
#' @param max the maximum number of decimal places allowed
#'
#' @return the rounded value
#'
#' @examples
#'
#' dig <- atools:::.dyn_round(5.3223)
#'
#' @keywords internal
#'
.dyn_round <- function(value, max = 10) {
  dec <- 2
  while (round(value, dec) == 0 & dec < max) {
    dec <- dec + 1
  }
  output <- round(value, dec)
  if (output == 0) {
    output <- paste0("<0.", paste0(rep(0, max - 1), collapse = ""), "1")
  }
  return(output)
}

#' Concatenate vectors with commas
#'
#' @param x The vector to write out
#' @param max_i maximum number of vector elements to display before
#'  saying "and n others"
#'
#' @return a string
#'
#' @keywords internal
#' @examples
#'   atools:::.comma(LETTERS[1])
#'

.comma <- function(x, max_i = 5) {
  if (max_i < 2) {
    if (length(x) == 1) {
      output <- x
    } else {
      output <- paste0(
        x[1],
        " and ",
        length(x) - 1,
        ifelse(length(x) - 1 == 1, " other", " others")
      )
    }
  } else {
    if (length(x) == 1) {
      output <- x
    }
    if (length(x) == 2) {
      output <- paste0(x[1], " and ", x[2])
    }
    if (length(x) > 2) {
      if (length(x) <= max_i) {
        output <- paste0(
          paste0(x[-length(x)], collapse = ", "),
          ", and ",
          x[length(x)]
        )
      } else {
        output <- paste0(
          paste0(x[1:max_i], collapse = ", "),
          ", and ",
          length(x) - max_i,
          ifelse(length(x) - max_i == 1, " other", " others")
        )
      }
    }
  }
  return(output)
}
