#' log10p1_trans
#'
#' Transform to execute a log10(x+1) scale transformation
#'
#' @return A transformation object of class `transform` (see
#' [scales::new_transform()]) with `transform` and `inverse` functions, to be
#' used in the `trans` or `transform` argument of ggplot2 scales.
#' @examples
#' log10p1_trans$transform(c(0, 9, 99))
#' log10p1_trans$inverse(c(0, 1, 2))
#'
#' library(ggplot2)
#' df <- data.frame(x = 1:5, y = c(0, 3, 30, 300, 3000))
#' ggplot(df, aes(x, y)) +
#'   geom_point() +
#'   scale_y_continuous(trans = log10p1_trans)
#' @export
log10p1_trans <- scales::trans_new(
  name = "log10p1",
  transform = function(x) log10(x + 1),
  inverse = function(x) 10^x - 1
)

#' log10p1_breaks_like
#'
#' Breaks and label generator for log10p1_trans
#' @param x the numeric vector for which labels are computed
#' @return A numeric vector of breaks (powers of 10, preceded by 0 if `x`
#'   contains values below 1).
#' @examples
#' log10p1_breaks_like(c(0, 5, 2000))
#' log10p1_breaks_like(c(3, 50, 800))
#'
#' library(ggplot2)
#' df <- data.frame(x = 1:5, y = c(0, 3, 30, 300, 3000))
#' ggplot(df, aes(x, y)) +
#'   geom_point() +
#'   scale_y_continuous(trans = log10p1_trans, breaks = log10p1_breaks_like)
#' @export
log10p1_breaks_like <- function(x) {
  rng <- range(x, na.rm = TRUE)
  upper <- ceiling(log10(rng[2] + 1))
  lower <- floor(log10(max(1, rng[1] + 1)))
  breaks <- 10^(lower:upper)
  if (lower == 0 && any(x < 1, na.rm = TRUE)) {
    breaks <- c(0, breaks)
  }
  return(breaks)
}
