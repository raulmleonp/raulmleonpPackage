#' My first function
#'
#' @param a A numerical vector.
#' @param b Also a numerical vector.
#'
#' @return A numerical vector of a + b * a.
#' @export
#'
#' @examples
#' myfunc(3, 5)
myfunc <- function(a, b) {
  result <- a * b + a
  return(result)
}

#' Estimate OLS beta coefficients
#'
#' Calculates beta_hat = (X'X)^{-1} X'Y without using lm().
#'
#' @param y A numeric vector of outcome observations (n x 1).
#' @param X A numeric matrix of predictors (n x k), including intercept column if desired.
#'
#' @return A named numeric vector of OLS coefficient estimates.
#' @export
#'
#' @examples
#' y <- c(1, 2, 3, 4, 5)
#' X <- cbind(1, c(2, 3, 4, 5, 6))
#' estimate_beta(y, X)
estimate_beta <- function(y, X) {
  beta_hat <- solve(t(X) %*% X) %*% t(X) %*% y
  return(beta_hat)
}

#' Custom ggplot2 theme
#'
#' Returns a custom ggplot2 theme with at least 3 modifications to the default.
#'
#' @return A ggplot2 theme object.
#' @export
#'
#' @examples
#' library(ggplot2)
#' ggplot(mtcars, aes(x = wt, y = mpg)) +
#'   geom_point() +
#'   my_theme()
my_theme <- function() {
  ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.title       = ggplot2::element_text(face = "bold", size = 14, hjust = 0.5),
      panel.grid.minor = ggplot2::element_blank(),
      axis.line        = ggplot2::element_line(color = "grey50"),
      legend.position  = "bottom",
      plot.background  = ggplot2::element_rect(fill = "white", color = NA)
    )
}
