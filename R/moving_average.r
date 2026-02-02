moving_average <- function(x, n) {
  stats::filter(x, rep(1 / n, n), sides = 2)
}