moving_average <- function(x, n) {
  stats::filter(x, rep(1 / n, n), sides = 2)
}

asymmetric_moving_average <- function(x, n_left, n_right) {
  out <- rep(NA, n_left)

  for (i in 1:(length(x) - (n_left + n_right))) {
    start <- i
    end <- i + n_left + n_right

    out <- c(out, mean(x[start:end]))
  }

  c(out, rep(NA, n_right))
}