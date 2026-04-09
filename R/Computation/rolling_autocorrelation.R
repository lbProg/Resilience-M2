rolling_autocorrelation <- function(data, window) {
  out <- rep(NA, window)
  for (i in 1:(length(data) - window)) {
    start <- i
    end <- i + window

    out <- c(out, acf(data[start:end], lag.max = 1, plot = FALSE)$acf[2])
  }

  out
}