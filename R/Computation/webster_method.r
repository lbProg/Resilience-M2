mahalanobis_distance <- function(group1, group2) {
  n1 <- nrow(group1)
  n2 <- nrow(group2)

  means_1 <- colMeans(group1)
  means_2 <- colMeans(group2)

  d_12 <- abs(means_1 - means_2)

  disp_mat <- 1 /
    (n1 + n2 - 2) *
    ((n1 - 1) * cov(group1) + (n2 - 1) * cov(group2))

  D2 <- d_12 %*% disp_mat %*% d_12

  sqrt(D2)
}

webster_method <- function(data, width = 2, dates = seq(1, nrow(data))) {
  if (width < 2) stop("Width must be at least 2")

  n <- nrow(data)
  distances <- data.frame(date = dates, dist = rep(0, n))

  for (i in (width + 1):(n - width)) {
    distances[i, 2] <- mahalanobis_distance(
      data[(i - width):(i - 1), ],
      data[(i + 1):(i + width), ]
    )
  }

  distances
}

webster_method_date <- function(data, dates, width = 30) {
  n <- nrow(data)
  distances <- data.frame(date = dates, dist = rep(0, n))

  start_date <- min(dates[dates > min(dates) + days(width)])
  stop_date <- max(dates[dates < max(dates) - days(width)])

  for (d in dates[between(dates, start_date, stop_date)]) {
    d <- as.Date(d)

    distances[which(distances$date == d), 2] <- mahalanobis_distance(
      data[between(dates, d - days(width), d - days(1)), ],
      data[between(dates, d + days(1), d + days(width)), ]
    )
  }

  distances
}