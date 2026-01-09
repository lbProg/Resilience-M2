library(dplyr)
library(ggplot2)
library(tidyr)
library(ecotraj)
library(vegan)
library(lubridate)
library(ggTimeSeries)

data <- read.csv2("Phytoplankton_Commu.csv")
data <- data |>
  mutate(date = as.Date(Date, format = "%d/%m/%Y"), .before = everything()) |>
  select(-Date)

summary(data) # 196 Genres, 1014 sampling dates

# 25/03/1998 - 29/12/2022

as.period(interval(ymd("1998-03-25"), ymd("2022-12-29")))

calendar <- data.frame(date = seq(ymd("1998-03-25"), ymd("2022-12-29"), "days"))
samplings <- data |>
  select(date) |>
  mutate(sampled = TRUE)

calendar <- calendar |>
  left_join(samplings, by = "date") |>
  replace_na(list(sampled = FALSE))

ggplot_calendar_heatmap(calendar, 'date', 'sampled', monthBorderSize = 0.75) +
  scale_fill_manual(values = c("grey85", "red")) +
  labs(x = "Mois", y = "Jour", fill = "Échantillon") +
  theme_test()

data_long <- data |>
  pivot_longer(-1, names_to = "genus", values_to = "abundance")

ggplot(
  data_long |> filter(genus == "Cryptophyceae"),
  aes(x = date, y = abundance)
) +
  geom_line() +
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y"
  ) +
  theme_bw()

data_hell <- decostand(data[-1], method = "hellinger")
dist_hell <- vegdist(data_hell, "euclidean")

trajs <- defineTrajectories(
  dist_hell,
  sites = rep("st-Anne", nrow(data)),
  times = as.numeric(as.Date(data$Date, format = "%d/%m/%Y"))
)

pcoa <- trajectoryPCoA(trajs, lwd = 2, length = 0.1)

pcoa_data <- data.frame(pcoa$points) |>
  mutate(
    date = as.Date(data$Date, format = "%d/%m/%Y"),
    year = as.factor(year(date)),
    month = as.factor(month(date)),
    .before = everything()
  )

ggplot(pcoa_data, aes(x = X1, y = X2)) +
  geom_path() +
  geom_point(aes(color = month)) +
  facet_wrap(vars(year)) +
  scale_color_viridis_d() +
  theme_bw()

ggplot(pcoa_data, aes(x = date, y = X1)) +
  geom_line() +
  theme_bw()

mahalanobis_distance <- function(group1, group2) {
  n1 <- nrow(group1)
  n2 <- nrow(group2)

  means_1 <- colMeans(group1)
  means_2 <- colMeans(group2)

  d_12 <- abs(means_1 - means_2)

  disp_mat <- 1 / (n1 + n2 - 2) * ((n1 - 1) * cov(group1) + (n2 - 1) * cov(group2))

  D2 <- d_12 %*% disp_mat %*% d_12

  sqrt(D2)
}

g1 <- data.frame(x = c(1, 1, 2, 1), y = c(3, 4, 2, 3), z = c(0, 0, 1, 1))
g2 <- data.frame(x = c(2, 1, 1, 1), y = c(1, 3, 4, 3), z = c(4, 1, 0, 1))

mahalanobis_distance(g1 * 100, g2 * 100)

webster_method <- function(data, width = 2, dates = seq(1, nrow(data))) {
  if (width < 2) stop("Width must be at least 2")

  n <- nrow(data)
  distances <- data.frame(date = dates, dist = rep(0, n))

  for (i in (width + 1):(n - width)) {
    distances[i, 2] <- mahalanobis_distance(data[(i - width):(i - 1), ], data[(i + 1):(i + width), ])
  }

  distances
}

distances <- webster_method(data[-1], width = 4)

data_dist <- pcoa_data |>
  mutate(distance = distances$dist)

data_dist |>
  select(date, X1:X6, distance) |>
  pivot_longer(X1:X6, names_to = "component", values_to = "value") |>
  ggplot(aes(x = date)) +
  geom_line(aes(y = value), color = "grey") +
  geom_line(aes(y = distance / 1E12), color = "red") +
  facet_wrap(vars(component)) +
  scale_y_continuous('PCos', sec.axis = sec_axis(~. * 1E12, name = "Window distance")) +
  theme_bw()

# Mahalanobis distance on the PCos

distances <- webster_method(pcoa_data[, 4:34], width = 10) # Diminishing return on the number of PCos, 20 is good enough (?)

data_dist <- pcoa_data |>
  mutate(distance = distances$dist)

data_dist |>
  select(date, X1:X6, distance) |>
  pivot_longer(X1:X6, names_to = "component", values_to = "value") |>
  ggplot(aes(x = date)) +
  geom_line(aes(y = value), color = "grey") +
  geom_line(aes(y = distance * 3), color = "red") +
  facet_wrap(vars(component)) +
  scale_y_continuous('PCos', sec.axis = sec_axis(~. / 3, name = "Window distance")) +
  theme_bw()

# Constrained clustering : https://search.r-project.org/CRAN/refmans/adespatial/html/constr.hclust.html
