plot_silhouette <- function(clustering, dist_matrix) {
  silhouettes <- data.frame(n_clusters = seq(1:20), silhouette = rep(0, 20))

  for (i in silhouettes$n_clusters) {
    s <- summary(silhouette(
      cutree(clustering, k = i + 1),
      dist_matrix
    ))$avg.width
    silhouettes$silhouette[i] <- s
  }
  silhouettes$n_clusters <- silhouettes$n_clusters + 1

  print(silhouettes)

  ggplot(silhouettes, aes(x = n_clusters, y = silhouette)) +
    geom_bar(stat = "identity") +
    theme_bw()
}