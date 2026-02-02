invert_pca <- function(pca, community, comps = 1:length(pca$CA$eig)) {
  scale <- sqrt(nrow(community) - 1) * sqrt(pca$CA$eig)
  sites <- pca$CA$u %*% diag(scale)
  species <- pca$CA$v

  reconstruction <- sites[, comps] %*%
    t(species[, comps]) |>
    scale(center = -colMeans(community), scale = FALSE)

  reconstruction[reconstruction < 1E-4] <- 0

  # This is the Hellinger-transformed matrix, not the original community table
  as.data.frame(reconstruction)
}