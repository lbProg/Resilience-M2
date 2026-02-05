invert_pca <- function(pca, community, comps = 1:length(pca$CA$eig)) {
  community_hell <- decostand(community, "hellinger")

  scale <- sqrt(nrow(community_hell) - 1) * sqrt(pca$CA$eig)
  sites <- pca$CA$u %*% diag(scale)
  species <- pca$CA$v

  reconstruction <- sites[, comps] %*%
    t(species[, comps]) |>
    scale(center = -colMeans(community_hell), scale = FALSE)

  reconstruction[reconstruction < 1E-4] <- 0

  # Convert the Hellinger-transformed matrix to the original community table

  as.data.frame(reconstruction**2 * rowSums(community))
}