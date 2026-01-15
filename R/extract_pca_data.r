library(tibble)

extract_pca_data <- function(pca, scaling = 1, ax1 = 1, ax2 = 2) {
  # Fonctions internes
  
  "format_pca_data" <- function(data, name) {
    data %>%
      as.data.frame() %>%
      rename_all(~gsub("V", "PC", .)) %>%
      rownames_to_column(name)
  }
  
  "stretch" <- function(sites, species, ax1, ax2, n) {
    tmp1 <- rbind(c(0, 0), sites[, c(ax1, ax2)])
    D <- dist(tmp1)
    target <- max(D[1:n])
    
    p <- nrow(species)
    tmp2 <- rbind(c(0, 0), species[, c(ax1, ax2)])
    D <- dist(tmp2)
    longest <- max(D[1:p])
    
    target / longest
  }
  
  # Position des sites et espèces sur les axes selon le scaling
  
  pca_eig <- pca$CA$eig
  lambda <- diag(pca_eig)
  n <- nrow(pca$CA$u)
  
  species_sc1 <- pca$CA$v
  species_sc2 <- species_sc1 %*% lambda ^ (0.5)
  
  sites_sc2 <- pca$CA$u * sqrt(n - 1)
  sites_sc1 <- sites_sc2 %*% lambda ^ (0.5)
  
  if (scaling == 1) {
    sites <- sites_sc1
    species <- species_sc1
  } else {
    sites <- sites_sc2
    species <- species_sc2
  }
  
  # Correction de la position des espèces
  
  stretch <- stretch(sites, species, ax1, ax2, n)
  
  species <- species * stretch
  
  # Formatage des sites et espèces en dataframes
  
  sites <- format_pca_data(sites, "sites")
  species <- format_pca_data(species, "species")
  
  # Pourcentages de variance expliqués par chaque axe
  
  s <- summary(pca)
  percent_var <- round(s$cont$importance[2, ] * 100, 2)
  
  list(
    sites = sites,
    species = species,
    percent_var = percent_var
  )
}