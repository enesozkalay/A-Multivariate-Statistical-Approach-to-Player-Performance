
library(dplyr)
library(ggplot2)
library(factoextra)


X_all <- nba_data[, sapply(nba_data, is.numeric)]
X_all <- na.omit(X_all)



dim(X_all)
str(X_all)


X_scaled <- scale(X_all)


pca_all <- prcomp(X_scaled, center = TRUE, scale. = TRUE)


summary(pca_all)


fviz_eig(pca_all, addlabels = TRUE)


fviz_pca_var(
  pca_all,
  col.var = "contrib",
  gradient.cols = c("steelblue", "orange", "red"),
  repel = TRUE
)


fviz_pca_ind(
  pca_all,
  geom.ind = "point",
  alpha.ind = 0.6
)

)
loadings_all <- pca_all$rotation
head(loadings_all)
