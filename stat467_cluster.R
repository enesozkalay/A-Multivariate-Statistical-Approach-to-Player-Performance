
library(dplyr)
library(ggplot2)
library(factoextra)

X_clust <- PC_scores %>%
  dplyr::select(PC1, PC2, PC3, PC4, PC5, PC6)


X_clust_scaled <- scale(X_clust)


fviz_nbclust(
  X_clust_scaled,
  kmeans,
  method = "wss"
) +
  labs(title = "Elbow Method for K-means")


set.seed(123)
kmeans_fit <- kmeans(
  X_clust_scaled,
  centers = 3,
  nstart = 25
)

e
PC_scores$cluster <- factor(kmeans_fit$cluster)

table(PC_scores$cluster)


ggplot(PC_scores, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(alpha = 0.7, size = 2) +
  labs(
    title = "K-means Clustering on PCA Scores",
    x = "PC1",
    y = "PC2",
    color = "Cluster"
  ) +
  theme_minimal()


table(PC_scores$cluster, PC_scores$Pos3)


PC_scores %>%
  group_by(cluster) %>%
  summarise(
    across(starts_with("PC"), mean),
    n = n()
  )




table(PC_scores$cluster)

k4_fit$centers

library(ggplot2)

ggplot(PC_scores, aes(x = PC1, y = PC2, color = cluster)) +
  geom_point(size = 2, alpha = 0.7) +
  labs(
    title = "K-means Clustering on PCA Scores",
    x = "PC1",
    y = "PC2"
  ) +
  theme_minimal()



nba_data_clustered <- nba_data %>%
  mutate(cluster = PC_scores$cluster)

cluster_profiles <- nba_data_clustered %>%
  group_by(cluster) %>%
  summarise(
    PTS = mean(PTS),
    AST = mean(AST),
    TRB = mean(TRB),
    `3PA` = mean(`3PA`),
    BLK = mean(BLK),
    FG_perc = mean(`FG%`)
  )

cluster_profiles



