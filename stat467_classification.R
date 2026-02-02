
library(MASS)
library(caret)


X_all <- nba_data[, sapply(nba_data, is.numeric)]
X_all <- na.omit(X_all)


Pos <- nba_data$Pos3[complete.cases(nba_data[, sapply(nba_data, is.numeric)])]
Pos <- as.factor(Pos)


pca_fit <- prcomp(X_all, center = TRUE, scale. = TRUE)

PC_scores <- as.data.frame(pca_fit$x[, 1:6])
PC_scores$Pos3 <- Pos

summary(PC_scores)


set.seed(123)
train_index <- createDataPartition(PC_scores$Pos3, p = 0.7, list = FALSE)

train_data <- PC_scores[train_index, ]
test_data  <- PC_scores[-train_index, ]


lda_fit <- lda(Pos3 ~ ., data = train_data)


lda_fit


lda_pred <- predict(lda_fit, newdata = test_data)


confusionMatrix(
  data = lda_pred$class,
  reference = test_data$Pos3
)


head(lda_pred$posterior)

