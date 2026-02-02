
library(psych)


X_all <- nba_data[, sapply(nba_data, is.numeric)]
X_all <- na.omit(X_all)


R <- cor(X_all)


fa.parallel(
  X_all,
  fa = "fa",
  n.iter = 100,
  show.legend = TRUE,
  main = "Parallel Analysis for Factor Retention"
)

)
fa_fit <- fa(
  X_all,
  nfactors = 6,
  rotate = "varimax",
  fm = "ml"
)


print(fa_fit)


print(fa_fit$loadings, cutoff = 0.4)


fa_fit$communality
