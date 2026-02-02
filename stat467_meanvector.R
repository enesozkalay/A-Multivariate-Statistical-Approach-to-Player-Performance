library(tidyverse)
library(MVN)
library(psych)
X <- nba_data %>%
  dplyr::select(PTS, AST, TRB, TOV, `eFG%`) %>%
  na.omit()


n <- nrow(X)
p <- ncol(X)

mu0 <- colMeans(X)
mu0_test <- mu0 + c(1, 0.5, 1, 0.2, 0.2)

xbar <- colMeans(X)
S <- cov(X)
T2 <- n * t(xbar - mu0_test) %*% solve(S) %*% (xbar - mu0_test)
T2

F_stat <- (n - p) / (p * (n - 1)) * T2
p_value <- 1 - pf(F_stat, p, n - p)
F_stat
p_value


alpha <- 0.05
if (p_value < alpha) {
  "H0 reddedilir: Ortalama vekt??r anlaml?? ??ekilde farkl??d??r."
} else {
  "H0 reddedilemez."
}


install.packages("gsl", type = "binary")
install.packages("MVN")
library(gsl)
library(MVN)
mvn(X)


md <- mahalanobis(X, colMeans(X), cov(X))
cutoff <- qchisq(0.99, df = p)
sum(md > cutoff)


plot(md, pch = 19, col = "gray",
     main = "Mahalanobis Distances")
abline(h = cutoff, col = "red", lwd = 2)





