nba_data <- nba_data %>%
  mutate(
    Pos3 = case_when(
      Pos %in% c("PG", "SG") ~ "Guard",
      Pos %in% c("SF", "PF") ~ "Forward",
      Pos == "C" ~ "Center",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(Pos3))

Y <- nba_data %>%
  dplyr::select(PTS, AST, TRB, TOV, `eFG%`)


manova_fit <- manova(
  cbind(PTS, AST, TRB, TOV, `eFG%`) ~ Pos3,
  data = nba_data
)


summary(manova_fit, test = "Wilks")
summary(manova_fit, test = "Pillai")
summary(manova_fit, test = "Hotelling-Lawley")
summary(manova_fit, test = "Roy")


summary.aov(manova_fit)

install.packages("biotools")
library(biotools)
boxM(Y, nba_data$Pos3)


library(MVN)
mvn(Y)








