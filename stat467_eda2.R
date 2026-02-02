
df <- read_excel("nba_playoffs_2016.xlsx")


dim(df)
str(df)


df_withoutna <- na.omit(df)


numeric_cols <- c("PTS", "AST", "TRB", "STL", "BLK", "MP", "Age", "FG%")
df_numeric <- df_withoutna[, numeric_cols]




stats_matrix <- as.matrix(df[1:3, c("PTS", "AST", "TRB")])
rownames(stats_matrix) <- df$Player[1:3]

print("Player Statistics Matrix (A):")
print(stats_matrix)


stats_matrix[,3]


t_stats <- t(stats_matrix)
print("Transpose of A (t(A)):")
print(t_stats)


SSCP_players <- stats_matrix %*% t(stats_matrix)
print("A %*% t(A) Result:")
print(SSCP_players)

SSCP_vars <- t(stats_matrix) %*% stats_matrix
print("t(A) %*% A (Related to variable covariance):")
print(SSCP_vars)

det(stats_matrix)



cor_mat_all <- cor(df_numeric)
ev <- eigen(cor_mat_all)

print("Eigenvalues (Variance explained by each new component):")

print(ev$values) 

print("Eigenvectors (Loadings/Directions of the new components):")
print(ev$vectors)



summary(df)


colMeans(df_numeric)


var(df_numeric)


cor(df_numeric)



install.packages("mosaic")
library(mosaic)

favstats(PTS ~ Pos, data = df) 


library(RColorBrewer)
mypalette_set3 <- brewer.pal(8, "Set3")
mypalette_spectral <- brewer.pal(5, "Spectral")


t_pos <- table(df$Pos)
par(bg = "#F8F8FF")
barplot(t_pos, main="Distribution of Player Positions", 
        xlab="Position", ylab="Frequency", 
        col=mypalette_set3, border="white")



par(mfrow=c(2,2)) 
hist(df$PTS, main="Histogram: Points (PTS)", xlab="PTS", col="darkmagenta")


hist(df$PTS, main="Histogram: PTS (Scott Breaks)", xlab="PTS", col="darkmagenta", breaks="Scott")


hist(df$MP, main="Histogram: Minutes Played (MP)", xlab="Minutes", col="orange")


hist(df$MP, main="Density Estimate: Minutes Played", xlab="Minutes", 
     col="mistyrose", border="white", prob=TRUE)
lines(density(df$MP), col="red", lwd=2)

par(mfrow=c(1,1)) 



par(mfrow=c(1,3))
boxplot(df$PTS, main="Boxplot: PTS", col=mypalette_set3[1], ylab="Count")
boxplot(df$AST, main="Boxplot: AST", col=mypalette_set3[2])
boxplot(df$TRB, main="Boxplot: TRB", col=mypalette_set3[3])


par(mfrow=c(1,1))
boxplot(PTS ~ Pos, data=df, 
        main="Points Distribution by Position", 
        xlab="Position", ylab="Points Per Game (PTS)", 
        col=mypalette_spectral, names=c("C","PF","PG","SF","SG"))



plot(PTS ~ MP, data=df,
     xlab="Minutes Played (MP)", ylab="Points (PTS)",
     main="Scatter Plot: Minutes vs. Points", 
     pch=19, col=rgb(0,0.4,0.8,0.5), frame=FALSE) 


pairs(df_withoutna[, c("PTS", "AST", "TRB", "MP")],
      main = "Scatterplot Matrix of Key Stats",
      pch = 19, col = rgb(0,0,0,0.3),
      upper.panel = NULL) 
library(corrplot)

M <- cor(df_numeric)
par(bg = "#F8F8FF")
corrplot(M, method="ellipse", type="upper", order="hclust", 
         tl.col="black", tl.srt=45, 
         title="Correlation Structure of NBA Stats", mar=c(0,0,2,0))
corrplot(cor(df_numeric), 
         method = "number", 
         type = "upper", 
         tl.col = "black",  
         tl.srt = 45,     
         number.cex = 0.9,  
         cl.pos = "n")
corrplot(M, 
         method = "color",        
         type = "full",           
         addCoef.col = "black",   
         tl.col = "black",        
         tl.srt = 45,             
         number.cex = 0.8,        
         col = colorRampPalette(c("blue", "cyan", "yellow", "red"))(200), 
         title = "NBA Data Correlation Matrix",
         mar = c(0,0,1,0))

library(lattice)


histogram(~PTS | factor(Pos), data=df, 
          main="Points Distribution Conditioned by Position", xlab="PTS",
          col="steelblue")


xyplot(PTS ~ MP | Pos, data=df, pch=19, alpha=0.5, grid = TRUE,
       main="Minutes vs Points, Conditioned by Position")



library(vcd)

df$AgeGroup <- cut(df$Age, breaks=c(-Inf, 25, Inf), labels=c("Young (<25)", "Veteran (25+)"))


par(bg = "#F8F8FF")
mosaic(~ Pos + AgeGroup, data = df,
       shade = TRUE, legend = TRUE,
       main="Mosaic Plot: Position vs. Age Group Structure")



library(ggplot2)


ggplot(df, aes(x = FGA, y = PTS)) + 
   geom_point(alpha=0.4, color="darkblue") +
   geom_smooth(method="lm", color="red") +
   labs(title = "Relationship between Field Goal Attempts and Points",
        subtitle = "Strong linear relationship indicates efficiency consistency",
        x = "Field Goal Attempts per Game (FGA)", y = "Points (PTS)") +
   theme_minimal()


ggplot(df, aes(x = MP, y = PTS, size = TRB, color = Pos)) + 
   geom_point(alpha = 0.6) +
   scale_size(range = c(1, 10), name="Rebounds (TRB)") + # Adjust bubble sizes
   scale_color_brewer(palette = "Set1") +
   labs(title = "Multivariate Bubble Plot: MP vs PTS vs TRB vs Pos",
        x = "Minutes Played", y = "Points") + 
   theme_minimal()



ggplot(df, aes(x=Pos, y=PTS, fill=Pos)) + 
   geom_violin(trim=FALSE, alpha=0.8) + 
   # Overlay a narrow boxplot inside to show median and quartiles
   geom_boxplot(width=0.1, fill="white", outlier.shape = NA) +
   scale_fill_brewer(palette = "Spectral") +
   labs(title = "Violin Plot: Density of Points scored by Position",
        x = "Position", y = "Points (PTS)") +
   theme_minimal() +
   theme(legend.position = "none")


#=============================================================================

star_data_raw <- df_withoutna[1:10, c("PTS", "AST", "TRB", "STL", "BLK")]
star_data_scaled <- scale(star_data_raw) # Standardizing the data

palette(rainbow(10)) 
stars(star_data_scaled, 
      labels = df$Player[1:10], 
      key.loc = c(13, 1.5), 
      main = "Performance Profiles of Top 10 Players (Star Plot)",
      draw.segments = TRUE, 
      frame.plot = TRUE, cex=0.8)


library(MASS)

parcoord_data <- df_withoutna[1:20, c("PTS", "AST", "TRB", "FG%")]


pos_colors <- as.numeric(factor(df_withoutna$Pos[1:20]))
palette_parcoord <- brewer.pal(5, "Set1")

parcoord(parcoord_data, 
         col = palette_parcoord[pos_colors], # Color lines by position
         var.label = TRUE, 
         lwd = 2,
         main = "Parallel Coordinates: Top 20 Players Profiles")
legend("topright", legend=levels(factor(df$Pos)), fill=palette_parcoord, cex=0.8, title="Pos")



