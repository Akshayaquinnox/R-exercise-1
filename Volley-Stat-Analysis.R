
library(corrplot)
library(ggplot2)
library(tidyverse)
library(dplyr)
library(GGally)
library(MASS)
library(mice)

#1. loading the data and check for missing values

setwd(getwd())
matchstatsdata <- read.csv("DataSet/matchStats.csv",header = TRUE,  sep = ";",dec = ".")

#2 NA Values
colSums(is.na(matchstatsdata))   
#NA columns: Receptions.Home,Set4.Home,Set4.Away,Set5.Home,Set5.Away 

#MNAR:Set4,Set5----------Values Depend on previous 3 sets
#MCAR:Receptions.Home----Value does not depend on any variables

#3 IMPUTATION

#since the matches were not played in set4 and set5 replacing NA values to 0

sets_mnar <- c("Set4.Home","Set4.Away","Set5.Home","Set5.Away")

matchstatsdata[sets_mnar] <- lapply(matchstatsdata[sets_mnar],
                                    function(x) ifelse(is.na(x), 0, x))
colSums(is.na(matchstatsdata))


# Select only numeric variables for imputation model
num_data <- matchstatsdata[, sapply(matchstatsdata, is.numeric)]

# Run multiple imputation with PMM
# Predictive Mean Matching preserves realistic values for continuous variables
imputation_model <- mice(num_data, 
            m = 5,          # number of imputed datasets
            method = "pmm", # predictive mean matching
            seed = 123)
imputed_data <- complete(imputation_model, 1)   # choose imputed dataset 1
matchstatsdata$Receptions.Home <- imputed_data$Receptions.Home

#4.
# Adding column Home.Team_won to indicate whether the home team won 
matchstatsdata$Home.Team_won <- ifelse(matchstatsdata$Home.Team == matchstatsdata$Winner, 1, 0)

#5.outlier detection for all non-numeric variable

ggplot(matchstatsdata,aes(x=Kills.Home,y=Home.Team))+geom_boxplot() 
ggplot(matchstatsdata,aes(x=Blocks.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Set1.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Set2.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Set3.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Set4.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Set5.Home,y=Home.Team))+geom_boxplot()
ggplot(matchstatsdata,aes(x=Kills.Home,y=Home.Team))+geom_boxplot() 
num_cols <- names(matchstatsdata)[sapply(matchstatsdata, is.numeric)]

sapply(num_cols, function(col) {
  print(
    ggplot(matchstatsdata, aes(x = .data[[col]], y = Home.Team)) +
      geom_boxplot() +
      ggtitle(col) +
      theme_bw()
  )
})


#correlation
# df_num=matchstatsdata[, sapply(matchstatsdata, is.numeric)]
# cormatrix <- cor(df_num, use = "pairwise.complete.obs")
# cormatrix
# corrplot(cormatrix, method = "color")



#normality Detection for one variable Opponents.Errors.Away
q_empirical <- sort(matchstatsdata$Opponents.Errors.Away)
j_star <- (1:length(q_empirical) - 0.5) / length(q_empirical)
q_theoretical <- qnorm(j_star)

plot(q_theoretical, q_empirical,
     xlab="Theoretical Quantiles",
     ylab="Empirical Quantiles")


abline(lm(q_empirical ~ q_theoretical), col="red")

shapiro.test(q_empirical)

#Normality of Reception.Away and Total Points
ggplot(matchstatsdata, aes(x = Receptions.Away, y = Total.Points.Home)) +
  geom_point(color = "steelblue", alpha = 0.7) +
  geom_smooth(method = "lm", se = FALSE, color = "red") +
  labs(title = "Relationship: Away Reception vs Home Total Points",
       x = "Receptions (Away)",
       y = "Total Points (Home)")


#applying normal distribution to all numeric columns
numeric_cols <- matchstatsdata[, sapply(matchstatsdata, is.numeric)]
par(mar = c(4, 3, 2, 2))
layout(matrix(1:8, ncol = 4, nrow = 2))
sapply(colnames(numeric_cols), function(x) {
  vec <- na.omit(numeric_cols[[x]])  # extract numeric vector and remove NAs
  
  qqnorm(vec, main = x, pch = 19, cex.lab = 1.5, cex.main = 1.5, ylab = "")
  qqline(vec, lwd = 2, col = "red")
  
})


#EDA


winner_counts <- sort(table(matchstatsdata$Winner), decreasing = TRUE)

barplot(winner_counts,
        col = "steelblue",
        las = 2,
        cex.names = 0.8,
        main = "Winner Stats (Sorted)",
        xlab = "Teams",
        ylab = "Number of Wins")

text(x = seq_along(winner_counts),
     y = winner_counts,
     labels = winner_counts,
     pos = 3, cex = 0.8)



loser_df <- as.data.frame(table(matchstatsdata$Loser))
colnames(loser_df) <- c("Team", "Losses")

ggplot(loser_df, aes(x = reorder(Team, Losses), y = Losses)) +
  geom_col(fill = "tomato") +
  geom_text(aes(label = Losses), vjust = -0.3, size = 3) +
  labs(title = "Loser Stats",
       x = "Team",
       y = "Number of Losses") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


home_win_counts <- matchstatsdata %>%
  group_by(Home.Team) %>%
  summarise(HomeWins = sum(Home.Team_won))

# Home_team win count
ggplot(home_win_counts, aes(x = reorder(Home.Team, HomeWins), y = HomeWins)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = HomeWins), vjust = -0.3) +
  labs(title = "Home Team Win Counts",
       x = "Home Team",
       y = "Number of Home Wins") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#Home_team loss count
home_loss_counts <- matchstatsdata %>%
  group_by(Home.Team) %>%
  summarise(HomeLosses = sum(Home.Team_won == 0))

ggplot(home_loss_counts, aes(x = reorder(Home.Team, HomeLosses), y = HomeLosses)) +
  geom_col(fill = "tomato") +
  geom_text(aes(label = HomeLosses), vjust = -0.3) +
  labs(title = "Home Team Loss Counts",
       x = "Home Team",
       y = "Number of Home Losses") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

#comparing home team win and loss
home_compare <- home_win_counts %>%
  left_join(home_loss_counts, by = "Home.Team")


home_compare_long <- home_compare %>%
  pivot_longer(cols = c(HomeWins, HomeLosses),
               names_to = "Result",
               values_to = "Count")


ggplot(home_compare_long, aes(x = Home.Team, y = Count, fill = Result)) +
  geom_col(position = "dodge") +
  labs(title = "Home Wins vs Home Losses",
       x = "Home Team",
       y = "Count",
       fill = "Result") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



#set3.Away 
#homecountry is Argentina has outlier 37 which can be genuine but was a long match
#homecountry is Poland has outlier has lowest 14 which can be genuine 
#homecountry is Turkey has outlier 22 and 29 which can be genuine
#homecountry is slovenia has outlier 22 and 29 which can be genuine

#Reception.Away
#lowest reception is serbia and they lost the game

#reception.Home
#Usa has highest 87 and they won against IRAN

#Digs.Away
# Serbia digs.away has highest of 106 digs still serbia lost slovania
#Serbia digs.away has lowest of 29 still serbia lost
