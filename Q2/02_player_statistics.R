## ============================================================
## Exercise 2 - Volleyball Players Statistics
## Unsupervised Learning and Evol. Computation Using R
## ============================================================

## ---- Packages ----
# install.packages(c("dplyr","tidyr","readr","tibble","stringr","ggplot2",
#                     "corrplot","GGally","gridExtra"))
library(dplyr)
library(tidyr)
library(readr)
library(tibble)
library(stringr)
library(ggplot2)
library(corrplot)
library(GGally)
library(gridExtra)

## ------------------------------------------------------------
## 1. Load the dataset
## ------------------------------------------------------------
players <- read_csv("playerStats.csv", show_col_types = FALSE)

names(players) <- make.names(names(players))
glimpse(players)

## ------------------------------------------------------------
## 2. Create a column that sums up all "Errors" columns
## ------------------------------------------------------------
error_cols <- names(players)[str_ends(names(players), "Errors")]
error_cols

players <- players %>%
  mutate(Total.Errors = rowSums(across(all_of(error_cols)), na.rm = TRUE))

## ------------------------------------------------------------
## 3. Convert Height to numeric (e.g. "203cm" -> 203)
## ------------------------------------------------------------
players <- players %>%
  mutate(Height = as.numeric(str_remove(Height, "cm")))

summary(players$Height)

## ------------------------------------------------------------
## 4. (★) Exploratory Data Analysis
## ------------------------------------------------------------

## -- 4.1 Overview of variables --
str(players)
glimpse(players)

# variable types
var_types <- sapply(players, class)
table(var_types)

## -- 4.2 Descriptive statistics --
summary(players)

numeric_vars <- players %>% select(where(is.numeric))

desc_stats <- numeric_vars %>%
  summarise(across(everything(),
                    list(mean = ~mean(.x, na.rm = TRUE),
                         sd   = ~sd(.x, na.rm = TRUE),
                         min  = ~min(.x, na.rm = TRUE),
                         max  = ~max(.x, na.rm = TRUE),
                         median = ~median(.x, na.rm = TRUE)))) %>%
  pivot_longer(everything(),
               names_to = c("variable", "stat"),
               names_pattern = "(.*)_(mean|sd|min|max|median)") %>%
  pivot_wider(names_from = stat, values_from = value)

print(desc_stats, n = Inf)
write_csv(desc_stats, "plots/descriptive_statistics.csv")

## -- 4.3 Visualizations --

# distribution of players per position
p_pos <- ggplot(players, aes(x = Position)) +
  geom_bar(fill = "steelblue") +
  theme_minimal() +
  labs(title = "Number of players per position", x = NULL, y = "Count") +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("plots/players_per_position.png", p_pos, width = 7, height = 5)

# height & age distributions
p_height <- ggplot(players, aes(x = Height)) +
  geom_histogram(bins = 20, fill = "darkorange", color = "white") +
  theme_minimal() + labs(title = "Height distribution")

p_age <- ggplot(players, aes(x = Age)) +
  geom_histogram(bins = 15, fill = "seagreen", color = "white") +
  theme_minimal() + labs(title = "Age distribution")

ggsave("plots/height_age_hist.png",
       arrangeGrob(p_height, p_age, ncol = 2), width = 9, height = 4)

# total errors by position
p_err_pos <- ggplot(players, aes(x = Position, y = Total.Errors, fill = Position)) +
  geom_boxplot(show.legend = FALSE) +
  theme_minimal() +
  labs(title = "Total errors by position", y = "Total Errors", x = NULL) +
  theme(axis.text.x = element_text(angle = 30, hjust = 1))
ggsave("plots/total_errors_by_position.png", p_err_pos, width = 7, height = 5)

# kills vs attacking attempts, colored by position
p_kills <- ggplot(players, aes(x = Attacking.Attempts, y = Kills, color = Position)) +
  geom_point(alpha = 0.7) +
  theme_minimal() +
  labs(title = "Kills vs Attacking Attempts")
ggsave("plots/kills_vs_attempts.png", p_kills, width = 7, height = 5)

## -- 4.4 Correlations --
cor_mat <- cor(numeric_vars, use = "pairwise.complete.obs")

png("plots/correlation_matrix.png", width = 1000, height = 1000, res = 120)
corrplot(cor_mat, method = "color", type = "upper",
         tl.cex = 0.6, tl.col = "black", number.cex = 0.5,
         addCoef.col = NULL, order = "hclust")
dev.off()

# a focused pairs-plot on core offensive/defensive stats
core_vars <- players %>%
  select(Kills, Blocks, Aces, Digs.Per.Match, Attacking.Errors, Total.Errors)

p_pairs <- ggpairs(core_vars) + theme_minimal()
ggsave("plots/pairs_core_vars.png", p_pairs, width = 9, height = 9)

## ------------------------------------------------------------
## 5. Check for uni- and multivariate outliers
## ------------------------------------------------------------

## -- 5.1 Univariate outliers: IQR rule per numeric variable --
iqr_outliers <- function(x) {
  q1 <- quantile(x, 0.25, na.rm = TRUE)
  q3 <- quantile(x, 0.75, na.rm = TRUE)
  iqr <- q3 - q1
  which(x < (q1 - 1.5 * iqr) | x > (q3 + 1.5 * iqr))
}

univariate_outlier_counts <- sapply(numeric_vars, function(x) length(iqr_outliers(x)))
sort(univariate_outlier_counts, decreasing = TRUE)

# visual check via boxplots (z-scored so scales are comparable)
scaled_long <- numeric_vars %>%
  mutate(across(everything(), ~as.numeric(scale(.x)))) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "z")

p_out <- ggplot(scaled_long, aes(x = variable, y = z)) +
  geom_boxplot(outlier.color = "red", outlier.alpha = 0.5) +
  theme_minimal() +
  labs(title = "Standardized variables - univariate outlier check") +
  theme(axis.text.x = element_text(angle = 90, hjust = 1, vjust = 0.5, size = 7))
ggsave("plots/univariate_outliers_boxplots.png", p_out, width = 10, height = 6)

## -- 5.2 Multivariate outliers: Mahalanobis distance --
# Using ALL numeric columns together is problematic here: totals and their
# "Per Match" counterparts are almost perfectly collinear, which makes the
# covariance matrix (numerically) singular. We therefore compute the
# Mahalanobis distance on one representative, non-redundant variable per
# playing phase instead of on the full (highly collinear) variable set.
mv_vars <- c("Age", "Height", "Setting.Errors", "Successful.Receives",
             "Receiving.Errors", "Aces", "Service.Errors", "Blocks",
             "Blocking.Errors", "Defensive.Errors", "Defensive.Receptions",
             "Kills", "Attacking.Errors")

mv_data <- players %>% select(all_of(mv_vars))
keep_idx <- complete.cases(mv_data)
mv_data <- mv_data[keep_idx, ]

center <- colMeans(mv_data)
cov_mat <- cov(mv_data)

mahal <- mahalanobis(mv_data, center = center, cov = cov_mat)
p_val <- pchisq(mahal, df = ncol(mv_data), lower.tail = FALSE)

mv_outliers <- players[keep_idx, ] %>%
  mutate(Mahalanobis = mahal, p_value = p_val) %>%
  filter(p_value < 0.001) %>%
  arrange(desc(Mahalanobis)) %>%
  select(Player.Name, Team, Position, Mahalanobis, p_value)

print(mv_outliers)
write_csv(mv_outliers, "plots/multivariate_outliers.csv")

p_mahal <- ggplot(data.frame(mahal = mahal), aes(x = mahal)) +
  geom_histogram(bins = 30, fill = "purple", alpha = 0.7) +
  geom_vline(xintercept = qchisq(0.999, df = ncol(mv_data)),
             color = "red", linetype = "dashed") +
  theme_minimal() +
  labs(title = "Mahalanobis distances (dashed line = 99.9% chi-sq cutoff)",
       x = "Mahalanobis distance")
ggsave("plots/mahalanobis_distances.png", p_mahal, width = 7, height = 5)

## ------------------------------------------------------------
## 6. Group by country, compute means, compare with teamStats.csv
## ------------------------------------------------------------

# map 3-letter team codes in playerStats to the country names used in teamStats
team_lookup <- c(
  TUR = "Türkiye", BUL = "Bulgaria", POL = "Poland", BRA = "Brazil",
  NED = "Netherlands", CUB = "Cuba", IRI = "Iran", ITA = "Italy",
  ARG = "Argentina", UKR = "Ukraine", GER = "Germany", SLO = "Slovenia",
  SRB = "Serbia", USA = "USA", FRA = "France", CAN = "Canada",
  JPN = "Japan", CHN = "China"
)
# unicode escape used above avoids source-file encoding mismatches with
# the accented "Türkiye" string found in teamStats.csv
team_lookup["TUR"] <- "T\u00fcrkiye"

players <- players %>%
  mutate(Country = team_lookup[Team])

# sanity check: any codes not mapped?
players %>% filter(is.na(Country)) %>% distinct(Team)

player_country_means <- players %>%
  group_by(Country) %>%
  summarise(across(where(is.numeric), ~mean(.x, na.rm = TRUE)), .groups = "drop")

print(player_country_means, n = Inf, width = Inf)
write_csv(player_country_means, "plots/player_country_means.csv")

## -- compare with teamStats.csv --
team_stats <- read_csv("teamStats.csv", show_col_types = FALSE)
names(team_stats) <- make.names(names(team_stats))

comparison <- player_country_means %>%
  select(Country, Kills, Blocks, Aces, Total.Errors) %>%
  inner_join(
    team_stats %>% select(Team, Won, Lost, Point.Ratio),
    by = c("Country" = "Team")
  ) %>%
  arrange(desc(Point.Ratio))

print(comparison, n = Inf)
write_csv(comparison, "plots/player_vs_team_comparison.csv")

p_compare <- ggplot(comparison, aes(x = Point.Ratio, y = Kills, label = Country)) +
  geom_point(color = "steelblue", size = 2) +
  geom_text(vjust = -0.6, size = 3) +
  theme_minimal() +
  labs(title = "Team point ratio (teamStats.csv) vs average kills per player (playerStats.csv)",
       x = "Team Point Ratio", y = "Avg. Kills per Player")
ggsave("plots/team_vs_player_comparison.png", p_compare, width = 7, height = 5)

## ------------------------------------------------------------
## 7. Best / worst player per position (by Total Errors)
## ------------------------------------------------------------

# Note: We use slice_head to break ties arbitrarily. In a real scenario,
# we might look at additional metrics (e.g., sets played) to determine the 'true' best.

best_worst <- players %>%
  group_by(Position) %>%
  filter(Total.Errors == min(Total.Errors) | Total.Errors == max(Total.Errors)) %>%
  mutate(Status = if_else(Total.Errors == min(Total.Errors), "Best", "Worst")) %>%
  # in case of ties keep only one best / one worst per position
  group_by(Position, Status) %>%
  slice_head(n = 1) %>%
  ungroup() %>%
  select(Position, Status, Player.Name, Team, Total.Errors) %>%
  arrange(Position, Status)

print(best_worst, n = Inf)
write_csv(best_worst, "plots/best_worst_players.csv")

cat("\n\nAll outputs (plots + csv tables) were written to the 'plots/' folder.\n")
