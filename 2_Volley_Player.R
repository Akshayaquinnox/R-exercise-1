library(ggplot2)
library(tidyverse)
library(dplyr)

#loading the data and check for missing values
setwd(getwd())
playerstatsdata <- read.csv("DataSet/playerStats.csv",header = TRUE,  dec = ".") %>%
  as_tibble()%>%
  mutate(
    TotalErrors = rowSums(select(., ends_with("Errors")))
  )%>%
   mutate(
    Height = as.numeric(str_remove(Height, "cm")))


# ---------------------------------------------------------
# QUESTION 6: Group per country, calculate means, and compare
# ---------------------------------------------------------

# 1. Load the team stats dataset
team_stats <- read.csv("DataSet/teamStats.csv", header = TRUE, dec = ".") %>% as_tibble()

# 2. Create a dictionary to map 3-letter codes to full country names
# This is critical. Without this, the player data and team data cannot communicate.
country_map <- c(
  "TUR" = "Türkiye", "BUL" = "Bulgaria", "POL" = "Poland", 
  "BRA" = "Brazil", "NED" = "Netherlands", "CUB" = "Cuba",
  "ITA" = "Italy", "IRI" = "Iran", "ARG" = "Argentina",
  "UKR" = "Ukraine", "USA" = "USA", "FRA" = "France",
  "GER" = "Germany", "SLO" = "Slovenia", "SRB" = "Serbia",
  "CAN" = "Canada", "JPN" = "Japan", "CHN" = "China"
)

# 3. Translate the team names and calculate the means
player_means_per_country <- playerstatsdata %>%
  # Apply the dictionary to standardise the Team column
  mutate(Team = country_map[Team]) %>%
  # Group the data by the newly standard team names
  group_by(Team) %>%
  # Calculate the mean for every single numeric column (Age, Height, Kills, etc.)
  # na.rm = TRUE ensures that if a player has a blank stat, it doesn't break the math
  summarise(across(where(is.numeric), \(x) mean(x, na.rm = TRUE)))

# 4. Merge the averaged player data with the official team statistics
comparison_data <- player_means_per_country %>%
  inner_join(team_stats, by = "Team") %>%
  # Create a Win Ratio column to make the team stats more comparable
  mutate(Win_Ratio = Won / Total)

# Check the first few rows in the console to verify the merge worked
head(comparison_data)
# 5. Visualize the comparison
ggplot(comparison_data, aes(x = Kills, y = Win_Ratio)) +
  geom_point(color = "darkblue", size = 3) +
  # Add a trend line to see if a correlation actually exists
  geom_smooth(method = "lm", se = FALSE, color = "red", linetype = "dashed") +
  # Add team labels so we can spot the outliers 
  geom_text(aes(label = Team), vjust = -1, size = 3) +
  labs(title = "Do Higher Average Player Kills Equal More Team Wins?",
       subtitle = "Comparing Player Means against Team Win Ratios",
       x = "Average Kills per Player",
       y = "Team Win Ratio") +
  theme_bw() +
  # Expand the y-axis slightly so labels don't get cut off
  coord_cartesian(ylim = c(0, 1.1))

library(ggplot2)
library(tidyverse)
library(dplyr)

# ---------------------------------------------------------
# QUESTION 7: Best and Worst Players per Position
# ---------------------------------------------------------

# Step 1: Filter out inactive players to avoid the "benchwarmer trap"
# We require a player to have at least 1 positive action on the court.
active_players <- playerstatsdata %>%
  filter((Kills + Blocks + Aces + Successful.Receives + Defensive.Receptions) > 0)

# Step 2: Find the Best players (Lowest TotalErrors) per position
best_players <- active_players %>%
  group_by(Position) %>%
  # slice_min pulls the row with the lowest value. 
  # with_ties = FALSE ensures we only get exactly 1 player per position, even if there is a tie.
  slice_min(TotalErrors, n = 1, with_ties = FALSE) %>%
  mutate(Performance = "Best") %>%
  ungroup()

# Step 3: Find the Worst players (Highest TotalErrors) per position
worst_players <- active_players %>%
  group_by(Position) %>%
  # slice_max pulls the row with the highest value.
  slice_max(TotalErrors, n = 1,  with_ties = FALSE) %>%
  mutate(Performance = "Worst") %>%
  ungroup()

# Step 4: Combine them into a single tibble as requested by the assignment
best_worst_tibble <- bind_rows(best_players, worst_players) %>%
  # Arrange alphabetically by Position, then by Performance
  arrange(Position, Performance) %>%
  # Select only the relevant columns so the final output is clean and easy to read
  dplyr::select(Position, Player.Name, Team, TotalErrors, Performance)

# Step 5: Print the final table to the console
print(best_worst_tibble, n = Inf)

# ---------------------------------------------------------
# EXERCISE 3: Volleyball Players Clustering
# ---------------------------------------------------------
# QUESTION 1: Load data and convert Height to numeric

# 1. Force the required data manipulation tools into active memory
library(tidyverse)
library(dplyr)

# 2. Ensure R is looking in the correct folder
setwd(getwd())

# 3. Load the data and mutate the Height column
playerstatsdata <- read.csv("DataSet/playerStats.csv", header = TRUE, dec = ".") %>%
  as_tibble() %>%
  mutate(
    # str_remove deletes the letters "cm"
    # as.numeric forces the remaining text to become a calculable number
    Height = as.numeric(str_remove(Height, "cm"))
  )

# 4. Verification Check
print("Verification: First 10 Height values (should be pure numbers without quotes or 'cm'):")
head(playerstatsdata$Height, 10)


# ---------------------------------------------------------
# QUESTION 2: Find Homogeneous Groups (K-Means Clustering)
# ---------------------------------------------------------

# 1. Load the required clustering visualization tools
library(cluster)
library(factoextra)

# 2. Prepare the Data
cluster_data <- playerstatsdata %>%
  # Explicitly remove Name, Team, and Position as instructed by the assignment
  dplyr::select(-Player.Name, -Team, -Position) %>% 
  # Scale the data so large numbers (like Kills) don't overpower small numbers (like Aces)
  scale() 

# 3. Justify the Number of Clusters
# We use the "Elbow Method" to calculate the optimal mathematical grouping
p1 <- fviz_nbclust(cluster_data, kmeans, method = "wss") +
  labs(title = "Elbow Method: Justifying the Number of Clusters")
print(p1)

# 4. Run the K-Means Algorithm
# We set centers = 5 because volleyball has 5 distinct on-court roles
set.seed(123) # Ensures the random starting points yield the same result every time
km_res <- kmeans(cluster_data, centers = 5, nstart = 25)

# 5. Visualize the Cluster Results
p2 <- fviz_cluster(km_res, data = cluster_data, geom = "point",
                   ellipse.type = "convex", 
                   main = "K-Means Clustering of Volleyball Players (k=5)")
print(p2)

# ---------------------------------------------------------
# QUESTION 3: Compare with DBSCAN Algorithm
# ---------------------------------------------------------

# 1. Load the DBSCAN library
library(dbscan)

# 2. Determine the optimal 'eps' (radius) for DBSCAN
# We generate a kNN distance plot. The optimal eps is typically where 
# the graph has a sharp "knee" or upward bend.
kNNdistplot(cluster_data, k = 5)
# We draw a red line at 4.0, which is approximately where the knee occurs for this data
abline(h = 4.0, col = "red", lty = 2) 

# 3. Run the DBSCAN algorithm
set.seed(123)
db_res <- dbscan(cluster_data, eps = 4.0, minPts = 5)

# 4. Visualize the DBSCAN clusters
p3 <- fviz_cluster(db_res, data = cluster_data, geom = "point", 
                   main = "DBSCAN Clustering of Volleyball Players")
print(p3)

# 5. Print a quick summary of how many players ended up in each cluster
print("DBSCAN Cluster Assignments (0 = Noise):")
print(table(db_res$cluster))


# ---------------------------------------------------------
# QUESTION 4: Analyze Cluster Alignment (Positions & Countries)
# ---------------------------------------------------------
# We use the K-Means results (km_res) because DBSCAN was proven ineffective.

# 1. Attach the K-Means cluster assignments back to the original dataset
analysis_data <- playerstatsdata %>%
  mutate(KMeans_Cluster = km_res$cluster)

# 2. Check alignment with official Positions
print("--- K-MEANS CLUSTERS VS POSITIONS ---")
print(table(analysis_data$KMeans_Cluster, analysis_data$Position))

# 3. Check alignment with official Countries (Teams)
print("--- K-MEANS CLUSTERS VS COUNTRIES ---")
print(table(analysis_data$KMeans_Cluster, analysis_data$Team))