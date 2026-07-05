## ============================================================
## Exercise 3 - Volleyball Players Clustering
## Unsupervised Learning and Evol. Computation Using R
## ============================================================

## ---- Packages ----
# install.packages(c("dplyr","tidyr","readr","stringr","ggplot2",
#                     "factoextra","dbscan","cluster","gridExtra"))

setwd("/Users/ramneekkaur/Documents/Paderborn_University/Unsupervised Learning with R/Case Study/Data-20260703") 
library(dplyr)
library(tidyr)
library(readr)
library(stringr)
library(ggplot2)
library(factoextra)
library(dbscan)
library(cluster)
library(gridExtra)

seed <- 0
set.seed(seed)

## ------------------------------------------------------------
## 1. Load the dataset, convert Height to numeric
## ------------------------------------------------------------
players <- read_csv("playerStats.csv", show_col_types = FALSE)
names(players) <- make.names(names(players))

players <- players %>%
  mutate(Height = as.numeric(str_remove(Height, "cm")))

## ------------------------------------------------------------
## 2. (★) Clustering on suitable variables
## ------------------------------------------------------------
## # Remove Player.Name, Team and Position from the clustering variables.
# Per-match statistics are preferred since total values mostly depend on
# playing time rather than player characteristics.
cluster_vars <- players %>%
  select(Age, Height,
         Sets.Per.Match, Receives.Per.Match, Serves.Per.Match,
         Blocks.Per.Match, Digs.Per.Match, Attacks.Per.Match)

# keep only complete cases and remember which rows they correspond to
keep_idx <- complete.cases(cluster_vars)
cluster_vars <- cluster_vars[keep_idx, ]
players_cl   <- players[keep_idx, ]

# standardize (z-score) so that variables on different scales
# (e.g. Height in cm vs. Digs.Per.Match) contribute equally
cluster_scaled <- scale(cluster_vars)

## -- 2.1 Decide on the number of clusters --
set.seed(seed)
p_elbow <- fviz_nbclust(cluster_scaled, kmeans, method = "wss", k.max = 10) +
  labs(title = "Elbow method (within-cluster sum of squares)")
ggsave("plots1/kmeans_elbow.png", p_elbow, width = 6, height = 5)

set.seed(seed)
p_sil <- fviz_nbclust(cluster_scaled, kmeans, method = "silhouette", k.max = 10) +
  labs(title = "Average silhouette width")
ggsave("plots1/kmeans_silhouette.png", p_sil, width = 6, height = 5)

# -> # The elbow and silhouette plots both indicate that k = 5 is a suitable
# choice. It also aligns with the five volleyball positions in the dataset.
k <- 5

## -- 2.2 Run k-means --
set.seed(seed)
km_res <- kmeans(cluster_scaled, centers = k, nstart = 50)

players_cl$kmeans_cluster <- factor(km_res$cluster)

table(players_cl$kmeans_cluster)

## -- 2.3 Visualize k-means clusters --
p_kmeans <- fviz_cluster(km_res, data = cluster_scaled,
                          geom = "point", ellipse.type = "convex",
                          palette = "jco", ggtheme = theme_minimal()) +
  labs(title = paste0("K-means clustering (k = ", k, ") on standardized rate variables"))
ggsave("plots1/kmeans_clusters.png", p_kmeans, width = 7, height = 6)

# cluster profiles: mean of each variable per cluster (on the original scale)
kmeans_profile <- players_cl %>%
  group_by(kmeans_cluster) %>%
  summarise(across(all_of(names(cluster_vars)), mean), n = n(), .groups = "drop")
print(kmeans_profile, width = Inf)
write_csv(kmeans_profile, "plots1/kmeans_cluster_profiles.csv")

## ------------------------------------------------------------
## 3. Compare with DBSCAN
## ------------------------------------------------------------

## -- 3.1 Choose eps via the k-nearest-neighbour distance plot --
p_knn <- kNNdistplot(cluster_scaled, k = 4)
abline(h = 1.5, col = "red", lty = 2)
png("plots1/dbscan_kNNdist.png", width = 700, height = 500)
kNNdistplot(cluster_scaled, k = 4)
abline(h = 1.5, col = "red", lty = 2)
dev.off()

# From the k-NN distance plot, eps = 1.5 appears to be a good choice.
# We set minPts = 4, following a commonly used default.

set.seed(seed)
db_res <- dbscan(cluster_scaled, eps = 1.5, minPts = 4)
players_cl$dbscan_cluster <- factor(db_res$cluster)

table(players_cl$dbscan_cluster)  # cluster "0" = noise points

## -- 3.2 Visualize DBSCAN clusters --
p_dbscan <- fviz_cluster(list(data = cluster_scaled, cluster = db_res$cluster),
                          geom = "point", ellipse = FALSE,
                          palette = "jco", ggtheme = theme_minimal(),
                          main = paste0("DBSCAN (eps = 1.5, minPts = 4) - ",
                                         sum(db_res$cluster == 0), " noise points"))
ggsave("plots1/dbscan_clusters.png", p_dbscan, width = 7, height = 6)

## -- 3.3 Do the results differ? --
comparison_table <- table(KMeans = players_cl$kmeans_cluster,
                           DBSCAN = players_cl$dbscan_cluster)
print(comparison_table)
write.csv(as.data.frame(comparison_table), "plots1/kmeans_vs_dbscan_table.csv",
          row.names = FALSE)

cat("\nNumber of DBSCAN noise points:", sum(db_res$cluster == 0), "out of",
    nrow(players_cl), "players\n")
cat("Number of DBSCAN clusters found (excl. noise):",
    length(unique(db_res$cluster)) - (0 %in% db_res$cluster), "\n")

## ------------------------------------------------------------
## 4. Alignment with positions and countries
## ------------------------------------------------------------

## -- 4.1 K-means vs. Position --
pos_vs_kmeans <- table(Position = players_cl$Position,
                        Cluster  = players_cl$kmeans_cluster)
print(pos_vs_kmeans)
write.csv(as.data.frame(pos_vs_kmeans), "plots1/kmeans_vs_position.csv",
          row.names = FALSE)

p_pos_km <- ggplot(players_cl, aes(x = kmeans_cluster, fill = Position)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "Position composition of each k-means cluster",
       x = "K-means Cluster", y = "Proportion")
ggsave("plots1/kmeans_vs_position.png", p_pos_km, width = 7, height = 5)

## -- 4.2 DBSCAN vs. Position --
pos_vs_dbscan <- table(Position = players_cl$Position,
                        Cluster  = players_cl$dbscan_cluster)
print(pos_vs_dbscan)
write.csv(as.data.frame(pos_vs_dbscan), "plots1/dbscan_vs_position.csv",
          row.names = FALSE)

## -- 4.3 K-means vs. Country/Team --
team_lookup <- c(
  TUR = "T\u00fcrkiye", BUL = "Bulgaria", POL = "Poland", BRA = "Brazil",
  NED = "Netherlands", CUB = "Cuba", IRI = "Iran", ITA = "Italy",
  ARG = "Argentina", UKR = "Ukraine", GER = "Germany", SLO = "Slovenia",
  SRB = "Serbia", USA = "USA", FRA = "France", CAN = "Canada",
  JPN = "Japan", CHN = "China"
)
players_cl <- players_cl %>% mutate(Country = team_lookup[Team])

country_vs_kmeans <- table(Country = players_cl$Country,
                            Cluster = players_cl$kmeans_cluster)
print(country_vs_kmeans)
write.csv(as.data.frame(country_vs_kmeans), "plots1/kmeans_vs_country.csv",
          row.names = FALSE)

p_country_km <- ggplot(players_cl, aes(x = Country, fill = kmeans_cluster)) +
  geom_bar(position = "fill") +
  theme_minimal() +
  labs(title = "K-means cluster composition per country",
       x = NULL, y = "Proportion", fill = "Cluster") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))
ggsave("plots1/kmeans_vs_country.png", p_country_km, width = 9, height = 5)

## -- 4.4 Quantify alignment: cluster purity w.r.t. position --
purity <- pos_vs_kmeans %>%
  as.data.frame() %>%
  group_by(Cluster) %>%
  mutate(prop = Freq / sum(Freq)) %>%
  slice_max(prop, n = 1) %>%
  ungroup()

cat("\nDominant position per k-means cluster (cluster purity):\n")
print(purity)

overall_purity <- purity %>% summarise(purity = weighted.mean(prop, table(players_cl$kmeans_cluster)))
cat("\nOverall (position-based) k-means cluster purity:",
    round(sum(apply(pos_vs_kmeans, 2, max)) / sum(pos_vs_kmeans), 3), "\n")

cat("\n\nAll outputs (plots + csv tables) were written to the 'plots1/' folder.\n")
