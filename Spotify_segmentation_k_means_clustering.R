
# Setup & Load Data

getwd()
setwd("C:/Users/praje/OneDrive/Desktop/Multiple Linear Regression")
getwd()
list.files()

# Read the dataset once, use a single object name
spotify <- read.csv("spotify_churn_dataset - 6276.csv", header = TRUE, stringsAsFactors = FALSE)

str(spotify)
head(spotify)


#SEGMENTATION – K-MEANS CLUSTERING

library(ggplot2)
library(cluster)
library(factoextra)

# Create a dataset for clustering (drop ID + churn)

# Include both categorical and numeric variables
spotify_seg <- spotify %>%
  select(gender, country, subscription_type, device_type,
         age, listening_time, songs_played_per_day,
         skip_rate, ads_listened_per_week, offline_listening)

# Remove missing rows (if any)
spotify_seg <- na.omit(spotify_seg)


# Create dummy variables for categorical features

spotify_dummies <- model.matrix(
  ~ gender + country + subscription_type + device_type - 1,
  data = spotify_seg
)

# Keep numeric variables separately
spotify_numeric <- spotify_seg %>%
  select(age, listening_time, songs_played_per_day,
         skip_rate, ads_listened_per_week, offline_listening)

# Combine dummy + numeric into one clustering matrix
spotify_cluster <- cbind(spotify_dummies, spotify_numeric)


#Scale the data

spotify_scaled <- scale(spotify_cluster)


#Choose number of clusters (Elbow & Silhouette)

fviz_nbclust(spotify_scaled, kmeans, method = "wss") +
  labs(title = "Elbow Method – Optimal K")

fviz_nbclust(spotify_scaled, kmeans, method = "silhouette") +
  labs(title = "Silhouette Method – Optimal K")
# From Elbow method and Silhouette we found that optimal  K = 2 

# Run K-means 

set.seed(123)
k2 <- kmeans(spotify_scaled, centers = 2, nstart = 25)

# Attach cluster labels back to main data
spotify$cluster <- as.factor(k2$cluster)


# Cluster profiles (means of variables by cluster)

aggregate(spotify_cluster, by = list(cluster = k2$cluster), mean)

install.packages("dplyr")
library(dplyr)
# Optional: summary using original data
spotify %>%
  group_by(cluster) %>%
  summarise(
    avg_listening_time = mean(listening_time),
    avg_songs_played_per_day = mean(songs_played_per_day),
    avg_skip_rate = mean(skip_rate),
    avg_ads = mean(ads_listened_per_week),
    avg_offline = mean(offline_listening),
    avg_age = mean(age),
    .groups = "drop"
  )

# Count Free vs Premium vs other by cluster
table(spotify$subscription_type, spotify$cluster)

# to visualize the clusters we need a package factoextra
install.packages("factoextra")
library(factoextra)

#  Visualize clusters in reduced space

fviz_cluster(k2, data = spotify_scaled,
             ellipse.type = "convex",
             ggtheme = theme_minimal(),
             main = "Spotify Listener Segments (K = 2)")
