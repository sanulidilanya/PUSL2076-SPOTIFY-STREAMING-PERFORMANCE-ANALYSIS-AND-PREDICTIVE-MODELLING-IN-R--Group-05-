# MEMBER 6 - K-MEANS CLUSTERING - Unsupervised segmentation of tracks by audio characteristics

library(readr)
library(dplyr)
library(ggplot2)
library(cluster)
library(tidyr)

dir.create("outputs",showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)
spotify_data <- read_csv("Data/spotify_data_RStudio_processed_for_modeling.csv", show_col_types = FALSE)
cluster_features <- c("danceability", "energy", "loudness",
                      "instrumentalness", "tempo", "duration_minutes")
cluster_data <- spotify_data %>% select(all_of(cluster_features))
scaled_features <- scale(cluster_data)
set.seed(42)
silhouette_rows <- sample(seq_len(nrow(scaled_features)), min(5000, nrow(scaled_features)))
diagnostics <- data.frame(k = 2:8, sample_inertia = NA_real_,
                          sample_silhouette = NA_real_)
set.seed(42)
for (i in seq_along(diagnostics$k)) {
  k <- diagnostics$k[i]
  km_sample <- kmeans(scaled_features[silhouette_rows, , drop = FALSE],
                      centers = k, nstart = 25, iter.max = 300)
  diagnostics$sample_inertia[i] <- km_sample$tot.withinss
  sil <- cluster::silhouette(km_sample$cluster,
                             dist(scaled_features[silhouette_rows, , drop = FALSE]))
  diagnostics$sample_silhouette[i] <- mean(sil[, "sil_width"])
}
write_csv(diagnostics,"Outputs/kmeans_k_diagnostics_from_R.csv")

#Final K-Means model 

set.seed(42)
kmeans_model <- kmeans(scaled_features, centers = 4, nstart = 25, iter.max = 300)
spotify_data$cluster <- factor(kmeans_model$cluster)

#cluster centers 
centres_scaled <- as.data.frame(kmeans_model$centers)
centres_original<- as.data.frame(scale(centres_scaled,
                                       center = -attr(scaled_features, "scaled:center") / attr(scaled_features, "scaled:scale"),
                                       scale = 1 / attr(scaled_features, "scaled:scale")))
for (v in cluster_features) {
  centres_original[[v]] <- kmeans_model$centers[, v] *
    attr(scaled_features, "scaled:scale")[v] +
    attr(scaled_features, "scaled:center")[v]
}

centres_original$cluster<- factor(seq_len(nrow(centres_original)))
centres_original <- centres_original %>% select(cluster, all_of(cluster_features))
write.csv(centres_original,"Outputs/kmeans_cluster_centres_from_R.csv")

#cluster profile
cluster_profile<- spotify_data %>%
  group_by(cluster)%>%
  summarise(
    tracks = n(),
    mean_danceability = mean(danceability),
    mean_energy = mean(energy),
    mean_loudness = mean(loudness),
    mean_instrumentalness = mean(instrumentalness),
    mean_tempo = mean(tempo),
    mean_duration_minutes = mean(duration_minutes),
    mean_stream_count = mean(stream_count),
    median_stream_count = median(stream_count),
    high_streaming_rate = mean(streaming_performance == "High") * 100,
    .groups = "drop"
  )
write_csv(cluster_profile,"Outputs/kmeans_cluster_profile_from_R.csv")
write_csv(spotify_data %>% select(track_id, cluster),
          "Outputs/kmeans_track_cluster_assignments_from_R.csv")

set.seed(42)
finale_sample<- kmeans(scaled_features[silhouette_rows, , drop = FALSE],
                       centers = 4, nstart = 25, iter.max = 300)
final_sil <- cluster::silhouette(finale_sample$cluster,
                                 dist(scaled_features[silhouette_rows, , drop = FALSE]))
model_summary <- tibble::tibble(
  clusters = 4,
  sample_size_for_silhouette = length(silhouette_rows),
  silhouette_sample = mean(final_sil[, "sil_width"]),
  random_seed = 42,
  nstart = 25,
  features_used = paste(cluster_features, collapse = ", ")
)
write_csv(model_summary, "Outputs/kmeans_model_summary_from_R.csv")

#elbow graph 

p_elbow <- ggplot(diagnostics, aes(x = k, y = sample_inertia)) +
  geom_line(color = "red") + geom_point(color="violet",size = 2) +
  scale_x_continuous(breaks = 2:8) +
  labs(title = "K-Means Elbow Assessment (5,000-row sample)",
       x = "Number of clusters (k)", y = "Within-cluster sum of squares") +
  theme_minimal()
ggsave("Images/kmeans_elbow_from_R.png", p_elbow, width = 7, height = 4.5, dpi = 220)

profile_long<- cluster_profile %>%
select(cluster, mean_danceability, mean_energy, mean_instrumentalness) %>%
pivot_longer(-cluster, names_to = "feature", values_to = "mean_value")  

#audio profile graph 

p_profile<- ggplot(profile_long, aes(x = cluster, y = mean_value, fill = feature)) +
  geom_col(position = "dodge") +  
  scale_fill_manual(values = c(
    "mean_danceability" = "skyblue",
    "mean_energy" = "darkorange",
    "mean_instrumentalness" = "green"
  ))+
  labs(title = "Mean Audio Characteristics by K-Means Cluster",
       x = "Cluster", y = "Mean feature value", fill = "Audio feature") +  
  theme_minimal()  
ggsave("Images/kmeans_audio_profile_from_R.png", p_profile, width = 8, height = 4.8, dpi = 220)

cat("K-Means clustering complete. Four clusters assigned to all tracks.\n")
cat("Mean sample silhouette:", round(mean(final_sil[, "sil_width"]), 4), "\n")
