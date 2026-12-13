# MEMBER 2 - EXPLORATORY DATA ANALYSIS (Base R)

library(readr)
library(dplyr)
library(tidyr)

spotify_data <- read.csv("Data/spotify_data_RStudio_processed_for_modeling.csv", stringsAsFactors = FALSE)

numeric_variables <- c("stream_count", "log_stream_count", "duration_minutes", "danceability", "energy",
                       "loudness", "instrumentalness", "tempo", "release_year", "release_month")

# Descriptive statistics including distribution and skewness information.
stat_rows <- list()
for (col in numeric_variables) {
  x <- spotify_data[[col]]
  m <- mean(x, na.rm = TRUE)
  s <- sd(x, na.rm = TRUE)
  vals <- c(
    mean = m,
    median = median(x, na.rm = TRUE),
    sd = s,
    min = min(x, na.rm = TRUE),
    q1 = as.numeric(quantile(x, 0.25, na.rm = TRUE)),
    q3 = as.numeric(quantile(x, 0.75, na.rm = TRUE)),
    max = max(x, na.rm = TRUE),
    skewness = mean((x - m)^3, na.rm = TRUE) / (s^3)
  )
  stat_rows[[col]] <- data.frame(
    measure = paste0(col, "_", names(vals)),
    value = as.numeric(vals),
    stringsAsFactors = FALSE
  )
}

dir.create("Outputs", showWarnings = FALSE)

descriptive_stats <- do.call(rbind, stat_rows)
write.csv(descriptive_stats, "Outputs/EDA_descriptive_statistics_from_R.csv", row.names = FALSE)

# Category frequency tables.
for (v in c("genre", "country", "label", "release_year", "release_month", "release_day_of_week", "streaming_performance")) {
  tbl <- as.data.frame(table(spotify_data[[v]]), stringsAsFactors = FALSE)
  names(tbl) <- c(v, "track_count")
  tbl <- tbl[order(-tbl$track_count), ]
  write.csv(tbl, paste0("Outputs/EDA_frequency_", v, "_from_R.csv"), row.names = FALSE)
}

# Group comparisons: show median and high-rate as well as mean because streams are highly skewed.
for (v in c("genre", "country", "label", "release_month", "release_year")) {
  groups <- split(spotify_data, spotify_data[[v]])
  group_summary <- do.call(rbind, lapply(names(groups), function(g) {
    df <- groups[[g]]
    data.frame(
      group = g,
      tracks = nrow(df),
      mean_streams = mean(df$stream_count, na.rm = TRUE),
      median_streams = median(df$stream_count, na.rm = TRUE),
      mean_log_streams = mean(df$log_stream_count, na.rm = TRUE),
      high_streaming_rate = mean(df$streaming_performance == "High", na.rm = TRUE) * 100,
      stringsAsFactors = FALSE
    )
  }))
  names(group_summary)[1] <- v
  group_summary <- group_summary[order(-group_summary$high_streaming_rate), ]
  write.csv(group_summary, paste0("Outputs/EDA_group_summary_", v, "_from_R.csv"), row.names = FALSE)
}

# Correlation matrix
corr_vars <- c("stream_count", "log_stream_count", "duration_minutes", "danceability", "energy",
               "loudness", "instrumentalness", "tempo", "release_year", "release_month")
correlation_matrix <- cor(spotify_data[, corr_vars], use = "pairwise.complete.obs")
write.csv(correlation_matrix, "Outputs/EDA_correlation_matrix_from_R.csv", row.names = TRUE)

