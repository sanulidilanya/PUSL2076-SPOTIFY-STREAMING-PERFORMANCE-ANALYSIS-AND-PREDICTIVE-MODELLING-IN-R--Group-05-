#Data visualizations section

library(readr)
library(dplyr)
library(ggplot2)

# Read the prepared data set
input_file <- "Data/spotify_data_RStudio_processed_for_modeling.csv"
if (!file.exists(input_file)) {
  stop("Dataset not found. Check that the CSV is inside the data folder and that the project is open.")
}

spotify_data <- read_csv(input_file, show_col_types = FALSE)

# Check if columns are available
needed_columns <- c(
  "stream_count", "log_stream_count", "genre", "streaming_performance",
  "country", "label", "danceability", "duration_minutes", "energy",
  "loudness", "instrumentalness", "tempo", "release_year", "release_month"
)
missing_columns <- setdiff(needed_columns, names(spotify_data))
if (length(missing_columns) > 0) {
  stop(paste("Missing columns:", paste(missing_columns, collapse = ", ")))
}

# Check if output folder is available
if (!dir.exists("Images")) {
  dir.create("Images", recursive = TRUE)
}

# 1. Distribution of original stream counts
upper_limit <- quantile(spotify_data$stream_count, 0.99, na.rm = TRUE)
plot1 <- ggplot(spotify_data, aes(x = stream_count)) +
  geom_histogram(bins = 60, fill = "maroon") +
  coord_cartesian(xlim = c(0, upper_limit)) +
  labs(
    title = "Distribution of Track Streams",
    subtitle = "Display limited to the 99th percentile; records are not removed",
    x = "Stream count", y = "Number of tracks"
  ) +
  theme_minimal()

ggsave("Images/01_stream_count_distribution(Visualization).png", plot1, width = 8, height = 5, dpi = 220)

# 2. Distribution after log transformation
plot2 <- ggplot(spotify_data, aes(x = log_stream_count)) +
  geom_histogram(bins = 50, fill = "darkcyan", colour = "white") +
  labs(
    title = "Distribution of Log-Transformed Stream Counts",
    x = "Log of stream count", y = "Number of tracks"
  ) +
  theme_minimal()

ggsave("Images/log_stream_distribution (Visualization).png", plot2, width = 8, height = 5, dpi = 220)

# 3. Median log streams for each genre
genre_summary <- spotify_data %>%
  group_by(genre) %>%
  summarise(median_log_streams = median(log_stream_count, na.rm = TRUE), .groups = "drop")

plot3 <- ggplot(genre_summary, aes(x = reorder(genre, median_log_streams), y = median_log_streams)) +
  geom_col(fill = "navyblue") +
  coord_flip() +
  labs(title = "Median Log Streams by Genre", x = "Genre", y = "Median log stream count") +
  theme_minimal()

ggsave("Images/genre_median_log_stream (Visualization).png", plot3, width = 8, height = 5, dpi = 220)

# 4. Percentage of high-streaming tracks in each genre
high_genre <- spotify_data %>%
  group_by(genre) %>%
  summarise(high_rate = mean(streaming_performance == "High", na.rm = TRUE) * 100, .groups = "drop")

plot4 <- ggplot(high_genre, aes(x = reorder(genre, high_rate), y = high_rate)) +
  geom_col(fill = "darkorange") +
  coord_flip() +
  labs(title = "High-Streaming Tracks by Genre", x = "Genre", y = "High-streaming tracks (%)") +
  theme_minimal()

ggsave("Images/high_rate_genre (visualization).png", plot4, width = 8, height = 5, dpi = 220)

# 5. Average log streams for each country
country_summary <- spotify_data %>%
  group_by(country) %>%
  summarise(mean_log_streams = mean(log_stream_count, na.rm = TRUE), .groups = "drop")

plot5 <- ggplot(country_summary, aes(x = reorder(country, mean_log_streams), y = mean_log_streams)) +
  geom_col(fill = "seagreen") +
  coord_flip() +
  labs(title = "Mean Log Streams by Country", x = "Country", y = "Mean log stream count") +
  theme_minimal()

ggsave("Images/country_mean_log (visualization).png", plot5, width = 8, height = 5, dpi = 220)

# 6. Median log streams for each record label
label_summary <- spotify_data %>%
  group_by(label) %>%
  summarise(median_log_streams = median(log_stream_count, na.rm = TRUE), .groups = "drop")

plot6 <- ggplot(label_summary, aes(x = reorder(label, median_log_streams), y = median_log_streams)) +
  geom_col(fill = "mediumpurple") +
  coord_flip() +
  labs(title = "Median Log Streams by Record Label", x = "Record label", y = "Median log stream count") +
  theme_minimal()

ggsave("Images/06_label_median_log (visualization).png", plot6, width = 8, height = 5, dpi = 220)

# 7. Danceability and log streams, using a reproducible sample
set.seed(42)
scatter_sample <- slice_sample(spotify_data, n = min(5000, nrow(spotify_data)))

plot7 <- ggplot(scatter_sample, aes(x = danceability, y = log_stream_count)) +
  geom_point(alpha = 0.25, colour = "purple") +
  labs(
    title = "Danceability and Log Streaming Count",
    subtitle = "Random sample of up to 5,000 tracks",
    x = "Danceability", y = "Log stream count"
  ) +
  theme_minimal()

ggsave("Images/danceability_logstreams (visualization).png", plot7, width = 8, height = 5, dpi = 220)

# 8. Correlation heatmap

numeric_data <- spotify_data %>%
  select(
    log_stream_count,
    duration_minutes,
    danceability,
    energy,
    loudness,
    instrumentalness,
    tempo,
    release_year,
    release_month
  )

# Calculate correlations
cor_matrix <- cor(numeric_data, use = "pairwise.complete.obs")

# Save the heatmap as a PNG image
png(
  "Images/correlation_heatmap (visualization).png",
  width = 3000,
  height = 2400,
  res = 300
)

# Set chart margins
par(mar = c(10, 10, 5, 2))

# Draw the heatmap
number_vars <- ncol(cor_matrix)

image(
  x = 1:number_vars,
  y = 1:number_vars,
  z = cor_matrix,
  zlim = c(-1, 1),
  col = colorRampPalette(c("red", "white", "blue"))(100),
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Correlation Matrix of Numerical Variables"
)

# Add variable names
axis(1, at = 1:number_vars, labels = colnames(cor_matrix),
     las = 2, cex.axis = 0.8)

axis(2, at = 1:number_vars, labels = rownames(cor_matrix),
     las = 2, cex.axis = 0.8)

# Add correlation values
text(
  expand.grid(x = 1:number_vars, y = 1:number_vars),
  labels = round(as.vector(cor_matrix), 2),
  cex = 0.8
)

# Finish saving the image
dev.off()

# 9. Median log streams by release year
year_summary <- spotify_data %>%
  group_by(release_year) %>%
  summarise(median_log_streams = median(log_stream_count, na.rm = TRUE), .groups = "drop")

plot9 <- ggplot(year_summary, aes(x = release_year, y = median_log_streams)) +
  geom_line(colour = "steelblue") +
  geom_point(colour = "blue") +
  scale_x_continuous(breaks = sort(unique(year_summary$release_year))) +
  labs(title = "Median Log Streams by Release Year", x = "Release year", y = "Median log stream count") +
  theme_minimal()

ggsave("Images/release_year_trend (visualization).png", plot9, width = 8, height = 5, dpi = 220)

# 10. Average log streams by release month
month_summary <- spotify_data %>%
  group_by(release_month) %>%
  summarise(mean_log_streams = mean(log_stream_count, na.rm = TRUE), .groups = "drop")

plot10 <- ggplot(month_summary, aes(x = release_month, y = mean_log_streams)) +
  geom_line(colour = "darkorange") +
  geom_point(colour = "orange") +
  scale_x_continuous(breaks = 1:12) +
  labs(title = "Mean Log Streams by Release Month", x = "Release month", y = "Mean log stream count") +
  theme_minimal()

ggsave("Images/release_month_trend (visualization).png", plot10, width = 8, height = 5, dpi = 220)

cat("Finished: 10 charts have been saved in the Images folder.\n")
