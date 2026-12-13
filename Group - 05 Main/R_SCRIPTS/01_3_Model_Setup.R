#Member 1 model setup 

library(readr)
library(dplyr)

spotify_data <- read_csv("Data/spotify_data_RStudio_processed_for_modeling.csv")
spotify_data <- spotify_data %>%
  
mutate(
  streaming_performance = factor(streaming_performance, levels = c("Other","High")),
  genre = factor(genre), country = factor(country), label = factor(label),
  release_day_of_week = factor(release_day_of_week),key_name = factor(key_name),
  mode_name =factor(mode_name), explicit = as.numeric(explicit)
)

#row-level split 80:20 
split_file <- "Outputs/Split_indices.csv"

if(file.exists(split_file)) {
  split_map <- read_csv(split_file, show_col_types = FALSE)
  train_rows <- split_map$row_number[split_map$split == "Training"]
  test_rows <- split_map$row_number [split_map$split == "Testing"]
} else {
  set.seed(42)
  train_rows <- unlist(lapply(levels(spotify_data$streaming_performance), function(class_value) {
    rows <- which(spotify_data$streaming_performance == class_value)
    sample(rows, size = floor(0.80*length(rows)))
  }))
  train_rows <- sort(train_rows)
  test_rows <- setdiff(seq_len(nrow(spotify_data)), train_rows)
}
train_data <- spotify_data[train_rows, ]
test_data <- spotify_data[test_rows, ]

saveRDS (list(train_rows=train_rows,test_rows=test_rows), "Outputs/train_test_split.rds")

write.csv(tibble::tibble(dataset = c("Training", "Testing"), rows = c(nrow(train_data), nrow(test_data))), "Outputs/train_test_split_summary.cvs")

numeric_predictors <- c("duration_minutes", "danceability", "energy", "loudness",
                        "instrumentalness", "tempo", "release_year", "release_month", "explicit")
categorical_predictors <- c("genre", "country", "label", "release_day_of_week", "key_name", "mode_name")
model_predictors <- c(numeric_predictors, categorical_predictors)

cat("Shared split created: training =", nrow(train_data), "testing =", nrow(test_data), "\n")
