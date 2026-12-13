library(tidyverse)

input_file <- "../Datasets/spotify_data_processed (direct  download from kaggle).csv"
spotify_data <- read_csv(input_file, show_col_types = FALSE)

#data inspection
head(spotify_data)
tail(spotify_data)
dim(spotify_data)
colnames(spotify_data)
str(spotify_data)
summary (spotify_data)

#missing values
missing_values <- colSums(is.na(spotify_data))
print(missing_values)
total_missing <- sum(is.na(spotify_data))
print (total_missing)

#invalid values and inconsistency checking 

quality_checks <- tibble(
  Check = c(
    "Danceability outside 0-1",
    "Energy outside 0-1",
    "Instrumentalness outside 0-1",
    "Explicit values other than 0 or 1",
    "Release month outside 1-12",
    "Non-positive stream counts",
    "Non-positive duration"
  ),
  
  Invalid_Count = c(
    sum(spotify_data$danceability < 0 |
          spotify_data$danceability > 1, na.rm = TRUE),
    
    sum(spotify_data$energy < 0 |
          spotify_data$energy > 1, na.rm = TRUE),
    
    sum(spotify_data$instrumentalness < 0 |
          spotify_data$instrumentalness > 1, na.rm = TRUE),
    
    sum(!spotify_data$explicit %in% c(0, 1), na.rm = TRUE),
    
    sum(spotify_data$release_month < 1 |
          spotify_data$release_month > 12, na.rm = TRUE),
    
    sum(spotify_data$stream_count <= 0, na.rm = TRUE),
    
    sum(spotify_data$duration_ms <= 0, na.rm = TRUE)
  )
)


print(quality_checks)

#existing data types
glimpse (spotify_data)

#categorical variables into factors conversion 
spotify_data <- spotify_data%>%
  mutate(
    genre = as.factor(genre),
    country = as.factor(country),
    label= as.factor(label),
    key_name=as.factor(key_name),
    mode_name=as.factor(mode_name),
    release_day_of_week= as.factor(release_day_of_week)
  )

#explicit remains a binary integer variable 
spotify_data<- spotify_data%>%
  mutate(
    explicit=as.integer(explicit)
  )

#updated data types
str(spotify_data)

#stream count distributes 
summary(spotify_data$stream_count)

Q1 <- quantile(spotify_data$stream_count,0.25)
Q3 <- quantile(spotify_data$stream_count,0.75)
IQR_value <- IQR(spotify_data$stream_count)

lower_bound<- Q1 - 1.5 * IQR_value
upper_bound <- Q3 + 1.5 * IQR_value

# Count potential statistical outliers
outlier_count <- sum(
  spotify_data$stream_count < lower_bound |
    spotify_data$stream_count > upper_bound
)

print(outlier_count)

# Visualize original stream counts
hist(
  spotify_data$log_stream_count,
  main = "Distribution of Stream Counts",
  xlab = " Log Stream Count",
  col= "lightgreen"
)

#newly adding feature for the streaming performance 
#making the numerical streaming performance into categorical binary variable
spotify_data <- spotify_data %>%
  mutate(
    streaming_performance = factor(
      if_else(stream_count >= 9000, "High", "Other"),
      levels = c("Other", "High")
    )
  )

# category frequencies
table(spotify_data$streaming_performance)

# category percentages
prop.table(
  table(spotify_data$streaming_performance)
) * 100

# 11. feature selection 
# Retain only the 21 variables required 

spotify_modeling_dataset <- spotify_data %>%
  select(
    track_id,
    track_name,
    artist_name,
    genre,
    duration_minutes,
    danceability,
    energy,
    key_name,
    loudness,
    mode_name,
    instrumentalness,
    tempo,
    country,
    explicit,
    label,
    release_year,
    release_month,
    release_day_of_week,
    stream_count,
    log_stream_count,
    streaming_performance
  )


# 12. Updated data set validation
# final dimensions
dim(spotify_modeling_dataset)


colnames(spotify_modeling_dataset)


str(spotify_modeling_dataset)


sum(is.na(spotify_modeling_dataset))


sum(duplicated(spotify_modeling_dataset))


sum(duplicated(spotify_modeling_dataset$track_id))

table(spotify_modeling_dataset$streaming_performance)

summary(spotify_modeling_dataset)
View(spotify_modeling_dataset)



# Create data folder
dir.create("Data", showWarnings = FALSE)

# Save the prepared data set as CSV
output_file <- "Data/spotify_data_RStudio_processed_for_modeling.csv"

write_csv( 
  spotify_modeling_dataset,
  output_file
)

# file location
print(normalizePath(output_file, mustWork = FALSE))

# Import the exported CSV again
updated_dataset <- read_csv(
  output_file,
  show_col_types = FALSE
)


dim(updated_dataset)

colnames(updated_dataset)


