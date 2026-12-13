#split csv file creation 

library(dplyr)
library(readr)

spotify_data <- read.csv("Data/spotify_data_RStudio_processed_for_modeling.csv")

set.seed(42)


group_rows <- split(seq_len(nrow(spotify_data)), spotify_data$streaming_performance)


#slect 80% from each column 

train_rows <- unlist(lapply(group_rows,function(x){sample(x, size = floor(0.8*length(x)))}))

#sort training row numbers
train_rows <- sort(train_rows)

test_rows <- setdiff(seq_len(nrow(spotify_data)), train_rows)

#split indices table 
split_indices <- data.frame(row_number =seq_len(nrow(spotify_data)),
                            split =ifelse( 
                              seq_len(nrow(spotify_data))%in% train_rows,
                              "Training",
                              "Testing"))
dir.create("Outputs", showWarnings = FALSE)

write_csv(split_indices,"Outputs/Split_indices.csv")

cat("Training rows:", length(train_rows),"\n")
cat("Testing rows:", length(test_rows),"\n")
