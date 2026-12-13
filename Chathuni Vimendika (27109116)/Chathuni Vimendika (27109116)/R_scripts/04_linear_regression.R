#Member 04- Linear Regression 


installed.packages("readr")
library(readr)
library(dplyr)
library(broom)
library(car)
library(ggplot2)

#loading the dataset
spotify_data<-read_csv("Data/spotify_data_RStudio_processed_for_modeling.csv",
                       show_col_types = FALSE)

#check the dataset
head(spotify_data)
tail(spotify_data)


#data preparation
spotify_data<-spotify_data %>%
mutate(across(c(genre, country, label,
                release_day_of_week,
                key_name, mode_name),as.factor))

#selecting the variables needed for the model
model_data<-spotify_data %>%
select(log_stream_count,duration_minutes,danceability,energy,loudness,instrumentalness,tempo,
       release_year,release_month,explicit,genre,country,label,release_day_of_week,key_name,
       mode_name,streaming_performance)


#removing incomplete rows
model_data<-na.omit(model_data)

#splitting data into trainning and testing sets

set.seed(42)
group_rows <- split(
  seq_len(nrow(model_data)),
  model_data$streaming_performance
)

train_rows <- unlist(
  lapply(group_rows, function(x) {
    sample(x, size = floor(0.8 * length(x)))
  })
)

test_rows <- setdiff(
  seq_len(nrow(model_data)),
  train_rows
)

train_data <- model_data[train_rows, ]
test_data <- model_data[test_rows, ]

#checking the no of rows
cat("Training rows:", nrow(train_data), "\n")
cat("Testing rows:", nrow(test_data), "\n")

#split indices table 
split_indices <- data.frame(row_number =seq_len(nrow(spotify_data)),
                            split =ifelse( 
                              seq_len(nrow(spotify_data))%in% train_rows,
                              "Training",
                              "Testing"))
write_csv(split_indices,"Outputs/Split_indices.csv")


saveRDS(
  list(train_rows = train_rows, test_rows = test_rows),
  "Outputs/train_test_split.rds")

#build the linear regression model

linear_model <- lm( log_stream_count ~duration_minutes +danceability +energy +
    loudness +instrumentalness +tempo +release_year +release_month +explicit +genre +country +
    label +release_day_of_week +key_name +mode_name,data = train_data)

#displaying model summary
summary(linear_model)

#generating predictions

predictions <- predict(linear_model,newdata = test_data)

actual_values <- test_data$log_stream_count

#evaluate model performance,mean absolute error
mae<-mean(abs(actual_values-predictions))

#root mean squared error
rmse<- sqrt(mean((actual_values-predictions)^2))

#R-squared

r_squared <- 1 -
  sum((actual_values - predictions)^2) /
  sum((actual_values - mean(actual_values))^2)

#baseline RMSE using training mean

baseline_predictions <- rep( mean(train_data$log_stream_count),length(actual_values))

baseline_rmse <- sqrt(mean((actual_values - baseline_predictions)^2))

#displaying results
cat("\nLINEAR REGRESSION RESULTS\n")

cat("MAE:", mae, "\n")
cat("RMSE:", rmse, "\n")
cat("Test R-squared:", r_squared, "\n")
cat("Baseline RMSE:", baseline_rmse, "\n")


#saving model evaluation results
metrics <- data.frame(
  Training_Rows = nrow(train_data),
  Testing_Rows = nrow(test_data),
  MAE = mae,
  RMSE = rmse,
  Test_R_squared = r_squared,
  Baseline_RMSE = baseline_rmse,
  Adjusted_R_squared = summary(linear_model)$adj.r.squared,
  Model_P_Value = pf(
    summary(linear_model)$fstatistic[1],
    summary(linear_model)$fstatistic[2],
    summary(linear_model)$fstatistic[3],
    lower.tail = FALSE
  )
)

write.csv(metrics,"Outputs/linear_regression_metrics.csv", row.names = FALSE)


#saving model coefficients
coefficients<-tidy(linear_model)

write.csv(coefficients,"Outputs/linear_regression_coefficients.csv",row.names = FALSE)


#saving actual and predicted values
prediction_results <- data.frame(
  Actual = actual_values,
  Predicted = predictions,
  Residual = actual_values - predictions)

write.csv(prediction_results,"Outputs/linear_regression_predictions.csv",
  row.names = FALSE)


#checking multicollinearity using VIF
vif_results <- tryCatch(car::vif(linear_model),
  error = function(e) {
    message("VIF could not be calculated: ", e$message)
    NULL
  }
)

if (!is.null(vif_results)) {write.csv(as.data.frame(vif_results),
    "Outputs/linear_regression_vif.csv"
  )
}


#######changed 

#residuals versus fitted values
residual_plot <- ggplot(
  data.frame(
    Fitted = fitted(linear_model),
    Residuals = residuals(linear_model)
  ),
  aes(x = Fitted, y = Residuals)
) +
  geom_point(
    aes(color = Residuals),
    alpha = 0.5,
    size = 1.2 
  )+
  scale_color_gradient2(
    low ="blue",
    mid="purple",
    high = "red",
    midpoint= 0
  )+
  geom_hline(yintercept = 0, color= "darkorange", linetype = "dashed", linewidth = 1) +
  labs(
    title = "Residuals vs Fitted Values",
    x = "Fitted Values",
    y = "Residuals"
  ) +
  theme_minimal()+
  theme(
    plot.title = element_text(
      color = "darkblue",
      face ="bold",
      size =16
    )
  )

ggsave(
  "Images/linear_regression_residuals.png",
  residual_plot,
  width = 8,
  height = 6
)


#normal Q-Q plot
png("Images/linear_regression_qqplot.png",
  width = 800,
  height = 600
)

qqnorm(
  residuals(linear_model),
  main = "Normal Q-Q Plot"
)

qqline(residuals(linear_model), col = "red")

dev.off()


#final output
cat("\nLinear Regression completed!\n")

#check the directory for folders

cat("Check the R_outputs and R_Images folders.\n")












