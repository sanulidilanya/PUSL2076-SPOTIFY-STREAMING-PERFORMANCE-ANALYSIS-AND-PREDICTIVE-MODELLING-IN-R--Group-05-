# MEMBER 5 - BINARY LOGISTIC REGRESSION: High vs Other (additional column added during the data preparation)

library(readr)
library(dplyr)
library (broom)
library(pROC)
library(ggplot2)
install.packages("pROC")

spotify_data <- read.csv("Data/spotify_data_RStudio_processed_for_modeling.csv", stringsAsFactors = FALSE)
for (col in c("genre", "country", "label", "release_day_of_week", "key_name", "mode_name")) {
  spotify_data[[col]] <- factor(spotify_data[[col]])
}
spotify_data$streaming_performance <- factor(spotify_data$streaming_performance, levels = c("Other", "High"))
spotify_data$explicit <- as.numeric(spotify_data$explicit)

split_info <- readRDS("Outputs/train_test_split.rds")
train_data <- spotify_data[split_info$train_rows, ]
test_data <- spotify_data[split_info$test_rows, ]

logistic_model <- glm(
  streaming_performance ~ duration_minutes + danceability + energy + loudness + instrumentalness + tempo +
    release_year + release_month + explicit + genre + country + label + release_day_of_week + key_name + mode_name,
  data = train_data,
  family = binomial(link = "logit")
)

prob_high <- predict(logistic_model, newdata = test_data, type = "response")
y_true <- ifelse(test_data$streaming_performance == "High", 1, 0)

# ROC-AUC calculation in Base R
r <- rank(prob_high)
n1 <- sum(y_true == 1)
n0 <- sum(y_true == 0)
auc_val <- (sum(r[y_true == 1]) - n1 * (n1 + 1) / 2) / (n1 * n0)

# function for classification metrics
calc_metrics <- function(actual_fac, probs, cutoff) {
  pred_fac <- factor(ifelse(probs >= cutoff, "High", "Other"), levels = c("Other", "High"))
  TP <- sum(actual_fac == "High" & pred_fac == "High")
  TN <- sum(actual_fac == "Other" & pred_fac == "Other")
  FP <- sum(actual_fac == "Other" & pred_fac == "High")
  FN <- sum(actual_fac == "High" & pred_fac == "Other")
  acc <- (TP + TN) / (TP + TN + FP + FN)
  prec <- ifelse(TP + FP == 0, 0, TP / (TP + FP))
  rec <- ifelse(TP + FN == 0, 0, TP / (TP + FN))
  f1 <- ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))
  list(
    cm = table(Actual = actual_fac, Predicted = pred_fac),
    metrics = data.frame(
      threshold = cutoff, accuracy = acc, precision = prec,
      recall = rec, f1_score = f1, roc_auc = auc_val,
      stringsAsFactors = FALSE
    )
  )
}

#Default 0.50 cut-off
res_05 <- calc_metrics(test_data$streaming_performance, prob_high, 0.50)
write.csv(as.data.frame.matrix(res_05$cm), "Outputs/logistic_regression_confusion_matrix_050_from_R.csv", row.names = TRUE)

#Youden's J tuned cut-off on training data (sensitivity analysis)
train_prob <- predict(logistic_model, newdata = train_data, type = "response")
train_y <- ifelse(train_data$streaming_performance == "High", 1, 0)
ord_tr <- order(train_prob, decreasing = TRUE)
tpr_tr <- cumsum(train_y[ord_tr]) / sum(train_y == 1)
fpr_tr <- cumsum(1 - train_y[ord_tr]) / sum(train_y == 0)
youden_cutoff <- train_prob[ord_tr][which.max(tpr_tr - fpr_tr)]

res_youden <- calc_metrics(test_data$streaming_performance, prob_high, youden_cutoff)
write.csv(as.data.frame.matrix(res_youden$cm), "Outputs/logistic_regression_confusion_matrix_tuned_from_R.csv", row.names = TRUE)

all_metrics <- rbind(
  cbind(setting = "Default (0.50)", res_05$metrics),
  cbind(setting = "Youden Tuned", res_youden$metrics)
)
write.csv(all_metrics, "Outputs/logistic_regression_metrics_from_R.csv", row.names = FALSE)

# Coefficients table
coef_mat <- summary(logistic_model)$coefficients
coef_df <- data.frame(
  term = rownames(coef_mat),
  estimate = coef_mat[, 1],
  std_error = coef_mat[, 2],
  z_value = coef_mat[, 3],
  p_value = coef_mat[, 4],
  odds_ratio = exp(coef_mat[, 1]),
  stringsAsFactors = FALSE
)
write.csv(coef_df, "Outputs/logistic_regression_coefficients_from_R.csv", row.names = FALSE)

# ROC Curve plot
ord <- order(prob_high, decreasing = TRUE)
y_ord <- y_true[ord]
tpr <- c(0, cumsum(y_ord) / n1)
fpr <- c(0, cumsum(1 - y_ord) / n0)
png("Images/logistic_regression_roc_glm.png", width = 800, height = 700, res = 120)
plot(fpr, tpr, type = "l", col = "cyan", lwd = 2,
     main = paste0("Binary Logistic Regression ROC Curve (AUC = ", round(auc_val, 3), ")"),
     xlab = "False positive rate", ylab = "True positive rate")
abline(0, 1, lty = 2, col = "red")

dev.off()

cat("Logistic regression complete.\n")
print(all_metrics)
