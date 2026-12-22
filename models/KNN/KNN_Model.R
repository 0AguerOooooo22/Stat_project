# =====================================================
# Fake News Detection - KNN
# Input: Clean_Data.csv
# Output: Figures in figures/
# =====================================================

library(class)

set.seed(42)

# Set Working Directory
setwd("D:/Stat Project/models/KNN")

# 1. Load Data
news <- read.csv("D:/Stat Project/Clean_Data.csv", stringsAsFactors = FALSE)

news$label <- factor(news$label, levels = c("FAKE", "REAL"))

cat("Dataset:", nrow(news), "rows\n")
print(table(news$label))

# 2. Select Features
features <- c(
  "text_length", "title_length", "exclaim",
  "title_caps", "text_words", "text_caps"
)

# 3. Split Data (80% Train - 20% Test)
train_index <- unlist(lapply(levels(news$label), function(x) {
  sample(which(news$label == x),
         round(0.8 * sum(news$label == x)))
}))

train <- news[train_index, ]
test  <- news[-train_index, ]

train_x <- train[, features]
test_x  <- test[, features]

train_y <- train$label
test_y  <- test$label

# 4. Feature Scaling
train_scaled <- scale(train_x)

test_scaled <- scale(
  test_x,
  center = attr(train_scaled, "scaled:center"),
  scale = attr(train_scaled, "scaled:scale")
)

# 5. Evaluation Function
evaluate <- function(pred, name) {
  
  cm <- table(Predicted = pred, Actual = test_y)
  
  TP <- cm["FAKE", "FAKE"]
  FP <- cm["FAKE", "REAL"]
  FN <- cm["REAL", "FAKE"]
  TN <- cm["REAL", "REAL"]
  
  accuracy  <- (TP + TN) / sum(cm)
  precision <- TP / (TP + FP)
  recall    <- TP / (TP + FN)
  f1        <- 2 * precision * recall / (precision + recall)
  
  cat("\n", name, "\n")
  print(cm)
  
  cat("Accuracy :", round(accuracy, 4), "\n")
  cat("Precision:", round(precision, 4), "\n")
  cat("Recall   :", round(recall, 4), "\n")
  cat("F1 Score :", round(f1, 4), "\n")
  
  return(c(accuracy, precision, recall, f1))
}

# 6. KNN Model
knn_pred <- knn(
  train = train_scaled,
  test = test_scaled,
  cl = train_y,
  k = 5
)

knn_results <- evaluate(knn_pred, "KNN (k = 5)")

# 7. Hyperparameter Tuning
k_values <- c(3, 5, 7, 9, 11, 15, 21)

best_k <- 5
best_accuracy <- 0

for (k in k_values) {
  
  pred <- knn(
    train = train_scaled,
    test = test_scaled,
    cl = train_y,
    k = k
  )
  
  acc <- sum(pred == test_y) / length(test_y)
  
  cat("K =", k, "| Accuracy =", round(acc, 4), "\n")
  
  if (acc > best_accuracy) {
    best_accuracy <- acc
    best_k <- k
  }
}

cat("\nBest K:", best_k, "\n")

# 8. Tuned KNN Model
knn_best_pred <- knn(
  train = train_scaled,
  test = test_scaled,
  cl = train_y,
  k = best_k
)

best_results <- evaluate(
  knn_best_pred,
  paste("Tuned KNN (k =", best_k, ")")
)

# 9. Model Comparison
results <- data.frame(
  Model = c("KNN (k=5)", "Tuned KNN"),
  Accuracy = c(knn_results[1], best_results[1]),
  Precision = c(knn_results[2], best_results[2]),
  Recall = c(knn_results[3], best_results[3]),
  F1 = c(knn_results[4], best_results[4])
)

cat("\nModel Comparison:\n")
print(results)
