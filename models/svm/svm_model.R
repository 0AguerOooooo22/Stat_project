library(e1071)

set.seed(42)

# 1. Load Data
news <- read.csv("Clean_Data.csv", stringsAsFactors = FALSE)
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

# 4. Evaluation Function
evaluate <- function(model, name) {

  pred <- predict(model, test_x)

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

# 5. Linear SVM
svm_linear <- svm(
  x = train_x,
  y = train_y,
  kernel = "linear",
  scale = TRUE
)

linear_results <- evaluate(svm_linear, "Linear SVM")

# 6. RBF SVM
svm_rbf <- svm(
  x = train_x,
  y = train_y,
  kernel = "radial",
  scale = TRUE
)

rbf_results <- evaluate(svm_rbf, "RBF SVM")

# 7. Hyperparameter Tuning
tuned <- tune.svm(
  x = train_x,
  y = train_y,
  kernel = "radial",
  gamma = c(0.01, 0.05, 0.1, 0.2),
  cost = c(1, 4, 16),
  tunecontrol = tune.control(cross = 5)
)

svm_best <- tuned$best.model

cat("\nBest Parameters:\n")
print(tuned$best.parameters)

best_results <- evaluate(svm_best, "Tuned RBF SVM")

# 8. Model Comparison
results <- data.frame(
  Model = c("Linear SVM", "RBF SVM", "Tuned RBF SVM"),
  Accuracy = c(linear_results[1], rbf_results[1], best_results[1]),
  Precision = c(linear_results[2], rbf_results[2], best_results[2]),
  Recall = c(linear_results[3], rbf_results[3], best_results[3]),
  F1 = c(linear_results[4], rbf_results[4], best_results[4])
)

cat("\nModel Comparison:\n")
print(results)
