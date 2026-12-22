# ==============================================================================
# 1. تثبيت وتحميل المكتبات المطلوبة تلقائياً
# ==============================================================================
pkgs <- c("rpart", "rpart.plot", "caret", "pROC", "ggplot2")
missing_pkgs <- pkgs[!pkgs %in% installed.packages()[, "Package"]]
if (length(missing_pkgs) > 0) {
  install.packages(missing_pkgs)
}

library(rpart)
library(rpart.plot)
library(caret)
library(pROC)
library(ggplot2)

# ==============================================================================
# 2. قراءة البيانات وتجهيزها وتنفيذ موديل Decision Tree (بدون أي رسومات)
# ==============================================================================
csv_path <- file.path(Sys.getenv("HOME"), "Downloads", "stat.csv")
if (file.exists(csv_path)) {
  df <- read.csv(csv_path, stringsAsFactors = FALSE)
} else if (file.exists("stat.csv")) {
  df <- read.csv("stat.csv", stringsAsFactors = FALSE)
} else {
  message("stat.csv not found. Please select the file...")
  df <- read.csv(file.choose(), stringsAsFactors = FALSE)
}

df$label <- factor(df$label, levels = c("REAL", "FAKE"))
features <- c("text_length", "title_length", "exclaim", "title_caps", "text_words", "text_caps")

dt_data <- na.omit(df[, c(features, "label")])

# تقسيم Train / Test (80% / 20%)
set.seed(42)
train_idx <- createDataPartition(dt_data$label, p = 0.80, list = FALSE)
train_set <- dt_data[train_idx, ]
test_set  <- dt_data[-train_idx, ]

# بناء الشجرة الأولية ثم Pruning باستخدام أفضل CP
set.seed(42)
dt_model <- rpart(
  label ~ .,
  data = train_set,
  method = "class",
  control = rpart.control(cp = 0.001, minsplit = 20, xval = 10)
)

best_cp <- dt_model$cptable[which.min(dt_model$cptable[, "xerror"]), "CP"]
dt_pruned <- prune(dt_model, cp = best_cp)

# التنبؤ على Test Set
pred_class <- predict(dt_pruned, newdata = test_set, type = "class")
pred_prob  <- predict(dt_pruned, newdata = test_set, type = "prob")[, "FAKE"]

# حساب Confusion Matrix و ROC
cm <- confusionMatrix(pred_class, test_set$label, positive = "FAKE")
roc_obj <- roc(
  response = test_set$label,
  predictor = pred_prob,
  levels = c("REAL", "FAKE"),
  quiet = TRUE
)
auc_val <- as.numeric(auc(roc_obj))

# ==============================================================================
# 3. طباعة مقاييس الأداء
# ==============================================================================
cat("\n=== Decision Tree Model Summary ===\n")
cat("Best CP    :", best_cp, "\n")
cat("Train Size :", nrow(train_set), "\n")
cat("Test Size  :", nrow(test_set), "\n")

cat("\n=== Performance Metrics (Test Set) ===\n")
cat("Accuracy          :", round(cm$overall["Accuracy"] * 100, 2), "%\n")
cat("Balanced Accuracy :", round(cm$byClass["Balanced Accuracy"] * 100, 2), "%\n")
cat("Precision (FAKE)  :", round(cm$byClass["Pos Pred Value"] * 100, 2), "%\n")
cat("Recall (FAKE)     :", round(cm$byClass["Sensitivity"] * 100, 2), "%\n")
cat("Specificity (REAL):", round(cm$byClass["Specificity"] * 100, 2), "%\n")
cat("F1-Score (FAKE)   :", round(cm$byClass["F1"] * 100, 2), "%\n")
cat("Cohen's Kappa     :", round(cm$overall["Kappa"], 4), "\n")
cat("ROC-AUC           :", round(auc_val, 4), "\n")

cat("\n=== Confusion Matrix Table ===\n")
print(cm$table)

# ==============================================================================
# 4. الرسومات (Figures) بالترتيب المطلوب
# ==============================================================================

# 1) Feature Distribution (Boxplots clipped at 98th percentile for clarity)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))
for (col in features) {
  upper <- quantile(df[[col]], 0.98, na.rm = TRUE)
  vals  <- pmin(df[[col]], upper)
  boxplot(
    vals ~ df$label,
    main = paste(col, "(98th pct)"),
    col  = c("#2ecc71", "#e74c3c"),
    xlab = "",
    ylab = col
  )
}
par(mfrow = c(1, 1))

# 2) Feature Importance
imp <- sort(dt_pruned$variable.importance, decreasing = FALSE)
par(mar = c(5, 8, 4, 2))
barplot(
  imp,
  horiz = TRUE,
  las   = 1,
  col   = "#3498db",
  main  = "Decision Tree Feature Importance",
  xlab  = "Importance Score"
)
par(mar = c(5, 4, 4, 2) + 0.1)

# 3) Decision Tree Structure
rpart.plot(
  dt_pruned,
  type = 4,
  extra = 104,
  main = "Pruned Decision Tree (Fake vs Real News)"
)

# 4) Decision Tree Structure (Top 3 Levels only for readability)
dt_plot <- rpart(
  label ~ .,
  data = train_set,
  method = "class",
  control = rpart.control(cp = best_cp, minsplit = 20, maxdepth = 3)
)

rpart.plot(
  dt_plot,
  type = 4,
  extra = 104,
  fallen.leaves = TRUE,
  cex = 0.85,
  main = "Pruned Decision Tree - Top 3 Levels (Fake vs Real News)"
)

# 5) ROC Curve
plot(
  roc_obj,
  col  = "#e67e22",
  lwd  = 2,
  legacy.axes = TRUE,
  main = paste0("DT ROC Curve (AUC = ", round(auc_val, 4), ")")
)

# 6) Confusion Matrix Heatmap
cm_df <- as.data.frame(cm$table)
colnames(cm_df) <- c("Predicted", "Actual", "Freq")

p_cm <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = Freq)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = Freq), size = 7, fontface = "bold", color = "black") +
  scale_fill_gradient(low = "#deebf7", high = "#3182bd") +
  labs(
    title = "Confusion Matrix (Decision Tree - Test Set)",
    x = "Predicted Label",
    y = "Actual Label"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(p_cm)

cat("all figures done\n")

