# load data
mydata <- read.csv("~/Downloads/stat.csv", stringsAsFactors = FALSE)
head(mydata)

# convert label to factor 
mydata$label <- factor(mydata$label, levels = c("FAKE", "REAL"))

features <- c(
  "text_length", "title_length", "exclaim",
  "title_caps", "text_words", "text_caps"
)

mydata <- na.omit(mydata[, c(features, "label")])

mylogit <- glm(
  label ~ text_length + title_length + exclaim +
    title_caps + text_words + text_caps,
  data = mydata,
  family = "binomial"
)

summary(mylogit)
ci_vals <- confint(mylogit)
print(ci_vals)

#  Example: text_length=2500, title_length=60, exclaim=2,
# title_caps=3, text_words=400, text_caps=15

result <- mylogit$coefficients[[1]] +
  mylogit$coefficients[[2]] * 2500 +
  mylogit$coefficients[[3]] * 60 +
  mylogit$coefficients[[4]] * 2 +
  mylogit$coefficients[[5]] * 3 +
  mylogit$coefficients[[6]] * 400 +
  mylogit$coefficients[[7]] * 15

result

# --- Evaluation / Measurement tools ---
probs <- predict(mylogit, type = "response")
preds <- factor(ifelse(probs >= 0.5, "REAL", "FAKE"), levels = c("FAKE", "REAL"))

cm <- table(Predicted = preds, Actual = mydata$label)
print(cm)

accuracy <- mean(preds == mydata$label)

tp <- cm["REAL", "REAL"]
fp <- cm["REAL", "FAKE"]
fn <- cm["FAKE", "REAL"]

precision <- tp / (tp + fp)
recall    <- tp / (tp + fn)
f1_score  <- 2 * (precision * recall) / (precision + recall)

cat("Accuracy :", round(accuracy, 4), "\n")
cat("Precision:", round(precision, 4), "\n")
cat("Recall   :", round(recall, 4), "\n")
cat("F1-Score :", round(f1_score, 4), "\n")

# ROC-AUC
library(pROC)
library(ggplot2)

roc_obj <- roc(mydata$label, probs, quiet = TRUE)
auc_val <- as.numeric(auc(roc_obj))
print(auc_val)

# ==============================================================================
# Figures
# ==============================================================================

# 1) Feature Distribution (Boxplots clipped at 98th percentile)
par(mfrow = c(2, 3), mar = c(4, 4, 3, 1))
for (col in features) {
  upper <- quantile(mydata[[col]], 0.98, na.rm = TRUE)
  vals  <- pmin(mydata[[col]], upper)
  boxplot(
    vals ~ mydata$label,
    main = paste(col, "(98th pct)"),
    col  = c("#e74c3c", "#2ecc71"),
    xlab = "",
    ylab = col
  )
}
par(mfrow = c(1, 1))

# 2) Odds Ratios Plot (95% CI)
or_mat <- exp(cbind(OR = coef(mylogit), ci_vals))
or_df <- data.frame(
  Feature = rownames(or_mat)[-1],
  OR      = or_mat[-1, "OR"],
  Lower   = or_mat[-1, "2.5 %"],
  Upper   = or_mat[-1, "97.5 %"]
)
or_df$Feature <- factor(or_df$Feature, levels = or_df$Feature[order(or_df$OR)])

p_or <- ggplot(or_df, aes(x = OR, y = Feature)) +
  geom_vline(xintercept = 1, linetype = "dashed", color = "#7f8c8d", linewidth = 0.9) +
  geom_errorbarh(aes(xmin = Lower, xmax = Upper), height = 0.2, color = "#2980b9", linewidth = 0.9) +
  geom_point(size = 3.2, color = "#1f4e78") +
  scale_x_log10() +
  labs(
    title = "Logistic Regression Odds Ratios (95% CI, Log Scale)",
    x = "Odds Ratio (OR > 1 favors REAL)",
    y = ""
  ) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(p_or)

# 3) ROC Curve
plot(
  roc_obj,
  col         = "#8e44ad",
  lwd         = 2,
  legacy.axes = TRUE,
  main        = paste0("Logistic ROC Curve (AUC = ", round(auc_val, 4), ")")
)

# 4) Confusion Matrix Heatmap
cm_df <- as.data.frame(cm)
colnames(cm_df) <- c("Predicted", "Actual", "Freq")

p_cm <- ggplot(cm_df, aes(x = Predicted, y = Actual, fill = Freq)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = Freq), size = 7, fontface = "bold", color = "black") +
  scale_fill_gradient(low = "#ede7f6", high = "#5e35b1") +
  labs(
    title = "Confusion Matrix (Logistic Regression)",
    x = "Predicted Label",
    y = "Actual Label"
  ) +
  theme_minimal(base_size = 13) +
  theme(plot.title = element_text(hjust = 0.5, face = "bold"))

print(p_cm)

cat("all figures done\n")
