
# =====================================================
# Fake News Detection - KNN Figures
# Output: Figures in figures/
# =====================================================

# Create Figures Folder
if (!dir.exists("figures")) {
  dir.create("figures")
}

# Figure 1: Model Accuracy Comparison

png("figures/model_accuracy.png", width = 800, height = 600)

barplot(
  results$Accuracy,
  names.arg = results$Model,
  col = c("steelblue", "forestgreen"),
  ylim = c(0, 1),
  main = "KNN Model Accuracy Comparison",
  ylab = "Accuracy"
)

dev.off()


# Figure 2: Confusion Matrix

cm <- table(
  Predicted = knn_best_pred,
  Actual = test_y
)

png("figures/confusion_matrix.png", width = 700, height = 600)

image(
  1:2, 1:2, t(cm[2:1, ]),
  axes = FALSE,
  col = hcl.colors(20, "Blues", rev = TRUE),
  main = "Tuned KNN Confusion Matrix",
  xlab = "Actual",
  ylab = "Predicted"
)

axis(1, at = 1:2, labels = colnames(cm))
axis(2, at = 1:2, labels = rev(rownames(cm)))

for (i in 1:2) {
  for (j in 1:2) {
    text(
      j, i,
      cm[rev(rownames(cm))[i], colnames(cm)[j]],
      cex = 2, font = 2
    )
  }
}

dev.off()


# Figure 3: Feature Distribution

png("figures/feature_distribution.png", width = 1000, height = 600)

par(mfrow = c(2, 3))

for (feature in features) {
  boxplot(
    news[[feature]] ~ news$label,
    main = feature,
    col = c("red", "steelblue"),
    outline = FALSE,
    xlab = "News Type",
    ylab = "Value"
  )
}

dev.off()


# Figure 4: Accuracy for Different K Values

k_accuracies <- numeric(length(k_values))

for (i in seq_along(k_values)) {
  
  pred <- knn(
    train = train_scaled,
    test = test_scaled,
    cl = train_y,
    k = k_values[i]
  )
  
  k_accuracies[i] <- sum(pred == test_y) / length(test_y)
}

png("figures/k_comparison.png", width = 800, height = 600)

plot(
  k_values,
  k_accuracies,
  type = "b",
  pch = 19,
  xlab = "K Value",
  ylab = "Accuracy",
  ylim = c(0, 1),
  main = "KNN Accuracy for Different K Values"
)

dev.off()


# Figure 5: Scatter Plot

png("figures/scatter_plot.png",
    width = 900, height = 650)

plot(
  news$text_length,
  news$title_length,
  col = ifelse(news$label == "FAKE", "red", "steelblue"),
  pch = 19,
  main = "Text Length vs Title Length",
  xlab = "Text Length",
  ylab = "Title Length"
)

legend(
  "topleft",
  legend = c("FAKE", "REAL"),
  col = c("red", "steelblue"),
  pch = 19
)

dev.off()


# Figure 6: Histogram

png("figures/histogram.png",
    width = 900, height = 650)

fake_data <- news$text_length[news$label == "FAKE"]
real_data <- news$text_length[news$label == "REAL"]

breaks <- seq(
  min(news$text_length, na.rm = TRUE),
  max(news$text_length, na.rm = TRUE),
  length.out = 31
)

h_fake <- hist(
  fake_data,
  breaks = breaks,
  plot = FALSE
)

h_real <- hist(
  real_data,
  breaks = breaks,
  plot = FALSE
)

plot(
  h_fake,
  freq = FALSE,
  col = adjustcolor("red", alpha.f = 0.4),
  border = "red",
  ylim = c(0, max(h_fake$density, h_real$density) * 1.1),
  main = "Text Length Distribution",
  xlab = "Text Length",
  ylab = "Density"
)

plot(
  h_real,
  freq = FALSE,
  add = TRUE,
  col = adjustcolor("steelblue", alpha.f = 0.4),
  border = "steelblue"
)

legend(
  "topright",
  legend = c("FAKE", "REAL"),
  fill = c(
    adjustcolor("red", alpha.f = 0.4),
    adjustcolor("steelblue", alpha.f = 0.4)
  )
)

dev.off()

cat("\nAll figures done!\n")
