# Figure 4: Scatter Plot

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



# Figure 5: Histogram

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
