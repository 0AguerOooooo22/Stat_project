# -- Data visualization --
news <- read.csv("E:/Stat/Clean_Data.csv", stringsAsFactors = FALSE)
news$label <- factor(news$label, levels = c("FAKE", "REAL"))

# -- Data visualization --
cols <- c(FAKE = "red", REAL = "steelblue")
plot(news$label, col = cols, xlab = "Label", ylab = "Number of articles",
     main = "Class balance: FAKE vs REAL")
par(mfrow = c(1, 2))
brk <- seq(0, max(news$text_length) + 1000, by = 1000)
hist(news$text_length[news$label == "FAKE"], col = "red", breaks = brk, xlim = c(0, 20000),
     xlab = "Text length (characters)", main = "FAKE: text length")
hist(news$text_length[news$label == "REAL"], col = "steelblue", breaks = brk, xlim = c(0, 20000),
     xlab = "Text length (characters)", main = "REAL: text length")
par(mfrow = c(1, 1))
par(mfrow = c(1, 4))
boxplot(text_length ~ label, data = news, col = cols, outline = FALSE,
        ylab = "Characters", main = "Text length")
boxplot(title_length ~ label, data = news, col = cols, outline = FALSE,
        ylab = "Characters", main = "Title length")
boxplot(title_caps ~ label, data = news, col = cols, outline = FALSE,
        ylab = "Share of capital letters", main = "Capital letters in title")
boxplot(text_words ~ label, data = news, col = cols, outline = FALSE,
        ylab = "Words",main = "Text Word Count")
par(mfrow = c(1, 1))
plot(news$text_length, news$title_caps,
     col = adjustcolor(cols[as.character(news$label)], alpha.f = 0.35), pch = 16, cex = 0.7,
     xlim = c(0, 20000), ylim = c(0, 0.6),
     xlab = "Text length (characters)", ylab = "Share of capital letters in title",
     main = "Text length vs capital letters in title")
legend("topright", legend = names(cols), col = cols, pch = 16)
