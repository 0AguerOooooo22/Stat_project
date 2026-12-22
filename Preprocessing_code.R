# -- Data preprocessing --
raw <- read.csv("E:/Stat/news.csv", stringsAsFactors = FALSE)
dim(raw)
names(raw)[1:6]
head(sort(table(raw$label), decreasing = TRUE), 3)
sum(raw$label %in% c("FAKE", "REAL"))
news <- raw[, c("title", "text", "label")]
news$label <- toupper(trimws(news$label))
n0 <- nrow(news)
# Remove invalid labels
news <- news[news$label %in% c("FAKE", "REAL"), ]
n1 <- nrow(news)
# Remove missing or empty text
news <- news[!is.na(news$text) & trimws(news$text) != "", ]
n2 <- nrow(news)
# Remove duplicate articles
news <- news[!duplicated(news$text), ]
n3 <- nrow(news)
# Handle missing titles
news$title[is.na(news$title)] <- ""
news$label <- factor(news$label, levels = c("FAKE", "REAL"))
rownames(news) <- NULL
# -- Cleaning summary --
cleaning_summary <- data.frame(
  step = c(
    "raw rows",
    "after removing broken rows (label not FAKE/REAL)",
    "after removing empty text",
    "after removing duplicate articles"
  ),
  rows = c(n0, n1, n2, n3)
)
print(cleaning_summary)
colSums(is.na(news))
table(news$label)
dim(news)
# -- Feature engineering --
# Original 4 features
news$text_length  <- nchar(news$text)
news$title_length <- nchar(news$title)
news$exclaim <- nchar(gsub("[^!]", "", news$text))
news$title_caps <- nchar(gsub("[^A-Z]", "", news$title)) /
  pmax(nchar(gsub("[^A-Za-z]", "", news$title)), 1)
# New features
news$text_words <- lengths(strsplit(trimws(news$text), "\\s+"))
news$text_caps <- nchar(gsub("[^A-Z]", "", news$text)) /
  pmax(nchar(gsub("[^A-Za-z]", "", news$text)), 1)
# -- Feature summary --
summary(news[, c(
  "text_length", "title_length", "exclaim", "title_caps",
  "text_words", "text_caps"
)])

# -- Save cleaned data with features --
write.csv(news, "E:/Stat/Clean_Data.csv", row.names = FALSE) 
