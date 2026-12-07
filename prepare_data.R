raw <- read.csv("raw/steam.csv", stringsAsFactors = FALSE, fileEncoding = "UTF-8")

games <- data.frame(
  name     = raw$name,
  positive = raw$positive_ratings,
  negative = raw$negative_ratings,
  stringsAsFactors = FALSE
)
games$n <- games$positive + games$negative

# Cleaning rules
games <- games[games$n > 0, ]                      
games <- games[!is.na(games$name) & games$name != "", ]
games <- games[!duplicated(games$name), ]      

dir.create("data", showWarnings = FALSE)
write.csv(games, "data/steam_reviews.csv", row.names = FALSE, fileEncoding = "UTF-8")
cat("rows kept:", nrow(games), "\n")
