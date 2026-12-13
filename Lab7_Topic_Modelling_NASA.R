# -------------------------------
# Topic Modelling using NASA Metadata
# -------------------------------
rm(list = ls())
# Load libraries
library(jsonlite)
library(tm)
library(topicmodels)
library(dplyr)

# Step 1: Read NASA metadata
#options(timeout = 300)
#metadata <- fromJSON("https://data.nasa.gov/data.json")
metadata <- fromJSON("https://data.nasa.gov/data.json")


# Step 2: Extract dataset information
datasets <- metadata$dataset

# Step 3: Create text data (title + description)
text_data <- data.frame(
  title = sapply(datasets$title, as.character),
  description = sapply(datasets$description, as.character),
  stringsAsFactors = FALSE
)

# Combine title and description
text_data$text <- paste(text_data$title, text_data$description)

# Step 4: Create corpus
corpus <- Corpus(VectorSource(text_data$text))

# Step 5: Text preprocessing
corpus <- tm_map(corpus, content_transformer(tolower))
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, stripWhitespace)

# Step 6: Create Document-Term Matrix
dtm <- DocumentTermMatrix(corpus)

# Remove sparse terms
#dtm <- removeSparseTerms(dtm, 0.99)


# Step 7: Apply LDA topic model
lda_model <- LDA(dtm, k = 5, control = list(seed = 1234))

# Step 8: Display top words in each topic
topics <- terms(lda_model, 30)

cat("Top words for each topic:\n")
print(topics)

# Step 9: Assign dominant topic to each document
topic_prob <- posterior(lda_model)

text_data$topic <- apply(topic_prob$topics, 1, which.max)

# Step 10: Topic distribution
cat("\nTopic distribution:\n")
print(table(text_data$topic))

# Step 11: View sample results
head(text_data[, c("title", "topic")])
