#install.packages("tm")
#install.packages("Matrix")
#install.packages("nnet")
#install.packages("LiblineaR")



library(tm)
library(Matrix)
library(LiblineaR)
library(nnet)

rm(list = ls())

getwd()
setwd("C:/MyLaptop/GGU/RProgramming/Spring2026")

### Read the data

tweet = read.csv("GOP_REL_ONLY.csv",stringsAsFactors = FALSE)

head(tweet)
View(tweet)

tweet$text= as.character(tweet$text)
tweet$sentiment = as.factor(tweet$sentiment)

tweet$sentiment = relevel(tweet$sentiment, ref = "Neutral")
View(tweet)

summary(tweet$sentiment)
head(tweet$text)

corpus = VCorpus(VectorSource(tweet$text))

control = list(tolower = TRUE, removePunctuation = TRUE, removeNumbers = TRUE, 
               stopwords = TRUE, wordLengths = c(3, Inf))

dtm = DocumentTermMatrix(corpus, control = control)
dtm$ncol
dtm$nrow
dtm$dimnames
View(dtm$terms)

dtm = removeSparseTerms(dtm, 0.99)
View(dtm$terms)

dtm_df= as.data.frame(as.matrix(dtm))

colnames(dtm_df) = make.names(colnames(dtm_df))

data_model = cbind(sentiment = tweet$sentiment, dtm_df)

set.seed(123)

train_X = sample(1:nrow(data_model), floor(0.8*nrow(data_model)))

train_data = data_model[train_X,]
test_data = data_model[-train_X,]

# 

model_mm = multinom(sentiment~ .,data = train_data)
pred_mm = predict(model_mm, newdata = test_data )

accuracy_mm = mean(pred_mm == test_data$sentiment)

install.packages('e1071')
library(e1071)

model_nb = naiveBayes(sentiment~ .,data = train_data)
pred_nb = predict(model_nb, newdata = test_data )

accuracy_nb = mean(pred_nb == test_data$sentiment)


install.packages('rpart')
library(rpart)

model_dt = rpart(sentiment~ .,data = train_data, method = "class")
pred_dt = predict(model_dt, newdata = test_data, type = "class")

accuracy_dt = mean(pred_dt == test_data$sentiment)


