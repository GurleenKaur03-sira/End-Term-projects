##########################################
###TOPIC MODELLING########################
##########################################

rm(list = ls())

#install.packages("tm")
#install.packages("topicmodels")
#install.packages("SnowballC")
#install.packages("dplyr")

#install.packages("tidyr")
#install.packages("ggplot2")
#install.packages("wordcloud")
#install.packages("RColorBrewer")

library(tm)
library(topicmodels)
library(SnowballC)
library(dplyr)
library(tidyr)
library(ggplot2)
library(wordcloud)
library(RColorBrewer)


#########Data
documents =  c(
  
  "Artificial intelligence and machine learning are transforming technology. Deep learning and neural networks help computers learn from data.",
  
  "Machine learning algorithms include random forest, support vector machines and decision trees. Data science uses Python and artificial intelligence.",
  
  "Healthcare systems use artificial intelligence for disease prediction, medical imaging and patient monitoring. Machine learning improves diagnosis.",
  
  "Doctors use medical data and deep learning to identify diseases. Healthcare technology improves patient care and hospital management.",
  
  "Football and cricket are popular sports. Players participate in international tournaments and championship matches.",
  
  "Sports teams use data analytics to evaluate player performance. Cricket players improve their batting and bowling through practice.",
  
  "Climate change causes rising temperatures and extreme rainfall. Global warming affects agriculture, forests and water resources.",
  
  "Climate research studies rainfall, drought, temperature and environmental changes. Satellite data helps monitor climate conditions.",
  
  "Students learn mathematics, statistics and programming in universities. Education develops analytical and problem-solving skills.",
  
  "Universities offer online education, data science courses and machine learning programs. Students develop technical skills through practical learning."
)

corpus = VCorpus(VectorSource(documents))
View(corpus)

inspect(corpus)
corpus[[2]]

#### Text Preprocessing

corpus_clean = tm_map(corpus,content_transformer(tolower))
corpus_clean = tm_map(corpus_clean,removePunctuation)
corpus_clean = tm_map(corpus_clean,removeNumbers)
corpus_clean = tm_map(corpus_clean,removeWords,stopwords(kind = "english"))
corpus_clean = tm_map(corpus_clean,stripWhitespace)

inspect(corpus_clean)

### convert corpus into dtm
dtm = DocumentTermMatrix(corpus_clean,control = list(wordLenths= c(3,Inf)))

dim(dtm)

#set.seed(13)
lda_model = LDA(dtm,k = 5, method = "Gibbs", 
                control = list(seed = 1,iter= 2000,thin = 100))
topic_words = terms(lda_model,10)
print(topic_words)

### topic--word probabilities 

topic_term = posterior(lda_model)$terms

print(round(topic_term,2))


### document-topic probabilities
topic_prob = posterior(lda_model)$topics
print(round(topic_prob,3))

dominant_topic = apply(topic_prob,1,which.max)
dominant_topic

### visualise 
topic_long = as.data.frame(topic_prob)
topic_long
colnames(topic_long)= paste0("Topic_",seq_len(ncol(topic_long)))
topic_long$Document = paste("Document", seq_len(nrow(topic_long)))

topic_long = pivot_longer(topic_long, 
                          cols = starts_with("Topic_"), 
                          names_to = "Topic", 
                          values_to = "Probability")
View(topic_long)

View(topic_long)

p1 = ggplot(topic_long, aes(x = Document, y = Probability, fill = Topic))+geom_col()+
  theme_minimal()+theme(axis.text.x = element_text(angle = 45, hjust = 1))


print(p1)

###  topwords for each of the topic 
top_terms = do.call(rbind,lapply(seq_len(nrow(topic_term)),function(i){
  probabilities=sort(topic_term[i,], decreasing = TRUE)
  data.frame(Topic = paste("Topic",i), 
             Word = names(probabilities)[1:10], 
             Probability = as.numeric(probabilities[1:10]))

}))

View(top_terms)

nrow(topic_term)

p2 = ggplot(top_terms, aes(x = reorder(Word,Probability), y = Probability))+
  geom_col(fill = "steelblue")+coord_flip()+facet_wrap(~Topic, scales = "free")+
  theme_minimal()

p2


### word cloud 

term_frequency = sort(colSums(as.matrix(dtm)), decreasing = T)
View(term_frequency)

wordcloud(words = names(term_frequency), freq = term_frequency,
          min.freq = 1, 
          max.words = 50,
          colors = brewer.pal(8, "Dark2"))

k_values <- c(2, 3, 4, 5, 6, 7)

models <- lapply(
  k_values,
  function(k) {
    
    LDA(
      dtm,
      k = k,
      method = "Gibbs",
      control = list(
        seed = 1234,
        burnin = 500,
        iter = 1000,
        thin = 100
      )
    )
