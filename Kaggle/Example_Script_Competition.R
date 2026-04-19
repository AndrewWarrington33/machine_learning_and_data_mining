#### Importing the Dataset:
load("./full.data.Rdata")
colnames(full.data)


#### Predictive Analysis Using the training set:

# Text Mining:

library(tm)
removeURL <- function(x) gsub("http[^[:space:]]*", "", x)
removeNonWords <- function(x) gsub("[^a-zA-Z]+", " ", x)

corpus <- Corpus(DataframeSource(full.data))
corpus <- tm_map(corpus, removeURL)
corpus <- tm_map(corpus, tolower)
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeNonWords)
corpus <- tm_map(corpus, removeWords, stopwords("english"))


for(i in 1:length(corpus)){
  full.data$text.tm[i] <- strwrap(corpus[[i]], width = 10000)
}


corpus <- tm_map(corpus, stemDocument)

drugs.dtm <- DocumentTermMatrix(corpus)

drugs.dtm2 <- removeSparseTerms(drugs.dtm, 0.95)

drugs.final <- as.data.frame(as.matrix(drugs.dtm2))


# Emoxicon:
library(emoxicon)
emoxicon.scores <- emoxicon(text = full.data$text.tm, lexicon = emotions)

full.data2 <- data.frame(full.data,  emoxicon.scores[,-c(1,2)])
colnames(full.data2)
head(full.data2)

# EGA:

library(EGAnet)
library(qgraph)
ega.drugs.tmfg <- EGA(drugs.final, model = "TMFG")
plot(ega.drugs.tmfg)

# Cluster Scores:
scores.drugs <- net.scores(drugs.final, A = ega.drugs.tmfg$network, wc = ega.drugs.tmfg$wc, impute = FALSE)
colnames(scores.drugs$std.scores) <- paste0("Topic", 1:ncol(scores.drugs$std.scores))

full.data2 <- data.frame(full.data2, scores.drugs$std.scores)
head(full.data2)

# Sent Analysis package:

library(SentimentAnalysis)
sent.analysis2 <- analyzeSentiment(full.data2$text.tm)
head(sent.analysis2)
head(full.data)
full.data2 <- data.frame(full.data2, sent.analysis2)
colnames(full.data2)
head(full.data2)

# Separating Training and Testing:
training.data <- full.data2[which(full.data2$DataGroup=="Training"),]
testing.data <- full.data2[which(full.data2$DataGroup=="Testing"),]

### CARET:
library(caret)

# Creating a Training and Testing set using the Training.data object:
Index <- createDataPartition(training.data$rating, p = .8, 
                                  list = FALSE)

training <- training.data[Index,]
testing <- training.data[-Index,]


colnames(training)
# Removing DataGroup and text.tm:
training <- training[,c(3:7,10:40)]

## Using the caret package:
fitControl <- trainControl(## 5-fold CV
  method = "repeatedcv",
  number = 5,
  ## repeated 5 times
  repeats = 5)

# Linear Model using only the emotion scores:
colnames(training)
fit.lm0 <- train(rating ~ ., data = training[,c(1,6:13)], 
                method = "lm",
                trControl = fitControl)


summary(fit.lm0)
pred.lm0 <- predict(fit.lm0, newdata = testing)
postResample(pred = pred.lm0, obs = testing$rating)

# Linear Model using all the predictors:
colnames(training)
fit.lm1 <- train(rating ~ ., data = training, 
                 method = "lm",
                 trControl = fitControl)


summary(fit.lm1)
pred.lm1 <- predict(fit.lm1, newdata = testing)
postResample(pred = pred.lm1, obs = testing$rating)

resamps <- resamples(list(LinearModel_Emotions = fit.lm0,
                          LinearModel_All = fit.lm1))

trellis.par.set(caretTheme())

dotplot(resamps, metric = "RMSE")

pred.lm1.sub <- predict(fit.lm1, newdata = testing.data)

# Submission Example:
example.submission <- data.frame(doc_id = testing.data$doc_id, Prediction1 = pred.lm1.sub)
write.csv(example.submission, "example.submission.csv", row.names = FALSE)


