### Example Kaggle:
load("./full.data.Rdata")
colnames(full.data)

### Sentiment Analysis:
library(SentimentAnalysis)
sentiment <- SentimentAnalysis::analyzeSentiment(full.data$text)

### Merging the sentiment scores + number of words with full.data:
full.data.sent <- cbind(full.data, sentiment)

colnames(full.data.sent)
head(full.data.sent$DataGroup)

# Predicting rating using Machine Learning:
train <- full.data.sent[which(full.data.sent$DataGroup == "Training"),]
test <- full.data.sent[which(full.data.sent$DataGroup == "Testing"),]

library(caret)
set.seed(12345)
trainIndex <- createDataPartition(train$rating, p = .6, list = FALSE)
train.ml <- train[trainIndex, ]
test.ml <- train[-trainIndex, ]
nrow(train.ml)
nrow(test.ml)


fitControl <- trainControl(## 5-fold CV
  method = "repeatedcv",
  number = 5,
  ## repeated 5 times
  repeats = 5)



## Linear Regression
colnames(train.ml)
set.seed(1234)
fit.lm <- train(rating ~ ., 
                data = train.ml[,c(3,4,5,7,9:22)], 
                method = "lm",
                trControl = fitControl)
fit.lm


## Linear Regression Sentiments Only:
colnames(train.ml)
set.seed(1234)
fit.lm2 <- train(rating ~ ., 
                data = train.ml[,c(3,10:22)], 
                method = "lm",
                trControl = fitControl)
fit.lm2


# Comparing both models
resamp <- resamples(list("LM All" = fit.lm, 
                         "LM Sentiment Only" = fit.lm2))

trellis.par.set(caretTheme())
dotplot(resamp, metric = "RMSE")

# RMSE LM:
pred.lm.ml <- predict(fit.lm, newdata = test.ml)
postResample(test.ml$rating, pred.lm.ml)


pred.lm.ml.train <- predict(fit.lm, newdata = train.ml)
postResample(train.ml$rating, pred.lm.ml.train)

# Mean LM (0.9184)
(postResample(test.ml$rating, pred.lm.ml)[[1]]+postResample(train.ml$rating, pred.lm.ml.train)[[1]])/2

## Submit the LM model:
test <- full.data.sent[which(full.data.sent$DataGroup=="Testing"),]

pred.lm.ml.kaggle <- predict(fit.lm, newdata = test)
pred.lm.ml.kaggle <- data.frame(doc_id = test$doc_id, 
                                Prediction1 = pred.lm.ml.kaggle)

write.csv(pred.lm.ml.kaggle, "pred.example.kaggle2022.csv", row.names = FALSE)

