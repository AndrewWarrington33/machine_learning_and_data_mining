#Week 12 - Tree Based Methods
#using a Regression Tree
load("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 12 -Tree Based Methods/TreeBased_Models/scores.sentiment.trump.Rdata")
scores.sentiment.trump <- na.omit(scores.sentiment.trump) 
colnames(scores.sentiment.trump)
# Spliting the data into train and test sets: training = 60%, test = 40%
library(caret)
set.seed(123)
trainIndex <- createDataPartition(scores.sentiment.trump$retweetCount, p = .6, list = FALSE)

train <- scores.sentiment.trump[trainIndex, ]
test <- scores.sentiment.trump[-trainIndex, ]
## Using the caret package:
fitControl <- trainControl(## 10-fold CV
  method = "repeatedcv",
  number = 5,
  ## repeated 10 times
  repeats = 5)
# Tunning parameters: cp = complexity parameter (or alpha)
treeGrid <-  expand.grid(cp = seq(0.01,0.3, by = 0.01))
#predict retweet count using all variables
fit.tree <- train(retweetCount ~ ., 
                  data = train, 
                  method = "rpart",
                  tuneGrid = treeGrid,
                  trControl = fitControl)
install.packages("rpart.plot")
library(rpart.plot)
rpart.plot(fit.tree$finalModel)
# Predicting on the test set:
pred.tree1 <- predict(fit.tree, newdata = test)
# Mean Squared Error: Test:
postResample(test$retweetCount, pred.tree1)

###Bagging and Random Forest
bagGrid <-  expand.grid(mtry = ncol(train)) ##number of columns of training data

fit.bagging <- train(retweetCount ~ ., 
                     data = train, 
                     method = "rf",
                     tuneGrid = bagGrid,
                     trControl = fitControl)
fit.bagging
# Predicting on the testing set:
pred.bagging <- predict(fit.bagging, newdata = test)
# Calculating the RMSE
postResample(test$retweetCount, pred.bagging)
rfGrid <-  expand.grid(mtry = 2:ncol(train)-1)
fit.rf <- train(retweetCount ~ ., data = train, method = "rf",tuneGrid = rfGrid,trControl = fitControl)
plot(fit.rf)
pred.rf <- predict(fit.rf, newdata = test)
# Calculating the RMSE
postResample(test$retweetCount, pred.rf)
Comparing the models
resamp <- resamples(list("CART" = fit.tree, "Bagging" = fit.bagging,
                         "RF" = fit.rf))
