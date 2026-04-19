#Week 10 Classwork - MARS
install.packages("earth")
library(earth)
data.zebec <- read.csv("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 10 - MARS/MARS/data.zebec.csv", header = TRUE)
data.zebec <- data.zebec[,-1]
#allowing lambda to go to the 4th degree
fit.mars <- earth(Raven_1~ FDS+BDS+RT+Stroop+Age+Prop+Arith+Alg, 
                  data.zebec, ncross=10, nfold=2, 
                  keepxy=TRUE, degree = 4, varmod.method = "earth")
summary(fit.mars)$coefficients
data.zebec[1,]
?earth
plot(fit.mars, which = 1) 
plotmo(fit.mars, pt.col = 1, level = .95)
predictions.mars <- predict(fit.mars, data.zebec)
#compute mean squared error
# predict function() -> compute weights for each individual, and apply mars model to each
mse <- mean((data.zebec$Raven_1 - predictions.mars)^2)
mse
#not a perfect model, not really reflecting reality

#now multiple linear regression
fit.lm <- lm(Raven_1~ FDS+BDS+RT+Stroop+Age+Prop+Arith+Alg, data.zebec)
predictions.lm <- predict(fit.lm, data.zebec)
mse.lm <- mean((data.zebec$Raven_1 - predictions.lm)^2)
mse.lm
load("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 10 - MARS/MARS/Twitter_Example/data.sentiments.RData")
colnames(data.sentiments)
data.sentiments.scaled <- as.data.frame(apply(data.sentiments[,-c(5)],
                                              2, function(x)
                                                scale(x,center = TRUE,
                                                      scale = TRUE)))
set.seed(12345)
index <- sample(1:nrow(data.sentiments.scaled), 0.8 * nrow(data.sentiments.scaled))
training <- data.sentiments.scaled[index,]
nrow(training)
testing <- data.sentiments.scaled[-index,]
nrow(testing)
set.seed(1234)
mars.twitter <- earth(SentimentLM~., 
                      training, ncross=10, nfold=2, 
                      keepxy=TRUE, degree = 4, varmod.method = "earth")
mars.twitter$coefficients
plotmo(mars.twitter, pt.col = 1, level = .95)
plot(mars.twitter, which = 1)
pred.mars <- predict(mars.twitter, newdata = testing)
mse.mars <- mean((testing$SentimentLM - pred.mars)^2)
mse.mars
lm.twitter <- lm(SentimentLM ~., data = training)

pred.lm <- predict(lm.twitter, newdata = testing)
mse.lm <- mean((testing$SAD - pred.lm)^2)
mse.lm
# now compare results of MARS and multiple regression using Raven_2
fit.mars2 <- earth(Raven_2~ FDS+BDS+RT+Stroop+Age+Prop+Arith+Alg, 
                  data.zebec, ncross=10, nfold=2, 
                  keepxy=TRUE, degree = 4, varmod.method = "earth")
summary(fit.mars2)$coefficients
plot(fit.mars2, which = 1)
