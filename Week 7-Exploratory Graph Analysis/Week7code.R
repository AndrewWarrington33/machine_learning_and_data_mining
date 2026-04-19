#Week 7 - Exploratory Graph Analysis (EGA)
library(qgraph)
library(EGAnet)
library(sna)
depression <- read.csv("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 7-Exploratory Graph Analysis/EGA/depression.csv", header = TRUE)
depression <- depression[,-1]
ega.bai <- EGA(depression[,48:66], model = "glasso")
items <- c("Numbness or tingling", "Feeling hot","Wobbliness in legs", 
           "Unable to relax", "Fear of worst happening", "Dizzy or lightheaded", 
           "Heart pounding/racing", "Unsteady","Terrified or afraid", 
           "Nervous", "Feeling of choking", "Hands trembling", 
           "Shaky/unsteady","Fear of losing control", "Difficulty in breathing", "Fear of dying", 
           "Scared","Indigestion", "Faint/lightheaded","Face flushed", "Hot/cold sweats")
qgraph(ega.bai$network, layout = "spring", groups = as.factor(ega.bai$wc), nodeNames = items, legend.cex = 0.4)
ega.bai.tmfg <- EGA(depression[,48:66], model = "TMFG")

#not identifying different communities like in the video

trump.tweets <- read.csv("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 3-Sentiment Analysis/SentimentAnalysis/trump_tweets.csv", header = TRUE)
library(qgraph)
library(EGAnet)
ega.trump <- EGA(trump.tweets, model = "glasso", algorithm = "walktrap")
