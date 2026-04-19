#Week 3 sentiment analysis
intsall.package("twitteR")
library(twitteR)
#importing csv of trump tweets, could not get access to twitter, ended free access.
tweets.trump <-read.csv("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 3-Sentiment Analysis/SentimentAnalysis/trump_tweets.csv")
# Selecting first tweet in Trump twitter data frame
tweets.trump$text[1]
#Reading Liu's lexicon
liu.pos.words <- scan("positive-words.txt", what="character", comment.char = ";", encoding = "UTF-8")
liu.neg.words <- scan("negative-words.txt", what="character", comment.char = ";", encoding = "UTF-8")
#Generating scores for the words - two objects either 1 or -1 (positive or negative)
liu.pos.scores <- rep(1, length(liu.pos.words))
liu.neg.scores <- rep(-1, length(liu.pos.words))
#Now combining to make whole lexicon of words and scores
liu.lexicon <-c(liu.pos.words, liu.neg.words)
liu.lexicon
liu.scores <-c(liu.pos.scores, liu.neg.scores)
liu.scores
#Text mining procedures: Remove URL and other characters
removeURL <- function(x) gsub("http[^[:space:]]*","", x)
removeNumPunct <- function(x) gsub ("[^[:alpha:][:space:]]*", "", x)
#Step 1-Preprocess text data using tm package
library(tm)
#creating new column in dataframe called doc_id - contains different ids for different tweets
#in order to use dataframesource function - data frame needs two specific columns (text and doc_id)
tweets.trump$doc_id <- paste0("doc_", 1:nrow(tweets.trump))
#automatically detects column with text data
trump.corpus <-Corpus(DataframeSource(tweets.trump))
#Step 2 - Applying transformations we want, (order matters!)
trump.corpus <- tm_map(trump.corpus, removeURL)
trump.corpus <- tm_map(trump.corpus, removePunctuation)
trump.corpus <- tm_map(trump.corpus, removeNumbers)
trump.corpus <- tm_map(trump.corpus, removeNumPunct)
trump.corpus <- tm_map(trump.corpus, tolower)
trump.corpus <- tm_map(trump.corpus, removeWords, stopwords("english"))
#not stemming this time, becuase bag of words approach matches lexicon to actual text
#Stem words won't match with the whole words from the lexicon
#Step 3 - convert corpus to text again
for(i in 1:length(trump.corpus)){tweets.trump$text.tm[i]<- strwrap(trump.corpus[[i]], width = 10000)}
#for loop - using function to take each element of corpus and save as separate row in nec column (text.tm)
#want to have two columns of text from tweets
#one is the orignal, the second is the processed text
#Before pre-processing the text
tweets.trump$text[1]
#after pre-processing the text
tweets.trump$text.tm[1]
#Using Liu and Hu's opinion sentiment lexicon
library(stringr)
#Using function to split every tweet into words
words0 <- str_split(tweets.trump$text.tm[2], '\\s+')
#taking second tweet in dataframe - function automatically prins each separate word of tweet, list with one element: the content of the tweet
words0
#Need to match our list of words with the positive and negative words from the lexicon
#unlist the words0 object which becomes the vector words
words <- unlist(words0)
#create two objects, positive and negative
#scores indicating number of positive or negative words in given list
#need to match our words with positive/negative words from the lexicon using match function, and sum all elements that are not NA
positive <-sum(!is.na(match(words, liu.pos.words)))
negative <-sum(!is.na(match(words, liu.neg.words)))
positive
negative
#if we just use match like this - Numbers represent the position of the words we have in the respective lexicon
# and NA means the first vector of this element doesn't match any element in the lexicon
match(words, liu.neg.words)
#so here, fifth element of vector of "words", matches element 4363 in liu.neg.words 
liu.neg.words[4363]
words[[5]]
match(liu.neg.words[[4363]],words[[5]])
#Creating a sentiment score
score <- positive - negative
score
#combiningsentiment score, positive and negative score into single data frame
all <- data.frame(score, positive, negative)
all
#Now, adding the text
scores.df = data.frame(all, text = tweets.trump$text.tm[2])
scores.df
#here, we have negative sentiment in the tweet. contains more negative than positive words
#we can create function to do all this automatically
#Step 4- Developing a scoring function
#adapted from: https://datamatters.blog/2011/07/04/twitter-text-mining-r-slides/
scoring.texts <- function(text, pos, neg) {require(plyr)
  require(stringr)
  scores <- ldply(text, function(text, pos, neg) {
    words0 <- str_split(text, '\\s+')
    words <- unlist(words0)
    positive <- sum(!is.na(match(words, pos)))
    negative <- sum(!is.na(match(words, neg)))
    score <- positive - negative
    all <- data.frame(score, positive, negative)
    return(all)
  }, pos, neg)
  scores.df = data.frame(scores, text=text)
  return(scores.df)
}
#function is automizing all of what we did before
#splitting text to create words and specific vector
#match vector of words with positive and negative lexicon
#then calculating sentiment score
#and combining in final data frame
#Step 5: Scoring Trump's tweets
trump.scores <- scoring.texts(text = tweets.trump$text.tm, pos = liu.pos.words, neg = liu.neg.words)
head(trump.scores)
#have sentiment score for every tweet in trump dataset
trump.scores$retweetCount <-tweets.trump$retweetCount
#now we are plotting sentiment scores against the number of retweets for each tweet
plot(trump.scores$score, tweets.trump$retweetCount)
#find relationship between valence of given tweet and the number of times retweeted?
#using a boxplot to do so
library(ggplot2)
ggplot(trump.scores, aes(x = as.factor(score), y = retweetCount)) + geom_boxplot()
#Highest median retweets are more negative, neutral are less retweets
#eyeballing a trend, is it statistically significant though?
#using sentiment analysis package which contains multiple lexicons
install.packages("SentimentAnalysis")
library(SentimentAnalysis)
#analyze sentiment
sentiment.trump <- analyzeSentiment(tweets.trump$text.tm)
head(sentiment.trump)
#first column is number of words, second is score for GI lexicon, and so on with other lexicons
plot(trump.scores$score, sentiment.trump$SentimentQDAP)
#very high level of agreement, positive trend, comparing QDAP lexicon with our calculated scores from Hu and Liu's Lexicon
#agreement beteween two scores is very good 
#choice of lexicon depends on user and type of analysis
plot(trump.scores$score, sentiment.trump$SentimentLM)
#still positive trend, less strong than previous
#plot sentiment scores over time
plotSentiment(sentiment.trump$SentimentLM)
#Steamgraphs - stacked area graph (for time series) displaced around central axis resulting in flowing shape
#complex layered effective in displaying large data sets to mass audience
#steamgraph layout emphasize legibility of individual layers arranging layers in distinctly organic form
#critical design goal - visualization does not look scientific or mathemetic, organic and emotionally pleasing
#Generate streamgraph in R
install.packages("devtools")
library(devtools)
install_github("hrbrmstr/streamgraph")
library(ggplot2)
library(dplyr)
library(tidyr)
#Step 2 - Create new object with scores AND date information of tweet
#trump.scores (1:sentiment, 2:positive, 3:negative)
#date comes from original trump data frame
trump.scores2 <- data.frame(trump.scores[,1:3], date = tweets.trump$created)
#transform trump.scores2 into a long format from the long format - using gather function from dplyr
trump_long <-gather(trump.scores2, sentiment, count, positive:negative, factor_key = TRUE)
head(trump_long)
#have score, date, sentiment, and count
#Step 3 - streamgraph function package
library(streamgraph)
trump_long %>%
  streamgraph("sentiment", "count", "date") %>%
  sg_legend(show = TRUE, label = "Sentiment Polarity: ")
# x-axis is date, (october - february), y-axis is indicating the sentiment score
#Emoxicon Approach: download from github
library(devtools)
install_github("tvall/emoxicon")
library(emoxicon)
trump.emotions <- emoxicon(text = tweets.trump$text.tm, lexicon = emotions)
head(trump.emotions[,3:10])
#dataset with 10 columns, 3:10 are the eight emotional categories
#numbers represent the number of words in each tweet (document) that is indicator of respective emotion
#Using the rasch model
library(eRm)
#variables will be dichotomoized automatically
#apply rasch model
rm.trump <- rasch(scores = trump.emotions)
#split using mean
#use rasch_fit function
fit.trump <- rasch_fit(rm.trump)
fit.trump
#check fit of emotional categories to the Rasch model
#Person fit and item fit
#good fitting person or emotional category should have Infit and Outfit MSQ of 1, if more than 1.3
#then emotion or person is not fitting rasch model well
#below 0.7, same thing
#worried more about greater than 1.3
#emotional category not fitting rasch model, so interpret carefully
#plot the person-item map
plotPImap(rm.trump$full_model, sorted = TRUE)
#latent dimension (theta)
#points are estimates for difficulty of emotions
#Emotions less difficult to be expressed for tweets extracted from Trump - annoyed, don't care, etc.
#uses words related to annoyed category more often than others
#most difficult expression is happy, sad, then amused
# goodness of fit using andersens LR-test
lrres.rasch <-LRtest(rm.trump$full_model, splitcr = "mean")
lrres.rasch
#How to interpret? Re-estimates the mean for part of rasch model for part of sample above and below mean
#makes comparison, estimated paramaters for tweets above and below mean arre different. Not fitting rasch model well?
plotGOF(lrres.rasch, beta.subset = c(1:8), tlab = "item", conf = list(ia=FALSE, col = "blue", lty = "dotted"))
#want to see emotional categories, and confidence ellipses to be shown in plot
#Interpret?
#We have 8 categories, if we sum scores of the 8, we have total score of emotions
#if we split sample into tweets above and below mean in reference to total score, apply rasch model to both, 
#compare estimated paramaters for emotional categories
#if similar, all blue ellipses would be crossing black line
#betaHappy -> emotion is being measured differently for those people 
#happy category does not work well with rasch model - from 1 persons (Trump), small sample of 300 tweets
#shouldn't be using rasch model to make interpretations about happy
#create streamgraph for emotions of trump tweets dataset
trump.emotions3 <- data.frame(trump.emotions[,3:10], date = tweets.trump$created)
trump_emotions_long <- gather(trump.emotions3, emotion, count, AFRAID:SAD, factor_key=TRUE)
trump_streamgraph <- trump_emotions_long %>%
  streamgraph("emotion", "count", "date") %>%
  sg_legend(show=TRUE, label="Emotion: ")
trump_streamgraph
