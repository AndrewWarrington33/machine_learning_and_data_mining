##############################################################################################################################
## ACTIVITY 1 - EGA WORKSHOP
##############################################################################################################################

##############################################################################################################################
## SYNTHETIC DATA 1:
##############################################################################################################################

## Load Data to R:
load("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 7-Exploratory Graph Analysis/R Activity 1/data1.RData")

#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#% DESCRIPTION OF THE DATA:
#%#% The data has 16 items and 1000 observations (cross-sectional data)
#%#% 
#%#% GOAL OF THE ACTIVITY:
#%#% To discover the dimensionality structure of the 16 items using EGA
#%#% with the GGM Network Method and the TMFG network method
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#


## Step 1: Check if you have the EGAnet package version 1.2.3 installed:
ifelse("EGAnet" %in% row.names(installed.packages())==TRUE,
       ifelse(packageVersion("EGAnet")=="1.2.3", 
       "The EGAnet package is installed, jump to step #3", 
       "The EGAnet package is installed, but you have a difference version. Please, install the EGAnet package from CRAN (see Step #2 below)."),
       "Please, install the EGAnet package (see Step #2 below)")

## Step 2:
## Install EGAnet version 1.2.3 from CRAN (delete the # sign below and run the code on line 33)
# install.packages("EGAnet")

## Step 3:
## Estimate the dimensionality structure using the 
## Gaussian Graphical Model (via EBICglasso) + the Walktrap algorithm
library(EGAnet)

ega.ggm1 <- EGA(data = data1, model = "glasso", algorithm = "walktrap",
                uni.method = "expand")

summary(ega.ggm1)
4#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 1 #?#?
#? What is the number of dimensions (i.e., communities, factors) estimated using EGA 
#? with the GGM network method (model = "glasso") and the walktrap algorithm?
#?#?#?#?#?#?#?#?#?#?#?



## Step 4:
## Check the summary of the EGA object:
summary(ega.ggm1)


#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 2 #?#?
#? Which correlation method was used automatically by the EGAnet package?
#?#?#?#?#?#?#?#?#?#?#?

#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 3 #?#?
#? Which Unidimensional Method method was used?
#?#?#?#?#?#?#?#?#?#?#?


## Step 5:
## Understanding the output of the EGA object:
## Number of estimated dimensions, factors, or communities:
ega.ggm1$n.dim

## Step 6:
## Correlation Matrix
ega.ggm1$correlation

## Step 7:
## Estimated Network (Matrix)
ega.ggm1$network

## Step 8:
## Estimated Dimensionality Structure (factors or communities)
ega.ggm1$wc

## Step 9:
## Dimensionality Structure (factors or communities) organized in a matrix form
ega.ggm1$dim.variables

## Step 10:
## Plot the dimensionality structure:
plot.structure1 <- plot(ega.ggm1, plot.args = list(vsize = 10, #Size of the nodes
                                label.size = 4, #Size of the labels
                                alpha = 0.3, #The level of transparency of the nodes, which might be a single value or a vector of values
                                edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                legend.names = c("Factor 1", "Factor 2", "Factor 3", "Factor 4"), # A vector with names for each dimension
                                color.palette = "polychrome"
                                ))

plot.structure1

## Step 11:
## Plot the dimensionality structure:
## Change alpha:
plot.structure1.a <- plot(ega.ggm1, plot.args = list(vsize = 10, #Size of the nodes
                                                   label.size = 4, #Size of the labels
                                                   alpha = 0.9, #The level of transparency of the nodes, which might be a single value or a vector of values
                                                   edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                                   legend.names = c("Factor 1", "Factor 2", "Factor 3", "Factor 4"), # A vector with names for each dimension
                                                   color.palette = "polychrome"
))

plot.structure1.a



#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 4 #?#?
#? What is the function of the `vsize` argument in the plot function of the EGAnet package?
#?#?#?#?#?#?#?#?#?#?#?


## Step 12:
## Compute the Total Entropy Fit Index for the EGA structure obtained with:
## the GGM network method + the walktrap algorithm
tefi.structure1 <- tefi(ega.ggm1$correlation, structure = ega.ggm1$wc)
tefi.structure1$VN.Entropy.Fit



#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 5 #?#?
#? What is the computed value of the total entropy fit index using the results of 
#? the EGA structure estimated with the GGM network method (model = "glasso") and 
#? the walktrap algorithm?
#?#?#?#?#?#?#?#?#?#?#?


## Step 13:
## Add a title to the plot (the EGA method + the TEFI value):
require(ggpubr)
plot.structure1.1 <- annotate_figure(plot.structure1, top =  text_grob("EGA GGM \n TEFI = -10.9769", color = "black", size = 10))  
plot.structure1.1

## Step 14:
## Estimate the dimensionality structure using the TMFG Network Method + Walktrap algorithm
ega.tmfg1 <- EGA(data = data1, model = "TMFG", algorithm = "walktrap",
                 uni.method = "expand")



#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 6 #?#?
#? What is the number of dimensions (i.e., communities, factors) estimated using EGA 
#? with the TMFG network method (model = "TMFG") and the walktrap algorithm?
#?#?#?#?#?#?#?#?#?#?#?


## Step 15:
## Check the summary of the EGA object:
summary(ega.tmfg1)

## Step 16:
## Plot the dimensionality structure:
plot.structure2 <- plot(ega.tmfg1, plot.args = list(vsize = 10, #Size of the nodes
                                                   label.size = 4, #Size of the labels
                                                   alpha = 0.3, #The level of transparency of the nodes, which might be a single value or a vector of values
                                                   edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                                   legend.names = c("Factor 1", "Factor 2", "Factor 3"), # A vector with names for each dimension
                                                   color.palette = "polychrome"
))


## Step 17:
## Plot the dimensionality structure:
### Change the color palette to "rainbow"
plot.structure2.1 <- plot(ega.tmfg1, plot.args = list(vsize = 10, #Size of the nodes
                                                    label.size = 4, #Size of the labels
                                                    alpha = 0.3, #The level of transparency of the nodes, which might be a single value or a vector of values
                                                    edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                                    legend.names = c("Factor 1", "Factor 2", "Factor 3"), # A vector with names for each dimension
                                                    color.palette = "rainbow"
))

## Step 17:
## Plot the dimensionality structure:
### Change the color palette to "itacare"
plot.structure2.2 <- plot(ega.tmfg1, plot.args = list(vsize = 10, #Size of the nodes
                                                      label.size = 4, #Size of the labels
                                                      alpha = 0.3, #The level of transparency of the nodes, which might be a single value or a vector of values
                                                      edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                                      legend.names = c("Factor 1", "Factor 2", "Factor 3"), # A vector with names for each dimension
                                                      color.palette = "itacare"
))


#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 7 #?#?
#? What is the function of the `edge.alpha` argument in the plot function of the EGAnet package?
#?#?#?#?#?#?#?#?#?#?#?


## Step 18:
## Compute the Total Entropy Fit Index for the EGA structure obtained with:
## the TMFG network method + the walktrap algorithm
tefi.structure2 <- tefi(ega.tmfg1$correlation, structure = ega.tmfg1$wc)
tefi.structure2$VN.Entropy.Fit


#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 8 #?#?
#? What is the computed value of the total entropy fit index using the results of the EGA 
#? structure estimated using EGA with the TMFG network method  (model = "TMFG") and the walktrap algorithm?
#?#?#?#?#?#?#?#?#?#?#?


## Step 19:
## Add a title to the plot:
require(ggpubr)
plot.structure2.1 <- annotate_figure(plot.structure2, top =  text_grob("EGA TMFG \n TEFI = -9.7263", color = "black", size = 10))  
plot.structure2.1

## Step 20:
## Plot both networks together:
plot.structures.all <- ggarrange(plot.structure1.1,
                                 plot.structure2.1,
                                 ncol = 2,
                                 nrow = 1)
plot.structures.all



#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 9 #?#?
#? What dimensionality structure fits better the data? EGA with the GGM method or with the TMFG method?
#? (The best structure is the one presenting the LOWER Total Entropy Fit Index)
#?#?#?#?#?#?#?#?#?#?#?


## Step 20:
## Compute the Network Loadings for each variable of the EGA structure estimated using the GGM network method. 
## The higher the network loading, the better the variable represents the dimension, or the higher the contribution of the 
## variable to the emergence of the community/cluster/factor.

networkloadings.ggm <- net.loads(ega.ggm1)

# Standardized Network Loadings. Columns represent each dimension or cluster or community estimated via EGA.
networkloadings.ggm$std

#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 10 #?#?
#? What variable has the highest network loading for community (or cluster) four?
#?#?#?#?#?#?#?#?#?#?#?



## Step 21:
## Compute the Network Scores for each observation using the net.scores function. 
## The higher the network score in a given dimension or community/cluster for a given individual, the higher the
## amount of the measured attribute the person has. For example, if dimension 1 represents Extroversion (a personality trait)
## a high network score in dimension 1 for John Doe indicates that John Doe is a very extroverted individual.

networkscores.ggm <- net.scores(data = data1, A = ega.ggm1, impute = "mean")
networkscores.ggm$std.scores


#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#% ANALYZING THE TOPICS OF TRUMP'S TWEETS
#%#% 
#%#% GOAL OF THE ACTIVITY:
#%#% To use EGA to discover the topic (dimension/community/cluster) structure of
#%#% Donald Trump Tweets
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#
#%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%##%#%#%#%#%#%#%#%#%#%#


## Step 1:
## Import the Data:
trump.tweets <- read.csv("trump_tweets.csv")
# Example of post
trump.tweets$text[1]

## Step 2:
## Use text mining to create a document-term matrix:

library(tm)

removeURL <- function(x) gsub("http[^[:space:]]*", "", x)
removeNumPunct <- function(x) gsub("[^[:alpha:][:space:]]*", "", x)
usableText <- function(x) stringr::str_replace_all(x,"[^[:graph:]]", " ")

corpus <- Corpus(VectorSource(trump.tweets$text))
corpus <- tm_map(corpus, usableText)
corpus <- tm_map(corpus, removeURL)
corpus <- tm_map(corpus, tolower)
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeNumPunct)
corpus <- tm_map(corpus, removeWords, stopwords("english"))
dtm <- DocumentTermMatrix(corpus)
dtm

data.dtm <- removeSparseTerms(dtm, 0.98)
trump.words.df <- as.data.frame(as.matrix(data.dtm))

## Step 3:
## Use EGA with TMFG to identify the topic/cluster structure:
library(EGAnet)
ega.trump.tmfg <- EGA(trump.words.df, model = "TMFG")
ega.trump.tmfg$dim.variables


plot.trump.topics <- plot(ega.trump.tmfg, plot.args = list(vsize = 12, #Size of the nodes
                                                     label.size = 4, #Size of the labels
                                                     alpha = 0.9, #The level of transparency of the nodes, which might be a single value or a vector of values
                                                     edge.alpha = 0.1, #The level of transparency of the edges, which might be a single value or a vector of values
                                                     legend.names = c("Republicans and the Media", "Campaign Discourse", "Criticizing Democrats", "Economy", "Unclear", "The Border Wall"), # A vector with names for each dimension
                                                     color.palette = "polychrome"
))

plot.trump.topics



#?#?#?#?#?#?#?#?#?#?#?
#?#?#? Question 11 #?#?
#? How many topics were estimated in Trump's Tweets using EGA with the TMFG network Method?
#?#?#?#?#?#?#?#?#?#?#?


## Step 4:
## Compute the network scores per tweet and per topic:

networkscores.trump <- net.scores(data = trump.words.df, A = ega.trump.tmfg, impute = "mean")
networkscores.trump$std.scores


## Change the column names to Topic 1, Topic 2, etc:
colnames(networkscores.trump$std.scores) <- paste0("Topic", colnames(networkscores.trump$std.scores))
head(networkscores.trump$std.scores)
