#Classwork 1/25/23

install.packages("tm")
install.packages("SnowballC")
library("tm")
example.tm1<-read.csv("/Users/andrewwarrington/Desktop/Spring 2023/PSYC 5710/Week 2-Text Mining/TextMining/example_tm1.csv", header = TRUE, stringsAsFactors = FALSE)
str(example.tm1)
example.tm1[13,1]
corpus <- Corpus(VectorSource(example.tm1[,1]))
corpus
corpus[[1]]
#make everything in this answer lowercase, row 13 column 1
tolower(example.tm1[13,1])
corpus <- tm_map(corpus,tolower)
corpus
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
#remove stopwords & Stemming (Porter stemming algorithm from 1980) & transforming to document term matrix
corpus <- tm_map(corpus, removeWords, stopwords("english"))
corpus <- tm_map(corpus, stemDocument)
dtm <- DocumentTermMatrix(corpus)
dtm
#We have 28 rows, 247 words(columns/unique words)
#maximum allowed sparsity for each term in dtm
#The sparse argument sets a numeric value for the maximal allowed sparsity for each term (word), i.e. the upper bound fot the sparsity of the terms:
dtm0 <- removeSparseTerms(dtm, sparse = 0.99)
dtm0
#non-/sparse entries 450/6466
  #which means frequencies that are greater than 0
#most cells in dtm are 0's, sparsity level of 93%
#Sparsity = (6466-450)/6466 = 93% of zeros (high sparsity)
#Let's take a look at the sparsity of the term instructor.
#It appears only once in a corpus with 28 documents. The sparsity of the term is: (28−1)/28=0.964.
#if threshold for sparsity is 99, if lower it is kept, so instructor word is kept
#way to get rid of sparse terms
dtm.df1 <- as.data.frame(as.matrix(dtm))
head(dtm.df1)
#turning it into a matrix and saving to new object, inspecting first 6 rows
#now a data set to be analyzed
#values inside are term frequency/count
dtm1 <- removeSparseTerms(dtm, sparse = 0.95)
dtm1
#have same number of documents, but less terms. Sparsity is much lower
dtm.df2 <- as.data.frame(as.matrix(dtm1))
head(dtm.df2)
#smaller more condensed dataset
#More sparse = more words we have, but have low frequency of use. 
#decrease sparsity goes from many words to few. Shrink number of columns, and have MORE information
#the words being kept are more important (more frequent)
dtm2 <- removeSparseTerms(dtm, sparse = 0.90)
dtm2
#even fewer terms when setting sparsity threshold so low
dtm3 <- removeSparseTerms(dtm, sparse = 0.85)
dtm3
#Decreasing sparsity:
#The argument sparse = .85 means that you will remove only terms that are more sparse than 0.85 (the upper bound for sparsity). If sparse = .01, then only terms that appear in (nearly) every document will be retained.
findAssocs(dtm2, "machin", 0.80)
findAssocs(dtm2, "machin", 0.30)
#last argument is level of correlation
#compute correlation of frequencies for each word
#traditional correlation, correlation coefficient (-1 - +1)
#transforming into dataframe
dtm.data <- as.data.frame(as.matrix(dtm2))
head(dtm.data)
#Plotting word frequencies
freq.dtm <- sort(colSums(dtm.data),decreasing=TRUE)
head(freq.dtm)
#colSums computes the sum for each column, most frequent -> least (decreasing=TRUE)
freq.data <- data.frame(word = names(freq.dtm),freq=freq.dtm)
head(freq.data)
#visual plotting frequency data
library(ggplot2)
ggplot(freq.data, aes(reorder(word, freq), freq))+geom_col() + xlab(NULL) + coord_flip() + ylab("Frequency") + theme(text = element_text(size = 15),axis.text.y = element_text(size = 5, angle = 45))
View(freq.plot)
library(wordcloud)
install.packages("wordcloud")
library(wordcloud)
set.seed(1234)
wordcloud(words = freq.data$word, freq = freq.data$freq, min.freq = 1, 
          max.words=200, random.order=FALSE, rot.per=0.35, 
          colors=brewer.pal(8, "Dark2"))

install.packages("plotly")
library(qgraph)
library(plotly)
library(dplyr)
# Compute the correlation matrix using the cor_auto function from qgraph:
cor.terms <- cor_auto(dtm.data)
# Define elements of the plot layout:
a <- list(showticklabels = TRUE, tickangle = -45)

# Plot the correlation matrix as a heatmap
plot.cor <- plot_ly(x = colnames(cor.terms), 
                    y = colnames(cor.terms),
                    z = cor.terms, type = "heatmap") %>%
  layout(xaxis = a,  showlegend = FALSE, margin =
           list(l=100,b=100,r=100,u=100))
# Save locally:
htmlwidgets::saveWidget(as_widget(plot.cor), file = "demo.html")
library(tm)
# You'll need to have the "Rgraphviz" installed. 
# Use the "BiocManager package to download 
# Rgraphviz from Bioconductor as follows:
install.packages("BiocManager")
library(BiocManager)
BiocManager::install("Rgraphviz")
# Generate the plot:
plot(dtm2, corThreshold = 0.6, weighting = TRUE, terms = Terms(dtm2))
