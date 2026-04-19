library(emoxicon)

authors.to.include <- table(tinyTrolls$author)>50
authors.to.include <- authors.to.include[which(authors.to.include==TRUE)]

tinyTrolls.dynega <- tinyTrolls[tinyTrolls$author %in% names(authors.to.include),]
tinyTrolls.dynega <- tinyTrolls.dynega[which(tinyTrolls.dynega$account_type=="Right"),]

library(tm)
tinyTrolls.dynega$content <- iconv(tinyTrolls.dynega$content, 'UTF-8', 'ASCII')
removeURL <- function(x) gsub("http[^[:space:]]*", "", x)
removeNumPunct <- function(x) gsub("[^[:alpha:][:space:]]*", "", x)
usableText <- function(x) stringr::str_replace_all(x,"[^[:graph:]]", " ")

corpus <- Corpus(VectorSource(tinyTrolls.dynega$content))
corpus <- tm_map(corpus, usableText)
corpus <- tm_map(corpus, removeURL)
corpus <- tm_map(corpus, tolower)
corpus <- tm_map(corpus, removePunctuation)
corpus <- tm_map(corpus, removeNumbers)
corpus <- tm_map(corpus, removeNumPunct)
corpus <- tm_map(corpus, removeWords, stopwords("english"))

for(i in 1:length(corpus)){
  tinyTrolls.dynega$text.tm[i] <- strwrap(corpus[[i]], 10000)
}

tinyTrolls.dynega$text.tm[[5]]


data.tinytrolls.dtm <- DocumentTermMatrix(corpus)
data.tinytrolls.dtm2 <- removeSparseTerms(data.tinytrolls.dtm, 0.99)

data.tinytrolls <- as.data.frame(as.matrix(data.tinytrolls.dtm2))

data.tinytrolls$Author <- tinyTrolls.dynega$author
data.tinytrolls$Author <- factor(data.tinytrolls$Author, levels = unique(data.tinytrolls$Author))

library(EGAnet)
colnames(data.tinytrolls[which(!data.tinytrolls$Author=="ANN1EMCCONNELL"),])
dynega.tinytrolls <- dynEGA(data = data.tinytrolls[which(!data.tinytrolls$Author=="ANN1EMCCONNELL"),], n.embed = 10, tau = 1,
                            delta = 1, id = 90, use.derivatives = 1,
                            level = "population", model = "TMFG", cor = "pearson")

plot(dynega.tinytrolls, plot.args = list(node.size = 3, node.label = colnames(dynega.tinytrolls$dynEGA$network)))


plot(dynega.tinytrolls$Derivatives$EstimatesDF[which(dynega.tinytrolls$Derivatives$EstimatesDF$ID=="ALBERTA_HAYNESS"),"great.Ord1"],type = "o")
plot(dynega.tinytrolls$Derivatives$EstimatesDF[which(dynega.tinytrolls$Derivatives$EstimatesDF$ID=="ALBERTA_HAYNESS"),"great.Ord2"],type = "o")


plot(dynega.tinytrolls$Derivatives$EstimatesDF[which(dynega.tinytrolls$Derivatives$EstimatesDF$ID=="ALBERTA_HAYNESS"),"great.Ord1"],
     dynega.tinytrolls$Derivatives$EstimatesDF[which(dynega.tinytrolls$Derivatives$EstimatesDF$ID=="ALBERTA_HAYNESS"),"great.Ord2"],
     type = "l")

plot(dynega.tinytrolls)

