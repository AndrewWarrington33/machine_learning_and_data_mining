#Week 6-Brief Intro to Networks
library(graph)
A=matrix(c(0,1,0,
           1,0,1,
           0,1,0), ncol = 3, byrow = TRUE)
A
library(qgraph)
qgraph(A)
A2 = matrix(c(0,1,0,
              1,0,0,
              0,0,0), ncol = 3, byrow = TRUE)
qgraph(A2)
A3 = matrix(c(0,0,0,
              0,0,0,
              0,0,0), ncol = 3, byrow = TRUE)
A3
qgraph(A3)
#Adjacency matrix, 
A <- matrix(0, 10, 10)
A[1, 1:7] <- 1
A[7, 7:10] <- 1
A[8, 8:10] <- 1
diag(A) <- 0
A
#not symmetric, this is actually directed graph, but lets represent as undirected

qgraph(A, directed = FALSE)
#Summary metrics for the network
#shortest path length
library(igraph)
G <- as.igraph(qgraph(A, DoNotPlot = TRUE))
spl.g <- shortest.paths(G)
spl.g
#Average path length
aspl.g <- average.path.length(G)
aspl.g

#simpler network
G2 <- as.igraph(qgraph(B, DoNotPlot = TRUE))
aspl.g2 <- average.path.length(G2)
qgraph(B, directed = FALSE)
aspl.g #first network average path length
aspl.g2
#First network is more complicated than the second network
#degree of node one
degree(G)
#first node is one with highest degree (6)
#so, most central node
#closeness 
closeness(G)
G
#Weighted networks
A = matrix(c(0,0,1,
             1,0,0,
             0,1,0), ncol = 3, byrow = TRUE)
A
#This adjacency matrix cannot be undirected network, since it is not symmetric. A =/= A^T
qgraph(A, directed = TRUE)
A
A == t(A)

#Making an undirected adj. matrix
A_1 <- matrix(c(0,1,1,
                1,0,1,
                1,1,0), ncol = 3, byrow = TRUE)
A_1
A_1==t(A_1)
#Symmetric, matrix is equal to transpose of the matrix, undirected graph
#adjacency matrix
A10 = matrix(c(0,1,0,
               1,0,1,
               0,1,0), ncol = 3, byrow = TRUE)
A10 == t(A10)
par(mfrow=c(1,2))
qgraph(A10)
qgraph(t(A10))
#when plotted, they look the same. symmetrical, undirected graph
#Weight matrix
W = matrix(c(0,0.2,0,
             0.2,0,0.8,
             0,0.8,0), ncol = 3, byrow = TRUE)
W == t(W)
#both exactly equal
par(mfrow=c(1,2))
qgraph(W)
qgraph(t(W))
#Exactly the same weight, because they are undirected network
#Depression dataset

depression <-read.csv2("/Users/andrewwarrington/Library/CloudStorage/OneDrive-UniversityofVirginia/Spring-2023/PSYC 5710/Week 6-Intro to Networks/NetworkIntro/depression.csv", header = TRUE)
head(depression)
depression <-depression[,-1]
cor.bai <- cor_auto(depression[,48:68])
plot.bai <- qgraph(cor.bai, layout = "spring")
centralityPlot(plot.bai)
qgraph(cor.bai, layout = "spring", cut = 0.6)
#thickness starts to vary for associations greater than 6^
qgraph(cor.bai, layout = "spring", minimum = 0.6)
#Only associations greater than .6 shown
qgraph(cor.bai, layout = "circle", cut = 0.6)
qgraph(cor.bai, layout = "spring", cut = 0.6, theme = "gray")
qgraph(cor.bai, layout = "spring", cut = 0.6, theme = "Hollywood")
qgraph(cor.bai, layout = "spring", cut = 0.6, theme = "TeamFortress")
qgraph(cor.bai, layout = "spring", cut = 0.6, theme = "Reddit")
