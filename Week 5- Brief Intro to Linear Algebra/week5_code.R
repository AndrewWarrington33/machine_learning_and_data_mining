#Week 5 - Brief Intro to Linear Algebra
X <- matrix(c(1,2,3,4,5,6,7,8,9), nrow = 3, ncol = 3, byrow = TRUE)
X
t(X)
#Transpose of transposed X is equal to original matrix
t(t(X))
#Premultiplication by identity matrix: IA = A
A <-matrix(c(1,2,3,4,5,6,7,8,9), nrow = 3, ncol = 3, byrow = TRUE)
A
#Then identity matrix with same dimensionality as A
# I%*%A -> matrix multiplication operator in are, multiply I by A
I <-matrix(c(1,0,0,0,1,0,0,0,1), nrow=3, ncol=3, byrow=TRUE)
I%*%A
#The inverse of a square matrix
#Matrix inverse
#AB=I, then
#BA=I
#B is called the inverse of A: A^-1
A <- matrix(c(1,0.7,0.8,
              0.7,1,0.5,
              0.8,0.5,1), nrow = 3, ncol = 3, byrow = TRUE)
A
#^ a square symmetric matrix
#Solve finds the inverse of A, which is B
B <-solve(A)
B
#Pre-multiplying B by A gives us the identity matrix
round(B%*%A)

#Calculate the inverse of a correlation matrix: R^-1
install.packages("EGAnet")
library(EGAnet)
colnames(depression[,c(23,45,69,78)])
#Calculating the correlation matrix with cor function
cor <-cor(na.omit(depression[,c(23,45,69,78)]))
cor
#correlation between nCriteria and Beck Depression Inventory
cor[1,2]
#calculate cofactor of I and J
mat <- matrix(c(1,2,3,4,5,6,7,8,9), nrow = 3, ncol = 3, byrow = TRUE)
mat
#The minor matrix X_-(2,3)
#Removing elements row 2, and column 3
mat[-c(2), -c(3)]
#use minus if I+J is odd, use plus if I+J is even
#Cofactor of X_-(2,3) -> 2+3 = 5, which is odd so use (-1)
(-1)^(2+3)*det(mat[-c(2), -c(3)])
#Cofactor of X_-(2,3)
#Calculate cofactor of i,j
#nCriteria and BDI_total
cof12<-(-1)^(1+2)*det(cor[-c(1), -c(2)])
cof12
#Inverse = cofactor i,j divided by determinat of R
cof12/det(cor)
#the same as doing 
solve(cor)[1,2]
#Inverse of correlation matrix is cofactor of i,j / determinant of R
# R^-1 = delta i,j / detR
#Expand to all entries: obtain inverse of correlation matrix
grid <- expand.grid(x=1:ncol(cor), y = 1:ncol(cor))
grid
# 1st row, 1st column
det.cor <- det(cor)
det.cor
#calculate cofactor for each element in the grid, and divide by determinant of correlation matrix
inverse.cor <-apply(grid,
                    1,
                    function(x){
                      return(
                        
                     (((-1)^(x[1] + x[2]))*det(cor[-x[1],-x[2]]))/det.cor)
                    })
#Transform vector into matrix
inverse.cor <-matrix(inverse.cor, nrow = nrow(cor), ncol = ncol(cor))
inverse.cor
#or just use solve function: both solve inverse of correlation matrix
solve(cor)
#Calculate partial correlations using matrix algebra
#inverse of variance-covariance matrix is the precision/concentration matrix
#making variance-covariance matrix
cov1<-cov(depression[,c(45,69,78)], use = "pairwise.complete.obs")
cov1
#Diagonal is the variances
#non-diagonal is the co-variances
#Correlation matrix is standardized version of covariance matrix
  #the associations are bounded between -1 and 1
#Transform covariance matrix intro partial correlation matrix
prec.matrix <- solve(cov1)
prec.matrix
#Take precision matrix and standardize it with cov2cor function from matrix package
kappa <- cov2cor(prec.matrix)
#Save standardized version in kappa
kappa <- -1*kappa
diag(kappa) <-1
kappa <-forceSymmetric(kappa)#not a function?
kappa
#partial correlation matrix:
  #linear relationship of two variables is calculated controlling affect of other variables in the dataset
#code below does the same thing
library(corpcor)
cor1<-cor(depression[,c(45,69,78)], use = "pairwise.complete.obs")
partcor1<-cor2pcor(cor1)
partcor1
#partial correlations control the affect of other variables
