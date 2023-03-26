library(MASS)

Y <- Boston[,14]
X <- scale(Boston[,1:13])
X <- cbind(1, X)
colnames(X)[1] <- 'intercept'

lm_medv <- lm(Y ~ X-1)
summary(lm_medv)
