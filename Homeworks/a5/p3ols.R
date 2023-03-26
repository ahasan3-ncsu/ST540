library(MASS)

Y <- Boston[,14]
X <- scale(Boston[,1:13])
X <- cbind(1, X)
colnames(X)[1] <- 'intercept'

beta_mean <- solve(t(X) %*% X) %*% t(X) %*% Y
sig2 <- mean((Y - X %*% beta_mean)^2)
beta_cov <- sig2 * solve(t(X) %*% X)
beta_scale <- sqrt(diag(beta_cov))

beta_025 <- beta_mean + beta_scale * qt(0.025, df=length(Y))
beta_975 <- beta_mean + beta_scale * qt(0.975, df=length(Y))
beta_tab <- cbind(beta_025, beta_mean, beta_975)
colnames(beta_tab) <- c('lower', 'mean', 'upper')
beta_tab
