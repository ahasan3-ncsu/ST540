set.seed(13)

# NBA free throw data
qs <- c(0.845, 0.847, 0.880, 0.674, 0.909, 0.898, 0.77, 0.801, 0.802, 0.875)
Ns <- c(75, 95, 63, 39, 83, 26, 41, 82, 54, 16)
Ys <- c(64, 72, 55, 27, 75, 24, 28, 66, 40, 13)

# iteration params
burn <- 1000
sim <- 11000

# initial guess
thetas <- matrix(0, 10, sim)
m <- rep(0, sim)

lpost <- function(m, theta) {
	lpri <- dnorm(m, 0, sqrt(10), log=TRUE)
	llik <- sum(dbeta(theta, exp(m)*qs, exp(m)*(1-qs), log=TRUE))
	return(lpri + llik)
}

for (i in 2:sim) {
	# Gibbs sampling
	for (j in 1:10) {
		thetas[j, i] <- rbeta(1, exp(m[i-1])*qs[j]+Ys[j],
		      exp(m[i-1])*(1-qs[j])+Ns[j]-Ys[j])
	}
	theta <- thetas[,i]

	# Metropolis sampling
	old <- m[i-1]
	for (k in 1:20) {
		can <- rnorm(1, old, 10)
		lR <- lpost(can, theta) - lpost(old, theta)
		if (log(runif(1)) < lR) {
			old <- can
		}
	}
	m[i] <- old
}

# discard burn-in
thetas <- thetas[,(burn+1):sim]
m <- m[(burn+1):sim]

# boxplots
boxplot(thetas, outline=FALSE, use.cols=FALSE, xlab='Index, i',
	ylab=expression(theta[i]))
boxplot(m, outline=FALSE, ylab='m')

# post. means, 95% credible interval
for (i in 1:10) {
	print(c(mean(thetas[i,]), quantile(thetas[i,], c(0.025, 0.5, 0.975))))
}
print(c(mean(m), quantile(m, c(0.025, 0.5, 0.975))))
