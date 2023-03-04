# NBA free throw data
qs <- c(0.845, 0.847, 0.880, 0.674, 0.909, 0.898, 0.77, 0.801, 0.802, 0.875)
Ns <- c(75, 95, 63, 39, 83, 26, 41, 82, 54, 16)
Ys <- c(64, 72, 55, 27, 75, 24, 28, 66, 40, 13)

# initial guess
thetas <- matrix(0, 10, 1100)
m <- rep(0.2, 1100)

lpost <- function(m, theta) {
	lpri <- dnorm(m, 0, sqrt(2), log=TRUE)
	llik <- sum(dbeta(theta, exp(m)*theta, exp(m)*(1-theta), log=TRUE))
	return(lpri + llik)
}

for (i in 2:1100) {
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
