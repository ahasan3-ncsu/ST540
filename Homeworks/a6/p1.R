library(geoR)
library(rjags)
set.seed(13)

Y <- gambia[,3]
X <- scale(gambia[,4:8])
n <- length(Y)

model_string <- textConnection('model{
	# Likelihoods
	for (i in 1:n) {
		Y[i] ~ dbern(p[i])
		logit(p[i]) <- beta[1] + beta[2] * X[i, 1] + beta[3] * X[i, 2]
			+ beta[4] * X[i, 3] + beta[5] * X[i, 4] + beta[6] * X[i, 5]
	}

	# Priors
	for (j in 1:6) {
		beta[j] ~ dnorm(0, 0.01)
	}

	# PPD checks
	for (i in 1:n) {
		Y2[i] ~ dbern(p[i])
	}
	D[1] <- mean(Y2[])
	D[2] <- sd(Y2[])
}')

jar <- list(Y=Y, X=X, n=n)
model <- jags.model(model_string, data=jar, n.chains=2)
update(model, 1000)

params <- c('D', 'beta')
samples <- coda.samples(model, variable.names=params, n.iter=10000)

D <- samples[[1]]

summary(samples)
plot(samples)

D0 <- c(mean(Y), sd(Y))
Dnames <- c('Mean Y', 'SD Y')

pval <- rep(0, 2)
names(pval) <- Dnames

for (j in 1:2) {
	pval[j] <- mean(D[,j] > D0[j])
	plot(density(D[,j]), xlim=range(c(D0[j], D[,j])),
	     xlab='D', ylab='Posterior probability',
	     main=paste0(Dnames[j],', Bayesian P-value: ',pval[j]))
	abline(v=D0[j], col=2)
	legend('topleft', c('Model', 'Data'), lty=1, col=1:2, bty='n')
}

pval
