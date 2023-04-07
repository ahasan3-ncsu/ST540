library(rjags)
set.seed(13)

# NBA free throw data
Ns <- c(75, 95, 63, 39, 83, 26, 41, 82, 54, 16)
Ys <- c(64, 72, 55, 27, 75, 24, 28, 66, 40, 13)
qs <- c(0.845, 0.847, 0.880, 0.674, 0.909, 0.898, 0.77, 0.801, 0.802, 0.875)
Xs <- log(qs) - log(1-qs)

model_string <- textConnection('model {
	# Likelihoods
	for (i in 1:10) {
		Y[i] ~ dbin(p[i], n[i])
		logit(p[i]) <- beta[1] + beta[2] * X[i]
	}

	# Priors
	beta[1] ~ dnorm(0, 0.01)
	beta[2] ~ dnorm(0, 0.01)

	# Posterior predictive checks
	for (i in 1:10) {
		Y2[i] ~ dbin(p[i], n[i])
		rate[i] <- Y2[i] / n[i]
	}
	D[1] <- min(Y2[])
	D[2] <- max(Y2[])
	D[3] <- max(Y2[]) - min(Y2[])
	D[4] <- min(rate[])
	D[5] <- max(rate[])
	D[6] <- max(rate[]) - min(rate[])
}')

jar <- list(Y=Ys, n=Ns, X=Xs)

model <- jags.model(model_string, data=jar, n.chains=2)
update(model, 1000)

params <- c('D', 'beta')
samples <- coda.samples(model, variable.names=params, n.iter=20000)

D <- samples[[1]]

summary(samples)
plot(samples[][,7:8])

# Compute the test stats for the data
rate <- Ys/Ns
D0   <- c(min(Ys), max(Ys), max(Ys)-min(Ys), min(rate), max(rate),
	  max(rate)-min(rate))
Dnames <- c("Min Y", "Max Y", "Range Y", "Min rate", "Max rate", "Range rate")

# Compute the test stats for the models
pval <- rep(0,6)
names(pval) <- Dnames

for (j in 1:6) {
	pval[j] <- mean(D[,j] > D0[j])
	plot(density(D[,j], adjust=5), xlim=range(c(D0[j], D[,j])),
	     xlab="D", ylab="Posterior probability",
	     main=paste0(Dnames[j],', Bayesian P-value: ',pval[j]))
	abline(v=D0[j], col=2)
	legend("topleft", c("Model","Data"), lty=1, col=1:2, bty="n")
}

pval
