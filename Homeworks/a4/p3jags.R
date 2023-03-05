library(rjags)
set.seed(13)

# NBA free throw data
qs <- c(0.845, 0.847, 0.880, 0.674, 0.909, 0.898, 0.77, 0.801, 0.802, 0.875)
Ns <- c(75, 95, 63, 39, 83, 26, 41, 82, 54, 16)
Ys <- c(64, 72, 55, 27, 75, 24, 28, 66, 40, 13)

model_string <- textConnection('model {
	# Likelihoods
	for (i in 1:10) {
		Y[i] ~ dbin(theta[i], n[i])
	}

	# Priors
	for (i in 1:10) {
		theta[i] ~ dbeta(exp(m)*q[i], exp(m)*(1-q[i]))
	}
	m ~ dnorm(0, 0.1)
}')

jar <- list(Y=Ys, n=Ns, q=qs)
ini <- list(theta=runif(10), m=0.2)

model <- jags.model(model_string, data=jar, inits=ini, n.chains=2)
update(model, 1000)

params <- c('theta', 'm')
samples <- coda.samples(model, variable.names=params, n.iter=10000)

summary(samples)
plot(samples)
