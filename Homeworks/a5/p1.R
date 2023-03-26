library(rjags)
set.seed(13)

model_string <- textConnection('model {
	Y1 ~ dpois(N1 * theta1)
	theta1 ~ dunif(0, 10)

	Y2 ~ dpois(N2 * theta2)
	theta2 ~ dunif(0, 10)

	# Ratio
	ratio <- theta2 / theta1
}')

jar <- list(Y1=563, N1=2820, Y2=10, N2=27)
model <- jags.model(model_string, data=jar, n.chains=2)
update(model, 1000)

params <- c('theta1', 'theta2', 'ratio')
samples <- coda.samples(model, variable.names=params, n.iter=10000)

plot(samples)
autocorr.plot(samples[1])

cat('\n', strrep('#', 30), '\n Summary of samples\n', strrep('#', 30), '\n')
summary(samples)

cat('\n', strrep('#', 30), '\n Effective sizes\n', strrep('#', 30), '\n')
effectiveSize(samples)

cat('\n', strrep('#', 30), '\n Gelman diagnostics\n', strrep('#', 30), '\n')
gelman.diag(samples)

cat('\n', strrep('#', 30), '\n Geweke diagnostics\n', strrep('#', 30), '\n')
geweke.diag(samples)
