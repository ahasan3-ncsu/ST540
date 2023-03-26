library(MASS)
library(rjags)
set.seed(13)

Y <- Boston[,14]
X <- scale(Boston[,1:13])
X <- cbind(1, X)
colnames(X)[1] <- 'intercept'

# uninformative gaussian priors
gauss_string <- textConnection('model {
	for (i in 1:n) {
		Y[i] ~ dnorm(inprod(X[i,], beta[]), taue)
	}
	beta[1] ~ dnorm(0, 0.0001)
	# X[i,1] = 1 for the intercept
	for (j in 2:p) {
		beta[j] ~ dnorm(0, taub * taue)
	}
	taue ~ dgamma(0.1, 0.1)
	taub ~ dgamma(0.1, 0.1)
}')

jar <- list(Y=Y, X=X, n=length(Y), p=ncol(X))
gauss_model <- jags.model(gauss_string, data=jar, n.chains=2)
update(gauss_model, 1000)

params <- c('beta')
samples_gauss <- coda.samples(gauss_model, variable.names=params, n.iter=10000)

plot(samples_gauss)

cat('\n', strrep('-', 30), '\n Effective sizes\n', strrep('-', 30), '\n')
effectiveSize(samples_gauss)
cat('\n', strrep('-', 30), '\n Gelman diagnostics\n', strrep('-', 30), '\n')
gelman.diag(samples_gauss)
cat('\n', strrep('-', 30), '\n Geweke diagnostics\n', strrep('-', 30), '\n')
geweke.diag(samples_gauss)

cat('\n', strrep('#', 60),
    '\n Summary of BLR model with uninformative Gaussian priors\n',
    strrep('#', 60), '\n')
summary(samples_gauss)

# classic least squares
lm_medv <- lm(Y ~ X-1)

cat('\n', strrep('#', 60),
    '\n Summary of classic least squares analysis using `lm`\n',
    strrep('#', 60), '\n')
summary(lm_medv)

# double exponential prior
dexp_string <- textConnection('model {
	for (i in 1:n) {
		Y[i] ~ dnorm(inprod(X[i,], beta[]), taue)
	}
	beta[1] ~ dnorm(0, 0.0001)
	# X[i,1] = 1 for the intercept
	for (j in 2:p) {
		beta[j] ~ ddexp(0, taub * taue)
	}
	taue ~ dgamma(0.1, 0.1)
	taub ~ dgamma(0.1, 0.1)
}')

dexp_model <- jags.model(dexp_string, data=jar, n.chains=2)
update(dexp_model, 1000)
samples_dexp <- coda.samples(dexp_model, variable.names=params, n.iter=10000)

cat('\n', strrep('#', 60),
    '\n Summary of BLR model with double exponential priors\n',
    strrep('#', 60), '\n')
summary(samples_dexp)

# posterior predictive distibutions
Ycut <- Y[1:500]
Ypred <- Y[501:506]
Xcut <- X[1:500,]
Xpred <- X[501:506,]

pred_string <- textConnection('model {
	for (i in 1:n) {
		Y[i] ~ dnorm(inprod(X[i,], beta[]), taue)
	}
	beta[1] ~ dnorm(0, 0.0001)
	# X[i,1] = 1 for the intercept
	for (j in 2:p) {
		beta[j] ~ dnorm(0, taub * taue)
	}
	taue ~ dgamma(0.1, 0.1)
	taub ~ dgamma(0.1, 0.1)

	for (k in 1:npred) {
		Ypred[k] ~ dnorm(inprod(Xpred[k,], beta[]), taue)
	}
}')

foo <- list(Y=Ycut, X=Xcut, Xpred=Xpred, n=length(Ycut), p=ncol(Xcut), npred=length(Ypred))
pred_model <- jags.model(pred_string, data=foo, n.chains=2)
update(pred_model, 1000)

params_pred <- c('Ypred')
samples_pred <- coda.samples(pred_model, variable.names=params_pred, n.iter=10000)

cat('\n', strrep('#', 60),
    '\n Summary of BLR model for posterior predictive distributions\n',
    strrep('#', 60), '\n')
summary(samples_pred)

for (i in 1:6) {
	plot(density(samples_pred[[1]][,i]), main='Prediction posterior')
	abline(v=Ypred[i], col='red')
}
