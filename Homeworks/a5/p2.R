library(rjags)
set.seed(13)

# placebo
Y1 <- c(2.0, -3.1, -1.0, 0.2, 0.3, 0.4)
Ybar1 <- mean(Y1)
sig2.1 <- mean((Y1-Ybar1)^2)
n1 <- length(Y1)

# treatment
Y2 <- c(-3.5, -1.6, -4.6, -0.9, -5.1, 0.1)
Ybar2 <- mean(Y2)
sig2.2 <- mean((Y2-Ybar2)^2)
n2 <- length(Y2)

# pooled variance
del.hat <- Ybar2 - Ybar1
sig2 <- (n1 * sig2.1 + n2 * sig2.2) / (n1 + n2)
scale <- sqrt(sig2 * (1/n1 + 1/n2))
cred.int <- del.hat + scale * qt(c(0.025, 0.975), df=n1+n2)

cat('\n', strrep('#', 40), '\n Quantiles using pooled variance and JP\n',
    strrep('#', 40), '\n')
quantile(cred.int, c(0.025, 0.975))

cat('\n', strrep('-', 30), '\n P(delta < 0) =',
    pt((0-del.hat)/scale, n1+n2), '\n', strrep('-', 30), '\n')

# unequal variance
mu1 <- Ybar1 + sqrt(sig2.1/n1) * rt(100000, df=n1)
mu2 <- Ybar2 + sqrt(sig2.2/n2) * rt(100000, df=n2)
delta <- mu2 - mu1
plot(density(delta))

cat('\n', strrep('#', 40), '\n Quantiles using unequal variance and JP\n',
    strrep('#', 40), '\n')
quantile(delta, c(0.025, 0.975))

Fdelta <- ecdf(delta)
cat('\n', strrep('-', 30), '\n P(delta < 0) =',
    Fdelta(0), '\n', strrep('-', 30), '\n')

# jags
model_string <- textConnection('model {
	for (i in 1:N1) {
		Y1[i] ~ dnorm(mu, tau)
	}
	for (i in 1:N2) {
		Y2[i] ~ dnorm(mu+delta, tau)
	}
	mu ~ dnorm(0, 0.0001)
	delta ~ dnorm(0, 0.0001)
	tau ~ dgamma(0.1, 0.1)
}')

jar <- list(Y1=Y1, N1=n1, Y2=Y2, N2=n2)
model <- jags.model(model_string, data=jar, n.chains=2)
update(model, 1000)

params <- c('delta')
samples <- coda.samples(model, variable.names=params, n.iter=10000)

cat('\n', strrep('#', 40), '\n Summary of samples\n', strrep('#', 40), '\n')
summary(samples)

Fdelta2 <- ecdf(as.matrix(samples[1][,1]))
cat('\n', strrep('-', 30), '\n P(delta < 0) =',
    Fdelta2(0), '\n', strrep('-', 30), '\n')
