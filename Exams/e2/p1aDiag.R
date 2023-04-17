library(rjags)
set.seed(13)

baz <- read.csv('paleo_dat.csv')
foo <- baz[!is.na(baz$Temperature.C),]
y <- foo$Temperature.C
x <- foo$Paleo.Lat
n <- length(x)
era <- as.numeric(as.factor(foo$Paleocoordinate.Age))
jar <- list(y=y, x=x, era=era, n=n, N=9)

model_1 <- textConnection('model {
	for (i in 1:n) {
		y[i] ~ dnorm(muY[i], tau[era[i]])
		muY[i] <- a[era[i]] + b[era[i]] * x[i] + c[era[i]] * x[i]^2
	}

	for (j in 1:N) {
		a[j] ~ dnorm(0, 0.001)
		b[j] ~ dnorm(0, 0.001)
		c[j] ~ dnorm(0, 0.001)
		tau[j] ~ dgamma(0.1, 0.1)
	}
}')

model1 <- jags.model(model_1, data=jar, n.chains=2)
update(model1, 1000)
samples1 <- coda.samples(model1, variable.names=c('a','b','c','tau'),n.iter=10000)

plot(samples1)
autocorr.plot(samples1)

ESS <- effectiveSize(samples1)
ESS[which.min(ESS)]
ESS[which.max(ESS)]

gelman.diag(samples1)
geweke.diag(samples1)
