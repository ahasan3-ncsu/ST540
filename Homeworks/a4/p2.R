library(invgamma)
set.seed(13)

# simulated dataset
Yn <- rnorm(50, mean=10, sd=2)
Ym <- rnorm(50, mean=10+1, sd=2)
print(c(mean(Yn), mean(Ym)-mean(Yn), (sd(Yn)+sd(Ym))^2/4))

# vectors for iterations
mu <- delta <- sig2 <- rep(NA, 11000)
mu[1] <- 10
delta[1] <- 1
sig2[1] <- 4

sYn <- sum(Yn)
sYm <- sum(Ym)

for (i in 2:11000) {
	mu[i] <- rnorm(1,
		(sYn+sYm-50*delta[i-1])/(100+sig2[i-1]/10000),
		(100*sqrt(sig2[i-1]))/(sqrt(1000000 + sig2[i-1])))
	delta[i] <- rnorm(1,
		(sYm-50*mu[i])/(50+sig2[i-1]/10000),
		(100*sqrt(sig2[i-1]))/(sqrt(500000 + sig2[i-1])))
	sig2[i] <- rinvgamma(1,
		shape=50.01,
		rate=sum((Yn-mu[i])^2)/2+sum((Ym-mu[i]-delta[i])^2)/2+0.01)
}

mu <- mu[-(1:1000)]
delta <- delta[-(1:1000)]
sig2 <- sig2[-(1:1000)]

hist(mu, breaks=50)
hist(delta, breaks=50)
hist(sig2, breaks=50)
