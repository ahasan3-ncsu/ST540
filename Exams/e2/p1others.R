# pooled variance; a[j] ~ dnorm(0, taua)
model_2 <- textConnection('model {
	for (i in 1:n) {
		y[i] ~ dnorm(muY[i], tau[1])
		muY[i] <- a[era[i]] + b[era[i]] * x[i] + c[era[i]] * x[i]^2
	}
	for (j in 1:N) {
		a[j] ~ dnorm(0, tau[2])
		b[j] ~ dnorm(0, tau[3])
		c[j] ~ dnorm(0, tau[4])
	}
	for (k in 1:4) {
		tau[k] ~ dgamma(0.01, 0.01)
	}
}')

# unpooled variance; a[j] ~ dnorm(0, taua)
model_3 <- textConnection('model {
	for (i in 1:n) {
		y[i] ~ dnorm(muY[i], tau[era[i]])
		muY[i] <- a[era[i]] + b[era[i]] * x[i] + c[era[i]] * x[i]^2
	}
	for (j in 1:N) {
		a[j] ~ dnorm(0, taua)
		b[j] ~ dnorm(0, taub)
		c[j] ~ dnorm(0, tauc)
		tau[j] ~ dgamma(0.1, 0.1)
	}
	taua ~ dgamma(0.01, 0.01)
	taub ~ dgamma(0.01, 0.01)
	tauc ~ dgamma(0.01, 0.01)
}')

# unpooled variance; a[j] ~ dnorm(mua, taua)
model_4 <- textConnection('model {
	for (i in 1:n) {
		y[i] ~ dnorm(muY[i], tau[era[i]])
		muY[i] <- a[era[i]] + b[era[i]] * x[i] + c[era[i]] * x[i]^2
	}
	for (j in 1:N) {
		a[j] ~ dnorm(mua, taua)
		b[j] ~ dnorm(mub, taub)
		c[j] ~ dnorm(muc, tauc)
		tau[j] ~ dgamma(0.1, 0.1)
	}
	mua ~ dnorm(0, 0.001)
	mub ~ dnorm(0, 0.001)
	muc ~ dnorm(0, 0.001)
	taua ~ dgamma(0.01, 0.01)
	taub ~ dgamma(0.01, 0.01)
	tauc ~ dgamma(0.01, 0.01)
}')
