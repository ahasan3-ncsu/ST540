library(rjags)
set.seed(13)

baz <- read.csv('paleo_dat.csv')
ageName <- unique(baz$Paleocoordinate.Age)
ageNumb <- unique(as.numeric(as.factor(baz$Paleocoordinate.Age)))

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

	# Latitude goes from -90 to 90
	# Array index goes from 1 to 181 (Lat. + 91)
	for (l in -90:90) {
		for (j in 1:N) {
			fitted[l+91, j] ~ dnorm(a[j] + b[j] * l + c[j] * l^2, tau[j])
		}
	}
}')

model1 <- jags.model(model_1, data=jar, n.chains=2)
update(model1, 1000)
samples1 <- coda.samples(model1, variable.names=c('a','b','c','fitted','tau'),n.iter=2000)

ESS <- effectiveSize(samples1)
ESS[which.min(ESS)]
ESS[which.max(ESS)]

dic1 <- dic.samples(model1, n.iter=2000)
dic1

bar <- summary(samples1)
write.table(bar$quantiles, file='bar.txt')

for (i in 1:9) {
	ii <- ageNumb[i]
	fit1 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),3]
	lo1 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),1]
	hi1 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),5]

	fooMa <- subset(foo, Paleocoordinate.Age==ageName[i])
	plot(fooMa$Paleo.Lat, fooMa$Temperature.C, xlim=c(-90,90),
	     xlab='Paleo latitude', ylab='MAT (C)', main=ageName[i])

	lines(-90:90, fit1, lty=1)
	lines(-90:90, lo1, lty=2)
	lines(-90:90, hi1, lty=2)

	if (i == 1) {
		legend('topright', c('Data', 'Post mean', '95% interval'),
		       pch=c(1,NA,NA), lty=c(NA,1,2))
	}
}
