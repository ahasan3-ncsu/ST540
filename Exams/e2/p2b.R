library(rjags)
set.seed(13)

baz <- read.csv('paleo_dat.csv')
ageName <- unique(baz$Paleocoordinate.Age)
era <- as.numeric(as.factor(baz$Paleocoordinate.Age))
ageNumb <- unique(era)

# quantitative data
foo <- baz[!is.na(baz$Temperature.C),]
era <- as.numeric(as.factor(foo$Paleocoordinate.Age))

y <- foo$Temperature.C
x <- foo$Paleo.Lat
n1 <- length(x)

# interval data
egg <- baz[is.na(baz$Temperature.C),]
era_c <- as.numeric(as.factor(egg$Paleocoordinate.Age))

x_c <- egg$Paleo.Lat
n2 <- length(x_c)

I <- rep(1, n2)
mlo <- egg$Min.Temp
mhi <- egg$Max.Temp
lim <- data.frame(mlo, mhi)

jar <- list(y=y, x=x, era=era, x_c=x_c, era_c=era_c, I=I, lim=lim,
	    n1=n1, n2=n2, N=9)

model_2 <- textConnection('model {
	for (i in 1:n1) {
		y[i] ~ dnorm(muY[i], tau[1])
		muY[i] <- a[era[i]] + b[era[i]] * x[i] + c[era[i]] * x[i]^2
	}

	for (i in 1:n2) {
		I[i] ~ dinterval(y_c[i], lim[i,])
		y_c[i] ~ dnorm(muY_c[i], tau[1])
		muY_c[i] <- a[era_c[i]] + b[era_c[i]] * x_c[i] + c[era_c[i]] * x_c[i]^2
	}

	for (j in 1:N) {
		a[j] ~ dnorm(0, tau[2])
		b[j] ~ dnorm(0, tau[3])
		c[j] ~ dnorm(0, tau[4])
	}

	for (k in 1:4) {
		tau[k] ~ dgamma(0.01, 0.01)
	}

	# Latitude goes from -90 to 90
	# Array index goes from 1 to 181 (Lat. + 91)
	for (l in -90:90) {
		for (j in 1:N) {
			fitted[l+91, j] ~ dnorm(a[j] + b[j] * l + c[j] * l^2, tau[1])
		}
	}
}')

model2 <- jags.model(model_2, data=jar, n.chains=2)
update(model2, 1000)
samples2 <- coda.samples(model2, variable.names=c('a','b','c','fitted','tau'),n.iter=2000)

ESS <- effectiveSize(samples2)
ESS[which.min(ESS)]
ESS[which.max(ESS)]

dic2 <- dic.samples(model2, n.iter=2000)
dic2

bar <- summary(samples2)

for (i in 1:9) {
	ii <- ageNumb[i]
	fit2 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),3]
	lo2 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),1]
	hi2 <- bar$quantiles[(28+181*(ii-1)):(28+181*(ii-1)+180),5]

	fooMa <- subset(foo, Paleocoordinate.Age==ageName[i])
	plot(fooMa$Paleo.Lat, fooMa$Temperature.C, xlim=c(-90,90),
	     xlab='Paleo latitude', ylab='MAT (C)', main=ageName[i])

	lines(-90:90, fit2, lty=1)
	lines(-90:90, lo2, lty=2)
	lines(-90:90, hi2, lty=2)

	if (i == 1) {
		legend('topright', c('Data', 'Post mean', '95% interval'),
		       pch=c(1,NA,NA), lty=c(NA,1,2))
	}
}
