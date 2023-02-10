props <- c(0.845, 0.847, 0.880, 0.674, 0.909, 0.898, 0.77, 0.801, 0.802, 0.875)
clatt <- c(75, 95, 63, 39, 83, 26, 41, 82, 54, 16)
clmak <- c(64, 72, 55, 27, 75, 24, 28, 66, 40, 13)

x <- seq(0, 1, 0.01)
plot(x, dbeta(x, clmak[1]+1, clatt[1]-clmak[1]+1), type='l', ylim=c(0,14),
     xlab='Success rate', ylab='Posterior density')
for (i in 1:10) {
	lines(x, dbeta(x, clmak[i]+1, clatt[i]-clmak[i]+1), type='l')
	print(c(mean(rbeta(1000, clmak[i]+1, clatt[i]-clmak[i]+1)),
		qbeta(0.5, clmak[i]+1, clatt[i]-clmak[i]+1),
		qbeta(0.025, clmak[i]+1, clatt[i]-clmak[i]+1),
		qbeta(0.975, clmak[i]+1, clatt[i]-clmak[i]+1)))
}

# Beta(2, 2) prior
plot(x, dbeta(x, clmak[1]+2, clatt[1]-clmak[1]+2), type='l', ylim=c(0,14),
     xlab='Success rate', ylab='Posterior density')
for (i in 1:10) {
	lines(x, dbeta(x, clmak[i]+2, clatt[i]-clmak[i]+2), type='l')
	print(c(mean(rbeta(1000, clmak[i]+2, clatt[i]-clmak[i]+2)),
		qbeta(0.5, clmak[i]+2, clatt[i]-clmak[i]+2),
		qbeta(0.025, clmak[i]+2, clatt[i]-clmak[i]+2),
		qbeta(0.975, clmak[i]+2, clatt[i]-clmak[i]+2)))
}
