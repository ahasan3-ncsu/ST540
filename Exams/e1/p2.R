set.seed(13)

LevAssign <- function(a1, b1, a2, b2, n1, Y1, n2, Y2) { # Hyperparameters and current data
	level30 <- rbeta(1, a1+Y1, b1+n1-Y1)            # Sampling from level 30 posterior
	level40 <- rbeta(1, a2+Y2, b2+n2-Y2)            # Sampling from level 40 posterior
	if (level30 > level40) return(1)                # Checking which sample is larger and
	else return(2)                                  # assigning random treatment accordingly
}

nDays <- 1000
prop30 <- prop40 <- rep(0, nDays)
theta1 <- theta2 <- rep(0, nDays)
a1 <- b1 <- a2 <- b2 <- 1
d1 <- d2 <- 0

for (t in 1:nDays) {
	level <- LevAssign(a1, b1, a2, b2, 0, 0, 0, 0)

	if (level == 1) {
		d1 <- d1 + 100
		suc <- rbinom(1, 100, 20034/44700)
		a1 <- a1 + suc; b1 <- b1 + 100 - suc
	} else {
		d2 <- d2 + 100
		suc <- rbinom(1, 100, 20119/45489)
		a2 <- a2 + suc; b2 <- b2 + 100 - suc
	}

	prop30[t] <- d1/t/100
	prop40[t] <- d2/t/100

	theta1[t] <- a1/(a1 + b1)
	theta2[t] <- a2/(a2 + b2)
}

plot(prop30, type='l', lty=1, col='green', xlab='Days',
     ylab='Cumulative proportion of days', ylim=c(0,1))
lines(prop40, lty=2, col='red')
legend('center', legend=c('Level 30','Level 40'), lty=c(1,2),
       col=c('green','red'))

plot(theta1, type='l', lty=1, col='green', xlab='Days',
     ylab='Posterior means', ylim=c(0.4,0.5))
lines(theta2, lty=2, col='red')
legend('topright', legend=c('Level 30','Level 40'), lty=c(1,2),
       col=c('green','red'))
