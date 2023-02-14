LevAssign <- function(a1, b1, a2, b2, n1, Y1, n2, Y2) { # Hyperparameters and current data
	level30 <- rbeta(1, a1+Y1, b1+n1-Y1)            # Sampling from level 30 posterior
	level40 <- rbeta(1, a2+Y2, b2+n2-Y2)            # Sampling from level 40 posterior
	if (level30 > level40) return(1)                # Checking which sample is larger and
	else return(2)                                  # assigning random treatment accordingly
}

simLen <- 1000
prop30 <- theta1 <- prop40 <- theta2 <- rep(0, simLen)
a1 <- b1 <- a2 <- b2 <- 1
d1 <- d2 <- 0

for (t in 1:simLen) {
	level <- LevAssign(a1, b1, a2, b2, 0, 0, 0, 0)

	if (level == 1) {
		suc <- rbinom(1, 100, 20034/44700)
		a1 <- a1 + suc; b1 <- b1 + 100 - suc
		d1 <- d1 + 100
	} else {
		suc <- rbinom(1, 100, 20119/45489)
		a2 <- a2 + suc; b2 <- b2 + 100 - suc
		d2 <- d2 + 100
	}

	prop30[t] <- d1/t/100
	prop40[t] <- d2/t/100

	theta1[t] <- a1 / (a1 + b1)
	theta2[t] <- a2 / (a2 + b2)
}

plot(prop30, type='l')
plot(prop40, type='l')

plot(theta1, type='l')
plot(theta2, type='l')
