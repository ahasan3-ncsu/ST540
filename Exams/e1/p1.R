set.seed(13)

# Posteriors
x <- seq(0.42, 0.48, 0.0001)
plot(x, dbeta(x, 20035, 44701-20034), type='l', lty=1, col='green',
     xlim=c(0.43,0.46), ylab='Posterior distributions')
lines(x, dbeta(x, 20120, 45490-20119), lty=2, col='red')
legend('topright', legend=c('Level 30', 'Level 40'), lty=c(1, 2), col=c('green','red'))

# Posterior prob. that each level is optimal
n <- 100000

y1 <- rbeta(n, 20035, 44701-20034)
y2 <- rbeta(n, 20120, 45490-20119)

diff <- y1 - y2
hist(diff, breaks=50, freq=FALSE, main='', xlab='theta_1 - theta_2')
segments(x0=0, y0=0, x1=0, y1=120, lty=2, col='red')

sum(y1 > y2) / n
sum(y2 > y1) / n

# Prior sensitivity analysis
plot(x, dbeta(x, 20035, 44701-20034), type='l', lty=1, col='green',
     xlim=c(0.435,0.46), ylab='Posteriors for various priors for Level 30')
lines(x, dbeta(x, 20034.5, 44700.5-20034), lty=2, col='red')
lines(x, dbeta(x, 20036, 44702-20034), lty=3, col='blue')
lines(x, dbeta(x, 20039, 44701-20034), lty=4, col='cyan')
lines(x, dbeta(x, 20035, 44703-20034), lty=5, col='black')
legend('topleft',
       legend=c('a=1,b=1', 'a=0.5,b=0.5', 'a=2,b=2', 'a=5,b=1', 'a=1,b=3'),
       lty=c(1, 2, 3, 4, 5),
       col=c('green','red', 'blue', 'cyan', 'black'))

plot(x, dbeta(x, 20120, 45490-20119), type='l', lty=1, col='green',
     xlim=c(0.43,0.455), ylab='Posteriors for various priors for Level 40')
lines(x, dbeta(x, 20119.5, 45489.5-20119), lty=2, col='red')
lines(x, dbeta(x, 20121, 45491-20119), lty=3, col='blue')
lines(x, dbeta(x, 20124, 45490-20119), lty=4, col='cyan')
lines(x, dbeta(x, 20120, 45492-20119), lty=5, col='black')
legend('topleft',
       legend=c('a=1,b=1', 'a=0.5,b=0.5', 'a=2,b=2', 'a=5,b=1', 'a=1,b=3'),
       lty=c(1, 2, 3, 4, 5),
       col=c('green','red', 'blue', 'cyan', 'black'))
