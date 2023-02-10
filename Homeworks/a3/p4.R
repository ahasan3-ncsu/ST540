Nr <- 2820
Yr <- 563
Nw <- 27
Yw <- 10

x <- seq(0, 1, 0.01)
plot(x, dgamma(x, 563.1, 2820.1), xlab='theta', ylab='posterior',
     type='l', lty=1, col='blue')
lines(x, dgamma(x, 10.1, 27.1), type='l', lty=2, col='red')
legend('topright', legend=c('Regular season', 'World series'),
       lty=c(1,2), col=c('blue','red'))

c(qgamma(0.025, 563.1, 2820.1), qgamma(0.975, 563.1, 2820.1))
c(qgamma(0.025, 10.1, 27.1), qgamma(0.975, 10.1, 27.1))
