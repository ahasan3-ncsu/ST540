x <- c(-3.3, 0.1, -1.1, 2.7, 2, -0.4)
y <- c(-2.6, -0.2, -1.5, 1.5, 1.9, -0.3)
plot(x, y, xlab='x', ylab='y')

x2s <- 0
y2s <- 0
xys <- 0
for (i in 1:length(x)) {
	x2s <- x2s + x[i]**2
	y2s <- y2s + y[i]**2
	xys <- xys + x[i]*y[i]
}

jig <- function(p) {
	f <- (1-p**2)**(-3) * exp(-(x2s - 2*p*xys + y2s)/2/(1-p**2))
	return(f)
}

step <- 0.01
poi <- seq(-0.99, 0.99, step)
fun <- rep(0, length(poi))

sum <- 0
for (i in 1:length(poi)) {
	fun[i] <- jig(poi[i])
	sum <- sum + fun[i] * step
}

for (i in 1:length(fun)) {
	fun[i] <- fun[i] / sum
}

plot(poi, fun, type='l', xlab='rho', ylab='pdf', col='blue')
segments(x0=-1, y0=1/2, x1=1, y1=1/2, lty=2, col='red')
legend('topleft', legend=c('Posterior', 'Prior'), lty=c(1,2),
       col=c('blue','red'))
