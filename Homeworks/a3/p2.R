x <- seq(0.01, 0.99, 0.01)

plot(x, dbeta(x, 25, 10), xlab='NDVI', ylab='Distribution', type='l', lty=4,
     col='blue')
lines(x, dbeta(x, 10, 15), type='l', lty=2, col='red')
lines(x, 0.9*dbeta(x, 25, 10) + 0.1*dbeta(x, 10, 15), type='l', lty=1,
      lwd=2, col='black')
legend('topleft', legend=c('Rain forest', 'Deforested area', 'Marginal NDVI'),
       lty=c(4,2,1), col=c('blue','red','black'))

prob <- (0.1 * dbeta(x, 10, 15)) / (0.1 * dbeta(x, 10, 15) + 0.9 * dbeta(x, 25, 10))
plot(x, prob, xlab='NDVI', ylab='Probability that a pixel is deforested.', type='l')
segments(x0=0.01, y0=0.9, x1=0.99, y1=0.9, lty=2, col='red')
legend('bottomleft', legend=c('Prob', 'Cutoff'), lty=c(1,2), col=c('black', 'red'))
