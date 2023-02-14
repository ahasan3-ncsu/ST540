n <- 100000

y1 <- rbeta(n, 20035, 44701-20034)
y2 <- rbeta(n, 20120, 45490-20119)

diff <- y1 - y2
hist(diff, breaks=50, freq=FALSE)

sum(y1 > y2) / n
sum(y2 > y1) / n
