jar <- read.csv('Growth_curves_data.csv')

means <- c()
devs <- c()

for (i in 1:4) {
	tmp <- jar$Mass[jar$Taxon.ID == i]
	means[i] <- mean(tmp)
	devs[i] <- sd(tmp)
}

names1 <- c('Gorgosaurus', 'Albertosaurus', 'Daspletosaurus', 'Tyrannosaurus')
names2 <- c('Means', 'Standard deviations')

mat <- cbind(means, devs)
rownames(mat) <- names1
colnames(mat) <- names2
mat

plot(jar$Mass, jar$Age, pch=jar$Taxon.ID, xlab='Mass', ylab='Age')
legend(x='bottomright', legend=names1, pch=1:4)

model <- lm(log(jar$Mass) ~ log(jar$Age))
summary(model)
plot(log(jar$Age), log(jar$Mass), xlab='log(Age)', ylab='log(Mass)')
abline(model, lty=1, col='red')
legend(x='topleft', legend='linear fit', lty=1, col='red')
