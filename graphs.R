set.seed(4201)
chosen <- mlr

png('QQ Compare.png', 1920, 1080)
par(mfrow = c(1,2))
par(cex = 1.8)
rr <- rgl(120, lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl")
qqplot(y = unclass(l_returns) , x = rr,
        main = 'ML Estimate GLD',
        xlab = 'Theoritical Quantile',
        ylab = 'Sample Quantile',
        cex.lab = 1.25, cex.main = 1.5, cex = 1.6)
qqline(l_returns,
        distribution =
        function(p) qgl(p, lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
                            lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],       param = "fmkl"),
                            probs = c(0.2, 0.8),
                            col = 'blue', lwd = 2.9, lty = 'dashed')
grid(10,10, lwd = 2.9)
par(cex = 1.8)
qqnorm(unclass(l_returns),
        main = 'Normal Estimate',
        xlab = 'Theoritical Quantile',
        ylab = 'Sample Quantile',
        cex.lab = 1.25, cex.main = 1.5, cex = 1.6)
qqline(unclass(l_returns),
        col = 'blue', lwd = 2.9, lty = 'dashed')
grid(10, 10, lwd = 2.9)
dev.off()

png('Naive.png', 850, 850)
par(cex = 1.8)
plot(density(l_returns), main = 'Density of Log Returns with Normal Density',
        cex.lab = 1.25, cex.main = 1.5, cex = 1.6)
grid(10,10, lwd = 2.9)
curve(dnorm(x, m, s), add = TRUE, lty = 'dashed', col = 'blue', lwd = 2.9)
legend("topleft", legend = c('Estimated Density', 'Fitted Normal'),
        lty = c('solid', 'dashed'), col = c('black', 'blue'))
dev.off()

png('Histogram.png', 850, 850)
par(cex = 1.8)
hist(l_returns, main = 'Histogram of returns with ML estimate of gld',
        breaks = 'FD', freq = FALSE, ylim = c(0, 15),
        cex.lab = 1.25, cex.main = 1.5, cex = 1.6,
        xlab = 'Log Returns')
chosen <- mlr
plotgld(lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl", add = TRUE, lwd = 2.9)
dev.off()
