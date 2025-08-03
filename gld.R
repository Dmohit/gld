#install.packages(c('quantmod', 'gld'))
library(quantmod)
library(gld)
#can try MSFT, NVDA, AMD
getSymbols('GME', from = "2025-01-01", to = "2025-06-30",
            periodicity = "daily")

l_returns <- diff(log(GME$GME.Adjusted), 1)
l_returns <- l_returns[-1]

m <- mean(l_returns)
s <- sd(l_returns)

plot(density(l_returns), main = 'Density of Log Returns with Normal Density')
grid(10, 10)
curve(dnorm(x, m, s), add = TRUE, lty = 'dashed', col = 'blue')
legend("topleft", legend = c('Estimated Density', 'Fitted Normal'),
        lty = c('solid', 'dashed'), col = c('black', 'blue'))

dev.new()
qqnorm(l_returns)
qqline(l_returns)
grid(10,10)

mlr <- fit.fkml(l_returns, method = 'ml')
starr <- fit.fkml(l_returns, method = 'SM')
lmom <- fit.fkml(l_returns, method = 'TL')

summary(mlr)
summary(starr)
summary(lmom)

dev.new()
hist(l_returns, main = 'ML', breaks = 'FD', freq = FALSE, ylim = c(0, 15))
chosen <- mlr
plotgld(lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl", add = TRUE)

dev.new()
hist(l_returns, main = 'Starship', freq = FALSE)
chosen <- starr
plotgld(lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl", add = TRUE)

dev.new()
hist(l_returns, main = 'L-Moments', freq = FALSE)
chosen <- lmom
plotgld(lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl", add = TRUE)

set.seed(4201)
chosen <- mlr
dev.new()
par(mfrow = c(1,2))
rr <- rgl(120, lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl")
qqplot(y = unclass(l_returns) , x = rr, main = 'ML Estimate GLD')
qqline(l_returns,
        distribution =
        function(p) qgl(p, lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
                            lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],       param = "fmkl"),
                            probs = c(0.2, 0.8), col = 'blue', lty = 'dashed')
grid(10,10)
qqnorm(unclass(l_returns))
qqline(unclass(l_returns))
grid(10, 10)

probs = seq(0,1, 0.01)
chosen <- mlr
rcor.gld <- function(d)
{
    rr <- rgl(120, lambda1 = chosen$lambda[1], lambda2 = chosen$lambda[2],
        lambda3 = chosen$lambda[3], lambda4 = chosen$lambda[4],
        param = "fmkl")
    return(cor(quantile(unclass(l_returns), probs),
                quantile(rr, probs),
                method = 'pearson'))
}

m <- mean(l_returns)
s <- sd(l_returns)

rcor.norm <- function(d)
{
    rn <- rnorm(120, m, s)
    return(cor(quantile(unclass(l_returns), probs),
                quantile(rn, probs),
                method = 'pearson'))
}

set.seed(4201)
r1 <- sapply(1:2000, FUN = rcor.gld)

set.seed(4201)
r2 <- sapply(1:2000, FUN = rcor.norm)

dis_probs <- c(0, 0.025, 0.05, 0.1, 0.2, 0.5, 0.7, 0.9, 1)
quantile(r1, dis_probs)
quantile(r2, dis_probs)

