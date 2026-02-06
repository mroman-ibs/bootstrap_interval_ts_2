wave.dat <- read.table("wave.dat", header = T)

attach (wave.dat)

wave.arma <- arima(waveht, order = c(4,0,4))

wave.arma

coef(wave.arma)

library(MASS)

data(SP500)

library(tseries)

sp.garch <- garch(SP500, trace = F)

sp.garch
