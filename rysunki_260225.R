weatherTemp1

plot(weatherTemp1[1:100,"left"],type="l",col="black",xlab="time",ylab="ITS",
     ylim = c(min(weatherTemp1[1:100,"left"],weatherTemp1[1:100,"right"]),
              max(weatherTemp1[1:100,"left"],weatherTemp1[1:100,"right"])))

lines(weatherTemp1[1:100,"right"],type="l",col="black")

set.seed(123456)

tempTest1 <- SampleMEBoot(weatherTemp1)

head(tempTest1)

lines(tempTest1[1:100,"left"],type="l",col="blue")



plot(series_ARMA_ex_100$intervals[1:50,"left"],type="l",col="grey28",xlab="time",ylab="ITS",
     ylim = c(min(series_ARMA_ex_100$intervals[1:50,"left"],series_ARMA_ex_100$intervals[1:50,"right"])-1,
              max(series_ARMA_ex_100$intervals[1:50,"left"],series_ARMA_ex_100$intervals[1:50,"right"])))

lines(series_ARMA_ex_100$intervals[1:50,"right"],type="l",col="black")

set.seed(123456)

tempTest1 <- SampleMEBoot(series_ARMA_ex_100$intervals)

head(tempTest1)

lines(tempTest1[1:50,"left"],type="l",col="red")

lines(tempTest1[1:50,"right"],type="l",col="blue")
