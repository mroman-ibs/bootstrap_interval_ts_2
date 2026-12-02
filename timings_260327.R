library(microbenchmark)


wynikiTim_ARMA_ex_100_20 <- CheckTimings(series_ARMA_ex_100$intervals,iterations = 500,blockLength=20,times=500)

print(wynikiTim_ARMA_ex_100_20)

boxplot(wynikiTim_ARMA_ex_100_20,names = bootNames,main=NA,col=colPal,xlab = NA)



