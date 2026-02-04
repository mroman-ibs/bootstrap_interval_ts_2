macWart <- matrix(c(8.39, 8.61,9.54, 11.43,9.78, 11.29,10.22, 11.54,9.25, 10.03,10.60, 11.86,10.59, 11.24,12.02, 12.44,
                    8.14, 9.93,9.04, 10.72,7.39, 8.84,7.982, 8.55),ncol=2,byrow = TRUE)

macWart

apply(macWart,MARGIN = 2,FUN=mean)

midMacWart <- (macWart[,1]+macWart[,2])/2

midMacWart

spreadMacWart <- (macWart[,2]-macWart[,1])/2

spreadMacWart

var(midMacWart)

var(spreadMacWart)

cov(midMacWart,spreadMacWart)

var(macWart[,1])

var(macWart[,2])

cov(macWart[,2],macWart[,1])

library(meboot)

set.seed(345)
out <- meboot(x=c(4, 12, 36, 20, 8), reps=3, trim=0.25, elaps=TRUE)

out$x

out$ensemble

head(testAR1$intervals)

head(TransformToMidSpread(testAR1$intervals))

transfAR1 <- TransformToMidSpread(testAR1$intervals)

transfAR1

checkAR1 <- TransformToTimeSeries(transfAR1)

head(testAR1$intervals)

head(checkAR1)

set.seed(123456)

testMeBoot1 <- meboot(x=transfAR1[,"mid"],reps=2)

testMeBoot1$ensemble[,1]

plot(transfAR1[,"mid"],type="l")

lines(testMeBoot1$ensemble[,1],type="l",col="red")

testMeBoot2 <- meboot(x=transfAR1[,"spread"],reps=2)

testMeBoot2$ensemble

plot(transfAR1[,"spread"],type="l")

lines(testMeBoot2$ensemble[,1],type="l",col="red")

library(TSA)

set.seed(1235678)
garch01.sim <- garch.sim(alpha=c(.01,.9),n=500)
plot(garch01.sim,type='l', main='',ylab=expression(r[t]),xlab='t')

garch02.sim <- garch.sim(alpha=c(.01,.9),n=500,rnd = rnorm, mean=0, sd=5)



set.seed(1235678)

testGarch <- GenerateGARCH(n=100,alpha=c(.01,.9),intervalPD=runif, parIntervalPD=list(min=0,max=1))

testGarch

set.seed(123456)

testMEBoot1 <- SampleMEBoot(testAR1$intervals)

testMEBoot1

plot(testAR1$intervals[,"left"],type="l")

lines(testAR1$intervals[,"right"],type="l")

lines(testMEBoot1[,"left"],type="l",col="red")

lines(testMEBoot1[,"right"],type="l",col="red")
