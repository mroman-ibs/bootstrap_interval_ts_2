set.seed(12356)

GenerateARMA(n=10,arParameters=c(1,2),
             startingValues=c(2,3),
             maParameters=c(1,2,-1),
             randomProcPD=rnorm, parRandomProcPD=list(mean=0,sd=2),
             intervalPD=runif, parIntervalPD=list(min=0,max=1))



1*3+2*2+(-0.6745143)+2.0867973+2*(-1.9462754)+(-1)*(-0.8290554)

1*5.348788+2*3+(2.4159487)+(-0.6745143)+2*(2.0867973)+(-1)*(-1.9462754)


set.seed(12345)

testMA1 <- GenerateMA(10,bParameters=c(1,2),
                   randomProcPD=rnorm, parRandomProcPD=list(mean=0,sd=2),
                   intervalPD=runif, parIntervalPD=list(min=0,max=1))

testMA1

set.seed(123456)

testAR1 <- GenerateAR(100,bParameters=c(1,-0.25),
                   startingValues=c(2,1),
                   randomProcPD=rnorm, parRandomProcPD=list(mean=0,sd=2),
                   intervalPD=runif, parIntervalPD=list(min=0,max=1))


testAR1


set.seed(123456)

SimulateBootstrap(inputSample=testAR1$intervals,iterations = 10,blockLength=10)

matrix(c(1,2,3,4),nrow=4,ncol=2)


