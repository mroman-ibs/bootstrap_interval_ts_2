library(robcp)

Z <- c(rnorm(20), rnorm(20, 2))

Z

lrv(Z,method = "kernel",control=(version="mean"))

var(Z)

var(Z)*2/sqrt(pi)

Z1 <- matrix(rnorm(40),ncol=2)

Z1

lrv(Z1)

var(Z1[,1])

cov(Z1[,1],Z1[,2])

2+2

int1 <- c(0,4)

names(int1) <- c("left","right")

int2 <- c(2,8)

names(int2) <- c("left","right")

CalculateCP(int1,int2)

set.seed(123456)

CoveragePercentage(test_ARMA1$intervals,blockLength=5)


set.seed(123456)

CoveragePercentage(test_ARMA1$intervals,blockLength=5,bootstrapType = "SampleMBB")

set.seed(123456)

CoveragePercentage(test_ARMA1$intervals,bootstrapType = "SampleMEBoot")

set.seed(123456)

testCP1 <- CompareCP(test_ARMA1$intervals,iterations = 500)

testCP1

xtable(testCP1)

set.seed(123456)

testCP_AR1_100_5 <- CompareCP(series_AR1_100$intervals,iterations=500,weight=0.05,blockLength=5)

testCP_AR1_100_5


set.seed(123456)

test_CP_CS2010Euro_6 <- CompareCP(data2010EuroFix,iterations =500,weight=0.01,blockLength=6)

test_CP_CS2010Euro_6

set.seed(123456)

testCP_WeatherHum_10 <- CompareCP(weatherHumidity1,iterations =500,weight=0.05,blockLength=10)

testCP_WeatherHum_10