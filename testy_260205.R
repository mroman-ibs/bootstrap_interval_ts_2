head(testMA1)


set.seed(123456)

results_test_MA1 <- CompareMethods(testMA1$intervals,iterations = 100,blockLength=5,geomProb = 1/6)

results_test_MA1


PlotResults(results_test_MA1,resultName = "results_test_MA1",pdfSave = FALSE)

set.seed(123456)

test_ARMA1 <- GenerateARMA2(n=100,list(ar = c(0.8897, -0.4858), ma = c(-0.2279, 0.2488)),
                            intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=0.5)

test_ARMA1

head(test_ARMA1)

is.matrix(test_ARMA1$intervals)

(0.03774045-0.05019276)/0.03774045
