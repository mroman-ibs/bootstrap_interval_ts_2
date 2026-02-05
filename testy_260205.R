head(testMA1)


set.seed(123456)

results_test_MA1 <- CompareMethods(testMA1$intervals,iterations = 100,blockLength=5,geomProb = 1/6)

results_test_MA1


PlotResults(results_test_MA1,resultName = "results_test_MA1",pdfSave = FALSE)
