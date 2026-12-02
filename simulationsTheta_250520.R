set.seed(123456)

results_Th13_ARMA_ex_100_5 <- CompareMethods(series_ARMA_ex_100$intervals,iterations = 500,blockLength=5,geomProb = 1/6,theta=1/3)

results_Th13_ARMA_ex_100_5

PlotResults(results_Th13_ARMA_ex_100_5,resultName = "results_ARMA_ex_100_5",yRangeVar = c(4,12),yRangeRM = c(0,3),yRangeLM = c(-1,2),
            pdfSave = FALSE)

MakeTableResults(results_Th13_ARMA_ex_100_5)

TableValMSE(results_Th13_ARMA_ex_100_5)


set.seed(123456)

CP_Th13_w005_ARMA_ex_100_5 <- CompareCP(series_ARMA_ex_100$intervals,iterations =500,weight=0.05,blockLength=5,geomProb = 1/6,theta=1/3)

CP_Th13_w005_ARMA_ex_100_5



set.seed(123456)

results_Th13_ARMA_wave_1000_10 <- CompareMethods(series_ARMA_wave_1000$intervals,iterations = 500,blockLength=10,theta=1/3)

results_Th13_ARMA_wave_1000_10

PlotResults(results_Th13_ARMA_wave_1000_10,resultName = "results_ARMA_wave_1000_10",yRangeVar = c(3,4.2),
            yRangeLM = c(-0.7,-0.3),yRangeRM = c(0.3,0.7),yRangeACF = c(-0.5,1),pdfSave = FALSE)

MakeTableResults(results_Th13_ARMA_wave_1000_10)

TableValMSE(results_Th13_ARMA_wave_1000_10)


set.seed(123456)

CP_Th13_w005_ARMA_wave_1000_10 <- CompareCP(series_ARMA_wave_1000$intervals,iterations =500,weight=0.05,blockLength=10,theta=1/3)

CP_Th13_w005_ARMA_wave_1000_10


set.seed(123456)

results_Th13_GARCH1_100_10 <- CompareMethods(series_GARCH1_100$intervals,iterations = 500,blockLength=10,theta=1/3)

results_Th13_GARCH1_100_10

PlotResults(results_Th13_GARCH1_100_10,resultName = "results_GARCH1_100_10",
            yRangeVar = c(0,1),yRangeLM = c(-0.6,-0.2),yRangeRM = c(0.3,0.8),yRangeACF = c(-0.4,1),pdfSave = FALSE)

MakeTableResults(results_Th13_GARCH1_100_10)

TableValMSE(results_Th13_GARCH1_100_10)

set.seed(123456)

CP_Th13_w005_GARCH1_100_10 <- CompareCP(series_GARCH1_100$intervals,iterations =500,weight=0.05,blockLength=10,theta=1/3)

CP_Th13_w005_GARCH1_100_10


set.seed(123456)

results_Th13_WeatherTemp_15 <- CompareMethods(weatherTemp1,iterations = 500,blockLength=15,theta=1/3)

results_Th13_WeatherTemp_15

PlotResults(results_Th13_WeatherTemp_15,resultName = "results_WeatherTemp_15",yRangeVar = c(30,37),yRangeLM = c(8,10),yRangeRM = c(13,15),
            pdfSave = FALSE)

MakeTableResults(results_Th13_WeatherTemp_15)

TableValMSE(results_Th13_WeatherTemp_15)


set.seed(123456)

CP_Th13_w005_WeatherTemp_15 <- CompareCP(weatherTemp1,iterations =500,weight=0.05,blockLength=15,theta=1/3)

CP_Th13_w005_WeatherTemp_15


set.seed(123456)

results_Th13_ElecDem_4 <- CompareMethods(elecDem1,iterations = 500,blockLength=4,theta=1/3)

results_Th13_ElecDem_4

PlotResults(results_Th13_ElecDem_4,resultName = "results_ElecDem_4",
            yRangeVar = c(4500000,7200000),yRangeLM = c(20000,26000),yRangeRM = c(34000,41000),
            yRangeACF = c(-0.4,1),pdfSave = FALSE)

MakeTableResults(results_Th13_ElecDem_4)

TableValMSE(results_Th13_ElecDem_4)

set.seed(123456)

CP_Th13_w005_ElecDem_4 <- CompareCP(elecDem1,iterations =500,weight=0.05,blockLength=4,theta=1/3)

CP_Th13_w005_ElecDem_4


set.seed(123456)

results_Th13_CS2010Euro_10 <- CompareMethods(data2010EuroFix,iterations = 500,blockLength=10,theta=1/3)

results_Th13_CS2010Euro_10

PlotResults(results_Th13_CS2010Euro_10,resultName = "results_CS2010Euro_10",
            yRangeLM = c(0.73,0.82),yRangeRM = c(0.745,0.84),yRangeVar = c(0.0005,0.002),pdfSave = FALSE)

MakeTableResults(results_Th13_CS2010Euro_10)

TableValMSE(results_Th13_CS2010Euro_10)


set.seed(123456)

CP_Th13_w005_CS2010Euro_10 <- CompareCP(data2010EuroFix,iterations =500,weight=0.05,blockLength=10,theta=1/3)

CP_Th13_w005_CS2010Euro_10