# AR process, 1, -0.25, epsilon - N(0,1)

set.seed(12356)

series_AR1_100 <- GenerateARMA2(n=100,list(ar = c(1,-0.25)),
                                intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

series_AR1_100

PlotITS(series_AR1_100)


set.seed(12356)

series_AR1_1000 <- GenerateARMA2(n=1000,list(ar = c(1,-0.25)),
                                intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

PlotITS(series_AR1_1000)


# ARMA process a1=0.892, b1=0.532, exchange 

set.seed(12356)

series_ARMA_ex_100 <- GenerateARMA2(n=100,list(ar = c(0.892),ma=c(0.532)),
                                intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

series_ARMA_ex_100

PlotITS(series_ARMA_ex_100)


set.seed(12356)

series_ARMA_ex_1000 <- GenerateARMA2(n=1000,list(ar = c(0.892),ma=c(0.532)),
                                    intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

PlotITS(series_ARMA_ex_1000)


# ARMA, wave

set.seed(123456)

series_ARMA_wave_100 <- GenerateARMA2(n=100,list(ar = c(2.3402206, -2.5292539,  1.3754360, -0.3931939),
                                                  ma=c(-2.0925616,  1.0514877,  0.4342816, -0.3703649)),
                                     intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

PlotITS(series_ARMA_wave_100)

set.seed(123456)

series_ARMA_wave_1000 <- GenerateARMA2(n=1000,list(ar = c(2.3402206, -2.5292539,  1.3754360, -0.3931939),
                                                  ma=c(-2.0925616,  1.0514877,  0.4342816, -0.3703649)),
                                      intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

PlotITS(series_ARMA_wave_1000)



# GARCH, a1=0.1, a2=0.4, b1=0.2

set.seed(12356)

series_GARCH1_100 <- GenerateGARCH(n=100,alpha=c(0.1,0.4),beta = 0.2,
                                     intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

series_GARCH1_100

PlotITS(series_GARCH1_100)

set.seed(12356)

series_GARCH1_1000 <- GenerateGARCH(n=1000,alpha=c(0.1,0.4),beta = 0.2,
                                   intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

PlotITS(series_GARCH1_1000)


# GARCH, S&P500

set.seed(123456)

series_GARCH2_100 <- GenerateGARCH(n=100,alpha=c(0.004292,0.050054),beta = 0.946773,
                                   intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)

series_GARCH2_100

PlotITS(series_GARCH2_100)


set.seed(123456)

series_GARCH2_1000 <- GenerateGARCH(n=1000,alpha=c(0.004292,0.050054),beta = 0.946773,
                                   intervalPD=runif, parIntervalPD=list(min=0,max=1),sd=1)


PlotITS(series_GARCH2_1000)



# comparison of the bootstrap methods

# AR process, 1, -0.25, epsilon - N(0,1)

set.seed(123456)

results_AR1_100_5 <- CompareMethods(series_AR1_100$intervals,iterations = 500,blockLength=5,geomProb = 1/6)

results_AR1_100_5

PlotResults(results_AR1_100_5,resultName = "results_AR1_100_5",yRangeVar = c(1.5,4),yRangeRM = c(0,2),yRangeLM = c(-1,1),yRangeACF = c(-0.4,1),
            pdfSave = FALSE)

MakeTableResults(results_AR1_100_5)

TableValMSE(results_AR1_100_5)

set.seed(123456)

results_AR1_100_10 <- CompareMethods(series_AR1_100$intervals,iterations = 500,blockLength=10)

results_AR1_100_10

PlotResults(results_AR1_100_10,resultName = "results_AR1_100_10",yRangeVar = c(1.5,4),yRangeRM = c(0,2),yRangeLM = c(-1,1),yRangeACF = c(-0.4,1),
            pdfSave = TRUE)

MakeTableResults(results_AR1_100_10)

TableValMSE(results_AR1_100_10)

set.seed(123456)

results_AR1_100_20 <- CompareMethods(series_AR1_100$intervals,iterations = 500,blockLength=20)

results_AR1_100_20

PlotResults(results_AR1_100_20,resultName = "results_AR1_100_20",yRangeVar = c(1.5,4),yRangeRM = c(0,2),yRangeLM = c(-1,1),yRangeACF = c(-0.4,1),
            pdfSave = TRUE)

MakeTableResults(results_AR1_100_20)

TableValMSE(results_AR1_100_20)



set.seed(123456)

results_AR1_1000_5 <- CompareMethods(series_AR1_1000$intervals,iterations = 500,blockLength=5,geomProb = 1/6)

results_AR1_1000_5

MakeTableResults(results_AR1_1000_5)

TableValMSE(results_AR1_1000_5)

PlotResults(results_AR1_1000_5,resultName = "results_AR1_1000_5",yRangeVar = c(2.5,4),yRangeRM = c(0,1),yRangeLM = c(-1,0),yRangeACF = c(-0.2,1),
            pdfSave = TRUE)

set.seed(123456)

results_AR1_1000_10 <- CompareMethods(series_AR1_1000$intervals,iterations = 500,blockLength=10)

results_AR1_1000_10

PlotResults(results_AR1_1000_10,resultName = "results_AR1_1000_10",yRangeVar = c(2.5,4),yRangeRM = c(0,1),yRangeLM = c(-1,0),yRangeACF = c(-0.2,1),
            pdfSave = TRUE)

MakeTableResults(results_AR1_1000_10)

TableValMSE(results_AR1_1000_10)

set.seed(123456)

results_AR1_1000_20 <- CompareMethods(series_AR1_1000$intervals,iterations = 500,blockLength=20)

results_AR1_1000_20

PlotResults(results_AR1_1000_20,resultName = "results_AR1_1000_20",yRangeVar = c(2.5,4),yRangeRM = c(0,1),yRangeLM = c(-1,0),yRangeACF = c(-0.2,1),
            pdfSave = TRUE)

MakeTableResults(results_AR1_1000_20)

TableValMSE(results_AR1_1000_20)



# ARMA process a1=0.892, b1=0.532, exchange 

set.seed(123456)

results_ARMA_ex_100_5 <- CompareMethods(series_ARMA_ex_100$intervals,iterations = 500,blockLength=5,geomProb = 1/6)

results_ARMA_ex_100_5

PlotResults(results_ARMA_ex_100_5,resultName = "results_ARMA_ex_100_5",yRangeVar = c(4,12),yRangeRM = c(0,3),yRangeLM = c(-1,2),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_100_5)

TableValMSE(results_ARMA_ex_100_5)

set.seed(123456)

results_ARMA_ex_100_10 <- CompareMethods(series_ARMA_ex_100$intervals,iterations = 500,blockLength=10)

results_ARMA_ex_100_10

PlotResults(results_ARMA_ex_100_10,resultName = "results_ARMA_ex_100_10",yRangeVar = c(4,12),yRangeRM = c(0,3),yRangeLM = c(-1,2),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_100_10)

TableValMSE(results_ARMA_ex_100_10)

set.seed(123456)

results_ARMA_ex_100_20 <- CompareMethods(series_ARMA_ex_100$intervals,iterations = 500,blockLength=20)

results_ARMA_ex_100_20

PlotResults(results_ARMA_ex_100_20,resultName = "results_ARMA_ex_100_20",yRangeVar = c(4,12),yRangeRM = c(0,3),yRangeLM = c(-1,2),yRangeACF = c(-0.4,1),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_100_20)

TableValMSE(results_ARMA_ex_100_20)


set.seed(123456)

results_ARMA_ex_1000_5 <- CompareMethods(series_ARMA_ex_1000$intervals,iterations = 500,blockLength=5,geomProb = 1/6)

results_ARMA_ex_1000_5

PlotResults(results_ARMA_ex_1000_5,resultName = "results_ARMA_ex_1000_5",yRangeVar = c(11,18),yRangeRM = c(-1,1),yRangeLM = c(-2,0),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_1000_5)

TableValMSE(results_ARMA_ex_1000_5)

set.seed(123456)

results_ARMA_ex_1000_10 <- CompareMethods(series_ARMA_ex_1000$intervals,iterations = 500,blockLength=10)

results_ARMA_ex_1000_10

PlotResults(results_ARMA_ex_1000_10,resultName = "results_ARMA_ex_1000_10",yRangeVar = c(11,18),yRangeRM = c(-1,1),yRangeLM = c(-2,0),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_1000_10)

TableValMSE(results_ARMA_ex_1000_10)


set.seed(123456)

results_ARMA_ex_1000_20 <- CompareMethods(series_ARMA_ex_1000$intervals,iterations = 500,blockLength=20)

results_ARMA_ex_1000_20

PlotResults(results_ARMA_ex_1000_20,resultName = "results_ARMA_ex_1000_20",yRangeVar = c(11,18),yRangeRM = c(-1,1),yRangeLM = c(-2,0),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_ex_1000_20)

TableValMSE(results_ARMA_ex_1000_20)

# ARMA, wave

set.seed(123456)

results_ARMA_wave_100_5 <- CompareMethods(series_ARMA_wave_100$intervals,iterations = 500,blockLength=5)

results_ARMA_wave_100_5

PlotResults(results_ARMA_wave_100_5,resultName = "results_ARMA_wave_100_5",yRangeVar = c(2,4),yRangeLM = c(-1,0),yRangeRM = c(0,1),yRangeACF = c(-0.5,1),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_100_5)

TableValMSE(results_ARMA_wave_100_5)

set.seed(123456)

results_ARMA_wave_100_10 <- CompareMethods(series_ARMA_wave_100$intervals,iterations = 500,blockLength=10)

results_ARMA_wave_100_10

PlotResults(results_ARMA_wave_100_10,resultName = "results_ARMA_wave_100_10",yRangeVar = c(2,4.5),yRangeLM = c(-1,0),yRangeRM = c(0,1),yRangeACF = c(-0.5,1),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_100_10)

TableValMSE(results_ARMA_wave_100_10)

set.seed(123456)

results_ARMA_wave_100_20 <- CompareMethods(series_ARMA_wave_100$intervals,iterations = 500,blockLength=20)

results_ARMA_wave_100_20

PlotResults(results_ARMA_wave_100_20,resultName = "results_ARMA_wave_100_20",yRangeVar = c(2,4),yRangeLM = c(-1,0),yRangeRM = c(0,1),yRangeACF = c(-0.5,1),
            pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_100_20)

TableValMSE(results_ARMA_wave_100_20)


set.seed(123456)

results_ARMA_wave_1000_5 <- CompareMethods(series_ARMA_wave_1000$intervals,iterations = 500,blockLength=5)

results_ARMA_wave_1000_5

PlotResults(results_ARMA_wave_1000_5,resultName = "results_ARMA_wave_1000_5",yRangeVar = c(3,4),
            yRangeLM = c(-0.8,-0.2),yRangeRM = c(0.2,0.8),yRangeACF = c(-0.5,1),pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_1000_5)

TableValMSE(results_ARMA_wave_1000_5)

set.seed(123456)

results_ARMA_wave_1000_10 <- CompareMethods(series_ARMA_wave_1000$intervals,iterations = 500,blockLength=10)

results_ARMA_wave_1000_10

PlotResults(results_ARMA_wave_1000_10,resultName = "results_ARMA_wave_1000_10",yRangeVar = c(3,4.2),
            yRangeLM = c(-0.7,-0.3),yRangeRM = c(0.3,0.7),yRangeACF = c(-0.5,1),pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_1000_10)

TableValMSE(results_ARMA_wave_1000_10)

set.seed(123456)

results_ARMA_wave_1000_20 <- CompareMethods(series_ARMA_wave_1000$intervals,iterations = 500,blockLength=20)

results_ARMA_wave_1000_20

PlotResults(results_ARMA_wave_1000_20,resultName = "results_ARMA_wave_1000_20",yRangeVar = c(3,4.2),
            yRangeLM = c(-0.7,-0.3),yRangeRM = c(0.3,0.7),yRangeACF = c(-0.5,1),pdfSave = TRUE)

MakeTableResults(results_ARMA_wave_1000_20)

TableValMSE(results_ARMA_wave_1000_20)


# GARCH, a1=0.1, a2=0.4, b1=0.2

set.seed(123456)

results_GARCH1_100_5 <- CompareMethods(series_GARCH1_100$intervals,iterations = 500,blockLength=5)

results_GARCH1_100_5

PlotResults(results_GARCH1_100_5,resultName = "results_GARCH1_100_5",yRangeVar = c(0,1),yRangeLM = c(-0.6,-0.2),yRangeRM = c(0.3,0.8),
            pdfSave = TRUE)

MakeTableResults(results_GARCH1_100_5)

TableValMSE(results_GARCH1_100_5)

set.seed(123456)

results_GARCH1_100_10 <- CompareMethods(series_GARCH1_100$intervals,iterations = 500,blockLength=10)

results_GARCH1_100_10

PlotResults(results_GARCH1_100_10,resultName = "results_GARCH1_100_10",
            yRangeVar = c(0,1),yRangeLM = c(-0.6,-0.2),yRangeRM = c(0.3,0.8),yRangeACF = c(-0.4,1),pdfSave = TRUE)

MakeTableResults(results_GARCH1_100_10)

TableValMSE(results_GARCH1_100_10)

set.seed(123456)

results_GARCH1_100_20 <- CompareMethods(series_GARCH1_100$intervals,iterations = 500,blockLength=20)

results_GARCH1_100_20

PlotResults(results_GARCH1_100_20,resultName = "results_GARCH1_100_20",
            yRangeVar = c(0,1),yRangeLM = c(-0.6,-0.2),yRangeRM = c(0.3,0.8),yRangeACF = c(-0.4,1),pdfSave = TRUE)

MakeTableResults(results_GARCH1_100_20)

TableValMSE(results_GARCH1_100_20)


set.seed(123456)

results_GARCH1_1000_5 <- CompareMethods(series_GARCH1_1000$intervals,iterations = 500,blockLength=5)

results_GARCH1_1000_5

PlotResults(results_GARCH1_1000_5,resultName = "results_GARCH1_1000_5",
            yRangeVar = c(0.2,0.5),yRangeLM = c(-0.6,-0.4),yRangeRM = c(0.4,0.6),yRangeACF = c(-0.2,1),pdfSave = TRUE)

MakeTableResults(results_GARCH1_1000_5)

TableValMSE(results_GARCH1_1000_5)

set.seed(123456)

results_GARCH1_1000_10 <- CompareMethods(series_GARCH1_1000$intervals,iterations = 500,blockLength=10)

results_GARCH1_1000_10

PlotResults(results_GARCH1_1000_10,resultName = "results_GARCH1_1000_10",
            yRangeVar = c(0.2,0.5),yRangeLM = c(-0.6,-0.4),yRangeRM = c(0.4,0.6),yRangeACF = c(-0.2,1),pdfSave = TRUE)

MakeTableResults(results_GARCH1_1000_10)

TableValMSE(results_GARCH1_1000_10)

set.seed(123456)

results_GARCH1_1000_20 <- CompareMethods(series_GARCH1_1000$intervals,iterations = 500,blockLength=20)

results_GARCH1_1000_20

PlotResults(results_GARCH1_1000_20,resultName = "results_GARCH1_1000_20",
            yRangeVar = c(0.2,0.5),yRangeLM = c(-0.6,-0.4),yRangeRM = c(0.4,0.6),yRangeACF = c(-0.2,1),pdfSave = TRUE)

MakeTableResults(results_GARCH1_1000_20)

TableValMSE(results_GARCH1_1000_20)


# GARCH, S&P 500

set.seed(123456)

results_GARCH2_100_5 <- CompareMethods(series_GARCH2_100$intervals,iterations = 500,blockLength=5)

results_GARCH2_100_5

PlotResults(results_GARCH2_100_5,resultName = "results_GARCH2_100_5",yRangeVar = c(0.6,1.4),yRangeLM = c(-1,0),yRangeRM = c(0,1),pdfSave = TRUE)

MakeTableResults(results_GARCH2_100_5)

TableValMSE(results_GARCH2_100_5)

set.seed(123456)

results_GARCH2_100_10 <- CompareMethods(series_GARCH2_100$intervals,iterations = 500,blockLength=10)

results_GARCH2_100_10

PlotResults(results_GARCH2_100_10,resultName = "results_GARCH2_100_10",yRangeVar = c(0.6,1.4),yRangeLM = c(-1,0),yRangeRM = c(0,1),pdfSave = TRUE)

MakeTableResults(results_GARCH2_100_10)

TableValMSE(results_GARCH2_100_10)

set.seed(123456)

results_GARCH2_100_20 <- CompareMethods(series_GARCH2_100$intervals,iterations = 500,blockLength=20)

results_GARCH2_100_20

PlotResults(results_GARCH2_100_20,resultName = "results_GARCH2_100_20",yRangeVar = c(0.6,1.4),yRangeLM = c(-1,0),yRangeRM = c(0.1,0.9),
            pdfSave = TRUE)

MakeTableResults(results_GARCH2_100_20)

TableValMSE(results_GARCH2_100_20)


set.seed(123456)

results_GARCH2_1000_5 <- CompareMethods(series_GARCH2_1000$intervals,iterations = 500,blockLength=5)

results_GARCH2_1000_5

PlotResults(results_GARCH2_1000_5,resultName = "results_GARCH2_1000_5",yRangeVar = c(0.6,1.2),yRangeLM = c(-0.6,-0.3),yRangeRM = c(0.3,0.7),
            pdfSave = TRUE)

MakeTableResults(results_GARCH2_1000_5)

TableValMSE(results_GARCH2_1000_5)

set.seed(123456)

results_GARCH2_1000_10 <- CompareMethods(series_GARCH2_1000$intervals,iterations = 500,blockLength=10)

results_GARCH2_1000_10

PlotResults(results_GARCH2_1000_10,resultName = "results_GARCH2_1000_10",yRangeVar = c(0.6,1.2),yRangeLM = c(-0.6,-0.3),yRangeRM = c(0.3,0.7),
            pdfSave = TRUE)

MakeTableResults(results_GARCH2_1000_10)

TableValMSE(results_GARCH2_1000_10)

set.seed(123456)

results_GARCH2_1000_20 <- CompareMethods(series_GARCH2_1000$intervals,iterations = 500,blockLength=20)

results_GARCH2_1000_20

PlotResults(results_GARCH2_1000_20,resultName = "results_GARCH2_1000_20",yRangeVar = c(0.6,1.2),yRangeLM = c(-0.6,-0.3),yRangeRM = c(0.3,0.7),
            pdfSave = TRUE)

MakeTableResults(results_GARCH2_1000_20)

TableValMSE(results_GARCH2_1000_20)

# weather temp

3656^(1/3)

set.seed(123456)

results_WeatherTemp_10 <- CompareMethods(weatherTemp1,iterations = 500,blockLength=10)

results_WeatherTemp_10

PlotResults(results_WeatherTemp_10,resultName = "results_WeatherTemp_10",yRangeVar = c(30,37),yRangeLM = c(8,10),yRangeRM = c(13,15),
            pdfSave = TRUE)

MakeTableResults(results_WeatherTemp_10)

TableValMSE(results_WeatherTemp_10)

set.seed(123456)

results_WeatherTemp_15 <- CompareMethods(weatherTemp1,iterations = 500,blockLength=15)

results_WeatherTemp_15

PlotResults(results_WeatherTemp_15,resultName = "results_WeatherTemp_15",yRangeVar = c(30,37),yRangeLM = c(8,10),yRangeRM = c(13,15),
            pdfSave = TRUE)

MakeTableResults(results_WeatherTemp_15)

TableValMSE(results_WeatherTemp_15)

set.seed(123456)

results_WeatherTemp_20 <- CompareMethods(weatherTemp1,iterations = 500,blockLength=20)

results_WeatherTemp_20

PlotResults(results_WeatherTemp_20,resultName = "results_WeatherTemp_20",,yRangeVar = c(30,37),yRangeLM = c(8,10),yRangeRM = c(13,15),pdfSave = TRUE)

MakeTableResults(results_WeatherTemp_20)

TableValMSE(results_WeatherTemp_20)

# weather humidity

set.seed(123456)

results_WeatherHum_10 <- CompareMethods(weatherHumidity1,iterations = 500,blockLength=10)

results_WeatherHum_10

PlotResults(results_WeatherHum_10,resultName = "results_WeatherHum_10",yRangeVar = c(80,100),yRangeLM = c(65,75),yRangeRM = c(85,100),
            pdfSave = TRUE)

MakeTableResults(results_WeatherHum_10)

TableValMSE(results_WeatherHum_10)

set.seed(123456)

results_WeatherHum_15 <- CompareMethods(weatherHumidity1,iterations = 500,blockLength=15)

results_WeatherHum_15

PlotResults(results_WeatherHum_15,resultName = "results_WeatherHum_15",yRangeVar = c(80,100),yRangeLM = c(65,75),yRangeRM = c(85,100),
            pdfSave = TRUE)

MakeTableResults(results_WeatherHum_15)

TableValMSE(results_WeatherHum_15)

set.seed(123456)

results_WeatherHum_20 <- CompareMethods(weatherHumidity1,iterations = 500,blockLength=20)

results_WeatherHum_20

PlotResults(results_WeatherHum_20,resultName = "results_WeatherHum_20",yRangeVar = c(80,100),yRangeLM = c(65,75),yRangeRM = c(85,100),
            pdfSave = TRUE)

MakeTableResults(results_WeatherHum_20)

TableValMSE(results_WeatherHum_20)

# electricity demand

84^(1/3)

set.seed(123456)

results_ElecDem_4 <- CompareMethods(elecDem1,iterations = 500,blockLength=4)

results_ElecDem_4

PlotResults(results_ElecDem_4,resultName = "results_ElecDem_4",yRangeVar = c(4500000,7200000),yRangeLM = c(20000,26000),yRangeRM = c(34000,41000),
            yRangeACF = c(-0.4,1),pdfSave = TRUE)

MakeTableResults(results_ElecDem_4)

TableValMSE(results_ElecDem_4)

c

PlotResults(results_ElecDem_8,resultName = "results_ElecDem_8",yRangeVar = c(5000000,7200000),yRangeLM = c(20000,26000),yRangeRM = c(34000,41000),
            yRangeACF = c(-0.4,1),pdfSave = TRUE)

MakeTableResults(results_ElecDem_8)

TableValMSE(results_ElecDem_8)

# case study, 2010, USD/EUR

set.seed(123456)

results_CS2010Euro_6 <- CompareMethods(data2010EuroFix,iterations = 500,blockLength=6)

results_CS2010Euro_6

PlotResults(results_CS2010Euro_6,resultName = "results_CS2010Euro_6",
            yRangeLM = c(0.73,0.82),yRangeRM = c(0.745,0.84),yRangeVar = c(0.0005,0.002),pdfSave = TRUE)

MakeTableResults(results_CS2010Euro_6)

TableValMSE(results_CS2010Euro_6)


set.seed(123456)

results_CS2010Euro_10 <- CompareMethods(data2010EuroFix,iterations = 500,blockLength=10)

results_CS2010Euro_10

PlotResults(results_CS2010Euro_10,resultName = "results_CS2010Euro_10",
            yRangeLM = c(0.73,0.82),yRangeRM = c(0.745,0.84),yRangeVar = c(0.0005,0.002),pdfSave = TRUE)

MakeTableResults(results_CS2010Euro_10)

TableValMSE(results_CS2010Euro_10)

set.seed(123456)

results_CS2010Euro_20 <- CompareMethods(data2010EuroFix,iterations = 500,blockLength=20)

results_CS2010Euro_20

PlotResults(results_CS2010Euro_20,resultName = "results_CS2010Euro_20",
            yRangeLM = c(0.73,0.82),yRangeRM = c(0.745,0.84),yRangeVar = c(0.0005,0.002),pdfSave = TRUE)


MakeTableResults(results_CS2010Euro_20)

TableValMSE(results_CS2010Euro_20)
