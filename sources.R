# https://keras.io/examples/timeseries/timeseries_weather_forecasting/

# https://rpubs.com/pcmolinari/1326862

# prepare weather data

weatherData <- read.csv("https://raw.githubusercontent.com/pcmolinari/Edx_Capstone2/main/data/open-meteo-52.13N4.31E7m.csv", sep = ",", header = TRUE, skip=3)

head(weatherData)

colnames(weatherData) <- c("time", "temperature", "humidity", "rain_mm", "snow_fall", "precipitation_mm", "cloud_cover")

library(lubridate)

weatherData$time <- ymd_hm(weatherData$time)

weatherData <- weatherData %>%
  mutate(
    date = as.Date(time),              # just the date part
    clock_time = format(time, "%H:%M") # formatted time string, e.g. "14:30"
  )


head(weatherData,10)

tail(weatherData,10)

hist(weatherData$temperature)

plot(weatherData$temperature)

plot(weatherData$humidity)

# prepare temperature values

weatherMinTemp <- aggregate(weatherData$temperature,by=list(weatherData$date),FUN=min)

head(weatherMinTemp)

weatherMaxTemp <- aggregate(weatherData$temperature,by=list(weatherData$date),FUN=max)

nrow(weatherMaxTemp)

weatherTemp1 <- cbind(1:nrow(weatherMaxTemp),weatherMinTemp[,2],weatherMaxTemp[,2])

head(weatherTemp1)

colnames(weatherTemp1) <- c("t","left","right")

weatherTemp1 <- as.matrix(weatherTemp1)

head(weatherTemp1)

anyNA(weatherTemp1)

nrow(weatherTemp1)

# prepare humidity values 

weatherMinH <- aggregate(weatherData$humidity,by=list(weatherData$date),FUN=min)

nrow(weatherMinH)

head(weatherMinH)

weatherMaxH <- aggregate(weatherData$humidity,by=list(weatherData$date),FUN=max)

nrow(weatherMaxH)

head(weatherMaxH)

weatherHumidity1 <- cbind(1:nrow(weatherMaxH),weatherMinH[,2],weatherMaxH[,2])

head(weatherHumidity1,10)

colnames(weatherHumidity1) <- c("t","left","right")

weatherHumidity1 <- as.matrix(weatherHumidity1)

head(weatherHumidity1)

# library timeSeriesDataSets

library(timeSeriesDataSets)

head(taylor_30_min_df_ts)

taylor_30_min_df_df <- as.data.frame(taylor_30_min_df_ts)

head(taylor_30_min_df_df)

library(dplyr)

taylor_30_min_df_df <- taylor_30_min_df_df %>%
  mutate(
    date = as.Date(date),              # just the date part
    clock_time = format(date, "%H:%M") # formatted time string, e.g. "14:30"
  )

elecDemMin <-  aggregate(value ~ date, taylor_30_min_df_df, min)

head(elecDemMin)

elecDemMax <-  aggregate(value ~ date, taylor_30_min_df_df, max)

elecDem1 <- cbind(1:nrow(elecDemMin),elecDemMin[,2],elecDemMax[,2])

head(elecDem1,10)

colnames(elecDem1) <- c("t","left","right")

nrow(elecDem1)

citation("timeSeriesDataSets")


# currency data

data2010 <- read.csv("2010_data.csv",header=TRUE)

head(data2010,20)

# Euro, 2010

filteredRows <- which(data2010$Ticker=="EUR=X")

filteredRows

data2010Euro <- data2010[filteredRows,c("Low","High")]

head(data2010Euro)

nrow(data2010Euro)

261^(1/3)

6*43

data2010EuroFix <- cbind(c(1:nrow(data2010Euro)),data2010Euro)

head(data2010EuroFix)

colnames(data2010EuroFix) <- c("t","left","right")

head(data2010EuroFix)

data2010EuroFix <- as.matrix(data2010EuroFix)

head(data2010EuroFix)

rownames(data2010EuroFix) <- 1:nrow(data2010EuroFix)

head(data2010EuroFix)

nrow(data2010EuroFix)
