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

hist(weatherData$temperature)

plot(weatherData$temperature)

plot(weatherData$humidity)

# prepare temperature values

weatherMinTemp <- aggregate(weatherData$temperature,by=list(weatherData$date),FUN=min)

head(weatherMinTemp)

weatherMaxTemp <- aggregate(weatherData$temperature,by=list(weatherData$date),FUN=max)

nrow(weatherMaxTemp)

weatherTemp1 <- cbind(weatherMinTemp,weatherMaxTemp[,2])

head(weatherTemp1)

colnames(weatherTemp1) <- c("t","left","right")

weatherTemp1 <- as.data.frame(weatherTemp1)

head(weatherTemp1)

anyNA(weatherTemp1)

# prepare humidity values 

weatherMinH <- aggregate(weatherData$humidity,by=list(weatherData$date),FUN=min)

weatherMaxH <- aggregate(weatherData$humidity,by=list(weatherData$date),FUN=max)

weatherHumidity1 <- cbind(weatherMinH,weatherMaxH[,2])

head(weatherHumidity1,10)

colnames(weatherHumidity1) <- c("t","left","right")

weatherHumidity1 <- as.data.frame(weatherHumidity1)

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

elecDem1 <- cbind(elecDemMin,elecDemMax[,2])

head(elecDem1,10)

colnames(elecDem1) <- c("t","left","right")
