library(httr)
library(jsonlite)
library(dplyr)
library(ggplot2)
install.packages("dplyr")
url <- "https://api.open-meteo.com/v1/forecast?latitude=-33.8688&longitude=151.2093&daily=temperature_2m_max,temperature_2m_min,precipitation_sum&timezone=Australia%2FSydney"
response <- GET(url)
data_json <- content(response, "text")
weather_data <- fromJSON(data_json)
weather_df <- data.frame(
  date = weather_data$daily$time,
  max_temp = weather_data$daily$temperature_2m_max,
  min_temp = weather_data$daily$temperature_2m_min,
  precipitation = weather_data$daily$precipitation_sum)
head(weather_df)
weather_df <- weather_df %>%
  mutate(avg_temp = (max_temp + min_temp) / 2,temp_range = max_temp - min_temp)
rainy_days <- weather_df %>%
  filter(precipitation > 0)
summary_stats <- weather_df %>%
  summarise(average_max = mean(max_temp),average_min = mean(min_temp),average_rain = mean(precipitation))
summary_stats
analysis <- weather_df %>%
  summarise(avg_max_temp = mean(max_temp),avg_min_temp = mean(min_temp),highest_temp = max(max_temp),lowest_temp = min(min_temp),total_rainfall = sum(precipitation))
analysis
ggplot(weather_df, aes(x = date)) +
  geom_line(aes(y = max_temp, color = "Max Temp")) +
  geom_line(aes(y = min_temp, color = "Min Temp")) + labs(title = "Daily Temperatures", x = "Date", y = "Temperature (°C)")
ggplot(weather_df, aes(x = date, y = precipitation)) + geom_bar(stat = "identity") + labs(title = "Daily Precipitation", x = "Date", y = "Rainfall (mm)")
ggplot(weather_df, aes(x = date, y = avg_temp)) + geom_line() + labs(title = "Average Daily Temperature",x = "Date",y = "Average Temp (°C)")
weather_df$date <- as.Date(weather_df$date)
ggplot(weather_df, aes(x = date, y = avg_temp)) + geom_line() + labs(title = "Average Daily Temperature",x = "Date", y = "Average Temp (°C)")
ggplot(weather_df, aes(x = date)) + geom_line(aes(y = max_temp, color = "Max Temp")) + geom_line(aes(y = min_temp, color = "Min Temp")) + labs(title = "Daily Temperatures",x = "Date", y = "Temperature (°C)")

