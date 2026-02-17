# loading the library
library(tidyr)
library(lubridate)
library(dplyr)
library(stringr)
library(zoo)
library(quantmod)
library(ggplot2)
library(xts)
install.packages("xts")

# loading the first dataset
stock <- read.csv("Uniqlo(FastRetailing)2012-2016(in).csv")
head(stock)
str(stock)

# removing duplicates
stock <- stock |> distinct()

# checking for any left over duplicate rows
nrow(stock)-nrow(distinct(stock))

summary(stock)

unique(head(stock$Date, 10))

# changing the date column from character to date
stock$Date <- as.Date(stock$Date, format = "%m/%d/%Y")

# saving the cleaned dataset for analysis
write.csv(stock, "cleaned_uniqlo", row.names = FALSE)

# loading the cleaned stock market dataset for analysis
stock_cleaned <- read.csv("cleaned_uniqlo")
head(stock_cleaned)
str(stock_cleaned)
stock_cleaned$Date <- as.Date(stock$Date, format = "%m/%d/%Y")

#EXPLORATORY DATA ANALYSIS
# stock votality
stock_cleaned <- stock_cleaned %>%
  arrange(Date) %>%
  mutate(daily_return = (Close - lag(Close)) / lag(Close))
stock_cleaned

# votality(rolling standard deviation)
stock_cleaned <- stock_cleaned %>%
  mutate(votality_30 = rollapply(daily_return,
                                 width = 30,
                                 FUN = sd,
                                 fill = NA))
stock_cleaned

# extracting the year and month 
stock_cleaned <- stock_cleaned %>%
  mutate(year = format(Date, "%Y"),
         month = format(Date, "%m"))



#VISUALIZATIONS
# stock performance over time
ggplot(stock_cleaned, aes(x = Date, y = Close)) +
  geom_line() +
  labs(title = "Closing Price Over Time",
       x = "Date",
       y = "Closing Price") +
  theme_minimal()


# daily returns over time
ggplot(stock_cleaned, aes(x = Date, y = daily_return)) +
  geom_line() +
  labs(title = "Daily Returns Over Time")

head(stock_cleaned)

# votality (rolling standard deviation)
ggplot(stock_cleaned, aes(x = Date, y = votality_30)) +
  geom_line() +
  labs(title = "30-Day Rolling Votality")

# volume vs price
ggplot(stock_cleaned, aes(x = Date, y = Volume)) +
  geom_line() +
  labs(title = "Trading Volume Over Time")

# trading volume over time correlation
cor(stock_cleaned$daily_return, stock_cleaned$Volume, 
    use = "complete.obs")
# i got a weak correlation of -0.008 which indicates that price doesn't corresponds with volume 

colnames(stock_cleaned)
class(stock_cleaned)
# converting stock_cleaned to xts

# Using candlestick
stock_xts <- xts(stock_cleaned[, c("Open", "High", "Low", "Close")],
             order.by = as.Date(stock_cleaned$Date))
chart_Series(stock_xts, type = "candlesticks")
