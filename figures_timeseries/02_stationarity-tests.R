
library(ggplot2)
library(zoo)
library(tseries)
library(forecast)
# load data
cfweimean <- readRDS('data/cfweimean.rds')
cfweimean$year <- 1901:2021
obsweimean <- readRDS('data/obsweimean.rds')
obsweimean$year <- 1901:2021
# check that these dates are correct
dwdweimean <- readRDS('data/dwdweimean.rds')
dwdweimean$year <- 1961:2022

# show three time series for comparison
plot(cfweimean$year, cfweimean$era5, type='b', ylim=c(0, 150))
lines(obsweimean$year, obsweimean$era5, type='b', col='blue')
lines(dwdweimean$year, dwdweimean$value, type='b', col='red')
legend('topleft', legend=c('cf', 'obs', 'dwd'), col=c('black', 'blue', 'red'), pch=1)

first_diff <- data.frame(
  value = c(
    c(diff(cfweimean$era5), NA),
    c(diff(obsweimean$era5), NA),
    c(rep(NA, 60),diff(dwdweimean$value))
  ),
  label = rep(c('cf_era5', 'obs_era5', 'dwd'), each=121),
  year = rep(1902:2022, 3)
)

second_diff <- data.frame(
  value = c(
    c(diff(cfweimean$era5, lag=2), NA),
    c(diff(obsweimean$era5, lag=2), NA),
    c(rep(NA, 60),diff(dwdweimean$value, lag=2))
  ),
  label = rep(c('cf_era5', 'obs_era5', 'dwd'), each=120),
  year = rep(1903:2022, 3)
)

ggplot(first_diff, aes(x=year, y=value, color=label)) +
  geom_line(aes(y=rollmean(value, 7, na.pad=TRUE)))
  # geom_smooth()

ggplot(second_diff, aes(x=year, y=value, color=label)) +
  geom_line()

# ggplot(first_diff, aes(x=year, y=value, color=label)) +
#   geom_line() +
#   geom_line(aes(y=rollmean(value, 10, na.pad=TRUE)))



ggplot(first_diff, aes(x=value, color=label)) +
  geom_histogram(fill="white", position='dodge') +
  theme(legend.position='top')
