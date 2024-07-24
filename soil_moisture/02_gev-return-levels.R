library(extRemes)
library(zoo)
library(xts)

# load files with daily averages.
avgs <- list()
models <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')

for (model_name in models) {
  
  avgs[[model_name]] <- readRDS(sprintf('data/hist_%s/daily_average_soilm.rds', model_name))
  print(length(avgs[[model_name]]))
}

sm_average <- do.call(cbind.data.frame, avgs)
sm_average$date <- seq(as.Date("1901-01-01"), by='day', length=41638)

sm_timeseries <- list(
  gfdl = xts(sm_average$gfdl, order.by=sm_average$date),
  ipsl = xts(sm_average$ipsl, order.by=sm_average$date),
  mpi  = xts(sm_average$mpi, order.by=sm_average$date),
  mri  = xts(sm_average$mri, order.by=sm_average$date),
  uke  = xts(sm_average$uke, order.by=sm_average$date)
)

sm_moving_average <- data.frame(
  gfdl = rollmean(sm_timeseries[['gfdl']], k=200, align='right', fill=NA),
  ipsl = rollmean(sm_timeseries[['ipsl']], k=200, align='right', fill=NA),
  mpi  = rollmean(sm_timeseries[['mpi']], k=200, align='right', fill=NA),
  mri  = rollmean(sm_timeseries[['mri']], k=200, align='right', fill=NA),
  uke  = rollmean(sm_timeseries[['uke']], k=200, align='right', fill=NA)
)

plot(sm_timeseries$gfdl, lwd=0.5)
lines(rollmean(sm_timeseries[['gfdl']], k=200, align='right', fill=NA), lwd=2, col='red')

plot(sm_timeseries$ipsl, lwd=0.5)
lines(rollmean(sm_timeseries[['ipsl']], k=200, align='right', fill=NA), lwd=2, col='red')

plot(sm_timeseries$mpi, lwd=0.5)
lines(rollmean(sm_timeseries[['mpi']], k=200, align='right', fill=NA), lwd=2, col='red')

plot(sm_timeseries$mri, lwd=0.5)
lines(rollmean(sm_timeseries[['mri']], k=200, align='right', fill=NA), lwd=2, col='red')

plot(sm_timeseries$uke, lwd=0.5)
lines(rollmean(sm_timeseries[['uke']], k=200, align='right', fill=NA), lwd=2, col='red')


