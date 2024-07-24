
library(extRemes)


fitGumbel <- function(x, simyear) {
  ts <- x
  date <- simyear
  trend <- Kendall::MannKendall(ts)
  v <- NA
  # simple linear model
  ams_df <- data.frame(ts = ts, date = date)
  out <- try(
    {
      mle_trend <- fevd(
        x = ts, data = ams_df, location.fun = ~date, scale.fun = ~date,
        units = "1/year", method = "MLE", type = "Gumbel"
        # units = "1/year", method = "MLE", type = "GEV"
      )
    },
    silent = T
  )
  
  if (class(out) != "try-error") {
    return(list(mankendall = trend, data = ams_df, fevd = out))
  }
  if (class(out) == "try-error") {
    return(list(mankendall = trend, data = ams_df, fevd = NA))
  }
}

analy.rp.rl <- function(x) {
  # returnlevel <- seq(0, 365, 0.1)
  returnlevel <- seq(0, 365)
  rpv <- rep(NA, length(returnlevel))
  v <- make.qcov(x$fevd, vals = list(
    mu1 = c(min(x$data$date), mean(x$data$date), max(x$data$date)),
    sigma1 = c(min(x$data$date), mean(x$data$date), max(x$data$date))
  ))
  locE <- as.numeric(x$fevd$results$par)[1] + 2018 * as.numeric(x$fevd$results$par)[2]
  scaleE <- as.numeric(x$fevd$results$par)[3] + 2018 * as.numeric(x$fevd$results$par)[4]
  cdfdistrE <- try(
    {
      pevd(returnlevel, loc = locE, scale = scaleE, shape = 0)
      # pevd(returnlevel, loc = locE, scale = scaleE, shape = 1.309823e-01)
    },
    silent = T
  )
  if (class(cdfdistrE) == "try-error") cdfdistrE <- rep(NA, length(returnlevel))
  rpv <- 1 / (1 - cdfdistrE)
  return(cbind(cdfdistrE, rpv))
}


# load data
counterfactuals_wa <- readRDS('data/cfweimean.rds')
cfweimean <- counterfactuals_wa[['era5']]
observed_wa <- readRDS('data/obsweimean.rds')
obsweimean <- observed_wa[['era5']]

# Icf <- which(seq(1901, 2021) %in% seq(2021, by = -1, length.out = length(cfweimean)))
# outcfwei <- fitGumbel(cfweimean[Icf], seq(1901, 2021)[Icf])
# Iobs <- which(seq(1901, 2021) %in% seq(2021, by = -1, length.out = length(obsweimean)))
# outobswei <- fitGumbel(obsweimean[Iobs], seq(1901, 2021)[Iobs])

gev_fit_cf  <- fevd(cfweimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)
gev_fit_obs <- fevd(obsweimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)

rp_cf <- 1 / (1 - pevd(
  seq(2, 365), loc=gev_fit_cf$results$par[['location']],
  scale=gev_fit_cf$results$par[['scale']],
  shape=gev_fit_cf$results$par[['shape']]))
rp_obs <- 1 / (1 - pevd(
  seq(2, 365), loc=gev_fit_obs$results$par[['location']],
  scale=gev_fit_obs$results$par[['scale']],
  shape=gev_fit_obs$results$par[['shape']]))

ci_cf  <- ci(gev_fit_cf, return.period=seq(2, 500))
ci_obs <- ci(gev_fit_obs, return.period=seq(2, 500))


plot(seq(2, 500), ci_cf[, 2], type='l')
lines(rp_cf, seq(2, 365), type='l', col='red')

# lines(seq(2, 500), ci_obs[, 2], type='l', col='red')





# rl.cfwei <- analy.rp.rl(outcfwei)
# rl.obswei <- analy.rp.rl(outobswei)
dim(ci_cf)
#################### example
data(PORTw)
# Gumbel
fit0 <- fevd(TMX1, PORTw, type="Gumbel", units="deg C")
fit0
plot(fit0)
plot(fit0, "trace")
return.level(fit0)

# GEV
fit1 <- fevd(TMX1, PORTw, units="deg C")
fit1
plot(fit1)
plot(fit1, "trace")
return.level(fit1)
return.level(fit1, do.ci=TRUE)
ci(fit1, return.period=c(2,20,100)) # Same as above.

returnlevel <- seq(0, 365)

