
library(extRemes)
library(MASS)
library(fitdistrplus)

dwd_wa <- readRDS('data/dwdweimean.rds')
dwd_weimean <- dwd_wa$value
counterfactuals_wa <- readRDS('data/cfweimean.rds')
cf_weimean <- counterfactuals_wa[['era5']]
# cf_weimean <- counterfactuals_wa[['GSWP3_W5E5']][1:119]
observed_wa <- readRDS('data/obsweimean.rds')
obs_weimean <- observed_wa[['era5']]
# obs_weimean <- observed_wa[['GSWP3_W5E5']][1:119]

dgumbel <- function(x, a, b) 1/b * exp((a-x)/b) * exp(-exp((a-x)/b))
pgumbel <- function(q, a, b) exp(-exp((a-q)/b))
qgumbel <- function(p, a, b) a-b*log(-log(p))

return_level <- seq(1, 365)

gev_fit_cf  <- fevd(cf_weimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)
gev_fit_obs <- fevd(obs_weimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)

rp_gev_cf <- 1 / (1 - pevd(
  seq(2, 365), loc=gev_fit_cf$results$par[['location']],
  scale=gev_fit_cf$results$par[['scale']],
  shape=gev_fit_cf$results$par[['shape']]))
rp_gev_obs <- 1 / (1 - pevd(
  seq(2, 365), loc=gev_fit_obs$results$par[['location']],
  scale=gev_fit_obs$results$par[['scale']],
  shape=gev_fit_obs$results$par[['shape']]))

plot(rp_gev_cf, seq(2, 365), type='l', col='blue')
lines(rp_gev_obs, seq(2, 365), type='l', col='red')

ci(gev_fit_cf, return.period=c(10, 20, 100, 200, 1000))
ci(gev_fit_obs, return.period=c(10, 20, 100, 200, 1000))

gumbel_fit_cf  <- fevd(cf_weimean, units='1/year', method='MLE', type='Gumbel', verbose=TRUE)
plot(gev_fit_cf)
plot(gumbel_fit_cf)

descdist(cf_weimean, boot=1000)
descdist(obs_weimean, boot=1000)


par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
fw <- fitdist(cf_weimean, "weibull")
fg <- fitdist(cf_weimean, "gamma")
fln <- fitdist(cf_weimean, "lnorm")
fgev <- fitdist(cf_weimean, "gumbel", start=list(a=10, b=10))
plot.legend <- c("Weibull", "lognormal", "gamma", 'gumbel')
denscomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
qqcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
cdfcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
ppcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)

gofstat(list(fw, fln, fg, fgev), fitnames = c("weibull", "lognormal", "gamma", "gumbel"))


par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
fw <- fitdist(obs_weimean, "weibull")
fg <- fitdist(obs_weimean, "gamma")
fln <- fitdist(obs_weimean, "lnorm")
fgev <- fitdist(obs_weimean, "gumbel", start=list(a=10, b=10))
plot.legend <- c("Weibull", "lognormal", "gamma", 'gumbel')
denscomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
qqcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
cdfcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)
ppcomp(list(fw, fln, fg, fgev), legendtext = plot.legend)

gofstat(list(fw, fln, fg, fgev), fitnames = c("weibull", "lognormal", "gamma", "gumbel"))



gamma_fit_cf <- fitdist(cf_weimean, 'gamma')
gamma_fit_obs <- fitdist(obs_weimean, 'gamma')

rp_gamma_cf <- 1 / (1 - pgamma(
  seq(2, 365), shape=gamma_fit_cf$estimate[['shape']], rate=gamma_fit_cf$estimate[['rate']]))
rp_gamma_obs <- 1 / (1 - pgamma(
  seq(2, 365), shape=gamma_fit_obs$estimate[['shape']], rate=gamma_fit_obs$estimate[['rate']]))

plot(rp_gamma_obs, seq(2, 365), type='l', col='red', ylim = c(0, 370), xlim=c(0, 1000),
     xlab='return period', ylab='return level')
lines(rp_gamma_cf, seq(2, 365), type='l', col='blue')

# plot(rp_gamma_obs, seq(2, 365), type='l', col='red', ylim = c(0, 370),
#      xlab='return period', ylab='return level')
# lines(rp_gamma_cf, seq(2, 365), type='l', col='blue')


library(actuar)

cf.W <- fitdist(cf_weimean, "weibull")
cf.g <- fitdist(cf_weimean, "gamma")
cf.P <- fitdist(cf_weimean, "pareto", start = list(shape = 1, scale = 500))
cf.B <- fitdist(cf_weimean, "burr", start = list(shape1 = 0.3, shape2 = 1, rate = 1))

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
plot.legend <- c("weibull", "gamma", "Pareto", "Burr")
denscomp(list(cf.W, cf.g, cf.P, cf.B), legendtext = plot.legend)
qqcomp(list(cf.W, cf.g, cf.P, cf.B), legendtext = plot.legend)
cdfcomp(list(cf.W, cf.g, cf.P, cf.B), xlogscale=F, ylogscale=F, legendtext = plot.legend)
ppcomp(list(cf.W, cf.g, cf.P, cf.B), legendtext = plot.legend)


gofstat(list(cf.W, cf.g, cf.P, cf.B), fitnames = c("weibull", "gamma", "Pareto", "Burr"))



