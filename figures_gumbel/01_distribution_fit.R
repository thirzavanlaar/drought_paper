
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


gev_fit_dwd <- fevd(x = dwd_weimean, use.phi = F, units = "1/year",
                method = "MLE", type="GEV", verbose=TRUE)

# calculate these manually to check for consistency
return_level <- seq(0,365,0.1)

gev_fit_cf  <- fevd(cf_weimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)
gev_fit_obs <- fevd(obs_weimean, units='1/year', method='MLE', type='GEV', verbose=TRUE)

# cdf <- pevd(return_level, npy=0,
#             loc=gev_fit$results$par[['location']],
#             scale = gev_fit$results$par[['scale']],
#             shape=gev_fit$results$par[['shape']])
# rpv <- 1/(1-cdf)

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


# plot(seq(2, 500), ci_cf[, 2], type='l')
# lines(rp_cf, seq(2, 365), type='l', col='red')

plot(rp_cf, seq(2, 365), type='l', col='blue')
lines(rp_obs, seq(2, 365), type='l', col='red')

lognorm_fit_cf <- fitdistr(x=cf_weimean, densfun='lognormal')


dgumbel <- function(x, a, b) 1/b * exp((a-x)/b) * exp(-exp((a-x)/b))
pgumbel <- function(q, a, b) exp(-exp((a-q)/b))
qgumbel <- function(p, a, b) a-b*log(-log(p))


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

# fit gamma and calculate return levels/periods

fg_cf <- fitdist(cf_weimean, 'gamma')
fg_obs <- fitdist(obs_weimean, 'gamma')
rp_cf <- 1 / (1 - pgamma(
  seq(2, 365), shape=fg_cf$estimate[['shape']], rate=fg_cf$estimate[['rate']]))
rp_obs <- 1 / (1 - pgamma(
  seq(2, 365), shape=fg_obs$estimate[['shape']], rate=fg_obs$estimate[['rate']]))

plot(rp_cf, seq(2, 365), type='l', col='blue', ylim = c(0, 370))
plot(rp_cf, seq(2, 365), type='l', col='blue', xlim = c(0, 10000), ylim = c(0, 300))
lines(rp_obs, seq(2, 365), type='l', col='red')

plot(rp_obs, seq(2, 365), type='l', col='red', ylim = c(0, 370),
     xlab='return period', ylab='return level')
lines(rp_cf, seq(2, 365), type='l', col='blue')

plot(rp_obs, seq(2, 365), type='l', col='red', ylim = c(0, 370), xlim=c(0, 1000),
     xlab='return period', ylab='return level')
lines(rp_cf, seq(2, 365), type='l', col='blue')
################################################

data("groundbeef")
str(groundbeef)

plotdist(groundbeef$serving, histo=T, demp=T)

descdist(groundbeef$serving, boot=1000)

par(mfrow = c(2, 2), mar = c(4, 4, 2, 1))
fw <- fitdist(groundbeef$serving, "weibull")
fg <- fitdist(groundbeef$serving, "gamma")
fln <- fitdist(groundbeef$serving, "lnorm")
plot.legend <- c("Weibull", "lognormal", "gamma")
denscomp(list(fw, fln, fg), legendtext = plot.legend)
qqcomp(list(fw, fln, fg), legendtext = plot.legend)
cdfcomp(list(fw, fln, fg), legendtext = plot.legend)
ppcomp(list(fw, fln, fg), legendtext = plot.legend)

library(actuar)
data("endosulfan")
ATV <- endosulfan$ATV
fendo.ln <- fitdist(ATV, "lnorm")
fendo.ll <- fitdist(ATV, "llogis", start = list(shape = 1, scale = 500))
fendo.P <- fitdist(ATV, "pareto", start = list(shape = 1, scale = 500))
fendo.B <- fitdist(ATV, "burr", start = list(shape1 = 0.3, shape2 = 1, rate = 1))
cdfcomp(list(fendo.ln, fendo.ll, fendo.P, fendo.B), xlogscale = TRUE, 
        ylogscale = TRUE, legendtext = c("lognormal", "loglogistic", "Pareto", "Burr"))

gofstat(list(fendo.ln, fendo.ll, fendo.P, fendo.B), 
        fitnames = c("lnorm", "llogis", "Pareto", "Burr"))









