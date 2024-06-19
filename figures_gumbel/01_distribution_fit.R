
library(extRemes)

dwd_data <- readRDS('data/dwdweimean.rds')

gev_fit <- fevd(x = value, data = dwd_data, use.phi = F, units = "1/year", method = "MLE", type="GEV")

# calculate these manually to check for consistency
return_level <- seq(0,365,0.1)
cdf <- pevd(return_level, npy=0,
            loc=gev_fit$results$par[['location']],
            scale = gev_fit$results$par[['scale']],
            shape=gev_fit$results$par[['shape']])

rpv <- 1/(1-cdf)

