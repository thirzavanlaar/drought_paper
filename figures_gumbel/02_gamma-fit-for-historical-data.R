
library(MASS)
library(fitdistrplus)

return_levels <- seq(1, 365)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

# Load data
dwdweimean <- readRDS('data/dwdweimean.rds')$value
counterfactuals_wa <- readRDS('data/cfweimean.rds')
observed_wa <- readRDS('data/obsweimean.rds')

gamma_fit_dwd <- fitdist(dwdweimean, 'gamma')
dwd_return_periods <- 
  1 / (1 - pgamma(return_levels,
                  shape=gamma_fit_dwd$estimate[['shape']],
                  rate=gamma_fit_dwd$estimate[['rate']]))

gamma_fit_cf <- list()
gamma_fit_obs <- list()
cf_return_periods <- list()
obs_return_periods <- list()

for (name in colnames(counterfactuals_wa)) {
  gamma_fit_cf[[name]] <- fitdist(
    as.vector(na.omit(counterfactuals_wa[[name]])), 'gamma')
  cf_return_periods[[name]] <-
    1 / (1 - pgamma(return_levels,
                    shape=gamma_fit_cf[[name]]$estimate[['shape']],
                    rate=gamma_fit_cf[[name]]$estimate[['rate']]))
  gamma_fit_cf[['all']] <- fitdist(rowMeans(counterfactuals_wa, na.rm=T), 'gamma')
  cf_return_periods[['all']] <- 
    1 / (1 - pgamma(return_levels,
                    shape=gamma_fit_cf[['all']]$estimate[['shape']],
                    rate=gamma_fit_cf[['all']]$estimate[['rate']]))
  
  gamma_fit_obs[[name]] <- fitdist(
    as.vector(na.omit(observed_wa[[name]])), 'gamma')
  obs_return_periods[[name]] <-
    1 / (1 - pgamma(return_levels,
                    shape=gamma_fit_obs[[name]]$estimate[['shape']],
                    rate=gamma_fit_obs[[name]]$estimate[['rate']]))
  gamma_fit_obs[['all']] <- fitdist(rowMeans(observed_wa, na.rm=T), 'gamma')
  obs_return_periods[['all']] <- 
    1 / (1 - pgamma(return_levels,
                    shape=gamma_fit_obs[['all']]$estimate[['shape']],
                    rate=gamma_fit_obs[['all']]$estimate[['rate']]))
}

maxallobs <- apply(do.call(cbind, obs_return_periods), 1, max)
minallobs <- apply(do.call(cbind, obs_return_periods), 1, min)
maxallcf <- apply(do.call(cbind, cf_return_periods), 1, max)
minallcf <- apply(do.call(cbind, cf_return_periods), 1, min)

maxlevel <- max(dwdweimean)
maxlevelobs <- max(rowMeans(observed_wa, na.rm=T))
maxlevelcf <- max(rowMeans(counterfactuals_wa, na.rm=T))
rp_maxeventobs <- obs_return_periods[['all']][round(maxlevelobs)]
rp_maxeventcf <- cf_return_periods[['all']][round(maxlevelcf)]

cols <- c("#1f77b4", "#ff7f0e")

ycf <- c(return_levels[maxallcf <= 1000], rev(return_levels[minallcf <= 1000]))
yoc <- c(return_levels[maxallobs <= 1000], rev(return_levels[minallobs <= 1000]))
xcf <- c(maxallcf[maxallcf <= 1000], rev(minallcf[minallcf <= 1000]))
xoc <- c(maxallobs[maxallobs <= 1000], rev(minallobs[minallobs <= 1000]))
round(maxlevelobs - maxlevelcf, digits = 0)
round(rp_maxeventcf - rp_maxeventobs, digits = 0)


par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
plot(return_levels, return_levels,
     type = "n", xlim = c(0, 1000), ylim = c(0, 200), xlab = "return period [year]",
     ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]"))
)
polygon(xcf, ycf, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(cols[2], 0.5),
        border = col2alpha(cols[2], 0.5)
)
polygon(xoc, yoc, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(cols[1], 0.5),
        border = col2alpha(cols[1], 0.5)
)
lines(dwd_return_periods, return_levels, lwd = 2)
lines(cf_return_periods[['all']], return_levels, col = cols[2], lwd = 2)
lines(obs_return_periods[['all']], return_levels, col = cols[1], lwd = 2)
abline(h = maxlevelobs, lwd = 1, lty = 3)
abline(v = rp_maxeventobs, lwd = 1, lty = 3)
abline(h = maxlevelcf, lwd = 1, lty = 3)
abline(v = rp_maxeventcf, lwd = 1, lty = 3)
points(rp_maxeventobs, maxlevelobs, pch = 16)
points(rp_maxeventcf, maxlevelcf, pch = 16)
# text(280, 158, "2018", col = "navyblue", pos = 2, cex = 0.8)
# text(870, 140, "2018", col = "red3", pos = 2, cex = 0.8)
# text(250, 140, delta18, pos = 4, cex = 0.8)
# text(460, 143, delta18year, pos = 4, cex = 0.8)
legend("bottomright", c("mean+range factual", "mean+range counterfactual", "observed DWD 1961-2022"),
       bty = "n", lty = c(1, 1, 1),
       col = c(col2alpha(cols[1], 0.5), col2alpha(cols[2], 0.5), "black"), pch = c(15, 15, NA), pt.cex = 2, cex = 0.9
)











