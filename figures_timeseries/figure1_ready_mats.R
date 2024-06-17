# rm(list=ls())
# setwd("/home/thirza/Documents/Waldspektrum/drought_paper/figure1")
simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]

str(simdat)

library(Kendall)
library(RColorBrewer)
library(caTools)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

# loading weighted trota days (number days below 40% NFK)

# trotascen<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/simulated_trota_hist_fut_scen.rds")
# trota<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/allweightedmeanGER_obs_6122_nfk40.txt")


# 4 counterfactuals
cf1 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_1_7000.rds")
cf2 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
cf3 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
cf4 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
cf5 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
cf6 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
cf7 <- readRDS("data/counterclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
str(cf1)
cfall <- cbind(cf1, cf2, cf3, cf4, cf5, cf6, cf7)
str(cfall)

cfweimean <- apply(
  cfall * matrix(rep(simdat$repha, length(cfall[, 1])),
                 nrow = length(cfall[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

cfCRv3_W5E5_1 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
cfCRv3_W5E5_2 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
cfCRv3_W5E5_3 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
cfCRv3_W5E5_4 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
cfCRv3_W5E5_5 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
cfCRv3_W5E5_6 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
cfCRv3_W5E5_7 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
cfallCRv3_W5E5 <- cbind(cfCRv3_W5E5_1, cfCRv3_W5E5_2, cfCRv3_W5E5_3, cfCRv3_W5E5_4, cfCRv3_W5E5_5, cfCRv3_W5E5_6, cfCRv3_W5E5_7)
str(cfallCRv3_W5E5)
# cfweimeanCRv3_W5E5<-apply(cfallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3_W5E5 <- apply(
  cfallCRv3_W5E5 * matrix(rep(simdat$repha, length(cfallCRv3_W5E5[, 1])),
                          nrow = length(cfallCRv3_W5E5[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

cfCRv3_1 <- readRDS("data/counterclim20CRv3/outlist_day40_1_7000.rds")
cfCRv3_2 <- readRDS("data/counterclim20CRv3/outlist_day40_7001_14000.rds")
cfCRv3_3 <- readRDS("data/counterclim20CRv3/outlist_day40_14001_21000.rds")
cfCRv3_4 <- readRDS("data/counterclim20CRv3/outlist_day40_21001_28000.rds")
cfCRv3_5 <- readRDS("data/counterclim20CRv3/outlist_day40_28001_35000.rds")
cfCRv3_6 <- readRDS("data/counterclim20CRv3/outlist_day40_35001_42000.rds")
cfCRv3_7 <- readRDS("data/counterclim20CRv3/outlist_day40_42001_48503.rds")
cfallCRv3 <- cbind(cfCRv3_1, cfCRv3_2, cfCRv3_3, cfCRv3_4, cfCRv3_5, cfCRv3_6, cfCRv3_7)
str(cfallCRv3)
# cfweimeanCRv3<-apply(cfallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3 <- apply(
  cfallCRv3 * matrix(rep(simdat$repha, length(cfallCRv3[, 1])),
                     nrow = length(cfallCRv3[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

cfGSWP3_W5E5_1 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
cfGSWP3_W5E5_2 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
cfGSWP3_W5E5_3 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
cfGSWP3_W5E5_4 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
cfGSWP3_W5E5_5 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
cfGSWP3_W5E5_6 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
cfGSWP3_W5E5_7 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
cfallGSWP3_W5E5 <- cbind(cfGSWP3_W5E5_1, cfGSWP3_W5E5_2, cfGSWP3_W5E5_3, cfGSWP3_W5E5_4, cfGSWP3_W5E5_5, cfGSWP3_W5E5_6, cfGSWP3_W5E5_7)
str(cfallGSWP3_W5E5)
# cfweimeanGSWP3_W5E5<-apply(cfallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanGSWP3_W5E5 <- apply(
  cfallGSWP3_W5E5 * matrix(rep(simdat$repha, length(cfallGSWP3_W5E5[, 1])),
                           nrow = length(cfallGSWP3_W5E5[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

# 4 obsclim
obs1 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_1_7000.rds")
obs2 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
obs3 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
obs4 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
obs5 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
obs6 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
obs7 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
obsall <- cbind(obs1, obs2, obs3, obs4, obs5, obs6, obs7)
str(obsall)
# obsweimean<-apply(obsall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimean <- apply(
  obsall * matrix(rep(simdat$repha, length(obsall[, 1])),
                  nrow = length(obsall[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

obsCRv3_W5E5_1 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
obsCRv3_W5E5_2 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
obsCRv3_W5E5_3 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
obsCRv3_W5E5_4 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
obsCRv3_W5E5_5 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
obsCRv3_W5E5_6 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
obsCRv3_W5E5_7 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
obsallCRv3_W5E5 <- cbind(obsCRv3_W5E5_1, obsCRv3_W5E5_2, obsCRv3_W5E5_3, obsCRv3_W5E5_4, obsCRv3_W5E5_5, obsCRv3_W5E5_6, obsCRv3_W5E5_7)
str(obsallCRv3_W5E5)
# obsweimeanCRv3_W5E5<-apply(obsallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3_W5E5 <- apply(
  obsallCRv3_W5E5 * matrix(rep(simdat$repha, length(obsallCRv3_W5E5[, 1])),
                           nrow = length(obsallCRv3_W5E5[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

obsCRv3_1 <- readRDS("data/obsclim20CRv3/outlist_day40_1_7000.rds")
obsCRv3_2 <- readRDS("data/obsclim20CRv3/outlist_day40_7001_14000.rds")
obsCRv3_3 <- readRDS("data/obsclim20CRv3/outlist_day40_14001_21000.rds")
obsCRv3_4 <- readRDS("data/obsclim20CRv3/outlist_day40_21001_28000.rds")
obsCRv3_5 <- readRDS("data/obsclim20CRv3/outlist_day40_28001_35000.rds")
obsCRv3_6 <- readRDS("data/obsclim20CRv3/outlist_day40_35001_42000.rds")
obsCRv3_7 <- readRDS("data/obsclim20CRv3/outlist_day40_42001_48503.rds")
obsallCRv3 <- cbind(obsCRv3_1, obsCRv3_2, obsCRv3_3, obsCRv3_4, obsCRv3_5, obsCRv3_6, obsCRv3_7)
str(obsallCRv3)
# obsweimeanCRv3<-apply(obsallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3 <- apply(
  obsallCRv3 * matrix(rep(simdat$repha, length(obsallCRv3[, 1])),
                      nrow = length(obsallCRv3[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

obsGSWP3_W5E5_1 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
obsGSWP3_W5E5_2 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
obsGSWP3_W5E5_3 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
obsGSWP3_W5E5_4 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
obsGSWP3_W5E5_5 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
obsGSWP3_W5E5_6 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
obsGSWP3_W5E5_7 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
obsallGSWP3_W5E5 <- cbind(obsGSWP3_W5E5_1, obsGSWP3_W5E5_2, obsGSWP3_W5E5_3, obsGSWP3_W5E5_4, obsGSWP3_W5E5_5, obsGSWP3_W5E5_6, obsGSWP3_W5E5_7)
str(obsallGSWP3_W5E5)
# obsweimeanGSWP3_W5E5<-apply(obsallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanGSWP3_W5E5 <- apply(
  obsallGSWP3_W5E5 * matrix(rep(simdat$repha, length(obsallGSWP3_W5E5[, 1])),
                            nrow = length(obsallGSWP3_W5E5[, 1]), byrow = T),
  1,
  sum,
  na.rm = T) / sum(simdat$repha)

# loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
dwd1 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
dwd2 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
dwd3 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
dwd4 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
dwd5 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
dwd6 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
dwd7 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
str(dwd1)
dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
str(dwdall)

dwdweimean <- apply(dwdall * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
# plot(1961:2022,dwdweimean,type="l")

################################################


getwd()
col <- brewer.pal(n = 3, "Dark2")
png("figures_timeseries/counter_obs_trota.png",
    width = 20, height = 10, res = 300, pointsize = 12, units = "cm")
par(las = 1, mar = c(3, 5, 0.5, 0.5))
plot(1901:2021, 1901:2021, type = "n", ylim = c(0, 160),
     xlab = "", ylab = "mean annaual number days PAW<40 [%]")
lines(1901:2021, obsweimean, col = col[1], lty = 2)
lines(1901:2021, cfweimean, col = col[2], lty = 2)
# lines(1961:2021,trota$V2,col=col[3],lty=2)
lines(1961:2022, dwdweimean, col = col[3], lty = 2)
lines(1901:2019, obsweimeanCRv3_W5E5, col = col[1], lty = 2)
lines(1901:2015, obsweimeanCRv3, col = col[1], lty = 2)
lines(1901:2019, obsweimeanGSWP3_W5E5, col = col[1], lty = 2)
# lines(1901:2021,runmean(obsweimean,10),col=col[1],lty=1,lwd=2)
# lines(1901:2021,runmean(cfweimean,10),col=col[2],lty=1,lwd=2)
# lines(1961:2021,runmean(trota$V2,10),col=col[3],lty=1,lwd=2)
legend("topleft", c("obs-20CRv3-ERA5", "cnt-20CRv3-ERA5", "obs-DWD"),
       col = col, bty = "n", lty = 1, lwd = 2)
dev.off()


cols <- c("#1f77b4", "#ff7f0e")
indtrend <- which(seq(1901, 2021) %in% seq(1961, 2022))

printout <- function(x) {
  if (x < 0.001) out <- "p<0.001"
  if (x >= 0.001) out <- paste0("p=", round(x, digits = 4))
  return(out)
}

xobs <- c(1901:2021, rev(1901:2021))
yobs <- rbind(
  obsweimean,
  c(obsweimeanCRv3_W5E5, NA, NA),
  c(obsweimeanGSWP3_W5E5, NA, NA),
  c(obsweimeanCRv3, NA, NA, NA, NA, NA, NA)
)
# define this to check consistency with the expressions below
yobs_midrange <- apply(rbind(
  apply(yobs, 2, min, na.rm = T),
  apply(yobs, 2, max, na.rm = T)
), 2, mean)
yobs_mean <- apply(yobs, 2, mean, na.rm = T)[indtrend]
yobs_range <- c(
      apply(yobs, 2, max, na.rm = T),
  rev(apply(yobs, 2, min, na.rm = T))
)

xcf <- c(1901:2021, rev(1901:2021))
ycf <- rbind(
  cfweimean,
  c(cfweimeanCRv3_W5E5, NA, NA),
  c(cfweimeanGSWP3_W5E5, NA, NA),
  c(cfweimeanCRv3, NA, NA, NA, NA, NA, NA)
)
ycf_mean <- apply(ycf, 2, mean, na.rm = T)[indtrend]
ycf_range <- c(
      apply(ycf, 2, max, na.rm = T),
  rev(apply(ycf, 2, min, na.rm = T))
)

ycf_old <- c(
  apply(
    rbind(cfweimean, c(cfweimeanCRv3_W5E5, NA, NA), c(cfweimeanGSWP3_W5E5, NA, NA),
          c(cfweimeanCRv3, NA, NA, NA, NA, NA, NA)),
    2, max, na.rm = T),
  rev(apply(
    rbind(cfweimean, c(cfweimeanCRv3_W5E5, NA, NA), c(cfweimeanGSWP3_W5E5, NA, NA),
          c(cfweimeanCRv3, NA, NA, NA, NA, NA, NA)),
    2, min, na.rm = T))
)

# Figure 1 a, c
png("figures_timeseries/test_counterobs_trota6122.png", width = 17, height = 20,
    res = 300, pointsize = 11, units = "cm")
par(las = 0, mar = c(0.25, 5, 0.5, 0), mfrow = c(2, 1))

plot(1901:2022, 1901:2022, type = "n", ylim = c(0, 160), xlab = "",
     ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]")),
     axes = F)
axis(2)
polygon(xcf, ycf_range, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha(cols[2], 0.5),
  border = col2alpha(cols[2], 0.5)
)
polygon(xobs, yobs_range, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha(cols[1], 0.5),
  border = col2alpha(cols[1], 0.5)
)
# lines(1961:2022,trota$V2,lwd=1.5,lty=2)
lines(1961:2022, dwdweimean, lwd = 1.5, lty = 2)

y1 <- apply(
  rbind(ycf_old[indtrend], rev(ycf_old[122:length(ycf_old)])[indtrend]), 2, mean)
x <- 1961:2021
mod1 <- lm(ycf_mean ~ x)
# plot(mod1, id.n=15, labels.id=x)
lines(1961:2021, predict(mod1), lty = 3, lwd = 2, col = "red")
lkendall <- MannKendall(ycf_mean)
textli1 <- paste0("trend counterfactual ", printout(lkendall$sl))

y2 <- apply(
  rbind(yobs_range[indtrend], rev(yobs_range[122:length(yobs_range)])[indtrend]), 2, mean)
x <- 1961:2021
mod2 <- lm(yobs_mean ~ x)
lines(1961:2021, predict(mod2), lty = 3, lwd = 2, col = "blue")
lkendall <- MannKendall(yobs_mean)
textli2 <- paste0("trend obsclim ", printout(lkendall$sl))

y3 <- dwdweimean[1:61]
x3 <- 1961:2021
mod3 <- lm(y3 ~ x3)
lines(1961:2021, predict(mod3), lty = 2, lwd = 2)
lkendall <- MannKendall(y3)
################################ for comparison:
# summary(MannKendall(y3[-58]))
# mod3_no2018 <- lm(y3 ~ x3, subset = x3 != 2018)
# fit_mod3_no2018 <- append(predict(mod3_no2018), 45.36, after=57)
# plot(y3 ~ x3)
# lines(1961:2021, predict(mod3))
# lines(1961:2021, fit_mod3_no2018)

textli3 <- paste0("trend observed ", printout(lkendall$sl))

segments(1901, 155, 1905, 155, col = "red", lty = 3)
segments(1901, 148, 1905, 148, col = "blue", lty = 3)
segments(1901, 141, 1905, 141, col = "black", lty = 2)
text(1905, 155, textli1, pos = 4, cex = 0.8)
text(1905, 148, textli2, pos = 4, cex = 0.8)
text(1905, 141, textli3, pos = 4, cex = 0.8)

legend(1960, 160, c("range obsclim", "range counterclim", "obs-DWD"),
  pch = c(15, 15, NA),
  col = c(col2alpha(cols[1], 0.5), col2alpha(cols[2], 0.5), "black"),
  lty = c(NA, NA, 2), lwd = c(NA, NA, 2), bty = "n", pt.cex = 2, cex = 0.8
)

xcf <- c(1901:2021, rev(1901:2021))
ycf_range_ma <- c(
  runmean(
    apply(
      rbind(obsweimean - cfweimean,
            c(obsweimeanCRv3_W5E5 - cfweimeanCRv3_W5E5, NA, NA),
            c(obsweimeanGSWP3_W5E5 - cfweimeanGSWP3_W5E5, NA, NA),
            c(obsweimeanCRv3 - cfweimeanCRv3, NA, NA, NA, NA, NA, NA)
      ),
      2, max, na.rm = T),
    10),
  rev(runmean(
    apply(
      rbind(obsweimean - cfweimean,
            c(obsweimeanCRv3_W5E5 - cfweimeanCRv3_W5E5, NA, NA),
            c(obsweimeanGSWP3_W5E5 - cfweimeanGSWP3_W5E5, NA, NA),
            c(obsweimeanCRv3 - cfweimeanCRv3, NA, NA, NA, NA, NA, NA)
      ),
      2, min, na.rm = T),
    10))
)

mattr <- c(
  apply(
    rbind(obsweimean - cfweimean,
          c(obsweimeanCRv3_W5E5 - cfweimeanCRv3_W5E5, NA, NA),
          c(obsweimeanGSWP3_W5E5 - cfweimeanGSWP3_W5E5, NA, NA),
          c(obsweimeanCRv3 - cfweimeanCRv3, NA, NA, NA, NA, NA, NA)
    ),
    2, mean, na.rm = T)
)

meanobs <- c(
  apply(
    rbind(obsweimean,
          c(obsweimeanCRv3_W5E5, NA, NA),
          c(obsweimeanGSWP3_W5E5, NA, NA),
          c(obsweimeanCRv3, NA, NA, NA, NA, NA, NA)
    ),
    2, mean, na.rm = T))

colat <- "#228b22"

par(mar = c(3, 5, 0.25, 0))
plot(1901:2022, 1901:2022, type = "n", ylim = c(0, 30), xlab = "",
     ylab = expression(paste("attributed ", italic(D[paw40]), " [", days %*% year^-1, "]")),
     axes = F)
axis(1)
axis(2)
abline(v = c(1976, 2003, 2018), lty = 2)
abline(h = runmean(mattr, 10)[which(1901:2021 %in% c(1976, 2003, 2018))], lty = 2)
polygon(xcf, ycf_range_ma, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha(colat, 0.5),
  border = col2alpha(colat, 0.5)
)
lines(1901:2019, mattr[1:119], lty = 1, col = "grey50")
lines(1901:2021, runmean(mattr, 10), lty = 2)
# lines(1901:2021,mattr,lty=1)
points(c(1976, 2003, 2018), runmean(mattr, 10)[which(1901:2021 %in% c(1976, 2003, 2018))], pch = 19, col = "red")
text(1976, 25, "1976", pos = 2, cex = 0.9)
text(2003, 25, "2003", pos = 2, cex = 0.9)
text(2018, 25, "2018", pos = 2, cex = 0.9)
text(1905, runmean(mattr, 10)[which(1901:2021 %in% c(1976))], "4 days", pos = 3, cex = 0.9)
text(1905, runmean(mattr, 10)[which(1901:2021 %in% c(2003))], "11 days", pos = 3, cex = 0.9)
text(1905, runmean(mattr, 10)[which(1901:2021 %in% c(2018))], "18 days", pos = 3, cex = 0.9)
legend("topleft", c("range obsclim-counterclim", "10-year running mean", "annual mean", "decadal mean"),
  pch = c(15, NA, NA, NA),
  col = c(col2alpha(colat, 0.5), "black", "grey50", "orange"),
  lty = c(NA, 2, 1, 2), lwd = c(NA, 2, 2, 2), bty = "n", pt.cex = 2, cex = 0.8
)

# decadal mean
decP <- list(
  dec1 = which(seq(1901, 2021) %in% seq(1902, 1911)),
  dec2 = which(seq(1901, 2021) %in% seq(1912, 1921)),
  dec3 = which(seq(1901, 2021) %in% seq(1922, 1931)),
  dec4 = which(seq(1901, 2021) %in% seq(1932, 1941)),
  dec5 = which(seq(1901, 2021) %in% seq(1942, 1951)),
  dec6 = which(seq(1901, 2021) %in% seq(1952, 1961)),
  dec7 = which(seq(1901, 2021) %in% seq(1962, 1971)),
  dec8 = which(seq(1901, 2021) %in% seq(1972, 1981)),
  dec9 = which(seq(1901, 2021) %in% seq(1982, 1991)),
  dec10 = which(seq(1901, 2021) %in% seq(1992, 2001)),
  dec11 = which(seq(1901, 2021) %in% seq(2002, 2011)),
  dec12 = which(seq(1901, 2021) %in% seq(2012, 2021))
)
decmean <- rep(NA, 12)
i <- 1

for (i in 1:12) {
  decmean[i] <- mean(mattr[decP[[i]]])
}

lines(1902:1911, rep(decmean[1], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1912:1921, rep(decmean[2], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1922:1931, rep(decmean[3], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1932:1941, rep(decmean[4], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1942:1951, rep(decmean[5], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1952:1961, rep(decmean[6], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1962:1971, rep(decmean[7], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1972:1981, rep(decmean[8], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1982:1991, rep(decmean[9], 10), lty = 2, col = "orange", lwd = 1.5)
lines(1992:2001, rep(decmean[10], 10), lty = 2, col = "orange", lwd = 1.5)
lines(2002:2011, rep(decmean[11], 10), lty = 2, col = "orange", lwd = 1.5)
lines(2012:2021, rep(decmean[12], 10), lty = 2, col = "orange", lwd = 1.5)

dev.off()

########
# abstract numbers
# percent attribution
mattr / meanobs * 100
sum(mattr[which(1901:2021 %in% seq(2018, 2021))])
sum(mattr[which(1901:2021 %in% seq(2018, 2021))]) / sum(meanobs[which(1901:2021 %in% seq(2018, 2021))]) * 100


##########
# Attributionsmap
str(obsall)
str(cfall)
attr10 <- matrix(NA, nrow = 10, ncol = 48503)
str(attr10)
obsallCRv3A <- matrix(0, nrow = 10, ncol = 48503)
cfallCRv3A <- matrix(0, nrow = 10, ncol = 48503)
obsallCRv3A[1:4, ] <- obsallCRv3[112:115, ]
cfallCRv3A[1:4, ] <- cfallCRv3[112:115, ]
obsallCRv3_W5E5A <- matrix(0, nrow = 10, ncol = 48503)
cfallCRv3_W5E5A <- matrix(0, nrow = 10, ncol = 48503)
obsallCRv3_W5E5A[1:8, ] <- obsallCRv3_W5E5[112:119, ]
cfallCRv3_W5E5A[1:8, ] <- cfallCRv3_W5E5[112:119, ]
obsallGSWP3_W5E5A <- matrix(0, nrow = 10, ncol = 48503)
cfallGSWP3_W5E5A <- matrix(0, nrow = 10, ncol = 48503)
obsallGSWP3_W5E5A[1:8, ] <- obsallGSWP3_W5E5[112:119, ]
cfallGSWP3_W5E5A[1:8, ] <- cfallGSWP3_W5E5[112:119, ]

attr10 <- (obsall[112:121, ] - cfall[112:121, ]) + (obsallCRv3A - cfallCRv3A) + (obsallCRv3_W5E5A - cfallCRv3_W5E5A) + (obsallGSWP3_W5E5A - cfallGSWP3_W5E5A)
str(attr10)
attr10[1:10, 1:20]
attr10[1:4, ] <- attr10[1:4, ] / 4
attr10[5:8, ] <- attr10[5:8, ] / 3
str(attr10)
mean(attr10, na.rm = T)

mattr10 <- (obsall[112:121, ]) + (obsallCRv3A) + (obsallCRv3_W5E5A) + (obsallGSWP3_W5E5A)
str(mattr10)
mattr10[1:10, 1:20]
mattr10[1:4, ] <- mattr10[1:4, ] / 4
mattr10[5:8, ] <- mattr10[5:8, ] / 3
str(mattr10)
mean(mattr10, na.rm = T)

wgebforest <- tapply(simdat$repha, simdat$wgeb, sum)
sum(wgebforest)
test <- apply(attr10 * matrix(rep(simdat$repha, length(attr10[, 1])), nrow = length(attr10[, 1]), byrow = T), 2, sum, na.rm = T) / 10
str(test)
wgattr <- tapply(test, simdat$wgeb, sum, na.rm = T) / wgebforest
test <- apply(dwdall[52:61, ] * matrix(rep(simdat$repha, length(dwdall[52:61, 1])), nrow = length(dwdall[52:61, 1]), byrow = T), 2, sum, na.rm = T) / 10
str(test)
wgattrdwd <- tapply(test, simdat$wgeb, sum, na.rm = T) / wgebforest

test <- apply(mattr10 * matrix(rep(simdat$repha, length(mattr10[, 1])), nrow = length(mattr10[, 1]), byrow = T), 2, sum, na.rm = T) / 10
str(test)
wgattrmod <- tapply(test, simdat$wgeb, sum, na.rm = T) / wgebforest

mean(wgattr)
mean(wgattrdwd)
mean(wgattrmod)

write.table(
  data.frame(
    wgebv = as.integer(names(wgattr)), attri1221 = round(as.numeric(wgattr), digits = 2),
    meandwd1221 = round(as.numeric(wgattrdwd), digits = 2), meanmod1221 = round(as.numeric(wgattrmod), digits = 2),
    perc1221 = round(as.numeric(wgattr) / as.numeric(wgattrmod) * 100, digits = 2)
  ),
  "out/wgebv_attr1221.txt",
  row.names = F, sep = ";"
)

# Attributionsmap 2018
str(obsall)
str(cfall)
attr18 <- rep(NA, 48503)
str(attr18)

attr18 <- ((obsall[118, ] - cfall[118, ]) + (obsallCRv3_W5E5[118, ] - cfallCRv3_W5E5[118, ]) + (obsallGSWP3_W5E5[118, ] - cfallGSWP3_W5E5[118, ])) / 3
str(attr18)
mean(attr18, na.rm = T)

mattr18 <- (obsall[118, ] + obsallCRv3_W5E5[118, ] + obsallGSWP3_W5E5[118, ]) / 3
str(mattr18)
mean(mattr18, na.rm = T)

wgebforest <- tapply(simdat$repha, simdat$wgeb, sum)
sum(wgebforest)

wgattr <- tapply(attr18 * simdat$repha, simdat$wgeb, sum, na.rm = T) / wgebforest

wgattrdwd <- tapply(dwdall[58, ] * simdat$repha, simdat$wgeb, sum, na.rm = T) / wgebforest

wgattrmod <- tapply(mattr18 * simdat$repha, simdat$wgeb, sum, na.rm = T) / wgebforest

mean(wgattr)
mean(wgattrdwd)
mean(wgattrmod)

write.table(
  data.frame(
    wgebv = as.integer(names(wgattr)), attri18 = round(as.numeric(wgattr), digits = 2),
    meandwd18 = round(as.numeric(wgattrdwd), digits = 2), meanmod18 = round(as.numeric(wgattrmod), digits = 2),
    perc18 = round(as.numeric(wgattr) / as.numeric(wgattrmod) * 100, digits = 2)
  ),
  "out/wgebv_attr2018.txt",
  row.names = F, sep = ";"
)


# 5 year drought
rumedwd <- apply(dwdall, 2, runmean, 5)
str(rumedwd)
maxplot <- apply(rumedwd[1:30, ], 2, max, na.rm = T)
indinf <- which(is.infinite(maxplot))


rumedwd[, 1]
runmean(dwdall[, 1], 5)

wgrumedwd <- tapply(rumedwd[60, -indinf] * simdat$repha[-indinf], simdat$wgeb[-indinf], sum, na.rm = T) / wgebforest
mean(wgrumedwd)

test <- apply(dwdall[1:30, -indinf] * matrix(rep(simdat$repha[-indinf], length(dwdall[1:30, 1])), nrow = length(dwdall[1:30, 1]), byrow = T), 2, sum, na.rm = T) / 30
str(test)
wgdwd6190 <- tapply(test, simdat$wgeb[-indinf], sum, na.rm = T) / wgebforest
mean(wgdwd6190)

test <- apply(rumedwd[1:30, -indinf] * matrix(rep(simdat$repha[-indinf], length(rumedwd[1:30, 1])), nrow = length(rumedwd[1:30, 1]), byrow = T), 2, sum, na.rm = T) / 30
str(test)
meanrume6190 <- tapply(test, simdat$wgeb[-indinf], sum, na.rm = T) / wgebforest
mean(meanrume6190)

maxrume6190 <- tapply(maxplot[-indinf] * simdat$repha[-indinf], simdat$wgeb[-indinf], sum, na.rm = T) / wgebforest
mean(maxrume6190)
# plot(maxrume6190,wgrumedwd)
# abline(a=0,b=1)

wgattrdwd <- tapply(dwdall[58, -indinf] * simdat$repha[-indinf], simdat$wgeb[-indinf], sum, na.rm = T) / wgebforest
# plot(wgdwd6190,wgattrdwd)
# abline(a=0,b=1)
# abline(a=0,b=2,lty=2)
# abline(a=0,b=3,lty=3)
# abline(a=0,b=4,lty=4)
# abline(a=0,b=5,lty=5)

write.table(
  data.frame(
    wgebv = as.integer(names(wgattrdwd)), y2018 = round(as.numeric(wgattrdwd), digits = 2),
    meandwd6190 = round(as.numeric(wgdwd6190), digits = 2), factor18 = round(as.numeric(wgattrdwd) / as.numeric(wgdwd6190), digits = 2),
    maxrume6190 = round(as.numeric(maxrume6190), digits = 2), rumelast5 = round(as.numeric(wgrumedwd), digits = 2)
  ),
  "out/wgebv_dwd6122.txt",
  row.names = F, sep = ";"
)
