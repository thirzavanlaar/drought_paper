# gumbel return periods and levels for weighted mean average of GER
rm(list = ls())

simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]

library(Kendall)
library(RColorBrewer)
library(caTools)
library(extRemes)
library(RobustLinearReg)


col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

jvek <- seq(1961, 2022)

# loading DWD days (number days below 40% NFK)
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
dwdmean <- apply(dwdall, 1, na.rm = T, mean)


difference <- dwdweimean - dwdmean
plot(1961:2022, difference, type = "l", ylim = c(0, 10))


plot(1961:2022, dwdweimean, type = "l", ylim = c(0, 160))
lines(1961:2022, dwdweimean, lty = 2, lwd = 2)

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

# analy.rp.rl<-function(x){
#   rp<-c(2,seq(5,3000,5))
#   rl<-rep(NA,length(rp))
#   v <- make.qcov(x$fevd, vals=list(mu1=c(min(x$data$date), mean(x$data$date), max(x$data$date)),
#                                    sigma1=c(min(x$data$date), mean(x$data$date), max(x$data$date))))
#   rl<-return.level(x$fevd, return.period=rp)[length(x$data$date),]
#   return(rl)
# }
# returnlevel <- seq(0, 365, 0.1)
returnlevel <- seq(0, 365)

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

outdwd <- fitGumbel(dwdweimean, seq(1961, 2022))
str(outdwd)

rl.dwdwei <- analy.rp.rl(outdwd)
str(rl.dwdwei)
plot(rl.dwdwei[, 2], returnlevel, xlim = c(0, 1000))
plot(rl.dwdwei[, 2], returnlevel)


dwd_gumbel <- fitGumbel(dwdweimean, seq(1961, 2022))
gumbel_rl <- analy.rp.rl(outdwd)

dwd_gev <- fitGumbel(dwdweimean, seq(1961, 2022))
gev_rl <- analy.rp.rl(outdwd)

plot(gev_rl[, 2], returnlevel, type='l', xlim=c(0, 1000))
lines(gumbel_rl[, 2], returnlevel, col='red')

# compare e.g.  gev_rl[101, 2] and gumbel_rl[101, 2]

# 4 counterfactuals
# x<-obsweimean
# y<-2021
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

# this seems to be wrong: compare
# a <- matrix(1:12, nrow=3, ncol=4, byrow=T)
# b <- matrix(rep(c(1, 1, 2, 1), length(a[, 1])), nrow=length(a[, 1]), byrow=T)
# a * b
# a * c(1, 1, 2, 1)

cfweimean <- apply(cfall * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)

plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, cfweimean, col = "green", lty = 2)
Icf <- which(seq(1901, 2021) %in% seq(2021, by = -1, length.out = length(cfweimean)))
outcfwei <- fitGumbel(cfweimean[Icf], seq(1901, 2021)[Icf])
rl.cfwei <- analy.rp.rl(outcfwei)

cfCRv3_W5E5_1 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
cfCRv3_W5E5_2 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
cfCRv3_W5E5_3 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
cfCRv3_W5E5_4 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
cfCRv3_W5E5_5 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
cfCRv3_W5E5_6 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
cfCRv3_W5E5_7 <- readRDS("data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
cfallCRv3_W5E5 <- cbind(cfCRv3_W5E5_1, cfCRv3_W5E5_2, cfCRv3_W5E5_3, cfCRv3_W5E5_4, cfCRv3_W5E5_5, cfCRv3_W5E5_6, cfCRv3_W5E5_7)
str(cfallCRv3_W5E5)
cfweimeanCRv3_W5E5 <- apply(cfallCRv3_W5E5 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, cfweimean, col = "green", lty = 2)
lines(1901:2019, cfweimeanCRv3_W5E5, col = "orange", lty = 2)

IcfCRv3_W5E5 <- which(seq(1901, 2019) %in% seq(2019, by = -1, length.out = length(cfweimeanCRv3_W5E5)))
outcfweiCRv3_W5E5 <- fitGumbel(cfweimeanCRv3_W5E5[IcfCRv3_W5E5], seq(1901, 2019)[IcfCRv3_W5E5])
rl.cfweiCRv3_W5E5 <- analy.rp.rl(outcfweiCRv3_W5E5)

cfCRv3_1 <- readRDS("data/counterclim20CRv3/outlist_day40_1_7000.rds")
cfCRv3_2 <- readRDS("data/counterclim20CRv3/outlist_day40_7001_14000.rds")
cfCRv3_3 <- readRDS("data/counterclim20CRv3/outlist_day40_14001_21000.rds")
cfCRv3_4 <- readRDS("data/counterclim20CRv3/outlist_day40_21001_28000.rds")
cfCRv3_5 <- readRDS("data/counterclim20CRv3/outlist_day40_28001_35000.rds")
cfCRv3_6 <- readRDS("data/counterclim20CRv3/outlist_day40_35001_42000.rds")
cfCRv3_7 <- readRDS("data/counterclim20CRv3/outlist_day40_42001_48503.rds")
cfallCRv3 <- cbind(cfCRv3_1, cfCRv3_2, cfCRv3_3, cfCRv3_4, cfCRv3_5, cfCRv3_6, cfCRv3_7)
str(cfallCRv3)
cfweimeanCRv3 <- apply(cfallCRv3 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, cfweimean, col = "green", lty = 2)
lines(1901:2019, cfweimeanCRv3_W5E5, col = "orange", lty = 2)
lines(1901:2015, cfweimeanCRv3, col = "blue", lty = 2)

IcfCRv3 <- which(seq(1901, 2015) %in% seq(2015, by = -1, length.out = length(cfweimeanCRv3)))
outcfweiCRv3 <- fitGumbel(cfweimeanCRv3[IcfCRv3], seq(1901, 2015)[IcfCRv3])
rl.cfweiCRv3 <- analy.rp.rl(outcfweiCRv3)

cfGSWP3_W5E5_1 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
cfGSWP3_W5E5_2 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
cfGSWP3_W5E5_3 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
cfGSWP3_W5E5_4 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
cfGSWP3_W5E5_5 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
cfGSWP3_W5E5_6 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
cfGSWP3_W5E5_7 <- readRDS("data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
cfallGSWP3_W5E5 <- cbind(cfGSWP3_W5E5_1, cfGSWP3_W5E5_2, cfGSWP3_W5E5_3, cfGSWP3_W5E5_4, cfGSWP3_W5E5_5, cfGSWP3_W5E5_6, cfGSWP3_W5E5_7)
str(cfallGSWP3_W5E5)
cfweimeanGSWP3_W5E5 <- apply(cfallGSWP3_W5E5 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, cfweimean, col = "green", lty = 2)
lines(1901:2019, cfweimeanCRv3_W5E5, col = "orange", lty = 2)
lines(1901:2015, cfweimeanCRv3, col = "blue", lty = 2)
lines(1901:2019, cfweimeanGSWP3_W5E5, col = "red", lty = 2)

IcfGSWP3_W5E5 <- which(seq(1901, 2019) %in% seq(2019, by = -1, length.out = length(cfweimeanGSWP3_W5E5)))
outcfweiGSWP3_W5E5 <- fitGumbel(cfweimeanGSWP3_W5E5[IcfGSWP3_W5E5], seq(1901, 2019)[IcfGSWP3_W5E5])
rl.cfweiGSWP3_W5E5 <- analy.rp.rl(outcfweiGSWP3_W5E5)

allcf <- cbind(rl.cfwei, rl.cfweiCRv3, rl.cfweiCRv3_W5E5, rl.cfweiGSWP3_W5E5)
str(allcf)


cfallmean <- apply(
  cbind(cfweimean, c(cfweimeanCRv3, rep(NA, 6)),
        c(cfweimeanCRv3_W5E5, rep(NA, 2)), c(cfweimeanGSWP3_W5E5, rep(NA, 2))),
  1, mean, na.rm = T)
outcfweiallmean <- fitGumbel(cfallmean[Icf], seq(1901, 2021)[Icf])
rl.cfweiallmean <- analy.rp.rl(outcfweiallmean)

# 4 obsclim
obs1 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_1_7000.rds")
obs2 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
obs3 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
obs4 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
obs5 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
obs6 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
obs7 <- readRDS("data/obsclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
str(obs1)
obsall <- cbind(obs1, obs2, obs3, obs4, obs5, obs6, obs7)
str(obsall)

obsweimean <- apply(obsall * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)

plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, obsweimean, col = "green", lty = 2)

Iobs <- which(seq(1901, 2021) %in% seq(2021, by = -1, length.out = length(obsweimean)))
outobswei <- fitGumbel(obsweimean[Iobs], seq(1901, 2021)[Iobs])
rl.obswei <- analy.rp.rl(outobswei)

obsCRv3_W5E5_1 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
obsCRv3_W5E5_2 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
obsCRv3_W5E5_3 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
obsCRv3_W5E5_4 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
obsCRv3_W5E5_5 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
obsCRv3_W5E5_6 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
obsCRv3_W5E5_7 <- readRDS("data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
obsallCRv3_W5E5 <- cbind(obsCRv3_W5E5_1, obsCRv3_W5E5_2, obsCRv3_W5E5_3, obsCRv3_W5E5_4, obsCRv3_W5E5_5, obsCRv3_W5E5_6, obsCRv3_W5E5_7)
str(obsallCRv3_W5E5)
obsweimeanCRv3_W5E5 <- apply(obsallCRv3_W5E5 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, obsweimean, col = "green", lty = 2)
lines(1901:2019, obsweimeanCRv3_W5E5, col = "orange", lty = 2)

IobsCRv3_W5E5 <- which(seq(1901, 2019) %in% seq(2019, by = -1, length.out = length(obsweimeanCRv3_W5E5)))
outobsweiCRv3_W5E5 <- fitGumbel(obsweimeanCRv3_W5E5[IobsCRv3_W5E5], seq(1901, 2019)[IobsCRv3_W5E5])
rl.obsweiCRv3_W5E5 <- analy.rp.rl(outobsweiCRv3_W5E5)

obsCRv3_1 <- readRDS("data/obsclim20CRv3/outlist_day40_1_7000.rds")
obsCRv3_2 <- readRDS("data/obsclim20CRv3/outlist_day40_7001_14000.rds")
obsCRv3_3 <- readRDS("data/obsclim20CRv3/outlist_day40_14001_21000.rds")
obsCRv3_4 <- readRDS("data/obsclim20CRv3/outlist_day40_21001_28000.rds")
obsCRv3_5 <- readRDS("data/obsclim20CRv3/outlist_day40_28001_35000.rds")
obsCRv3_6 <- readRDS("data/obsclim20CRv3/outlist_day40_35001_42000.rds")
obsCRv3_7 <- readRDS("data/obsclim20CRv3/outlist_day40_42001_48503.rds")
obsallCRv3 <- cbind(obsCRv3_1, obsCRv3_2, obsCRv3_3, obsCRv3_4, obsCRv3_5, obsCRv3_6, obsCRv3_7)
str(obsallCRv3)
obsweimeanCRv3 <- apply(obsallCRv3 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, obsweimean, col = "green", lty = 2)
lines(1901:2019, obsweimeanCRv3_W5E5, col = "orange", lty = 2)
lines(1901:2015, obsweimeanCRv3, col = "blue", lty = 2)


IobsCRv3 <- which(seq(1901, 2015) %in% seq(2015, by = -1, length.out = length(obsweimeanCRv3)))
outobsweiCRv3 <- fitGumbel(obsweimeanCRv3[IobsCRv3], seq(1901, 2015)[IobsCRv3])
rl.obsweiCRv3 <- analy.rp.rl(outobsweiCRv3)
str(rl.obsweiCRv3)

obsGSWP3_W5E5_1 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
obsGSWP3_W5E5_2 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
obsGSWP3_W5E5_3 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
obsGSWP3_W5E5_4 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
obsGSWP3_W5E5_5 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
obsGSWP3_W5E5_6 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
obsGSWP3_W5E5_7 <- readRDS("data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
obsallGSWP3_W5E5 <- cbind(obsGSWP3_W5E5_1, obsGSWP3_W5E5_2, obsGSWP3_W5E5_3, obsGSWP3_W5E5_4, obsGSWP3_W5E5_5, obsGSWP3_W5E5_6, obsGSWP3_W5E5_7)
str(obsallGSWP3_W5E5)
obsweimeanGSWP3_W5E5 <- apply(obsallGSWP3_W5E5 * simdat$repha, 1, sum, na.rm = T) / sum(simdat$repha)
plot(1961:2022, dwdweimean, type = "n", xlim = c(1901, 2021))
lines(1961:2022, dwdweimean)
lines(1901:2021, obsweimean, col = "green", lty = 2)
lines(1901:2019, obsweimeanCRv3_W5E5, col = "orange", lty = 2)
lines(1901:2015, obsweimeanCRv3, col = "blue", lty = 2)
lines(1901:2019, obsweimeanGSWP3_W5E5, col = "red", lty = 2)

IobsGSWP3_W5E5 <- which(seq(1901, 2019) %in% seq(2019, by = -1, length.out = length(obsweimeanGSWP3_W5E5)))
outobsweiGSWP3_W5E5 <- fitGumbel(obsweimeanGSWP3_W5E5[IobsGSWP3_W5E5], seq(1901, 2019)[IobsGSWP3_W5E5])
rl.obsweiGSWP3_W5E5 <- analy.rp.rl(outobsweiGSWP3_W5E5)

obsallmean <- apply(cbind(obsweimean, c(obsweimeanCRv3, rep(NA, 6)), c(obsweimeanCRv3_W5E5, rep(NA, 2)), c(obsweimeanGSWP3_W5E5, rep(NA, 2))), 1, mean, na.rm = T)
outobsweiallmean <- fitGumbel(obsallmean[Iobs], seq(1901, 2021)[Iobs])
rl.obsweiallmean <- analy.rp.rl(outobsweiallmean)


allobs <- cbind(rl.obswei, rl.obsweiCRv3, rl.obsweiCRv3_W5E5, rl.obsweiGSWP3_W5E5)
str(allobs)
maxallobs <- apply(allobs[, c(2, 4, 6, 8)], 1, max, na.rm = T)
minallobs <- apply(allobs[, c(2, 4, 6, 8)], 1, min, na.rm = T)
maxallcf <- apply(allcf[, c(2, 4, 6, 8)], 1, max, na.rm = T)
minallcf <- apply(allcf[, c(2, 4, 6, 8)], 1, min, na.rm = T)

maxlevel <- max(dwdweimean)
maxlevelobs <- max(obsallmean)
maxlevelcf <- max(cfallmean)
rp_maxeventobs <- rl.obsweiallmean[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]]
rp_maxeventcf <- rl.cfweiallmean[, 2][order(abs(returnlevel - round(maxlevelcf, digits = 1)))[1]]

cols <- c("#1f77b4", "#ff7f0e")

ycf <- c(returnlevel[maxallcf <= 1000], rev(returnlevel[minallcf <= 1000]))
yoc <- c(returnlevel[maxallobs <= 1000], rev(returnlevel[minallobs <= 1000]))
xcf <- c(maxallcf[maxallcf <= 1000], rev(minallcf[minallcf <= 1000]))
xoc <- c(maxallobs[maxallobs <= 1000], rev(minallobs[minallobs <= 1000]))
round(maxlevelobs - maxlevelcf, digits = 0)
round(rp_maxeventcf - rp_maxeventobs, digits = 0)

delta18 <- expression(paste(Delta, "18 days"))
delta18year <- expression(paste(Delta, "497 years"))

# png("figure2_factual_cf_returnperiods_levels.png", width = 13, height = 9, res = 300, pointsize = 11, units = "cm")
par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
plot(returnlevel, returnlevel,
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
lines(rl.dwdwei[, 2], returnlevel, lwd = 2)
lines(rl.cfweiallmean[, 2], returnlevel, col = cols[2], lwd = 2)
lines(rl.obsweiallmean[, 2], returnlevel, col = cols[1], lwd = 2)
abline(h = maxlevelobs, lwd = 1, lty = 3)
abline(v = rp_maxeventobs, lwd = 1, lty = 3)
abline(h = maxlevelcf, lwd = 1, lty = 3)
abline(v = rp_maxeventcf, lwd = 1, lty = 3)
points(rp_maxeventobs, maxlevelobs, pch = 16)
points(rp_maxeventcf, maxlevelcf, pch = 16)
text(280, 158, "2018", col = "navyblue", pos = 2, cex = 0.8)
text(870, 140, "2018", col = "red3", pos = 2, cex = 0.8)
text(250, 140, delta18, pos = 4, cex = 0.8)
text(460, 143, delta18year, pos = 4, cex = 0.8)
legend("bottomright", c("mean+range factual", "mean+range counterfactual", "observed DWD 1961-2022"),
  bty = "n", lty = c(1, 1, 1),
  col = c(col2alpha(cols[1], 0.5), col2alpha(cols[2], 0.5), "black"), pch = c(15, 15, NA), pt.cex = 2, cex = 0.9
)
# dev.off()


##################################################################################
## new figure with scenarios
# mitllere wgeb time series
# wgebv<-unique(simdat$wgeb)[order(unique(simdat$wgeb))]
# table(simdat$wgeb)
# wgebrepha<-sapply(wgebv,function(x)return(sum(simdat$repha[simdat$wgeb==x])))
# sum(wgebrepha)

wscenday <- readRDS("data/wscenday_fig3_original.rds")

analy.rp.rl <- function(x, y) {
  returnlevel <- seq(0, 365, 0.1)
  rpv <- rep(NA, length(returnlevel))
  v <- make.qcov(x$fevd, vals = list(
    mu1 = c(min(x$data$date), mean(x$data$date), max(x$data$date)),
    sigma1 = c(min(x$data$date), mean(x$data$date), max(x$data$date))
  ))
  locE <- as.numeric(x$fevd$results$par)[1] + y * as.numeric(x$fevd$results$par)[2]
  scaleE <- as.numeric(x$fevd$results$par)[3] + y * as.numeric(x$fevd$results$par)[4]
  cdfdistrE <- try(
    {
      pevd(returnlevel, loc = locE, scale = scaleE, shape = 0)
    },
    silent = T
  )
  if (class(cdfdistrE) == "try-error") cdfdistrE <- rep(NA, length(returnlevel))
  rpv <- 1 / (1 - cdfdistrE)
  return(cbind(cdfdistrE, rpv))
}

yhist <- c(apply(wscenday[1:5, ], 2, max, na.rm = T), rev(apply(wscenday[1:5, ], 2, min, na.rm = T)))
xhist <- c(1901:2022, rev(1901:2022))

# png("droughtday_ts_hist_dwd.png",width=15,height = 8,res=300,pointsize=12,units="cm")
# par(las=1,mar=c(2,4,0.1,0.2),mgp=c(2.7,1,0))
plot(1961:2022, dwdweimean,
  type = "n", xlim = c(1901, 2022), xlab = "",
  ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]"))
)
polygon(xhist, yhist, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha("orangered3", 0.5),
  border = col2alpha("orangered3", 0.5)
)
lines(1961:2022, dwdweimean, lwd = 2)
lines(1901:2022, wscenday[2, ], col = "orangered3")
legend("topleft", c("DWD", "historic"), lty = 1, col = c("black", "orangered3"), bty = "n")
# dev.off()

# historic and future scen
Ihist <- which(seq(1901, 2022) %in% seq(2014, by = -1, length.out = 114))

gumbelh1 <- fitGumbel(wscenday[1, Ihist], seq(1901, 2022)[Ihist])
rprlh1 <- analy.rp.rl(gumbelh1, 2018)
gumbelh2 <- fitGumbel(wscenday[2, Ihist], seq(1901, 2022)[Ihist])
rprlh2 <- analy.rp.rl(gumbelh2, 2018)
gumbelh3 <- fitGumbel(wscenday[3, Ihist], seq(1901, 2022)[Ihist])
rprlh3 <- analy.rp.rl(gumbelh3, 2018)
gumbelh4 <- fitGumbel(wscenday[4, Ihist], seq(1901, 2022)[Ihist])
rprlh4 <- analy.rp.rl(gumbelh4, 2018)
gumbelh5 <- fitGumbel(wscenday[5, Ihist], seq(1901, 2022)[Ihist])
rprlh5 <- analy.rp.rl(gumbelh5, 2018)
allhist <- cbind(rprlh1, rprlh2, rprlh3, rprlh4, rprlh5)
str(allhist)

histallmean <- apply(cbind(wscenday[1, Ihist], wscenday[2, Ihist], wscenday[3, Ihist], wscenday[4, Ihist], wscenday[5, Ihist]), 1, mean, na.rm = T)
outhistallmean <- fitGumbel(histallmean[Ihist], seq(1901, 2022)[Ihist])
rl.histallmean <- analy.rp.rl(outhistallmean, 2018)

str(allhist)

Issp <- which(seq(2015, 2099) %in% seq(2099, by = -1, length.out = 85))
gumbelsc26_1 <- fitGumbel(wscenday[6, Issp], seq(2015, 2099)[Issp])
rprlsc26_1 <- analy.rp.rl(gumbelsc26_1, 2099)
gumbelsc26_2 <- fitGumbel(wscenday[7, Issp], seq(2015, 2099)[Issp])
rprlsc26_2 <- analy.rp.rl(gumbelsc26_2, 2099)
gumbelsc26_3 <- fitGumbel(wscenday[8, Issp], seq(2015, 2099)[Issp])
rprlsc26_3 <- analy.rp.rl(gumbelsc26_3, 2099)
gumbelsc26_4 <- fitGumbel(wscenday[9, Issp], seq(2015, 2099)[Issp])
rprlsc26_4 <- analy.rp.rl(gumbelsc26_4, 2099)
gumbelsc26_5 <- fitGumbel(wscenday[10, Issp], seq(2015, 2099)[Issp])
rprlsc26_5 <- analy.rp.rl(gumbelsc26_5, 2099)
allssp26 <- cbind(rprlsc26_1, rprlsc26_2, rprlsc26_3, rprlsc26_4, rprlsc26_5)
str(allssp26)
ssp26allmean <- apply(cbind(wscenday[6, Issp], wscenday[7, Issp], wscenday[8, Issp], wscenday[9, Issp], wscenday[10, Issp]), 1, mean, na.rm = T)
outssp26allmean <- fitGumbel(ssp26allmean[Issp], seq(2015, 2099)[Issp])
rl.ssp26allmean <- analy.rp.rl(outssp26allmean, 2099)

gumbelsc45_1 <- fitGumbel(wscenday[11, Issp], seq(2015, 2099)[Issp])
rprlsc45_1 <- analy.rp.rl(gumbelsc45_1, 2099)
gumbelsc45_2 <- fitGumbel(wscenday[12, Issp], seq(2015, 2099)[Issp])
rprlsc45_2 <- analy.rp.rl(gumbelsc45_2, 2099)
gumbelsc45_3 <- fitGumbel(wscenday[13, Issp], seq(2015, 2099)[Issp])
rprlsc45_3 <- analy.rp.rl(gumbelsc45_3, 2099)
gumbelsc45_4 <- fitGumbel(wscenday[14, Issp], seq(2015, 2099)[Issp])
rprlsc45_4 <- analy.rp.rl(gumbelsc45_4, 2099)
gumbelsc45_5 <- fitGumbel(wscenday[15, Issp], seq(2015, 2099)[Issp])
rprlsc45_5 <- analy.rp.rl(gumbelsc45_5, 2099)
allssp45 <- cbind(rprlsc45_1, rprlsc45_2, rprlsc45_3, rprlsc45_4, rprlsc45_5)
str(allssp45)
ssp45allmean <- apply(cbind(wscenday[11, Issp], wscenday[12, Issp], wscenday[13, Issp], wscenday[14, Issp], wscenday[15, Issp]), 1, mean, na.rm = T)
outssp45allmean <- fitGumbel(ssp45allmean[Issp], seq(2015, 2099)[Issp])
rl.ssp45allmean <- analy.rp.rl(outssp45allmean, 2099)

gumbelsc70_1 <- fitGumbel(wscenday[16, Issp], seq(2015, 2099)[Issp])
rprlsc70_1 <- analy.rp.rl(gumbelsc70_1, 2099)
gumbelsc70_2 <- fitGumbel(wscenday[17, Issp], seq(2015, 2099)[Issp])
rprlsc70_2 <- analy.rp.rl(gumbelsc70_2, 2099)
gumbelsc70_3 <- fitGumbel(wscenday[18, Issp], seq(2015, 2099)[Issp])
rprlsc70_3 <- analy.rp.rl(gumbelsc70_3, 2099)
gumbelsc70_4 <- fitGumbel(wscenday[19, Issp], seq(2015, 2099)[Issp])
rprlsc70_4 <- analy.rp.rl(gumbelsc70_4, 2099)
gumbelsc70_5 <- fitGumbel(wscenday[20, Issp], seq(2015, 2099)[Issp])
rprlsc70_5 <- analy.rp.rl(gumbelsc70_5, 2099)
allssp70 <- cbind(rprlsc70_1, rprlsc70_2, rprlsc70_3, rprlsc70_4, rprlsc70_5)
str(allssp70)
ssp70allmean <- apply(cbind(wscenday[16, Issp], wscenday[17, Issp], wscenday[18, Issp], wscenday[19, Issp], wscenday[20, Issp]), 1, mean, na.rm = T)
outssp70allmean <- fitGumbel(ssp70allmean[Issp], seq(2015, 2099)[Issp])
rl.ssp70allmean <- analy.rp.rl(outssp70allmean, 2099)

gumbelsc85_1 <- fitGumbel(wscenday[21, Issp], seq(2015, 2099)[Issp])
rprlsc85_1 <- analy.rp.rl(gumbelsc85_1, 2099)
gumbelsc85_2 <- fitGumbel(wscenday[22, Issp], seq(2015, 2099)[Issp])
rprlsc85_2 <- analy.rp.rl(gumbelsc85_2, 2099)
gumbelsc85_3 <- fitGumbel(wscenday[23, Issp], seq(2015, 2099)[Issp])
rprlsc85_3 <- analy.rp.rl(gumbelsc85_3, 2099)
gumbelsc85_4 <- fitGumbel(wscenday[24, Issp], seq(2015, 2099)[Issp])
rprlsc85_4 <- analy.rp.rl(gumbelsc85_4, 2099)
gumbelsc85_5 <- fitGumbel(wscenday[25, Issp], seq(2015, 2099)[Issp])
rprlsc85_5 <- analy.rp.rl(gumbelsc85_5, 2099)
allssp85 <- cbind(rprlsc85_1, rprlsc85_2, rprlsc85_3, rprlsc85_4, rprlsc85_5)
str(allssp85)
ssp85allmean <- apply(cbind(wscenday[21, Issp], wscenday[22, Issp], wscenday[23, Issp], wscenday[24, Issp], wscenday[25, Issp]), 1, mean, na.rm = T)
outssp85allmean <- fitGumbel(ssp85allmean[Issp], seq(2015, 2099)[Issp])
rl.ssp85allmean <- analy.rp.rl(outssp85allmean, 2099)

rpvind <- c(2, 4, 6, 8, 10)

# medhist<-allhist[,rpvind[which(apply(allhist[,rpvind],2,sum,na.rm=T)==median(apply(allhist[,rpvind],2,sum,na.rm=T)))]]
# med26<-allssp26[,rpvind[which(apply(allssp26[,rpvind],2,sum,na.rm=T)==median(apply(allssp26[,rpvind],2,sum,na.rm=T)))]]
# med45<-allssp45[,rpvind[which(apply(allssp45[,rpvind],2,sum,na.rm=T)==median(apply(allssp45[,rpvind],2,sum,na.rm=T)))]]
# med70<-allssp70[,rpvind[which(apply(allssp70[,rpvind],2,sum,na.rm=T)==median(apply(allssp70[,rpvind],2,sum,na.rm=T)))]]
# med85<-allssp85[,rpvind[which(apply(allssp85[,rpvind],2,sum,na.rm=T)==median(apply(allssp85[,rpvind],2,sum,na.rm=T)))]]

maxhist <- apply(allhist[, rpvind], 1, max, na.rm = T)
medhist <- apply(allhist[, rpvind], 1, median, na.rm = T)
minhist <- apply(allhist[, rpvind], 1, min, na.rm = T)
xhist <- c(maxhist[maxhist <= 1000], rev(minhist[minhist <= 1000]))
maxfut <- apply(cbind(allssp26[, rpvind], allssp45[, rpvind], allssp70[, rpvind], allssp85[, rpvind]), 1, max, na.rm = T)
med26 <- apply(allssp26[, rpvind], 1, median, na.rm = T)
med45 <- apply(allssp45[, rpvind], 1, median, na.rm = T)
med70 <- apply(allssp70[, rpvind], 1, median, na.rm = T)
med85 <- apply(allssp85[, rpvind], 1, median, na.rm = T)
minfut <- apply(cbind(allssp26[, rpvind], allssp45[, rpvind], allssp70[, rpvind], allssp85[, rpvind]), 1, min, na.rm = T)
xfut <- c(maxfut[maxfut <= 1000], rev(minfut[minfut <= 1000]))
xcf <- c(maxallcf, rev(minallcf))

yhist <- c(returnlevel[maxhist <= 1000], rev(returnlevel[minhist <= 1000]))
yfut <- c(returnlevel[maxfut <= 1000], rev(returnlevel[minfut <= 1000]))

str(medhist)
colgrey <- "#808080"
library(RColorBrewer)
colfut <- brewer.pal(4, "Dark2")
polcol <- "#99ffcc"

png("figure3_rp_returnlevel_future_1000new.png", width = 14, height = 10, res = 300, pointsize = 12, units = "cm")
par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))
plot(returnlevel, returnlevel, type = "n", xlim = c(0, 1000), ylim = c(0, 370), xlab = "return period [year]", ylab = expression(paste(italic(D[paw40]), " [", days %*% year^-1, "]")))
polygon(xfut, yfut, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha(polcol, 0.5),
  border = col2alpha(polcol, 0.5)
)
polygon(xhist, yhist, # Linienzug des Polygons
  density = -1, # Ein negativer Wert zum Fuellen von Farbe
  col = col2alpha(cols[1], 0.5),
  border = col2alpha(cols[1], 0.5)
)
lines(rl.obsweiallmean[, 2], returnlevel, col = "black", lwd = 2)
lines(medhist, returnlevel, col = cols[1], lwd = 2)
lines(med26, returnlevel, col = colfut[1], lwd = 2)
lines(med45, returnlevel, col = colfut[2], lwd = 2)
lines(med70, returnlevel, col = colfut[3], lwd = 2)
lines(med85, returnlevel, col = colfut[4], lwd = 2)
abline(h = 365, lty = 3)
text(600, 375, "maximum = 365 days", pos = 4, cex = 0.8)
abline(h = maxlevelobs, lwd = 1, lty = 3)
abline(v = rp_maxeventobs, lwd = 1, lty = 3)
points(rp_maxeventobs, maxlevelobs, pch = 16)
text(360, 140, "2018", pos = 2, cex = 0.8)
legend("bottomright", c("mean factual"), bty = "n", col = "black", lty = 1, cex = 0.8, lwd = 2)
legend("topleft", c("range SSPs 126-585", "median SSP126", "median SSP245", "median SSP370", "median SSP585", "median+range historic"),
  bty = "n", lty = c(NA, 1, 1, 1, 1, 1), lwd = 2,
  col = c(col2alpha(polcol, 0.5), colfut, col2alpha(cols[1], 0.5)), pch = c(15, NA, NA, NA, NA, 15), pt.cex = 2, cex = 0.8
)

dev.off()
###########################
# tabelle 3
rp_maxeventobs
maxlevelobs


# historic
str(allhist)
hist_gfdl <- c(
  allhist[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allhist[, 2] - rp_maxeventobs))[1]]
)
hist_ipsl <- c(
  allhist[, 4][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allhist[, 4] - rp_maxeventobs))[1]]
)
hist_mpi <- c(
  allhist[, 6][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allhist[, 6] - rp_maxeventobs))[1]]
)
hist_mri <- c(
  allhist[, 8][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allhist[, 8] - rp_maxeventobs))[1]]
)
hist_uke <- c(
  allhist[, 10][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allhist[, 10] - rp_maxeventobs))[1]]
)
histtab <- cbind(hist_gfdl, hist_ipsl, hist_mpi, hist_mri, hist_uke)


# SSP126
ssp26_gfdl <- c(
  allssp26[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp26[, 2] - rp_maxeventobs))[1]]
)
ssp26_ipsl <- c(
  allssp26[, 4][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp26[, 4] - rp_maxeventobs))[1]]
)
ssp26_mpi <- c(
  allssp26[, 6][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp26[, 6] - rp_maxeventobs))[1]]
)
ssp26_mri <- c(
  allssp26[, 8][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp26[, 8] - rp_maxeventobs))[1]]
)
ssp26_uke <- c(
  allssp26[, 10][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp26[, 10] - rp_maxeventobs))[1]]
)
ssp26tab <- cbind(ssp26_gfdl, ssp26_ipsl, ssp26_mpi, ssp26_mri, ssp26_uke)

# SSP245
ssp45_gfdl <- c(
  allssp45[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp45[, 2] - rp_maxeventobs))[1]]
)
ssp45_ipsl <- c(
  allssp45[, 4][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp45[, 4] - rp_maxeventobs))[1]]
)
ssp45_mpi <- c(
  allssp45[, 6][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp45[, 6] - rp_maxeventobs))[1]]
)
ssp45_mri <- c(
  allssp45[, 8][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp45[, 8] - rp_maxeventobs))[1]]
)
ssp45_uke <- c(
  allssp45[, 10][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp45[, 10] - rp_maxeventobs))[1]]
)
ssp45tab <- cbind(ssp45_gfdl, ssp45_ipsl, ssp45_mpi, ssp45_mri, ssp45_uke)

# SSP370
ssp70_gfdl <- c(
  allssp70[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp70[, 2] - rp_maxeventobs))[1]]
)
ssp70_ipsl <- c(
  allssp70[, 4][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp70[, 4] - rp_maxeventobs))[1]]
)
ssp70_mpi <- c(
  allssp70[, 6][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp70[, 6] - rp_maxeventobs))[1]]
)
ssp70_mri <- c(
  allssp70[, 8][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp70[, 8] - rp_maxeventobs))[1]]
)
ssp70_uke <- c(
  allssp70[, 10][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp70[, 10] - rp_maxeventobs))[1]]
)
ssp70tab <- cbind(ssp70_gfdl, ssp70_ipsl, ssp70_mpi, ssp70_mri, ssp70_uke)

# SSP585
ssp85_gfdl <- c(
  allssp85[, 2][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp85[, 2] - rp_maxeventobs))[1]]
)
ssp85_ipsl <- c(
  allssp85[, 4][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp85[, 4] - rp_maxeventobs))[1]]
)
ssp85_mpi <- c(
  allssp85[, 6][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp85[, 6] - rp_maxeventobs))[1]]
)
ssp85_mri <- c(
  allssp85[, 8][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp85[, 8] - rp_maxeventobs))[1]]
)
ssp85_uke <- c(
  allssp85[, 10][order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]],
  returnlevel[order(abs(allssp85[, 10] - rp_maxeventobs))[1]]
)
ssp85tab <- cbind(ssp85_gfdl, ssp85_ipsl, ssp85_mpi, ssp85_mri, ssp85_uke)

allouttab4 <- round(rbind(histtab, ssp26tab, ssp45tab, ssp70tab, ssp85tab), digits = 0)

write.table(as.data.frame(allouttab4), "table4_numbers.txt", row.names = F, sep = ";")

# x-achse is return period of 2018 event
# y-achse is returnl level of 2018 event
colmod <- brewer.pal(5, "Dark2")

plot(ssp85tab[1, ], ssp85tab[2, ], type = "n", ylim = c(100, 350), xlim = c(0, 3000))
points(histtab[1, ], histtab[2, ], pch = 1, col = colmod)
points(ssp26tab[1, ], ssp26tab[2, ], pch = 2, col = colmod)
points(ssp45tab[1, ], ssp45tab[2, ], pch = 3, col = colmod)
points(ssp70tab[1, ], ssp70tab[2, ], pch = 4, col = colmod)
points(ssp85tab[1, ], ssp85tab[2, ], pch = 5, col = colmod)

climDWD <- readRDS("dwd6122_star_newvariables_difens.rds")
str(climDWD)

namcli <- names(climDWD)
idcli <- as.integer(as.numeric(sapply(namcli, function(x) {
  return(unlist(strsplit(x, "b"))[1])
})))
str(idcli)
idcli.scen <- seq(1, 340) + 10000

cfobsclim <- readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/allclimate_countf_obsclim_list.rds")
str(cfobsclim)
histclim <- readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/allclimate_histmod_list.rds")
str(histclim)
sspclim <- readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/allclimate_ssps_list.rds")
str(sspclim)


# plot probablity of 2018 level over mean annual temperature
# counterfactual
rl.dwdwei
ind2018 <- order(abs(returnlevel - round(maxlevelobs, digits = 1)))[1]
probs18 <- c(
  1 - rl.dwdwei[ind2018, 1],
  1 - rl.cfwei[ind2018, 1], # era
  1 - rl.cfweiCRv3_W5E5[ind2018, 1],
  1 - rl.cfweiCRv3[ind2018, 1],
  1 - rl.cfweiGSWP3_W5E5[ind2018, 1],
  1 - rl.obswei[ind2018, 1], # era
  1 - rl.obsweiCRv3_W5E5[ind2018, 1],
  1 - rl.obsweiCRv3[ind2018, 1],
  1 - rl.obsweiGSWP3_W5E5[ind2018, 1],
  1 - allhist[ind2018, c(1, 3, 5, 7, 9)],
  1 - allssp26[ind2018, c(1, 3, 5, 7, 9)],
  1 - allssp45[ind2018, c(1, 3, 5, 7, 9)],
  1 - allssp70[ind2018, c(1, 3, 5, 7, 9)],
  1 - allssp85[ind2018, c(1, 3, 5, 7, 9)]
)
hist(probs18)
matall <- c(
  mean(histclim$MAT$obsDWD, na.rm = T), mean(cfobsclim$MAT$cf20crv3_era5, na.rm = T),
  mean(cfobsclim$MAT$cf20CRT_w5e5, na.rm = T), mean(cfobsclim$MAT$cf20CRTv3, na.rm = T),
  mean(cfobsclim$MAT$cfgswp3_w5e5, na.rm = T), mean(cfobsclim$MAT$oc20crv3_era5, na.rm = T),
  mean(cfobsclim$MAT$oc20CRT_w5e5, na.rm = T), mean(cfobsclim$MAT$oc20CRTv3, na.rm = T),
  mean(cfobsclim$MAT$ocgswp3_w5e5, na.rm = T), mean(histclim$MAT$gfdl, na.rm = T),
  mean(histclim$MAT$gfdl, na.rm = T), mean(histclim$MAT$mpi, na.rm = T),
  mean(histclim$MAT$mri, na.rm = T), mean(histclim$MAT$ukesm, na.rm = T),
  mean(sspclim$MAT$SSP126$gfdl, na.rm = T), mean(sspclim$MAT$SSP126$ipsl, na.rm = T),
  mean(sspclim$MAT$SSP126$mpi, na.rm = T), mean(sspclim$MAT$SSP126$mri, na.rm = T),
  mean(sspclim$MAT$SSP126$ukesm, na.rm = T), mean(sspclim$MAT$SSP245$gfdl, na.rm = T),
  mean(sspclim$MAT$SSP245$ipsl, na.rm = T), mean(sspclim$MAT$SSP245$mpi, na.rm = T),
  mean(sspclim$MAT$SSP245$mri, na.rm = T), mean(sspclim$MAT$SSP245$ukesm, na.rm = T),
  mean(sspclim$MAT$SSP370$gfdl, na.rm = T), mean(sspclim$MAT$SSP370$ipsl, na.rm = T),
  mean(sspclim$MAT$SSP370$mpi, na.rm = T), mean(sspclim$MAT$SSP370$mri, na.rm = T),
  mean(sspclim$MAT$SSP370$ukesm, na.rm = T), mean(sspclim$MAT$SSP585$gfdl, na.rm = T),
  mean(sspclim$MAT$SSP585$ipsl, na.rm = T), mean(sspclim$MAT$SSP585$mpi, na.rm = T),
  mean(sspclim$MAT$SSP585$mri, na.rm = T), mean(sspclim$MAT$SSP585$ukesm, na.rm = T)
)
hist(matall)

plot(matall, probs18, ylim = c(-0.05, 0.2), xlim = c(5, 15))
start_values <- c(a = 0.01, b = 0.7)
y <- probs18
x <- matall
fit <- nls(y ~ a * exp(b * x),
  start = start_values,
  algorithm = "port",
  control = nls.control(maxiter = 1000)
)
summary(fit)
newX <- seq(5, 15, 0.1)
newp <- predict(fit, newdata = data.frame(x = newX))
lines(newX, newp, lwd = 1.5)
# Nonlinear confidence intervals can be obtained by simulation with package propagate
# https://stackoverflow.com/questions/61341287/how-to-calculate-confidence-intervals-for-nonlinear-least-squares-in-r
library(propagate)

y.conf <- predictNLS(fit, newdata = data.frame(x = newX), interval = "confidence", alpha = 0.1, nsim = 10000)$summary
y.pred <- predictNLS(fit, newdata = data.frame(x = newX), interval = "prediction", alpha = 0.1, nsim = 10000)$summary

# matlines(newX, y.conf[,c("Sim.2.5%", "Sim.97.5%")], col="red", lty="dashed")
# matlines(newX, y.pred[,c("Sim.2.5%", "Sim.97.5%")], col="blue", lty="solid")
# y ~ a * exp(b * x)
col2 <- brewer.pal(6, "Dark2")
cols <- c(col2[1], rep("#ff7f0e", 4), rep("#1f77b4", 4), rep(col2[-1], each = 5))
length(cols)
colleg <- unique(cols)

png("c:/Users/gutsch/Documents/drought_study/newsim/figure2_ready/suppl_cor_MAT_probs18.png", width = 14, height = 10, res = 300, pointsize = 10, units = "cm")
par(las = 1, mar = c(4, 4, 0.1, 0.2), mgp = c(2.7, 1, 0))

plot(matall, probs18, ylim = c(0, 0.2), xlim = c(5, 15), type = "n", ylab = "P(2018)", xlab = "MAT [�C]")
lines(newX, newp, lwd = 1.5)
lines(newX, newp + y.conf$Prop.sd.2, col = "blue", lty = 2)
lines(newX, newp - y.conf$Prop.sd.2, col = "blue", lty = 2)
sumFIT <- summary(fit)
sumFIT$coefficients
points(matall, probs18, pch = c(15, rep(16, 8), rep(15, 25)), col = cols)
text(8, 0.16, "P(2018) = a * exp(b * MAT)", pos = 4)
text(8, 0.14, paste("a= ", sumFIT$coefficients[1, 1]), pos = 4)
text(8, 0.13, paste("b= ", sumFIT$coefficients[2, 1]), pos = 4)
legend("topleft", c("DWD", "counterfactual", "factual", "historic", "SSP126", "SSP245", "SSP370", "SSP585"), col = colleg, pch = c(15, 16, 16, rep(15, 5)), bty = "n")
legend("top", c("exponential regression line", "2 x standard deviation"), col = c("black", "blue"), lty = c(1, 2), bty = "n")

dev.off()
