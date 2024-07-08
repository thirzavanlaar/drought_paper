rm(list = ls())

library(RobustLinearReg)
library(Kendall)
library(RColorBrewer)
library(caTools)
library(extRemes)
library(sjPlot)
library(mgcv)
library(ggplot2)
library(relaimpo)
# ?relaimpo::calc.relimp

# modki2<-lm(mdday~mage+sbasa+log(MAT)+log(MAP)+log(aPET)+aSPEIme+aSPEImi+log(nfk),data=lmkidat)
# lm(mdday~mage+sbasa+log(MAT)+log(MAP)+log(nfk),data=lmfidat)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col) / 255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

## read data
setwd("/p/projects/imaestro/drought/reruns_thirza/")
simdat <- read.table("figures/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]
str(simdat)

weham <- readRDS("../uebergabe/figure5_ready/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
str(weham)
# hier auf 6122 wechseln
climDWD <- readRDS("../uebergabe/figure5_ready/dwd6122_star_newvariables_difens.rds")
str(climDWD)

quv <- c("1_7000", "7001_14000", "14001_21000", "21001_28000", "28001_35000", "35001_42000", "42001_48503")
indexlist <- list(seq(1, 7000), seq(7001, 14000), seq(14001, 21000), seq(21001, 28000), seq(28001, 35000), seq(35001, 42000), seq(42001, 48503))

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


namcli <- names(climDWD)
idcli <- as.integer(as.numeric(sapply(namcli, function(x) {
  return(unlist(strsplit(x, "b"))[1])
})))
str(idcli)
idcli.scen <- seq(1, 340) + 10000

wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))]

wgeblist <- list()
# which(wgebv==27)

for (i in seq(along = wgebv)) {
  indplot <- which(simdat$wgeb == wgebv[i])
  traetmp <- simdat$id[simdat$wgeb == wgebv[i]]
  indcli <- which(idcli %in% simdat$WSTAT[simdat$wgeb == wgebv[i]])
  tmp.weham <- subset(weham, id %in% traetmp & !is.na(Ba3))
  indNB <- which(tmp.weham$Ba3 < 100)
  indLB <- which(tmp.weham$Ba3 >= 100)
  gfNB <- tapply((tmp.weham$Bhd3[indNB]**2 * pi / 4) * tmp.weham$N_ha3[indNB] / 1000000, tmp.weham$id[indNB], sum)
  gfLB <- tapply((tmp.weham$Bhd3[indLB]**2 * pi / 4) * tmp.weham$N_ha3[indLB] / 1000000, tmp.weham$id[indLB], sum)
  alterNB <- tapply(tmp.weham$Al_ba3[indNB], tmp.weham$id[indNB], mean, na.rm = T)
  alterLB <- tapply(tmp.weham$Al_ba3[indLB], tmp.weham$id[indLB], mean, na.rm = T)
  gfAL <- tapply((tmp.weham$Bhd3**2 * pi / 4) * tmp.weham$N_ha3 / 1000000, tmp.weham$id, sum)
  gfantNB <- mapply(function(x, y) {
    return(x / gfAL[names(gfAL) == y])
  }, x = as.numeric(gfNB), y = names(gfNB))
  gfantLB <- mapply(function(x, y) {
    return(x / gfAL[names(gfAL) == y])
  }, x = as.numeric(gfLB), y = names(gfLB))
  lbhid <- names(gfantLB[gfantLB > 0.5])
  ndhid <- names(gfantNB[gfantNB >= 0.5])
  indLplot <- which(simdat$id %in% lbhid)
  indNplot <- which(simdat$id %in% ndhid)
  if (length(indLplot) > 2 & length(indNplot) > 2) {
    indbwi3N <- which(ndhid %in% simdat$id)
    indbwi3L <- which(lbhid %in% simdat$id)

    xdf <- data.frame(
      bart = as.factor(c(rep("N", length(indbwi3N) * 62), rep("L", length(indbwi3L) * 62))),
      alter = c(rep(alterNB[indbwi3N], each = 62), rep(alterLB[indbwi3L], each = 62)), gf = c(rep(gfNB[indbwi3N], each = 62), rep(gfLB[indbwi3L], each = 62)),
      year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
      trae = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62))
    )


    # str(xdf)
    # str(climDWD)

    indcliN <- sapply(simdat$WSTAT[indNplot], function(x) {
      return(which(idcli == x))
    })
    indcliL <- sapply(simdat$WSTAT[indLplot], function(x) {
      return(which(idcli == x))
    })

    climxdf <- data.frame(
      year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
      cliid = c(rep(simdat$WSTAT[indNplot], each = 62), rep(simdat$WSTAT[indLplot], each = 62)),
      traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
      MAT = c(as.vector(sapply(climDWD[indcliN], function(x) {
        return(x$MAT)
      })), as.vector(sapply(climDWD[indcliL], function(x) {
        return(x$MAT)
      }))),
      MAP = c(as.vector(sapply(climDWD[indcliN], function(x) {
        return(x$MAP)
      })), as.vector(sapply(climDWD[indcliL], function(x) {
        return(x$MAP)
      }))),
      vegKWB = c(as.vector(sapply(climDWD[indcliN], function(x) {
        return(x$vegKWB)
      })), as.vector(sapply(climDWD[indcliL], function(x) {
        return(x$vegKWB)
      }))),
      gdd5 = c(as.vector(sapply(climDWD[indcliN], function(x) {
        return(x$gdd5)
      })), as.vector(sapply(climDWD[indcliL], function(x) {
        return(x$gdd5)
      })))
    )
    # str(climxdf)

    inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))
    # str(inxdf)
    drallN <- dwdall[, indNplot]
    drallL <- dwdall[, indLplot]

    inydf <- data.frame(
      year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
      traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
      nfk = c(rep(simdat$rootNFK[indNplot], each = 62), rep(simdat$rootNFK[indLplot], each = 62)),
      drall = c(as.vector(drallN), as.vector(drallL))
    )

    # str(inydf)
    inalldf <- merge(inxdf, inydf, by.x = c("trae", "year"), by.y = c("traid", "year"))
    # str(inalldf)
    ina <- apply(inalldf, 1, function(x) {
      return(all(!is.na(x)))
    })
    # any(ina==F)
    inalldf <- inalldf[ina, ]
    inalldf0 <- inalldf[inalldf$drall > 0, ]
    inmodN <- inalldf0[inalldf0$bart == "N", ]
    # str(inmodN)
    inmodL <- inalldf0[inalldf0$bart == "L", ]
    # str(inmodL)

    modN <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodN)
    modL <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodL)
    # summary(modN)
    # summary(modL)
    # plot(inmodN$drall,predict(modN),type="n")
    # points(inmodN$drall,predict(modN),pch=15,col="green")
    # points(inmodL$drall,predict(modL),pch=15,col="red")
    standvL <- unique(paste(inmodL$nfk, inmodL$alter, inmodL$gf, sep = "X"))
    standvN <- unique(paste(inmodN$nfk, inmodN$alter, inmodN$gf, sep = "X"))

    predcollect <- numeric()
    modcollect <- numeric()
    predyear <- integer()
    modyear <- integer()
    for (xx in seq(along = standvL)) {
      #  xx<-1
      nfktmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[1])
      altertmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[2])
      gftmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[3])
      modeldat <- inmodL[abs(1 - inmodL$nfk / nfktmp) < 0.001 & abs(1 - inmodL$alter / altertmp) < 0.001 & abs(1 - inmodL$gf / gftmp) < 0.001, ]
      newdata <- data.frame(
        MAT = apply(sapply(climDWD[indcliL], function(x) {
          return(x$MAT)
        }), 1, mean),
        MAP = apply(sapply(climDWD[indcliL], function(x) {
          return(x$MAP)
        }), 1, mean),
        vegKWB = apply(sapply(climDWD[indcliL], function(x) {
          return(x$vegKWB)
        }), 1, mean),
        gdd5 = apply(sapply(climDWD[indcliL], function(x) {
          return(x$gdd5)
        }), 1, mean),
        nfk = rep(nfktmp, 62), alter = rep(altertmp, 62), gf = rep(gftmp, 62)
      )
      lh.predict <- predict.lm(modL, newdata = newdata, interval = "conf")
      predcollect <- c(predcollect, lh.predict[, 1])
      modcollect <- c(modcollect, modeldat$drall)
      predyear <- c(predyear, 1961:2022)
      modyear <- c(modyear, modeldat$year)
    }
    predmean <- tapply(predcollect, predyear, mean, na.rm = T)
    modmean <- rep(NA, length(1961:2022))
    modmeanp <- tapply(modcollect, modyear, mean, na.rm = T)
    modmean[which(seq(1961, 2022) %in% as.integer(names(modmeanp)))] <- modmeanp
    fitmod <- summary(lm(predmean ~ modmean))
    png(paste0("/home/mahnken/git/drought_paper/figures_conversion/lindwd6122_", wgebv[i], ".png"),
      width = 14, height = 14, units = "cm", res = 300, pointsize = 10
    )
    par(mfrow = c(2, 1), mar = c(3, 5, 5, 0.5))
    plot(as.integer(names(predmean)), predmean,
      type = "n", ylim = c(-50, 300), xlab = "", ylab = expression(paste("", italic(D[paw40]), " [days]")),
      main = "broad-leaf"
    )
    lines(1961:2022, predmean, lty = 2)
    lines(1961:2022, modmean, col = "red")
    text(1961, 250, paste0("R<U+FFFD>= ", round(fitmod$adj.r.squared, digits = 2)), pos = 4)
    legend("topright", c("prediction linear model", "simulation 4C"), lty = c(2, 1), col = c("black", "red"), bty = "n", cex = 0.8)

    predcollect <- numeric()
    modcollect <- numeric()
    predyear <- integer()
    modyear <- integer()
    for (xx in seq(along = standvN)) {
      #  xx<-1
      nfktmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[1])
      altertmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[2])
      gftmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[3])
      modeldat <- inmodN[abs(1 - inmodN$nfk / nfktmp) < 0.001 & abs(1 - inmodN$alter / altertmp) < 0.001 & abs(1 - inmodN$gf / gftmp) < 0.001, ]
      newdata <- data.frame(
        MAT = apply(sapply(climDWD[indcliN], function(x) {
          return(x$MAT)
        }), 1, mean),
        MAP = apply(sapply(climDWD[indcliN], function(x) {
          return(x$MAP)
        }), 1, mean),
        vegKWB = apply(sapply(climDWD[indcliN], function(x) {
          return(x$vegKWB)
        }), 1, mean),
        gdd5 = apply(sapply(climDWD[indcliN], function(x) {
          return(x$gdd5)
        }), 1, mean),
        nfk = rep(nfktmp, 62), alter = rep(altertmp, 62), gf = rep(gftmp, 62)
      )
      nh.predict <- predict.lm(modN, newdata = newdata, interval = "conf")
      predcollect <- c(predcollect, nh.predict[, 1])
      modcollect <- c(modcollect, modeldat$drall)
      predyear <- c(predyear, 1961:2022)
      modyear <- c(modyear, modeldat$year)
    }
    predmean <- tapply(predcollect, predyear, mean, na.rm = T)
    modmean <- rep(NA, length(1961:2022))
    modmeanp <- tapply(modcollect, modyear, mean, na.rm = T)
    modmean[which(seq(1961, 2022) %in% as.integer(names(modmeanp)))] <- modmeanp
    fitmod <- summary(lm(predmean[!is.na(modmean)] ~ modmean[!is.na(modmean)]))
    plot(as.integer(names(predmean)), predmean,
      type = "n", ylim = c(-50, 300), xlab = "", ylab = expression(paste("", italic(D[paw40]), " [days]")),
      main = "needle-leaf"
    )
    lines(1961:2022, predmean, lty = 2)
    lines(1961:2022, modmean, col = "red")
    text(1961, 250, paste0("R<U+FFFD>= ", round(fitmod$adj.r.squared, digits = 2)), pos = 4)
    # legend("topright",c("prediction linear model","simulation 4C"),lty=c(2,1),col=c("black","red"))
    dev.off()
  } else {
    modN <- NA
    modL <- NA
    wgeblist[[i]] <- list(wgeb = wgebv[i], modN = NA, modL = NA)
    next
  }
  wgeblist[[i]] <- list(
    wgeb = wgebv[i], modN = modN, sum.modN = summary(modN), modL = modL, sum.modL = summary(modL), gfNB = gfNB, gfLB = gfLB, gfAL = gfAL,
    gfantNB = gfantNB, gfantLB = gfantLB, daframe = inalldf0, newdata = newdata, nh.predict = nh.predict, lh.predict = lh.predict
  )
  print(i)
}

saveRDS(wgeblist, "/home/mahnken/git/drought_paper/figures_conversion/wgeblist_modout_newlinmodel_dwd6122.rds")
