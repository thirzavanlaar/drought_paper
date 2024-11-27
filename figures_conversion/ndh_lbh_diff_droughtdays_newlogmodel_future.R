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


#setwd("/p/projects/imaestro/drought/reruns_thirza/")
simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]
str(simdat)

model <- c("GFDL-ESM4", "IPSL-CM6A-LR", "MPI-ESM1-2-HR", "MRI-ESM2-0", "UKESM1-0-LL")
scen <- c("ssp126", "ssp245", "ssp370", "ssp585")
#path <- c("/p/projects/imaestro/drought/uebergabe/figure5_ready/klivar_scen/")
tdat <- array(NA, dim = c(20, 85, 340))
pdat <- array(NA, dim = c(20, 85, 340))
vegKWBdat <- array(NA, dim = c(20, 85, 340))
gdd5dat <- array(NA, dim = c(20, 85, 340))
n <- 0
# i<-1
# j<-1
# x<-tmp[[1]]
# x
# length(tmp)

# for (i in seq(along = scen)) {
#   for (j in seq(along = model)) {
#     n <- n + 1
#     tmp <- readRDS(paste0(path, scen[i], "_", model[j], "_newvariables_difens.rds"))
#     # tmp2<-sapply(tmp,function(x)return(x[,1]))
#     tdat[n, , ] <- sapply(tmp, function(x) {
#       return(x$MAT)
#     })
#     pdat[n, , ] <- sapply(tmp, function(x) {
#       return(x$MAP)
#     })
#     vegKWBdat[n, , ] <- sapply(tmp, function(x) {
#       return(x$vegKWB)
#     })
#     gdd5dat[n, , ] <- sapply(tmp, function(x) {
#       return(x$gdd5)
#     })
#   }
# }
# str(tdat)

# scen<-c("hist")
# path<-c("c:/Users/gutsch/Documents/drought_study/newsim/climatedata/")
# tdathist<-array(NA,dim=c(5,114,340))
# n<-0
# for (i in seq(along=scen)){
#   for (j in seq(along=model)){
#     n<-n+1
#     tmp<-readRDS(paste0(path,scen[i],"_",model[j],"_ts.rds"))
#     #tmp2<-sapply(tmp,function(x)return(x[,1]))
#     tdathist[n,,]<-sapply(tmp,function(x)return(x[,1]))
#   }
# }
# str(tdathist)


#stchar <- read.table("/p/projects/imaestro/difens/data/standchar_droughtstudy_reinb4C.csv", header = T, sep = ";")
#str(stchar)


# alldat <- read.table("c:/Users/gutsch/d_lt429/weham/work/manage/alldat_bwi3sim_waumbau.txt", header = T, sep = "\t")
# str(alldat)
weham <- readRDS("data/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
str(weham)
# hier auf 6122 wechseln
# climDWD<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/dwd6122_star_newvariables_difens.rds")
# str(climDWD)

quv <- c("1_7000", "7001_14000", "14001_21000", "21001_28000", "28001_35000", "35001_42000", "42001_48503")
indexlist <- list(seq(1, 7000), seq(7001, 14000), seq(14001, 21000), seq(21001, 28000), seq(28001, 35000), seq(35001, 42000), seq(42001, 48503))

# loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
# dwd1<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_1_7000.rds")
# dwd2<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_7001_14000.rds")
# dwd3<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_14001_21000.rds")
# dwd4<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_21001_28000.rds")
# dwd5<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_28001_35000.rds")
# dwd6<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_35001_42000.rds")
# dwd7<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/bwi3run/outlist_dwd6122_day40_42001_48503.rds")
# str(dwd1)
# dwdall<-cbind(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
# str(dwdall)

mv <- c("gfdl", "ipsl", "mpi", "mri", "uke")
scens <- c(paste0("hist_", mv), paste0("ssp126_", mv), paste0("ssp245_", mv), paste0("ssp370_", mv), paste0("ssp585_", mv))
nrowv <- c(rep(114, 5), rep(85, 20))

wgebscen <- list()
# scenmod<-1
# i<-1

for (scenmod in seq(along = scens)) {
  tmp <- matrix(NA, nrow = nrowv[scenmod], ncol = length(simdat$id2))
  # i<-1
  for (i in seq(along = quv)) {
    tmp[, indexlist[[i]]] <- readRDS(paste0("data/", scens[scenmod], "/outlist_day40_", quv[i], ".rds"))
  }
  wgebscen[[scenmod]] <- tmp
  print(scens[scenmod])
}
str(wgebscen[[6]])
length(wgebscen)

# namcli<-names(climDWD)
# idcli<-as.integer(as.numeric(sapply(namcli,function(x)return(unlist(strsplit(x,"b"))[1]))))
# str(idcli)
idcli.scen <- seq(1, 340) + 10000

wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))]
i <- 1
# table(weham$Ba3)
# x<-gfNB[1]
length(wgebscen)


# future models
scens <- c(paste0("ssp126_", model), paste0("ssp245_", model), paste0("ssp370_", model), paste0("ssp585_", model))

wgeblist.fut <- list()
s <- 1
i <- 1

#for (s in seq(along = scens)) {
  s <- scen[1]
  wgebtmp <- list()
  #for (i in seq(along = wgebv)) {
    i <- 4
    indplot <- which(simdat$wgeb == wgebv[i])
    traetmp <- simdat$id[simdat$wgeb == wgebv[i]]
    indcli <- which(idcli.scen %in% simdat$cli_isimip3b[simdat$wgeb == wgebv[i]])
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
        bart = as.factor(c(rep("N", length(indbwi3N) * 85), rep("L", length(indbwi3L) * 85))),
        alter = c(rep(alterNB[indbwi3N], each = 85), rep(alterLB[indbwi3L], each = 85)), gf = c(rep(gfNB[indbwi3N], each = 85), rep(gfLB[indbwi3L], each = 85)),
        year = rep(seq(2015, 2099), length(indbwi3N) + length(indbwi3L)),
        trae = c(rep(ndhid[indbwi3N], each = 85), rep(lbhid[indbwi3L], each = 85))
      )


      # str(xdf)
      # str(climDWD)
      indcliN <- sapply(simdat$cli_isimip3b[indNplot], function(x) {
        return(which(idcli.scen == x))
      })
      indcliL <- sapply(simdat$cli_isimip3b[indLplot], function(x) {
        return(which(idcli.scen == x))
      })

      climxdf <- data.frame(
        year = rep(seq(2015, 2099), length(indbwi3N) + length(indbwi3L)),
        cliid = c(rep(simdat$cli_isimip3b[indNplot], each = 85), rep(simdat$cli_isimip3b[indLplot], each = 85)),
        traid = c(rep(simdat$id[indNplot], each = 85), rep(simdat$id[indLplot], each = 85)),
        MAT = c(as.vector(tdat[s, , indcliN]), as.vector(tdat[s, , indcliL])),
        MAP = c(as.vector(pdat[s, , indcliN]), as.vector(pdat[s, , indcliL])),
        vegKWB = c(as.vector(vegKWBdat[s, , indcliN]), as.vector(vegKWBdat[s, , indcliL])),
        gdd5 = c(as.vector(gdd5dat[s, , indcliN]), as.vector(gdd5dat[s, , indcliL]))
      )
      # str(climxdf)

      inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))
      # str(inxdf)
      drallN <- wgebscen[[s + 5]][, indNplot]
      drallL <- wgebscen[[s + 5]][, indLplot]

      inydf <- data.frame(
        year = rep(seq(2015, 2099), length(indbwi3N) + length(indbwi3L)),
        traid = c(rep(simdat$id[indNplot], each = 85), rep(simdat$id[indLplot], each = 85)),
        nfk = c(rep(simdat$rootNFK[indNplot], each = 85), rep(simdat$rootNFK[indLplot], each = 85)),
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
      newdata <- data.frame(
        MAT = apply(tdat[s, , indcliN], 1, mean),
        MAP = apply(pdat[s, , indcliN], 1, mean),
        vegKWB = apply(vegKWBdat[s, , indcliN], 1, mean),
        gdd5 = apply(gdd5dat[s, , indcliN], 1, mean),
        nfk = rep(100, 85), alter = rep(50, 85), gf = rep(30, 85)
      )
      nh.predict <- predict.lm(modN, newdata = newdata, interval = "conf")
      lh.predict <- predict.lm(modL, newdata = newdata, interval = "conf")
      # plot(lh.predict[,1],nh.predict[,1])
      # abline(a=0,b=1)
      # lines(lh.predict[,3][order(lh.predict[,3])],nh.predict[,2][order(nh.predict[,2])])
      # lines(lh.predict[,2][order(lh.predict[,2])],nh.predict[,3][order(nh.predict[,3])])

      # abline(a=0,b=1)
      # plot(inalldf0$drall,predict(mod))
    } else {
      modN <- NA
      modL <- NA
      wgebtmp[[i]] <- list(wgeb = wgebv[i], modN = NA, modL = NA)
      next
    }
    wgebtmp[[i]] <- list(wgeb = wgebv[i], modN = modN, modL = modL, nh.predict = nh.predict, lh.predict = lh.predict) # daframe=inalldf0,newdata=newdata,
    print(i)
  #}
  #wgeblist.fut[[s]] <- list(scennrio = scens[s], out = wgebtmp)
  print(s)
#}

saveRDS(wgeblist.fut, "/home/mahnken/git/drought_paper/figures_conversion/wgeblist_onlymodelobject_future.rds")
# wgeblist.fut<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/wgeblist_linmodel_future.rds")

length(wgeblist.fut)

wgeblist.fut[[20]]$out[[1]]$nh.predict

test <- sapply(wgeblist.fut[[20]]$out, function(x) {
  return(x$nh.predict[, 1])
})
lev <- sapply(test, length)
ind <- which(lev == 85)
valsN <- sapply(test[ind], function(x) {
  return(x)
})
str(valsN)

test <- sapply(wgeblist.fut[[20]]$out, function(x) {
  return(x$lh.predict[, 1])
})
lev <- sapply(test, length)
ind <- which(lev == 85)
valsL <- sapply(test[ind], function(x) {
  return(x)
})
str(valsL)


# sumdri<-data.frame(lh.predict=rep(NA,length(wgebv)),nh.predict=rep(NA,length(wgebv)),sigLH.decrease=rep(NA,length(wgebv)),
#                   absdiff=rep(NA,length(wgebv)),reldiff=rep(NA,length(wgebv)))

plot(1:1, 1:1, type = "n", xlim = c(0, 15000), ylim = c(0, 15000))
for (i in seq(along = wgebv[ind])) {
  lines(cumsum(valsL[, i][order(valsL[, i])]), cumsum(valsN[, i][order(valsN[, i])]))
  # lines(wgeblist[[i]]$lh.predict[,3][order(wgeblist[[i]]$lh.predict[,3])],wgeblist[[i]]$nh.predict[,2][order(wgeblist[[i]]$nh.predict[,2])])
  # lines(wgeblist[[i]]$lh.predict[,2][order(wgeblist[[i]]$lh.predict[,2])],wgeblist[[i]]$nh.predict[,3][order(wgeblist[[i]]$nh.predict[,3])])
  # sumdri[i,]<-c(sum(wgeblist[[i]]$lh.predict[,1]),sum(wgeblist[[i]]$nh.predict[,1]),sum(wgeblist[[i]]$lh.predict[,3])<sum(wgeblist[[i]]$nh.predict[,2]),
  #              sum(wgeblist[[i]]$lh.predict[,1])-sum(wgeblist[[i]]$nh.predict[,1]),
  #              (sum(wgeblist[[i]]$lh.predict[,1])-sum(wgeblist[[i]]$nh.predict[,1]))/sum(wgeblist[[i]]$nh.predict[,1]))
}
abline(a = 0, b = 1, col = "red", lwd = 2, lty = 2)

fitarray.lh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))
lwrarray.lh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))
uprarray.lh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))
fitarray.nh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))
lwrarray.nh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))
uprarray.nh <- array(NA, dim = c(20, length(wgebv), 85), dimnames = list(scenario = scens, wgebv = wgebv, years = seq(2015, 2099)))

i <- 1
j <- 1

for (i in seq(along = scens)) {
  for (j in seq(along = wgebv)) {
    if (is.null(wgeblist.fut[[i]]$out[[j]]$nh.predict)) next
    fitarray.lh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$lh.predict[, 1]
    lwrarray.lh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$lh.predict[, 2]
    uprarray.lh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$lh.predict[, 3]
    fitarray.nh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$nh.predict[, 1]
    lwrarray.nh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$nh.predict[, 2]
    uprarray.nh[i, j, ] <- wgeblist.fut[[i]]$out[[j]]$nh.predict[, 3]
  }
}

fitarray.lh

saveRDS(fitarray.lh, "/home/mahnken/git/drought_paper/figures_conversion/fitarray_lh_linmodel_future.rds")
saveRDS(lwrarray.lh, "/home/mahnken/git/drought_paper/figures_conversion/lwrarray_lh_linmodel_future.rds")
saveRDS(uprarray.lh, "/home/mahnken/git/drought_paper/figures_conversion/uprarray_lh_linmodel_future.rds")
saveRDS(fitarray.nh, "/home/mahnken/git/drought_paper/figures_conversion/fitarray_nh_linmodel_future.rds")
saveRDS(lwrarray.nh, "/home/mahnken/git/drought_paper/figures_conversion/lwrarray_nh_linmodel_future.rds")
saveRDS(uprarray.nh, "/home/mahnken/git/drought_paper/figures_conversion/uprarray_nh_linmodel_future.rds")
