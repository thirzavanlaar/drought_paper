rm(list = ls())

library(RColorBrewer)
library(et.nwfva)
etbu <- et_tafel("Buche", alter = 25)
etei <- et_tafel("Eiche", alter = 25)
gfLH <- median(c(etbu$G, etei$G))


col2alpha <- function(col, alpha) {
        col_rgb <- col2rgb(col) / 255
        rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

wgebdwd <- read.table("/p/projects/imaestro/drought/uebergabe/figure5_ready/wgebdwd_waumbau.txt", sep = ";", header = T)
wgebarea <- wgebdwd[, c(2, 4, 11)]

simdat <- read.table("/p/projects/imaestro/drought/reruns_thirza/figures/climsoil_dwd6121_4180_bwi3.txt", header = T, sep = ";")
simdat <- simdat[order(simdat$id2), ]
str(simdat)

# weham<-readRDS("c:/Users/gutsch/d_lt429/weham/work/ini/ti_daten/know_abfragen/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
# weham$id<-paste(weham$TNR,weham$ENR,sep="x")
# str(weham)
#
# traetmp<-simdat$id
# tmp.weham<-subset(weham,id %in% traetmp & !is.na(Ba3))
# indNB<-which(tmp.weham$Ba3<100)
# indLB<-which(tmp.weham$Ba3>=100)
# gfNB<-tapply((tmp.weham$Bhd3[indNB]**2*pi/4)*tmp.weham$N_ha3[indNB]/1000000,tmp.weham$id[indNB],sum)
# gfLB<-tapply((tmp.weham$Bhd3[indLB]**2*pi/4)*tmp.weham$N_ha3[indLB]/1000000,tmp.weham$id[indLB],sum)
# alterNB<-tapply(tmp.weham$Al_ba3[indNB],tmp.weham$id[indNB],mean,na.rm=T)
# alterLB<-tapply(tmp.weham$Al_ba3[indLB],tmp.weham$id[indLB],mean,na.rm=T)
# gfAL<-tapply((tmp.weham$Bhd3**2*pi/4)*tmp.weham$N_ha3/1000000,tmp.weham$id,sum)
# gfantNB<-mapply(function(x,y)return(x/gfAL[names(gfAL)==y]),x=as.numeric(gfNB),y=names(gfNB))
# gfantLB<-mapply(function(x,y)return(x/gfAL[names(gfAL)==y]),x=as.numeric(gfLB),y=names(gfLB))
# lbhid<-names(gfantLB[gfantLB>0.5])
# ndhid<-names(gfantNB[gfantNB>=0.5])
# indLplot<-which(simdat$id %in% lbhid)
# indNplot<-which(simdat$id %in% ndhid)
# str(indNB)
# str(gfNB)
# str(alterNB)
# str(gfAL)
# str(gfantNB)
# str(ndhid)
# str(indNplot)
# dfNstands<-data.frame(id=names(gfNB),gfNB=as.numeric(gfNB),antG=as.numeric(gfantNB),alter=as.numeric(alterNB))
# str(dfNstands)
# write.table(dfNstands,"c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/table_coniferdom_stands.txt",row.names = F,sep=";")

dfNstands <- read.table("/p/projects/imaestro/drought/uebergabe/figure5_ready/table_coniferdom_stands.txt", header = T, sep = ";")
str(dfNstands)


wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))]
areaALL <- tapply(simdat$repha, simdat$wgeb, sum)
sum(areaALL)
length(wgebv) == length(areaALL)
df.area <- data.frame(wgebv = wgebv, area_tot = areaALL)
df.area <- merge(df.area, wgebarea, by.x = "wgebv", by.y = "wgebv", all.x = T)
# auswahl der plots fuer linmodel weniger flaeche als aus simdat
df.area$areaN + df.area$areaL
df.area$area_tot

simsub <- subset(simdat, id %in% dfNstands$id)
str(simsub)
simsub <- merge(simsub, dfNstands, by.x = "id", by.y = "id", all.x = T)
str(simsub)
simsub <- subset(simsub, antG >= 0.5)
str(simsub)
rm(dfNstands)


##############################################################
wgeblist.fut <- readRDS("/home/mahnken/git/drought_paper/figures_conversion/wgeblist_onlymodelobject_future.rds")
model <- c("GFDL-ESM4", "IPSL-CM6A-LR", "MPI-ESM1-2-HR", "MRI-ESM2-0", "UKESM1-0-LL")
scen <- c("ssp126", "ssp245", "ssp370", "ssp585")
path <- c("/p/projects/imaestro/drought/uebergabe/figure5_ready/klivar_scen/")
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

for (i in seq(along = scen)) {
        for (j in seq(along = model)) {
                n <- n + 1
                tmp <- readRDS(paste0(path, scen[i], "_", model[j], "_newvariables_difens.rds"))
                # tmp2<-sapply(tmp,function(x)return(x[,1]))
                tdat[n, , ] <- sapply(tmp, function(x) {
                        return(x$MAT)
                })
                pdat[n, , ] <- sapply(tmp, function(x) {
                        return(x$MAP)
                })
                vegKWBdat[n, , ] <- sapply(tmp, function(x) {
                        return(x$vegKWB)
                })
                gdd5dat[n, , ] <- sapply(tmp, function(x) {
                        return(x$gdd5)
                })
        }
}
str(tdat)
# mtdat<-apply(tdat,c(2,3),mean,na.rm=T)
# mpdat<-apply(pdat,c(2,3),mean,na.rm=T)
# mvegKWBdat<-apply(vegKWBdat,c(2,3),mean,na.rm=T)
# mgdd5dat<-apply(gdd5dat,c(2,3),mean,na.rm=T)
# str(mtdat)
# sdtdat<-apply(tdat,c(2,3),sd,na.rm=T)
# sdpdat<-apply(pdat,c(2,3),sd,na.rm=T)
# sdvegKWBdat<-apply(vegKWBdat,c(2,3),sd,na.rm=T)
# sdgdd5dat<-apply(gdd5dat,c(2,3),sd,na.rm=T)
# str(sdtdat)
# vartdat<-sdtdat**2/mean(mtdat,na.rm=T)*100
# mean(vartdat,na.rm=T)

# rm(wgeblist.fut)

indy <- which(seq(2015, 2099) %in% seq(2023, 2050))
str(simsub)
sum(simsub$repha * simsub$antG) / 28

# modN<-lm(drall~alter+gf+MAT+MAP+vegKWB+gdd5+nfk,data=inmodN)
# modL<-lm(drall~alter+gf+MAT+MAP+vegKWB+gdd5+nfk,data=inmodL)
n <- 0
i <- 1
# lhsimsub<-matrix(NA,nrow=length(simsub$id2),ncol=28)
# nhsimsub<-matrix(NA,nrow=length(simsub$id2),ncol=28)
nh.predict <- array(NA, dim = c(length(simsub$id), 20, 28, 3))
lh.predict <- array(NA, dim = c(length(simsub$id), 20, 28, 3))
str(simsub)

for (i in seq(along = simsub$id2)) {
        indcli <- which((seq(1, 340) + 10000) == simsub$cli_isimip3b[i])
        indwgeb <- which(wgebv == simsub$wgeb[i])
        if (all(is.na(wgeblist.fut[[1]]$out[[indwgeb]]$modN))) next
        # nh.predict<-array(NA,dim=c(20,28,3))
        # lh.predict<-array(NA,dim=c(20,28,3))
        for (s in 1:20) {
                modN <- wgeblist.fut[[s]]$out[[indwgeb]]$modN
                modL <- wgeblist.fut[[s]]$out[[indwgeb]]$modL
                newdataN <- data.frame(
                        MAT = tdat[s, indy, indcli], MAP = pdat[s, indy, indcli],
                        vegKWB = vegKWBdat[s, indy, indcli],
                        gdd5 = gdd5dat[s, indy, indcli],
                        nfk = rep(simsub$rootNFK[i], length(indy)), alter = rep(simsub$alter[i], length(indy)), gf = rep(simsub$gfNB[i], length(indy))
                )
                newdataL <- data.frame(
                        MAT = tdat[s, indy, indcli], MAP = pdat[s, indy, indcli],
                        vegKWB = vegKWBdat[s, indy, indcli],
                        gdd5 = gdd5dat[s, indy, indcli],
                        nfk = rep(simsub$rootNFK[i], length(indy)), alter = rep(25, length(indy)), gf = rep(gfLH, length(indy))
                )

                nh.predict[i, s, , ] <- predict.lm(modN, newdata = newdataN, interval = "conf")
                lh.predict[i, s, , ] <- predict.lm(modL, newdata = newdataL, interval = "conf")
        }
        # nhsimsub[i,]<-apply(nh.predict,c(2,3),mean,na.rm=T)[,1]
        # lhsimsub[i,]<-apply(lh.predict,c(2,3),mean,na.rm=T)[,1]
        print(i)
}

str(nh.predict)

# saveRDS(nhsimsub,"c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/nhsimsub.rds")
# saveRDS(lhsimsub,"c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/lhsimsub.rds")
# saveRDS(nh.predict,"c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/nh_predict_conf_20scen.rds")
# saveRDS(lh.predict,"c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/lh_predict_conf_20scen.rds")
# rm(wgeblist.fut)
# nhsimsub<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/nhsimsub.rds")
# lhsimsub<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/lhsimsub.rds")

nh.predict <- readRDS("/p/projects/imaestro/drought/uebergabe/figure5_ready/nh_predict_conf_20scen.rds")
lh.predict <- readRDS("/p/projects/imaestro/drought/uebergabe/figure5_ready/lh_predict_conf_20scen.rds")

# str(nhsimsub)
waldverl <- 501000 # ha 2018-2021 (DLR) annahme alle 10 Jahre
# 2.228.038 ha Fichte unter 600m Bolte et al. 2021
simsub.copy <- simsub
act.cv <- cbind(
        rep(22000, 28), c(seq(22000, 50100, length.out = 10), rep(50100, 18)),
        c(seq(22000, 2228038 / 28, length.out = 10), rep(2228038 / 28, 18))
)
realsum.cv.area <- colSums(act.cv)
kf.cf.area <- c(1, 50100 * 28 / realsum.cv.area[2], 79600 * 28 / realsum.cv.area[3])
# to account for less conversion due to first 10 year transition period
act.cv[, 2] <- act.cv[, 2] * kf.cf.area[2]
act.cv[, 3] <- act.cv[, 3] * kf.cf.area[3]

realsum2.cv.area <- colSums(act.cv)

# unplanned selection of converted forest stands
pavdru <- array(NA, dim = c(20, 3, 28)) # percent avoided Dpaw40
nhdaysu <- array(NA, dim = c(20, 3, 28)) # Dpaw40 needle
lhdaysu <- array(NA, dim = c(20, 3, 28)) # Dpaw40 broad-leaf
maxpavdru <- array(NA, dim = c(20, 3, 28)) # percent avoided Dpaw40 upper confidence
minpavdru <- array(NA, dim = c(20, 3, 28)) # percent avoided Dpaw40 lower confidence
# A<-1
# i<-1
for (s in 1:20) {
        for (A in seq(along = act.cv[1, ])) {
                simsub.copy <- simsub
                convertedu <- character()
                selplot <- integer()
                for (i in 1:28) {
                        indarea <- sample.int(length(simsub.copy$id), size = length(simsub.copy$id))
                        # str(indarea)
                        cusu <- cumsum(simsub.copy$repha[indarea])
                        # str(cusu)
                        brpo <- which(cusu >= act.cv[i, A])[1]
                        selplot <- c(selplot, which(simsub$id %in% simsub.copy$id[indarea[1:brpo]]))
                        nhdaysu[s, A, i] <- mean(nh.predict[selplot, s, i, 1], na.rm = T)
                        lhdaysu[s, A, i] <- mean(lh.predict[selplot, s, i, 1], na.rm = T)
                        pavdru[s, A, i] <- sum(lh.predict[selplot, s, i, 1] - nh.predict[selplot, s, i, 1], na.rm = T) / sum(nh.predict[, s, i, 1], na.rm = T) * 100
                        maxpavdru[s, A, i] <- sum(lh.predict[selplot, s, i, 3] - nh.predict[selplot, s, i, 3], na.rm = T) / sum(nh.predict[, s, i, 3], na.rm = T) * 100
                        minpavdru[s, A, i] <- sum(lh.predict[selplot, s, i, 2] - nh.predict[selplot, s, i, 2], na.rm = T) / sum(nh.predict[, s, i, 2], na.rm = T) * 100
                        convertedu <- c(convertedu, simsub.copy$id[indarea])
                        simsub.copy <- simsub.copy[-indarea[1:brpo], ]
                        print(i)
                        print(brpo)
                }
        }
}

str(simsub.copy)

col <- brewer.pal(3, "Dark2")
# dev.off()

# figure 5A)
medianplots.ndh <- apply(nh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.ndh)
minclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.25, na.rm = T)
maxclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.75, na.rm = T)
medianplots.lbh <- apply(lh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.lbh)
minclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.25, na.rm = T)
maxclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.75, na.rm = T)
# figure 5C)
maxscen1 <- apply(pavdru, c(2, 3), quantile, p = 0.75, na.rm = T)[1, ]
minscen1 <- apply(pavdru, c(2, 3), quantile, p = 0.25, na.rm = T)[1, ]
maxscen2 <- apply(pavdru, c(2, 3), quantile, p = 0.75, na.rm = T)[2, ]
minscen2 <- apply(pavdru, c(2, 3), quantile, p = 0.25, na.rm = T)[2, ]
maxscen3 <- apply(pavdru, c(2, 3), quantile, p = 0.75, na.rm = T)[3, ]
minscen3 <- apply(pavdru, c(2, 3), quantile, p = 0.25, na.rm = T)[3, ]

png("/home/mahnken/git/drought_paper/figures_conversion/unplanned_perc_change_linmodel_zeitplot2050_withDpaw40.png", width = 15, height = 16, res = 300, pointsize = 11, units = "cm")
par(las = 1, mar = c(0.5, 4, 0.1, 4), mgp = c(2.7, 1, 0), mfrow = c(2, 1))

plot(2023:2050, 2023:2050, type = "n", ylim = c(40, 120), ylab = expression(paste("", italic(D[paw40]), " [days]")), xlab = "", axes = F)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.ndh, rev(maxclim.ndh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("darkred", 0.5),
        border = "darkred"
)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.lbh, rev(maxclim.lbh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("forestgreen", 0.5),
        border = "forestgreen"
)
legend("topleft", c("conifer forest", "broadleaf forest "),
        col = c("darkred", "forestgreen"), pch = 15, bty = "n", cex = 1
)
# text(x=2052,y=100, labels="A", cex=1.5,xpd=NA)

par(las = 1, mar = c(4, 4, 0.5, 4))
plot(2023:2050, pavdru[1, 1, ], type = "n", ylim = c(-20, 0), ylab = expression(paste("change of  ", italic(D[paw40]), " [%]")), xlab = "", axes = F)
axis(1)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen1, rev(minscen1))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[1], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen2, rev(minscen2))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[2], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen3, rev(minscen3))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[3], 0.5),
        border = "black"
)
# current forest conversion (22,000 ha)
# unplanned forest conversion
# ambitious forest conversion (79,600 ha)
# text(x=2052,y=5, labels="C", cex=1.5,xpd=NA)
abline(h = 0, lty = 2)
legend("bottomleft", c("current forest conversion (22,000 ha)", "disturbance forest conversion (50,100 ha)", "ambitious forest conversion (79,600 ha)"),
        col = col, pch = 15, bty = "n", cex = 1
)
dev.off()

##########
### most efficient plots first = planned selection of converted forest stands
##  order plots regarding absolute difference of Dpaw40

simsub.copy <- simsub

pavdr <- array(NA, dim = c(20, 3, 28))
nhdays <- array(NA, dim = c(20, 3, 28))
lhdays <- array(NA, dim = c(20, 3, 28))
maxpavdr <- array(NA, dim = c(20, 3, 28))
minpavdr <- array(NA, dim = c(20, 3, 28))
A <- 1
i <- 1
for (s in 1:20) {
        for (A in seq(along = act.cv[1, ])) {
                simsub.copy <- simsub
                selplot <- integer()
                converted <- character()
                for (i in 1:28) {
                        indarea <- sample.int(length(simsub.copy$id), size = length(simsub.copy$id))
                        # str(indarea) lh.predict[selplot,s,i,1]
                        indorder <- order(lh.predict[which(simsub$id %in% simsub.copy$id[indarea]), s, i, 1] - nh.predict[which(simsub$id %in% simsub.copy$id[indarea]), s, i, 1])
                        cusu <- cumsum(simsub.copy$repha[indorder])
                        # str(cusu)
                        brpo <- which(cusu >= act.cv[i, A])[1]
                        selplot <- c(selplot, which(simsub$id %in% simsub.copy$id[indorder[1:brpo]]))
                        nhdays[s, A, i] <- mean(nh.predict[selplot, s, i, 1], na.rm = T)
                        lhdays[s, A, i] <- mean(lh.predict[selplot, s, i, 1], na.rm = T)
                        pavdr[s, A, i] <- sum(lh.predict[selplot, s, i, 1] - nh.predict[selplot, s, i, 1], na.rm = T) / sum(nh.predict[, s, i, 1], na.rm = T) * 100
                        maxpavdr[s, A, i] <- sum(lh.predict[selplot, s, i, 3] - nh.predict[selplot, s, i, 3], na.rm = T) / sum(nh.predict[, s, i, 3], na.rm = T) * 100
                        minpavdr[s, A, i] <- sum(lh.predict[selplot, s, i, 2] - nh.predict[selplot, s, i, 2], na.rm = T) / sum(nh.predict[, s, i, 2], na.rm = T) * 100
                        converted <- c(converted, simsub.copy$id[indarea[1:brpo]])
                        simsub.copy <- simsub.copy[-indarea[1:brpo], ]
                        # print(i)
                        # print(brpo)
                }
        }
        print(s)
}

# save.image("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/zeitplotimage_uebergabe.Rdata")
# load("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/zeitplotimage_uebergabe.Rdata")


str(simsub.copy)
sum(simsub$repha[simsub$id %in% converted])

col <- brewer.pal(3, "Dark2")
str(nh.predict)

str(pavdr)

# figure 5A)
medianplots.ndh <- apply(nh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.ndh)
minclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.25, na.rm = T)
maxclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.75, na.rm = T)
medianplots.lbh <- apply(lh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.lbh)
minclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.25, na.rm = T)
maxclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.75, na.rm = T)
# figure 5C)
maxscen1 <- apply(pavdr, c(2, 3), quantile, p = 0.75, na.rm = T)[1, ]
minscen1 <- apply(pavdr, c(2, 3), quantile, p = 0.25, na.rm = T)[1, ]
maxscen2 <- apply(pavdr, c(2, 3), quantile, p = 0.75, na.rm = T)[2, ]
minscen2 <- apply(pavdr, c(2, 3), quantile, p = 0.25, na.rm = T)[2, ]
maxscen3 <- apply(pavdr, c(2, 3), quantile, p = 0.75, na.rm = T)[3, ]
minscen3 <- apply(pavdr, c(2, 3), quantile, p = 0.25, na.rm = T)[3, ]

png("/home/mahnken/git/drought_paper/figures_conversion/planned_perc_change_linmodel_zeitplot2050_withDpaw40.png", width = 15, height = 16, res = 300, pointsize = 11, units = "cm")
par(las = 1, mar = c(0.5, 4, 0.1, 4), mgp = c(2.7, 1, 0), mfrow = c(2, 1))

plot(2023:2050, 2023:2050, type = "n", ylim = c(40, 120), ylab = expression(paste("", italic(D[paw40]), " [days]")), xlab = "", axes = F)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.ndh, rev(maxclim.ndh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("darkred", 0.5),
        border = "darkred"
)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.lbh, rev(maxclim.lbh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("forestgreen", 0.5),
        border = "forestgreen"
)
legend("topleft", c("conifer forest", "broadleaf forest "),
        col = c("darkred", "forestgreen"), pch = 15, bty = "n", cex = 1
)
# text(x=2052,y=100, labels="A", cex=1.5,xpd=NA)

par(las = 1, mar = c(4, 4, 0.5, 4))
plot(2023:2050, pavdr[1, 1, ], type = "n", ylim = c(-20, 0), ylab = expression(paste("change of  ", italic(D[paw40]), " [%]")), xlab = "", axes = F)
axis(1)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen1, rev(minscen1))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[1], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen2, rev(minscen2))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[2], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen3, rev(minscen3))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[3], 0.5),
        border = "black"
)
# current forest conversion (22,000 ha)
# unplanned forest conversion
# ambitious forest conversion (79,600 ha)
# text(x=2052,y=5, labels="C", cex=1.5,xpd=NA)
abline(h = 0, lty = 2)
legend("bottomleft", c("current forest conversion (22,000 ha)", "disturbance forest conversion (50,100 ha)", "ambitious forest conversion (79,600 ha)"),
        col = col, pch = 15, bty = "n", cex = 1
)
dev.off()

## final figure --> mix from unplanned and planned forest conversion
# figure 5A)
medianplots.ndh <- apply(nh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.ndh)
minclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.25, na.rm = T)
maxclim.ndh <- apply(medianplots.ndh, 2, quantile, p = 0.75, na.rm = T)
medianplots.lbh <- apply(lh.predict, c(2, 3, 4), median, na.rm = T)
str(medianplots.lbh)
minclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.25, na.rm = T)
maxclim.lbh <- apply(medianplots.lbh, 2, quantile, p = 0.75, na.rm = T)
# figure 5C)
maxscen1 <- apply(pavdr, c(2, 3), quantile, p = 0.75, na.rm = T)[1, ]
minscen1 <- apply(pavdr, c(2, 3), quantile, p = 0.25, na.rm = T)[1, ]
maxscen2 <- apply(pavdru, c(2, 3), quantile, p = 0.75, na.rm = T)[2, ]
minscen2 <- apply(pavdru, c(2, 3), quantile, p = 0.25, na.rm = T)[2, ]
maxscen3 <- apply(pavdr, c(2, 3), quantile, p = 0.75, na.rm = T)[3, ]
minscen3 <- apply(pavdr, c(2, 3), quantile, p = 0.25, na.rm = T)[3, ]

png("/home/mahnken/git/drought_paper/figures_conversion/figure5_perc_change_linmodel_zeitplot2050_withDpaw40.png", width = 15, height = 16, res = 300, pointsize = 11, units = "cm")
par(las = 1, mar = c(0.5, 4, 0.1, 4), mgp = c(2.7, 1, 0), mfrow = c(2, 1))

plot(2023:2050, 2023:2050, type = "n", ylim = c(40, 120), ylab = expression(paste("", italic(D[paw40]), " [days]")), xlab = "", axes = F)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.ndh, rev(maxclim.ndh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("darkred", 0.5),
        border = "darkred"
)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- as.numeric(c(minclim.lbh, rev(maxclim.lbh)))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha("forestgreen", 0.5),
        border = "forestgreen"
)
legend("topleft", c("conifer forest", "broadleaf forest "),
        col = c("darkred", "forestgreen"), pch = 15, bty = "n", cex = 1
)
# text(x=2052,y=100, labels="A", cex=1.5,xpd=NA)

par(las = 1, mar = c(4, 4, 0.5, 4))
plot(2023:2050, pavdr[1, 1, ], type = "n", ylim = c(-20, 0), ylab = expression(paste("change of  ", italic(D[paw40]), " [%]")), xlab = "", axes = F)
axis(1)
axis(2)
xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen1, rev(minscen1))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[1], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen2, rev(minscen2))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[2], 0.5),
        border = "black"
)

xpo <- as.numeric(c(seq(2023, 2050), rev(seq(2023, 2050))))
ypo <- c(maxscen3, rev(minscen3))
polygon(xpo, ypo, # Linienzug des Polygons
        density = -1, # Ein negativer Wert zum Fuellen von Farbe
        col = col2alpha(col[3], 0.5),
        border = "black"
)
# current forest conversion (22,000 ha)
# unplanned forest conversion
# ambitious forest conversion (79,600 ha)
# text(x=2052,y=5, labels="C", cex=1.5,xpd=NA)
abline(h = 0, lty = 2)
legend("bottomleft", c("planned forest conversion current rate (0.616 Mha)", "unplanned forest conversion disturbance rate (1.4028 Mha)", "planned forest conversion ambitious rate (2.2288 Mha)"),
        col = col, pch = 15, bty = "n", cex = 1
)
dev.off()


# Figure 5B)
indy <- which(seq(2015, 2099) %in% seq(2023, 2050))
nh.predict.wgeb <- array(NA, dim = c(length(wgebv), 20, 28, 3))
lh.predict.wgeb <- array(NA, dim = c(length(wgebv), 20, 28, 3))
# i<-1
# s<-1

for (i in seq(along = wgebv)) {
        indcli <- which((seq(1, 340) + 10000) %in% simsub$cli_isimip3b[simsub$wgeb == wgebv[i]])
        indsimsub <- which(simsub$wgeb == wgebv[i])
        if (all(is.na(wgeblist.fut[[1]]$out[[i]]$modN))) next
        # nh.predict<-array(NA,dim=c(20,28,3))
        # lh.predict<-array(NA,dim=c(20,28,3))
        for (s in 1:20) {
                modN <- wgeblist.fut[[s]]$out[[i]]$modN
                modL <- wgeblist.fut[[s]]$out[[i]]$modL
                newdataLN <- data.frame(
                        MAT = apply(tdat[s, indy, indcli], 1, median, na.rm = T), MAP = apply(pdat[s, indy, indcli], 1, median, na.rm = T),
                        vegKWB = apply(vegKWBdat[s, indy, indcli], 1, median, na.rm = T),
                        gdd5 = apply(gdd5dat[s, indy, indcli], 1, median, na.rm = T),
                        nfk = rep(median(simsub$rootNFK[indsimsub], na.rm = T), length(indy)), alter = rep(median(simsub$alter[indsimsub], na.rm = T), length(indy)), gf = rep(median(simsub$gfNB[indsimsub], na.rm = T), length(indy))
                )

                nh.predict.wgeb[i, s, , ] <- predict.lm(modN, newdata = newdataLN, interval = "conf")
                lh.predict.wgeb[i, s, , ] <- predict.lm(modL, newdata = newdataLN, interval = "conf")
        }
        # nhsimsub[i,]<-apply(nh.predict,c(2,3),mean,na.rm=T)[,1]
        # lhsimsub[i,]<-apply(lh.predict,c(2,3),mean,na.rm=T)[,1]
        print(i)
}

str(nh.predict.wgeb)

##################################################################################################################
wgeblist.dwd6122 <- readRDS("/home/mahnken/git/drought_paper/figures_conversion/wgeblist_modout_newlinmodel_dwd6122.rds")
dwd6122 <- readRDS("/p/projects/imaestro/drought/uebergabe/figure5_ready/dwd6122_star_newvariables_difens.rds")
dwd6122[[1]]
length(dwd6122)
namcli <- names(dwd6122)
idclidwd <- as.integer(as.numeric(sapply(namcli, function(x) {
        return(unlist(strsplit(x, "b"))[1])
})))
str(idclidwd)

nh.predict.wgeb2018 <- array(NA, dim = c(length(wgebv), 3))
lh.predict.wgeb2018 <- array(NA, dim = c(length(wgebv), 3))
# i<-1
# s<-1

for (i in seq(along = wgebv)) {
        indcli <- which(idclidwd %in% simsub$WSTAT[simsub$wgeb == wgebv[i]])
        indsimsub <- which(simsub$wgeb == wgebv[i])
        if (all(is.na(wgeblist.dwd6122[[i]]$modN))) next
        modN <- wgeblist.dwd6122[[i]]$modN
        modL <- wgeblist.dwd6122[[i]]$modL
        newdataLN <- data.frame(
                MAT = median(sapply(dwd6122[indcli], function(x) {
                        return(x$MAT[58])
                }), na.rm = T), MAP = median(sapply(dwd6122[indcli], function(x) {
                        return(x$MAP[58])
                }), na.rm = T),
                vegKWB = median(sapply(dwd6122[indcli], function(x) {
                        return(x$vegKWB[58])
                }), na.rm = T),
                gdd5 = median(sapply(dwd6122[indcli], function(x) {
                        return(x$gdd5[58])
                }), na.rm = T),
                nfk = median(simsub$rootNFK[indsimsub], na.rm = T), alter = median(simsub$alter[indsimsub], na.rm = T), gf = median(simsub$gfNB[indsimsub], na.rm = T)
        )

        nh.predict.wgeb2018[i, ] <- predict.lm(modN, newdata = newdataLN, interval = "conf")
        lh.predict.wgeb2018[i, ] <- predict.lm(modL, newdata = newdataLN, interval = "conf")

        print(i)
}
i

nh.predict.wgeb2018[1, ]
lh.predict.wgeb2018[1, ]

# significance 2350 (upper confidence lh must be lower than lower confidence nh)
uLHlNH2350 <- apply(lh.predict.wgeb[, , , 3] - nh.predict.wgeb[, , , 2], c(1), mean, na.rm = T)
uLHlNH2018 <- lh.predict.wgeb2018[, 3] - nh.predict.wgeb2018[, 2]
sig2350 <- rep(NA, length(wgebv))
sig2018 <- rep(NA, length(wgebv))
sig2350[uLHlNH2350 <= 0] <- 1
sig2350[uLHlNH2350 > 0] <- 0
sig2018[uLHlNH2018 <= 0] <- 1
sig2018[uLHlNH2018 > 0] <- 0

new.gismap.forestconv.wgeb <- data.frame(
        wgeb = wgebv, ndh_peryear2350 = apply(nh.predict.wgeb[, , , 1], c(1), mean, na.rm = T),
        mdiff_peryear2350 = apply(lh.predict.wgeb[, , , 1] - nh.predict.wgeb[, , , 1], c(1), mean, na.rm = T),
        mpercdiff_peryear2350 = apply(lh.predict.wgeb[, , , 1] - nh.predict.wgeb[, , , 1], c(1), mean, na.rm = T) / apply(nh.predict.wgeb[, , , 1], c(1), mean, na.rm = T) * 100,
        ndh_peryear18 = nh.predict.wgeb2018[, 1],
        mdiff_peryear2350 = lh.predict.wgeb2018[, 1] - nh.predict.wgeb2018[, 1],
        mpercdiff_peryear2350 = (lh.predict.wgeb2018[, 1] - nh.predict.wgeb2018[, 1]) / nh.predict.wgeb2018[, 1] * 100,
        sig2350 = sig2350, sig2018 = sig2018
)

indnatable <- apply(new.gismap.forestconv.wgeb, 1, function(x) {
        return(any(is.na(x)))
})

write.table(new.gismap.forestconv.wgeb[which(indnatable == F), ], "/home/mahnken/git/drought_paper/figures_conversion/newgismap_forestconversion_fig5B.csv", sep = ";", row.names = F)





####################################################################################################################
