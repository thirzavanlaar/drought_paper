
library(dplyr)


get_simdat <- function() {
  climsoil<-read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  climsoil<-climsoil[order(climsoil$id2),]
  
  return(climsoil)
}

get_weham <- function() {
  weham <- readRDS("data/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
  weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
  
  return(weham)
}

get_dwdall_2022 <- function() {
  # This is the old data! #TODO
  dwd1 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  return(dwdall)
}

# load data
simdat <- get_simdat()
wehamdata <- get_weham()
climDWD <- readRDS("data/dwd6122_star_newvariables_difens.rds")
dwdall <- get_dwdall_2022()

##################
# preprocessing
# these are the WSTAT identifiers
namcli <- names(climDWD)
# these are just the WSTAT
idcli <- as.integer(as.numeric(sapply(namcli, function(x) {
  return(unlist(strsplit(x, "b"))[1])
})))


names(climDWD) <- idcli
for (i in names(climDWD)) {
  climDWD[[i]]$WSTAT <- as.integer(names(climDWD[i]))
  climDWD[[i]]$year <- seq(1961, 2022)
}
climdwd_df <- do.call('rbind', climDWD)

#str(idcli) # -> 60034, 60035, 60041, etc
# not used anywhere
# idcli.scen <- seq(1, 340) + 10000

wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete I think

wgeblist <- list()

##### outer for loop:
# select wuchsgebiet
i <- 1

indplot <- which(simdat$wgeb == wgebv[i]) # which plots it contains
traetmp <- simdat$id[simdat$wgeb == wgebv[i]] # ids of those plots (plot_id)

# every plot has one WSTAT; same WSTAT can belong to many plots.
# indcli is WSTAT in the WG
indcli <- which(idcli %in% simdat$WSTAT[simdat$wgeb == wgebv[i]]) 
# tree data for the WG. Ba3 is tree species
tmp.weham <- subset(wehamdata, id %in% traetmp & !is.na(Ba3))

# split by tree species, group by plot
nb_weham <- tmp.weham %>% filter(Ba3 < 100) %>% group_by(id)
lb_weham <- tmp.weham %>% filter(Ba3 >= 100) %>% group_by(id)

# basal area
gfNB <- nb_weham %>% summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
gfLB <- lb_weham %>% summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

# # indices nadel and laub:
# indNB <- which(tmp.weham$Ba3 < 100)
# indLB <- which(tmp.weham$Ba3 >= 100)
# # basal area nadel and laub:
# # these are grouped by plot_id within the WG. one plot can appear in both
# gfNB_ <- tapply((tmp.weham$Bhd3[indNB]**2 * pi / 4) * tmp.weham$N_ha3[indNB] / 1000000, tmp.weham$id[indNB], sum)
# gfLB_ <- tapply((tmp.weham$Bhd3[indLB]**2 * pi / 4) * tmp.weham$N_ha3[indLB] / 1000000, tmp.weham$id[indLB], sum)
# 
# # to check equality:
# merge(gfNB, data.frame(id=names(gfNB_), gfNB_))
# merge(gfNB, data.frame(id=names(gfNB_), gfNB_))

# average age nadel and laub:
alterNB <- nb_weham %>% summarise(age = mean(Al_ba3, na.rm=T))
alterLB <- lb_weham %>% summarise(age = mean(Al_ba3, na.rm=T))
alterNB_ <- tapply(tmp.weham$Al_ba3[indNB], tmp.weham$id[indNB], mean, na.rm = T)
alterLB_ <- tapply(tmp.weham$Al_ba3[indLB], tmp.weham$id[indLB], mean, na.rm = T)
# compare both
# merge(alterNB, data.frame(id=names(alterNB_), alterNB_))
# merge(alterLB, data.frame(id=names(alterLB_), alterLB_))

# basal area all (?): this does not count plots twice if they appear in both categories
gfAL <-  tmp.weham %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
# gfAL_ <- tapply((tmp.weham$Bhd3**2 * pi / 4) * tmp.weham$N_ha3 / 1000000, tmp.weham$id, sum)
# merge(gfAL, data.frame(id=names(gfAL_), gfAL_))
##################################################
# Anteil nadel and laub (?):
# names(gfNB): names of all plots that contain NB trees.
# TODO: implement this like a smart person would.
# gfantNB_ <- mapply(function(x, y) {
#   return(x / gfAL_[names(gfAL_) == y])
# }, x = as.numeric(gfNB_), y = names(gfNB_))
# gfantLB_ <- mapply(function(x, y) {
#   return(x / gfAL_[names(gfAL_) == y])
# }, x = as.numeric(gfLB_), y = names(gfLB_))

gfantNB <- 
  merge(gfNB, gfAL, by='id', suffixes=c('.nb', '.all')) %>%
  mutate(prop_nb = area.nb / area.all, .keep='unused')
gfantLB <- 
  merge(gfLB, gfAL, by='id', suffixes=c('.lb', '.all')) %>%
  mutate(prop_lb = area.lb / area.all, .keep='unused')

# merge(gfantNB, data.frame(id=names(gfantNB_), gfantNB_))
# merge(gfantLB, data.frame(id=names(gfantLB_), gfantLB_))
###################################################

# categorize plots as nadel or laub, threshold is at 50% either way
lbhid <- names(gfantLB_[gfantLB_ > 0.5])
ndhid <- names(gfantNB_[gfantNB_ >= 0.5])
indLplot <- which(simdat$id %in% lbhid)
indNplot <- which(simdat$id %in% ndhid)

if (!(length(indLplot) > 2 & length(indNplot) > 2)) {
  print('not enough') }

# these are plots
indbwi3N <- which(ndhid %in% simdat$id)
indbwi3L <- which(lbhid %in% simdat$id)

# dataframe with stand info: one row is a one plot in one year; both tree types
# TODO: xdf should have one row for each (year x plot) combination, and the 
# variables that correspond to it. maybe check for plot_id being in simdat,
# although that might always be the case (by construction).

# maybe it's easier to check and filter after constructing the data frame?

xdf_ <- data.frame(
  bart = as.factor(c(rep("N", length(indbwi3N) * 62), rep("L", length(indbwi3L) * 62))),
  # this method of constructing the data frame seems to produce wrong results, maybe
  # because of data ordering being different ? (see below)
  alter = c(rep(alterNB_[indbwi3N], each = 62), rep(alterLB_[indbwi3L], each = 62)), 
  gf = c(rep(gfNB_[indbwi3N], each = 62), rep(gfLB_[indbwi3L], each = 62)),
  year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
  trae = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62))
)

# create data frame
xdf <- data.frame(
  year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
  trae = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62)),
  bart = as.factor(c(rep("N", length(indbwi3N) * 62), rep("L", length(indbwi3L) * 62)))
)

# add age column
xdf <- bind_rows(
  inner_join(xdf, filter(alterNB, id %in% ndhid), join_by(trae == id)),
  inner_join(xdf, filter(alterLB, id %in% lbhid), join_by(trae == id))
)

# at this point, the values of "age" and "alter" are very different. see e.g.
tmp <- merge(xdf, xdf_, by=c('year', 'trae'))
head(tmp[tmp$trae=='17808x2',])
# and compare with the sources:
alterNB_['17808x2']
alterNB[alterNB$id=='17808x2',]

# add gf column
xdf <- bind_rows(
  inner_join(xdf, filter(gfNB, id %in% ndhid), join_by(trae == id)),
  inner_join(xdf, filter(gfLB, id %in% lbhid), join_by(trae == id))
)

# same situation with area, apparently
tmp <- merge(xdf, xdf_, by=c('year', 'trae'))
head(tmp[tmp$trae=='17808x2',])
# and compare with the sources:
gfNB_['17808x2']
gfNB[alterNB$id=='17808x2',]

indcliN <- sapply(simdat$WSTAT[indNplot], function(x) {
  return(which(idcli == x))
})
indcliL <- sapply(simdat$WSTAT[indLplot], function(x) {
  return(which(idcli == x))
})


# Dataframe with climate variables
# why is "traid" constructed differently from "trae" in xdf?
climxdf_ <- data.frame(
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

climxdf <-
  data.frame(
    year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
    traid = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62))
  ) %>% 
  inner_join(select(simdat, id, WSTAT), join_by(traid == id)) %>%
  inner_join(select(climdwd_df, MAT, MAP, vegKWB, gdd5, year, WSTAT), by=c("year", "WSTAT"))

# appears to be ok
tmp <- merge(climxdf, climxdf_, by.x=c("traid", "year"), by.y=c("traid", "year"))

# Merge stand and climate variables
inxdf_ <- merge(xdf_, climxdf_, by.x = c("trae", "year"), by.y = c("traid", "year"))
inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))

# dataframe with dpaw40 and rootnfk
drallN <- dwdall[, indNplot]
drallL <- dwdall[, indLplot]

inydf_ <- data.frame(
  year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
  traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
  nfk = c(rep(simdat$rootNFK[indNplot], each = 62), rep(simdat$rootNFK[indLplot], each = 62)),
  drall = c(as.vector(drallN), as.vector(drallL))
)

# check values
tmp <- inner_join(inydf_, select(simdat, id, rootNFK), join_by(traid==id))
tmp[tmp$nfk != tmp$rootNFK, ]

# merge dataframes
inalldf <- merge(inxdf, inydf_, by.x = c("trae", "year"), by.y = c("traid", "year"))

# Prepare complete dataframe for model fitting
ina <- apply(inalldf, 1, function(x) {
  return(all(!is.na(x)))
})
inalldf <- inalldf[ina, ]
# remove zeros
# inalldf0 <- inalldf[inalldf$drall > 0, ]
# inmodN <- inalldf0[inalldf0$bart == "N", ]
# inmodL <- inalldf0[inalldf0$bart == "L", ]

# don't remove zeros
inmodN <- inalldf[inalldf$bart == "N", ]
inmodL <- inalldf[inalldf$bart == "L", ]

# end data preprocessing

# linear models
modN <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodN)
modL <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodL)
# 
# 
# modN <- glm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodN)
# 
# 
# modN <- glm(drall ~ vegKWB + MAP + MAT, family='poisson', data=inmodN)
# 
# 
# 
standvL <- unique(paste(inmodL$nfk, inmodL$alter, inmodL$gf, sep = "X"))
standvN <- unique(paste(inmodN$nfk, inmodN$alter, inmodN$gf, sep = "X"))


predcollect <- numeric()
modcollect <- numeric()
predyear <- integer()
modyear <- integer()


xx <- 1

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

