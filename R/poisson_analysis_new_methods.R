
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
  dwd1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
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


wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete I think
wgeblist <- list()

##### outer for loop:
# select wuchsgebiet
i <- 3

indplot <- which(simdat$wgeb == wgebv[i]) # which plots it contains
traetmp <- simdat$id[simdat$wgeb == wgebv[i]] # ids of those plots (plot_id)

# every plot has one WSTAT; same WSTAT can belong to many plots.
# indcli is WSTAT in the WG
indcli <- which(idcli %in% simdat$WSTAT[simdat$wgeb == wgebv[i]]) 
# tree data for the WG. Ba3 is tree species
tmp.weham <- subset(wehamdata, id %in% traetmp & !is.na(Ba3))

#### old methods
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
# alterNB_ <- tapply(tmp.weham$Al_ba3[indNB], tmp.weham$id[indNB], mean, na.rm = T)
# alterLB_ <- tapply(tmp.weham$Al_ba3[indLB], tmp.weham$id[indLB], mean, na.rm = T)
# compare both
# merge(alterNB, data.frame(id=names(alterNB_), alterNB_))
# merge(alterLB, data.frame(id=names(alterLB_), alterLB_))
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
# merge(gfantNB, data.frame(id=names(gfantNB_), gfantNB_))
# merge(gfantLB, data.frame(id=names(gfantLB_), gfantLB_))
# categorize plots as nadel or laub, threshold is at 50% either way
# lbhid <- names(gfantLB_[gfantLB_ > 0.5])
# ndhid <- names(gfantNB_[gfantNB_ >= 0.5])
# indLplot <- which(simdat$id %in% lbhid)
# indNplot <- which(simdat$id %in% ndhid)
# these are plots
# indbwi3N <- which(ndhid %in% simdat$id)
# indbwi3L <- which(lbhid %in% simdat$id)
# xdf_ <- data.frame(
#   bart = as.factor(c(rep("N", length(indbwi3N) * 62), rep("L", length(indbwi3L) * 62))),
#   # this method of constructing the data frame seems to produce wrong results, maybe
#   # because of data ordering being different ? (see below)
#   alter = c(rep(alterNB_[indbwi3N], each = 62), rep(alterLB_[indbwi3L], each = 62)), 
#   gf = c(rep(gfNB_[indbwi3N], each = 62), rep(gfLB_[indbwi3L], each = 62)),
#   year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
#   trae = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62))
# )
# indcliN <- sapply(simdat$WSTAT[indNplot], function(x) {
#   return(which(idcli == x))
# })
# indcliL <- sapply(simdat$WSTAT[indLplot], function(x) {
#   return(which(idcli == x))
# })
# Dataframe with climate variables
# why is "traid" constructed differently from "trae" in xdf?
# climxdf_ <- data.frame(
#   year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
#   cliid = c(rep(simdat$WSTAT[indNplot], each = 62), rep(simdat$WSTAT[indLplot], each = 62)),
#   traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
#   MAT = c(as.vector(sapply(climDWD[indcliN], function(x) {
#     return(x$MAT)
#   })), as.vector(sapply(climDWD[indcliL], function(x) {
#     return(x$MAT)
#   }))),
#   MAP = c(as.vector(sapply(climDWD[indcliN], function(x) {
#     return(x$MAP)
#   })), as.vector(sapply(climDWD[indcliL], function(x) {
#     return(x$MAP)
#   }))),
#   vegKWB = c(as.vector(sapply(climDWD[indcliN], function(x) {
#     return(x$vegKWB)
#   })), as.vector(sapply(climDWD[indcliL], function(x) {
#     return(x$vegKWB)
#   }))),
#   gdd5 = c(as.vector(sapply(climDWD[indcliN], function(x) {
#     return(x$gdd5)
#   })), as.vector(sapply(climDWD[indcliL], function(x) {
#     return(x$gdd5)
#   })))
# )
# appears to be ok
# tmp <- merge(climxdf, climxdf_, by.x=c("traid", "year"), by.y=c("traid", "year"))
# inxdf_ <- merge(xdf_, climxdf_, by.x = c("trae", "year"), by.y = c("traid", "year"))
# drallN <- dwdall[, indNplot]
# drallL <- dwdall[, indLplot]


# split by tree species, group by plot
nb_weham <- tmp.weham %>% filter(Ba3 < 100) %>% group_by(id)
lb_weham <- tmp.weham %>% filter(Ba3 >= 100) %>% group_by(id)
nl_weham <- tmp.weham %>% group_by(id)

# basal area
gfNB <- nb_weham %>% summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
gfLB <- lb_weham %>% summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

# average age nadel and laub:
alterNB <- nb_weham %>% summarise(age = mean(Al_ba3, na.rm=T))
alterLB <- lb_weham %>% summarise(age = mean(Al_ba3, na.rm=T))

# basal area all (?): this does not count plots twice if they appear in both categories
gfAL <-  tmp.weham %>% group_by(id) %>%
  summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))

gfantNB <- 
  merge(gfNB, gfAL, by='id', suffixes=c('.nb', '.all')) %>%
  mutate(prop_nb = area.nb / area.all, .keep='unused')
gfantLB <- 
  merge(gfLB, gfAL, by='id', suffixes=c('.lb', '.all')) %>%
  mutate(prop_lb = area.lb / area.all, .keep='unused')

# 
# if (!(length(indLplot) > 2 & length(indNplot) > 2)) {
#   print('not enough') }

plot_ids <- unique(c(gfantNB$id, gfantLB$id))

# dataframe with stand info: one row is a one plot in one year; both tree types
# TODO: xdf should have one row for each (year x plot) combination, and the 
# variables that correspond to it. maybe check for plot_id being in simdat,
# although that might always be the case (by construction).
# maybe it's easier to check and filter after constructing the data frame?
# create data frame
xdf <- data.frame(
  year = rep(seq(1961, 2022), length(plot_ids)),
  trae = rep(plot_ids, each=62)
)
# add age column -- here add two instead, one for N, one for L
xdf <- left_join(xdf, alterNB %>% rename(age_nb = age), join_by(trae == id))
xdf <- left_join(xdf, alterLB %>% rename(age_lb = age), join_by(trae == id))
# add gf columns
xdf <- left_join(xdf, gfantNB, join_by(trae == id))
xdf <- left_join(xdf, gfantLB, join_by(trae == id))

# Dataframe with climate variables
climxdf <-
  data.frame(
    year = rep(seq(1961, 2022), length(plot_ids)),
    traid = rep(plot_ids, each = 62)
  ) %>% 
  inner_join(select(simdat, id, WSTAT), join_by(traid == id)) %>%
  inner_join(select(climdwd_df, MAT, MAP, vegKWB, gdd5, year, WSTAT), by=c("year", "WSTAT"))

# Merge stand and climate variables
inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))

# dataframe with dpaw40 and rootnfk
# TODO: check that this is correct!
ind_plots <- which(simdat$`id` %in% plot_ids)
# maybe it's not correct after all:
# head(ind_plots)
## [1] 10710 10711 10712 10713 10714 10715
# head(plot_ids)
## [1] "17802x4" "17808x2" "17808x3" "17808x4" "17815x1" "17815x2"
# which(simdat$id == plot_ids[1])
## [1] 10712
### => do it manually just to be sure.

# TODO: check this as well
drall <- data.frame(
  plot_id=rep(unique(xdf$trae), each=63),
  year=seq(1961, 2023),
  dr=0)

for (i in plot_ids) {
  j <- which(simdat$id == i)
  drall[drall$plot_id==i, 'dr'] <- dwdall[, j]
}

inydf <- data.frame(
  year = seq(1961, 2023),
  plot_id=rep(unique(xdf$trae), each=63)
  # nfk = c(rep(simdat$rootNFK[indNplot], each = 62), rep(simdat$rootNFK[indLplot], each = 62)),
  # drall = c(as.vector(drallN), as.vector(drallL))
)

inydf <- inner_join(inydf, select(simdat, id, rootNFK), join_by(plot_id==id)) %>% 
  rename(nfk = rootNFK)
inydf <- inner_join(inydf, drall, join_by(plot_id==plot_id, year==year))

# check values
# plot_ids[716]
# [1] "19919x3"
# which(simdat$id == plot_ids[716])
# [1] 13409
# inydf[inydf$plot_id==plot_ids[716], ]
# dwdall[, 13409]
# simdat[simdat$id==plot_ids[716], ]
###
# tmp <- inner_join(inydf_, select(simdat, id, rootNFK), join_by(traid==id))
# tmp[tmp$nfk != tmp$rootNFK, ]

# merge dataframes
inalldf <- merge(inxdf, inydf, by.x = c("trae", "year"), by.y = c("plot_id", "year"))

# end data preprocessing

# linear models
# what is the 'gf' variable in the original code?

# model for mixed use plots
covar <- c('age_nb', 'age_lb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk')
df_both <- na.omit(inalldf)
dr <- df_both$dr
X_both <- scale(select(df_both, covar))
glm_both <- glm(dr ~ age_nb + age_lb + prop_nb + MAT + MAP + vegKWB + gdd5 + nfk,
                family=quasipoisson, data=data.frame(X_both))

# only N
covar <- c('age_nb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk')
df_n <- na.omit(
  select(inalldf[is.na(inalldf$prop_lb), ],
         -prop_lb, -age_lb)
)
dr <- df_n$dr
X_n <- scale(select(df_n, covar))
glm_n <- glm(
  dr ~ age_nb + MAT + MAP + vegKWB + gdd5 + nfk,
  family=quasipoisson,
  data=data.frame(X_n)
)

# only L
covar <- c('age_lb', 'prop_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk')
df_l <- na.omit(
  select(inalldf[is.na(inalldf$prop_nb), ],
         -prop_nb, -age_nb)
)
dr <- df_l$dr
X_l <- scale(select(df_l, covar))
glm_l <- glm(
  dr ~ age_lb + MAT + MAP + vegKWB + gdd5 + nfk,
  family=quasipoisson,
  data=data.frame(X_l)
)

exp(glm_both$coefficients)
exp(glm_n$coefficients)
exp(glm_l$coefficients)
################################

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


tmpn <- tmp.weham %>% count(id) %>% filter(id %in% unique(xdf[is.na(xdf$prop_lb), 'trae']))
hist(tmpn$n)
