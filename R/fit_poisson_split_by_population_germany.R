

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

# select wuchsgebiet
# for WG 5, the mixed plots have only one value of nfk: there is a numerical stability
# issue when fitting the glm.

#i <- 6

#indplot <- which(simdat$wgeb == wgebv[i]) # which plots it contains
#traetmp <- simdat$id[simdat$wgeb == wgebv[i]] # ids of those plots (plot_id)


# every plot has one WSTAT; same WSTAT can belong to many plots.
# indcli is WSTAT in the WG
indcli <- idcli
# tree data for the WG. Ba3 is tree species
tmp.weham <- wehamdata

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

plot_ids <- unique(c(gfantNB$id, gfantLB$id))

# dataframe with stand info: one row is one plot in one year; both tree types
# TODO: check for plot_id being in simdat, although that might always be the
# case (by construction?).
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
# Thirza: but it's not used anywhere?
ind_plots <- which(simdat$`id` %in% plot_ids)

# empty dataframe to fill with values for dr (drought days)
drall <- data.frame(
  plot_id=rep(unique(xdf$trae), each=63),
  year=seq(1961, 2023),
  dr=0)

for (i in plot_ids) {
  #print(i)
  j <- which(simdat$id == i)
  if (length(dwdall[,j]>0)) {
    drall[drall$plot_id==i, 'dr'] <- dwdall[, j]
  } else {
    print(paste0('no data for plot: ', i))
  }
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