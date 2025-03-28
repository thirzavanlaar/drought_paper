rm(list=ls())

library(dplyr)
library(MASS)
library(pscl)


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

get_dwdall_2023 <- function() {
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

#########################################################################
# Read and preprocess climate data
#climDWD <- readRDS("data/dwd6122_star_newvariables_difens.rds")
climDWD <- readRDS("data/dwd23_corrected_newvariables_difens.rds")

# these are the file names of the climate data
namcli <- names(climDWD)
# these are just the WSTAT
idcli <- as.integer(as.numeric(sapply(namcli, function(x) {
  return(unlist(strsplit(x, "b"))[1])
})))

names(climDWD) <- idcli
for (i in names(climDWD)) {
  climDWD[[i]]$WSTAT <- as.integer(names(climDWD[i]))
  climDWD[[i]]$year <- seq(1961, 2023)
}
climdwd_df <- do.call('rbind', climDWD)

#########################################################################
# load data with info per plot about the wuchsgebiet it belongs to and which climate station
simdat <- get_simdat()
# remove climate stations that were based on the data till 2022
simdat <- subset(simdat, select = -c(WSTAT, WLAT, WLON, WHEIGHT, pdis, HEIDIFF))
# load and add climate station data for simulations till 2023
map_plot_to_climatestation <- read.table("data/zuordn_drought_dwd6123_4180_bwi3.txt", sep=";", header=TRUE)
simdat <- merge(simdat, map_plot_to_climatestation, by.x = "id2", by.y = "plot")

#########################################################################
# Load tree data
wehamdata <- get_weham()

# Load simulation output, aka number of drought days
dwdall <- get_dwdall_2023()


wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete 

#########################################################################
# Do regression per Wuchsgebiet

# select wuchsgebiet
# for WG 5, the mixed plots have only one value of nfk: there is a numerical stability
# issue when fitting the glm.
wg <- 12 #TODO check if this is correct -> is there a Wuchsgebiet 0? -> index and Wuchsgebiet are not the same

# id (trae) of plots in this wg
plot_ids <- simdat$id[simdat$wgeb == wgebv[wg]] 
# tree data for the WG. Ba3 is tree species
tmp.weham <- subset(wehamdata, id %in% plot_ids & !is.na(Ba3))

# Get elevation for plots
idx_plots <- match(plot_ids,tmp.weham$id) # first occurrence
elevation <- tmp.weham$Hoehe3[idx_plots]
elevation_df <- data.frame(plot_id=plot_ids, elevation=elevation)

# split by tree species, group by plot
nb_weham <- tmp.weham %>% filter(Ba3 < 100) %>% group_by(id)
lb_weham <- tmp.weham %>% filter(Ba3 >= 100) %>% group_by(id)
nl_weham <- tmp.weham %>% group_by(id)

nb_weham_dplyr <- tmp.weham %>% dplyr::filter(Ba3 < 100)
nb_weham_stats <- tmp.weham %>% dplyr::filter(Ba3 < 100)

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

# dataframe with stand info: one row is one plot in one year; both tree types
xdf <- data.frame(
  year = rep(seq(1961, 2023), length(plot_ids)),
  trae = rep(plot_ids, each=63)
)
# add age column -- here add two instead, one for N, one for L
xdf <- left_join(xdf, alterNB %>% rename(age_nb = age), join_by(trae == id))
xdf <- left_join(xdf, alterLB %>% rename(age_lb = age), join_by(trae == id))
# add columns with proportions
xdf <- left_join(xdf, gfantNB, join_by(trae == id))
xdf <- left_join(xdf, gfantLB, join_by(trae == id))
# add gf (basal area) columns
xdf <- left_join(xdf, gfAL, join_by(trae == id)) %>% rename(basal_area = area)
# add elevation
xdf <- left_join(xdf, elevation_df, join_by(trae==plot_id))

# Dataframe with climate variables
climxdf <-
  data.frame(
    year = rep(seq(1961, 2023), length(plot_ids)),
    traid = rep(plot_ids, each = 63)
  ) %>% 
  inner_join(dplyr::select(simdat, id, WSTAT), join_by(traid == id)) %>%
  inner_join(dplyr::select(climdwd_df, MAT, MAP, vegKWB, gdd5, vegP, year, WSTAT), by=c("year", "WSTAT"))

# Merge stand and climate variables
inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))

##########################################################################################
# dataframe with dpaw40 and rootnfk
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
)
inydf <- inner_join(inydf, dplyr::select(simdat, id, rootNFK), join_by(plot_id==id)) %>% 
  rename(nfk = rootNFK)
inydf <- inner_join(inydf, drall, join_by(plot_id==plot_id, year==year))

# merge dataframes
inalldf <- merge(inxdf, inydf, by.x = c("trae", "year"), by.y = c("plot_id", "year"))

# end data preprocessing
###################################################################################
# models

# model for mixed use plots
covar <- c('age_nb', 'age_lb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
df_both <- na.omit(inalldf)
dr <- df_both$dr
X_both <- scale(dplyr::select(df_both, covar))
glm_both <- glm.nb(dr ~ age_nb + age_lb + prop_nb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area, 
                   data=data.frame(X_both))

# only N
covar <- c('age_nb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area','vegP','elevation')
df_n <- na.omit(
  dplyr::select(inalldf[is.na(inalldf$prop_lb), ],
         -prop_lb, -age_lb)
)
dr <- df_n$dr
X_n <- scale(dplyr::select(df_n, covar))

#glm_n <- glm(dr ~ age_nb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
#  family=poisson,
#  data=data.frame(X_n))

glm_n <- glm.nb(
  dr ~ age_nb + MAT + vegKWB + gdd5 + nfk + basal_area + vegP + elevation, #without MAP
  data=data.frame(X_n)
)

#glm_n <- zeroinfl(dr ~ age_nb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
#                  data = data.frame(X_n), dist = "negbin")


# only L
covar <- c('age_lb', 'prop_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area','vegP','elevation')
df_l <- na.omit(
  dplyr::select(inalldf[is.na(inalldf$prop_nb), ],
         -prop_nb, -age_nb)
)
dr <- df_l$dr
X_l <- scale(dplyr::select(df_l, covar))
glm_l <- glm.nb(
  dr ~ age_lb + MAT + vegKWB + gdd5 + nfk + basal_area + vegP + elevation, #without MAP
  data=data.frame(X_l)
)

#glm_l <- zeroinfl(dr ~ age_lb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
#               data = data.frame(X_l), dist = "negbin")


#exp(glm_both$coefficients)
#exp(glm_n$coefficients)
#exp(glm_l$coefficients)
################################
# Do some testing, apply models to the plots in the Wuchsgebiet

covars_mixed <- c('age_nb', 'age_lb','prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
input_data_mixed <- as.data.frame(scale(select(inalldf, covars_mixed)))
inalldf$dr_both_pred <- exp(predict(glm_both,input_data_mixed))

covars_n <- c('age_nb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area') 
input_data_n <- as.data.frame(scale(select(inalldf, covars_n))) #TODO why does this work if prop_nb is always 1?
inalldf$dr_n_pred <- exp(predict(glm_n,input_data_n))

covars_l <- c('age_lb', 'prop_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
input_data_l <- as.data.frame(scale(select(inalldf, covars_l)))
inalldf$dr_l_pred <- exp(predict(glm_l,input_data_l))

inalldf$dr_both_fit <- exp(predict(glm_both))
#inalldf$dr_n_fit <- exp(predict(glm_n))
#inalldf$dr_l_fit <- exp(predict(glm_l))


inalldf_2018_predfit <- inalldf[inalldf$year==2018,]
inalldf_2002_predfit <- inalldf[inalldf$year==2002,]
inalldf_2003_predfit <- inalldf[inalldf$year==2003,]


only_l <- inalldf_2003_predfit[inalldf_2003_predfit$prop_lb==1.0,]
hist(only_l$dr - only_l$dr_l_pred)

############################################################
# Make some figures

inalldf_2018 <- inalldf[inalldf$year==2018,]

inalldf_2018$prop_lb[which(inalldf_2018$prop_nb==1.0)] <- 0.0
inalldf_2018$prop_nb[which(inalldf_2018$prop_lb==1.0)] <- 0.0

inalldf_2018$age_nb[which(is.na(inalldf_2018$age_nb))] <- inalldf_2018$age_lb[which(is.na(inalldf_2018$age_nb))]
inalldf_2018$age_lb[which(is.na(inalldf_2018$age_lb))] <- inalldf_2018$age_nb[which(is.na(inalldf_2018$age_lb))]



covars_mixed <- c('age_nb', 'age_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
input_data_mixed <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_mixed)))

df_percentages <- as.data.frame(seq(0.05, 0.95, 0.05))
names(df_percentages) <- 'percentages_nb'

for (i in seq_along(df_percentages$percentages_nb)) {
  print(df_percentages$percentages_nb[i])
  input_data_mixed$prop_nb <- df_percentages$percentages_nb[i]
  inalldf_2018$dr_pred <- exp(predict(glm_both,input_data_mixed))
  
  df_percentages$dr_pred[i] <- mean(inalldf_2018$dr_pred) # do weighted mean with repha?
}



covars_n <- c('age_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
input_data_n <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_n)))
input_data_n$prop_nb <- 1.0
inalldf_2018$dr_pred <- exp(predict(glm_n,input_data_n))


df_percentages <- rbind(df_percentages, c(1.0, mean(inalldf_2018$dr_pred)))


covars_l <- c('age_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
input_data_l <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_l)))
input_data_l$prop_lb <- 1.0 #is this correct now?
inalldf_2018$dr_pred <- exp(predict(glm_l,input_data_l))

df_percentages <- rbind(df_percentages, c(0.0, mean(inalldf_2018$dr_pred)))




