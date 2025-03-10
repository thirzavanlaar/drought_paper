rm(list=ls())

library(dplyr)
library(MASS)
library(broom)
library(ggplot2)
library(cowplot)
library(ggtext)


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

anova_all <- data.frame(
  wg=wgebv,
  Fvalue=0,
  pvalue=0)


for (wg in seq(1,89)) {
  print(wg)
#wg <- 50 #TODO check if this is correct -> is there a Wuchsgebiet 0? -> index and Wuchsgebiet are not the same

# id (trae) of plots in this wg
plot_ids <- simdat$id[simdat$wgeb == wgebv[wg]] 
# tree data for the WG. Ba3 is tree species
tmp.weham <- subset(wehamdata, id %in% plot_ids & !is.na(Ba3))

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

# merge dataframes
inalldf <- merge(xdf, drall, by.x = c("trae", "year"), by.y = c("plot_id", "year"))

##########################################################################################
# Prep for Anova

inalldf$prop_lb[which(inalldf$prop_nb==1.0)] <- 0.0
inalldf$prop_nb[which(inalldf$prop_lb==1.0)] <- 0.0
inalldf_anova <- inalldf[inalldf$prop_nb==1.0 | inalldf$prop_nb==0.0,]

aov.model <- aov(inalldf_anova$dr ~ inalldf_anova$prop_nb)
summary(aov.model)

fit = tidy(aov.model)

anova_all$Fvalue[anova_all$wg==wg] <- fit$statistic[1]
anova_all$pvalue[anova_all$wg==wg] <- fit$p.value[1]

}

anova_all$significant[anova_all$pvalue<0.05] <- TRUE

write.csv(anova_all, "data/anova_significance.csv", row.names=FALSE)

#ifelse(anova_all$pvalue<0.05, anova_all$significant <- TRUE, anova_all$significant <- FALSE)

##########################################################################################

calculate_b3_ecke_raum <- function() {
  b3_ecke_raum <- read.csv("figures_recreation_max/data/input_data/b3_ecke_raum.csv") #data from NFI 
  b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
  b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
  #b3_ecke_raum$Wb <- as.integer(gsub('.{2}$', '', b3_ecke_raum$Wb))
  b3_ecke_raum$Wb <- as.integer(gsub('.{2}$', '', b3_ecke_raum$Wb))
  #b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)
  
  return(b3_ecke_raum)
}



shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")
repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")

#merge repha and data 
var_to_merge <- 'significant'
input_data <- anova_all
var_out <- 'significant'

df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
b3_ecke_raum <- subset(tar_read(b3_ecke_raum), traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df[[var_out]] <- as.numeric(df[[var_out]])

#build weighted mean for each forest growing area 
#df <- df %>% 
#  group_by(Wb) %>%
#  dplyr::summarize(var_of_interest = weighted.mean(!! sym(var_out), repha, na.rm = TRUE))
#colnames(df) <- c("Wb", var_out)

shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "wg") 
#shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)




p_anova <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = significant)) 



# png("_targets/user/figures/significance_anova.png",width=15,height=10,units="cm",res=300)
# plot_grid(p_anova,
#           labels = 'AUTO',
#           hjust = 0, vjust = 1)
# dev.off()

  
  



