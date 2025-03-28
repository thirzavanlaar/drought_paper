rm(list=ls())

library(dplyr)
library(MASS)
library(pscl)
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

get_data <- function(wg) {
  print(wg)
  #wg <- 13 #TODO check if this is correct -> is there a Wuchsgebiet 0? -> index and Wuchsgebiet are not the same
  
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
  
  
  # Dataframe with climate variables
  climxdf <-
    data.frame(
      year = rep(seq(1961, 2023), length(plot_ids)),
      traid = rep(plot_ids, each = 63)
    ) %>% 
    inner_join(dplyr::select(simdat, id, WSTAT), join_by(traid == id)) %>%
    inner_join(dplyr::select(climdwd_df, MAT, MAP, vegKWB, gdd5, year, WSTAT), by=c("year", "WSTAT"))
  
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
  
  return(inalldf)
}



# end data preprocessing
###################################################################################
# models

get_glm_n <- function(inalldf) {
  # only Nadel
  covar <- c('age_nb', 'prop_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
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
    dr ~ age_nb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
    data=data.frame(X_n)
  )
  
  #glm_n <- zeroinfl(dr ~ age_nb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
  #                  data = data.frame(X_n), dist = "negbin")
  
  return(glm_n)
}


get_glm_l <- function(inalldf) {
  # only L
  covar <- c('age_lb', 'prop_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
  df_l <- na.omit(
    dplyr::select(inalldf[is.na(inalldf$prop_nb), ],
                  -prop_nb, -age_nb)
  )
  dr <- df_l$dr
  X_l <- scale(dplyr::select(df_l, covar))
  
  glm_l <- glm.nb(
    dr ~ age_lb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
    data=data.frame(X_l)
  )
  
  #glm_l <- zeroinfl(dr ~ age_lb + MAT + MAP + vegKWB + gdd5 + nfk + basal_area,
  #               data = data.frame(X_l), dist = "negbin")
  
  return(glm_l)
}

############################################################
# Make some figures

#inalldf <- get_data(12)

#all_wg <- seq(1,88) #TODO change this by using nr of wuchsgebiete
all_wg <- seq(1,88) 
drop <- c(8, 72, 86, 87, 88)
conversion_2018 <- data.frame(
  wg=all_wg, 
  dr_n=0,
  dr_l=0)


avg_difference <- data.frame(
  year=seq(1961, 2023), #2023
  dr_n=0,
  dr_l=0,
  difference=0)



anova <- read.csv("data/anova_significance.csv")
anova$significant[is.na(anova$significant)] <- FALSE
anova$significant[anova$wg==72] <- FALSE # this one gives trouble
anova$significant[anova$wg==86] <- FALSE # this one gives trouble
anova$significant[anova$wg==87] <- FALSE # this one gives trouble
anova$significant[anova$wg==88] <- FALSE # this one gives trouble

anova[nrow(anova)+1,] <- c(13, 0, 0, FALSE) # why is 13 missing?
anova[nrow(anova)+1,] <- c(74, 0, 0, FALSE) # why is 13 missing?
anova[nrow(anova)+1,] <- c(21, 0, 0, FALSE) # why is 13 missing?
anova[nrow(anova)+1,] <- c(23, 0, 0, FALSE) # why is 13 missing?



# start loop:
for (year in avg_difference$year) {
  print(year)
  for (wg in all_wg) {
    print(wg)
    if (anova$significant[anova$wg==wg]) { #TODO still think about this index vs wg thing
      inalldf <- get_data(wg) #TODO this should not be in this loop -> make a list of dfs
      
      if (nrow(inalldf[inalldf$prop_nb==1.0 & !is.na(inalldf$prop_nb),]) > 2) {
        glm_n <- get_glm_n(inalldf)
      }
      
      if ((nrow(inalldf[inalldf$prop_lb==1.0 & !is.na(inalldf$prop_lb),])) > 2) {
        print('in the glm_l')
        glm_l <- get_glm_l(inalldf)
      } 
      
      
      # Only here there should be a loop over all the years
      # Predict dr for conversion
      inalldf_2018 <- inalldf[inalldf$year==year,]
      
      inalldf_2018$age_nb[which(is.na(inalldf_2018$age_nb))] <- inalldf_2018$age_lb[which(is.na(inalldf_2018$age_nb))]
      inalldf_2018$age_lb[which(is.na(inalldf_2018$age_lb))] <- inalldf_2018$age_nb[which(is.na(inalldf_2018$age_lb))]
      
      covars_n <- c('age_nb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
      input_data_n <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_n)))
      input_data_n$prop_nb <- 1.0
      inalldf_2018$dr_pred <- exp(predict(glm_n,input_data_n))
      dr_n_wg <- mean(inalldf_2018$dr_pred)
      
      covars_l <- c('age_lb', 'MAT', 'MAP', 'vegKWB', 'gdd5', 'nfk','basal_area')
      input_data_l <- as.data.frame(scale(dplyr::select(inalldf_2018, covars_l)))
      input_data_l$prop_lb <- 1.0 #is this correct now?
      inalldf_2018$dr_pred <- exp(predict(glm_l,input_data_l))
      dr_l_wg <- mean(inalldf_2018$dr_pred)
      
      conversion_2018[conversion_2018$wg==wg, 'dr_n'] <- dr_n_wg
      conversion_2018[conversion_2018$wg==wg, 'dr_l'] <- dr_l_wg
    } else {
      print('not significant')
      conversion_2018[conversion_2018$wg==wg, 'dr_n'] <- NA
      conversion_2018[conversion_2018$wg==wg, 'dr_l'] <- NA
      
    }
  }
  
  conversion_2018$difference <- conversion_2018$dr_n - conversion_2018$dr_l
  
  # average over Germany
  
  #avg_2018 <- mean(conversion_2018$difference, na.rm=TRUE)
  col_avg <- apply(conversion_2018, MARGIN=2, FUN=mean, na.rm=TRUE)
  
  avg_difference[avg_difference$year==year,][2:4] <- col_avg[2:4]
}

avg_difference_copy <- avg_difference
write.csv(avg_difference, "data/avg_difference.csv", row.names=FALSE)

avg_difference$difference[avg_difference$year==1981] <- NA
avg_difference$dr_n[avg_difference$year==1981] <- NA
avg_difference$dr_l[avg_difference$year==1981] <- NA
#plot(avg_difference$year, avg_difference$difference)

plot(1961:2023,1961:2023,type="n",ylim=c(0,70),xlab="year",ylab="predicted drought days",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(avg_difference$year, avg_difference$difference,lwd=0.5,col='blue')
lines(avg_difference$year, avg_difference$dr_n,lwd=1.0,col='darkgreen')
lines(avg_difference$year, avg_difference$dr_l,lwd=2.0,col="red")

legend(1960,75,c("difference","nadel","laub"),
       col=c("blue","darkgreen","red"),lty=c(1,1,1),lwd = c(2,2,2),bty="n",pt.cex = 2,cex=0.8)



plot(1961:2023,1961:2023,type="n",ylim=c(0,20),xlab="year",ylab="predicted drought days",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(avg_difference$year, avg_difference$difference,lwd=0.5,col='blue')

legend(1960,70,c("difference"),
       col=c("blue"),lty=c(1),lwd = c(2),bty="n",pt.cex = 2,cex=0.8)




#####################################################################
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
b3_ecke_raum <- calculate_b3_ecke_raum()

#merge repha and data 
var_to_merge <- 'dr_n'
input_data <- conversion_2018
var_out <- 'dr_n'

df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
#b3_ecke_raum <- subset(tar_read(b3_ecke_raum), traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df[[var_out]] <- as.numeric(df[[var_out]])


shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "wg") 
#shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
p_nadel <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = dr_n)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 50), 
                    n.breaks = 5) 

######################################
var_to_merge <- 'dr_l'
var_out <- 'dr_l'

df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
#b3_ecke_raum <- subset(tar_read(b3_ecke_raum), traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df[[var_out]] <- as.numeric(df[[var_out]])


shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "wg") 
#shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)


p_laub <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = dr_l)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 50), 
                    n.breaks = 5) 

###################################################################
######################################
var_to_merge <- 'difference'
var_out <- 'difference'

df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
#b3_ecke_raum <- subset(tar_read(b3_ecke_raum), traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df[[var_out]] <- as.numeric(df[[var_out]])


shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "wg") 
#shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)


p_difference <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = difference)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 20), 
                    n.breaks = 10) 


# png("_targets/user/figures/dr_predicted_1965.png",width=25,height=10,units="cm",res=300)
# plot_grid(p_nadel, p_laub, p_difference,
#           labels = 'AUTO', nrow=1,
#           hjust = 0, vjust = 1)
# dev.off()

############################################################
# Get goodness of fit and figure per wuchsgebiet

for (wg in all_wg) {
  print(wg)
  if (anova$significant[anova$wg==wg]) { #TODO still think about this index vs wg thing
    inalldf <- get_data(wg) #TODO this should not be in this loop -> make a list of dfs
    
    if (nrow(inalldf[inalldf$prop_nb==1.0 & !is.na(inalldf$prop_nb),]) > 2) {
      glm_n <- get_glm_n(inalldf)
    }
    
    if ((nrow(inalldf[inalldf$prop_lb==1.0 & !is.na(inalldf$prop_lb),])) > 2) {
      print('in the glm_l')
      glm_l <- get_glm_l(inalldf)
    } 
    
  } 
    
  
  
    
}

df_l$dr_fit <- predict(glm_l)

fit_wg <- tapply(df_l$dr_fit,df_l$year,mean,na.rm=T)





