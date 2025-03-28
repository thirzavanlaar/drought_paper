

#library(MASS)
#library(pscl)
library(dplyr)
library(magrittr)

get_simdat <- function() {
  climsoil <- read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  simdat <- climsoil[order(climsoil$id2),]
  
  # remove climate stations that were based on the data till 2022
  simdat <- subset(simdat, select = -c(WSTAT, WLAT, WLON, WHEIGHT, pdis, HEIDIFF))
  # load and add climate station data for simulations till 2023
  map_plot_to_climatestation <- read.table("data/zuordn_drought_dwd6123_4180_bwi3.txt", sep=";", header=TRUE)
  simdat <- merge(simdat, map_plot_to_climatestation, by.x = "id2", by.y = "plot")
  
  return(simdat)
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

get_climdwd_df <- function() {
  # Read and preprocess climate data
  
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
  
  return(climdwd_df)
}


#########################################################################



#wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete 

#########################################################################
data_wuchsgebiet <- function(wg, simdat, wehamdata, dwdall, climdwd_df) {
  # Do regression per Wuchsgebiet
  
  #TODO check if wg is correct -> is there a Wuchsgebiet 0? -> index and Wuchsgebiet are not the same
  wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete 
  
  # id (trae) of plots in this wg
  plot_ids <- simdat$id[simdat$wgeb == wgebv[wg]] 
  # tree data for the WG. Ba3 is tree species
  tmp.weham <- subset(wehamdata, id %in% plot_ids & !is.na(Ba3))
  
  # Get elevation for plots
  idx_plots <- match(plot_ids,tmp.weham$id) # first occurrence
  elevation <- tmp.weham$Hoehe3[idx_plots]
  elevation_df <- data.frame(plot_id=plot_ids, elevation=elevation)
  
  # split by tree species, group by plot
  nb_weham <- tmp.weham %>% dplyr::filter(Ba3 < 100) %>% group_by(id)
  lb_weham <- tmp.weham %>% dplyr::filter(Ba3 >= 100) %>% group_by(id)
  nl_weham <- tmp.weham %>% group_by(id)
  
  # basal area
  gfNB <- nb_weham %>% dplyr::summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  gfLB <- lb_weham %>% dplyr::summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  
  # average age nadel and laub:
  alterNB <- nb_weham %>% dplyr::summarise(age = mean(Al_ba3, na.rm=T))
  alterLB <- lb_weham %>% dplyr::summarise(age = mean(Al_ba3, na.rm=T))

  # basal area all (?): this does not count plots twice if they appear in both categories
  gfAL <-  tmp.weham %>% group_by(id) %>%
    dplyr::summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  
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
  xdf <- left_join(xdf, alterNB %>% dplyr::rename(age_nb = age), join_by(trae == id))
  xdf <- left_join(xdf, alterLB %>% dplyr::rename(age_lb = age), join_by(trae == id))
  # add columns with proportions
  xdf <- left_join(xdf, gfantNB, join_by(trae == id))
  xdf <- left_join(xdf, gfantLB, join_by(trae == id))
  # add gf (basal area) columns
  xdf <- left_join(xdf, gfAL, join_by(trae == id)) %>% dplyr::rename(basal_area = area)
  # add elevation
  xdf <- left_join(xdf, elevation_df, join_by(trae==plot_id))
  
  # Dataframe with climate variables
  climxdf <-
    data.frame(
      year = rep(seq(1961, 2023), length(plot_ids)),
      traid = rep(plot_ids, each = 63)
    ) %>% 
    inner_join(dplyr::select(simdat, id, WSTAT), join_by(traid == id)) %>%
    inner_join(dplyr::select(climdwd_df, MAT, MAP, vegKWB, gdd5, vegP, syear, WSTAT), by=c("year", "WSTAT"))
  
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
    dplyr::rename(nfk = rootNFK)
  inydf <- inner_join(inydf, drall, join_by(plot_id==plot_id, year==year))
  
  # merge dataframes
  inalldf <- merge(inxdf, inydf, by.x = c("trae", "year"), by.y = c("plot_id", "year"))
  
  return(inalldf)
}

###################################################################################
# models

get_glm_n <- function(inalldf) {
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
  
  return(glm_n)
}


get_glm_l <- function(inalldf) {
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
  
  
  return(glm_l)
}





