#----------------------------------------------------------------------#
# This script tries to reconcile Figure 1 d)  from Gutsch et al. 
#---------------------------------------------------------------------#

rm(list = ls())

#-----------------#
#### libraries ####
#-----------------#

library(terra)
library(ggplot2)
library(RColorBrewer)
library(sf)

#------------------------------#
#### parameters and vectors ####
#------------------------------#

models <- c( "20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")


draw_key_polygon3 <- function(data, params, size) {
  lwd <- min(data$size, min(size) / 4)
  
  grid::rectGrob(
    width = grid::unit(0.6, "npc"),
    height = grid::unit(0.6, "npc"),
    gp = grid::gpar(
      col = data$colour,
      fill = alpha(data$fill, data$alpha),
      lty = data$linetype,
      lwd = lwd * .pt,
      linejoin = "mitre"
    ))
}

#-------------------#
#### script ####
#-------------------#

#--------------------#
#figure d) --> Map with attributed number of forest drought days for the exceptional drought year 2018 
#              aggregated on forest growing regions on the base of the simulation runs with the four climate data sets 
#              (obsclim-cntclim)
#-------------------#
m=1

#obsclim 
obsclim_data <- list()

for (m in 1:length(models)) {
  m<-1
  obsclim_list <- list.files(paste0("../data/obsclim", models[m]), full.names =TRUE)
  obsclim_list <- str_sort(obsclim_list, numeric = TRUE)

  files.list <- list()
  for (i in 1:length(obsclim_list)) {
    raw <- as.data.frame(readRDS(obsclim_list[i]))
    subset_raw <- raw[115:119,] # to get average over 2015-2019
    raw <- as.data.frame(colMeans(subset_raw[sapply(subset_raw, is.numeric)]))
    raw <- t(raw)
    colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
    raw <- t(raw)
    raw <- data.frame(names = row.names(raw), raw)
    colnames(raw) <- c("names", "X118")
    files.list[[i]] <-raw
  }

  files.list <- ldply(files.list)
  files.list$model <- models[m]
  obsclim_data[[m]] <- files.list
}
###################3
# testing
  
  # original
  #raw <- readRDS(obsclim_list[i])
  #raw1 <- as.data.frame(raw)
  #raw2 <- raw1[118,]
  #subset_raw <- raw[118]
  #raw <- colMeans(subset_raw[sapply(subset_raw, is.numeric)]) # average over 2015-2019
  #colnames(raw2) <- seq(1+7000*(i-1),length(raw2)+7000*(i-1),1)
  #raw3 <- t(raw2)
  #raw4 <- data.frame(names = row.names(raw3), raw3)
  #files.list[[i]] <-raw4
  
  
  
  
######################  
  
obsclim_data <- ldply(obsclim_data)
obsclim_mean <- obsclim_data %>% 
  group_by(names) %>% 
  dplyr::summarise(mean_Dpaw = mean(X118, na.rm = TRUE))


#counterclim

counterclim_data <- list()
for (m in 1:length(models)) {
  counterclim_list <- list.files(paste0("../data/counterclim", models[m]), full.names =TRUE)
  counterclim_list <- str_sort(counterclim_list, numeric = TRUE)
  files.list <- list()
  for (i in 1:length(counterclim_list)) {
    raw <- as.data.frame(readRDS(counterclim_list[i]))
    subset_raw <- raw[115:119,] # to get average over 2015-2019
    raw <- as.data.frame(colMeans(subset_raw[sapply(subset_raw, is.numeric)]))
    raw <- t(raw)
    colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
    raw <- t(raw)
    raw <- data.frame(names = row.names(raw), raw)
    colnames(raw) <- c("names", "X118")
    files.list[[i]] <-raw
  }
  
  files.list <- ldply(files.list)
  files.list$model <- models[m]
  counterclim_data[[m]] <- files.list
}

counterclim_data <- ldply(counterclim_data)
counterclim_mean <- counterclim_data %>% 
  group_by(names) %>% 
  dplyr::summarise(mean_Dpaw = mean(X118, na.rm = TRUE))

obscount_data <- merge(obsclim_mean, counterclim_mean, by = "names")
colnames(obscount_data) <- c("names", 'obsclim','countclim')
obscount_data$diff <- obscount_data$obsclim - obscount_data$countclim
#--------------------------------------#
# import map of Germany and merge data #
#--------------------------------------#

shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")
repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
b3_ecke_raum <- read.csv("figures_recreation_max/data/input_data/b3_ecke_raum.csv") #data from NFI 

#merge repha and data 
df <- merge(obscount_data, repha, by.x = "names", by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
b3_ecke_raum$Wb <- gsub('.{2}$', '', b3_ecke_raum$Wb)
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df$diff <- as.numeric(df$diff)

#build weighted mean for each forest growing area 
df <- df %>% 
  group_by(Wb) %>%
  summarize(diff = weighted.mean(diff, repha, na.rm = TRUE))

shp_growth_area_merged <- merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 
shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
#----------------#
#### plotting ####
#----------------#
colours_for_plot <- c("#FAFAFA", "#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")


ggplot(data = shp_growth_area_mergeddata)+
geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 40), 
                    n.breaks = 8, 
                    name = expression(paste("[ days x year"^"-1"," ]"))) + 
  theme_classic(base_size = 14) + 
  theme(axis.text = element_text(size = 11, colour = "black"), 
        legend.text = element_text(size = 12, colour = "black"), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA))




  