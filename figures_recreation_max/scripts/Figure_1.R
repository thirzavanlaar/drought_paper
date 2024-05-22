#----------------------------------------------------------------------#
# This script tries to reconcile Figure 1 b)  from Gutsch et al. 
#---------------------------------------------------------------------#

rm(list = ls())

#-----------------#
#### libraries ####
#-----------------#

library(terra)
library(ggplot2)
library(plyr)
library(dplyr)
library(reshape2)
library(stringr)
library(tidyterra)
library(RColorBrewer)

#------------------------------#
#### parameters and vectors ####
#------------------------------#

models <- c("20CRv3", "20CRv3-ERA5", "20CRv3-W5E5", "GSWP3-W5E5")



#-------------------#
#### script ####
#-------------------#

#--------------------#
#figure b) --> data from DWD for the period 1961-1990 
#-------------------#



filelist <- list.files("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/Dpaw40/DWD", full.names =TRUE)
filelist <- str_sort(filelist, numeric = TRUE)

files.list <- list()
for (i in 1:length(filelist)) {
    raw <- readRDS(filelist[i])
    raw <- as.data.frame(raw)
    colnames(raw) <- seq(1+7000*(i-1),length(raw)+7000*(i-1),1)
    raw <- raw[1:30,]
    means <- matrix(NA, nrow = ncol(raw), ncol = 2)
    means[,1] <- colnames(raw)
    means[,2]  <- colMeans(raw, na.rm = TRUE)
    files.list[[i]] <- means
}

files.list <- ldply(files.list)
  
colnames(files.list) <- c("traeck", "mean_Dpaw40")

#------------------------#
# import forest growing area 
#------------------------#

shp_growth_area <- vect("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/input_data/wuchsgebiete_shp/wuchsgebiete_2011.shp")
repha <- read.csv("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/input_data/repha_new.csv")
#growth_area <- read.csv("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/input_data/wuchsgebiete_2011.csv")
b3_ecke_raum <- read.csv("C:/Users/maxto/Desktop/Hiwi-Arbeit/drought/data/input_data/b3_ecke_raum.csv") #data from NFI 


#merge repha and data 
df <- merge(files.list, repha, by.x = "traeck", by.y = "standid_bwi", all.x = TRUE)
plots <- df$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
b3_ecke_raum$Wb <- gsub('.{2}$', '', b3_ecke_raum$Wb)
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)


#merge df with traeck_wb 
df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
df <- subset(df, standid_old %in% plots)
df$mean_Dpaw40 <- as.numeric(df$mean_Dpaw40)

#build weighted mean for each forest growing area 
df <- df %>% 
  group_by(Wb) %>%
  summarize(mean_Dpaw40 = weighted.mean(mean_Dpaw40, repha, na.rm = TRUE))


shp_growth_area <- merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 

#------------------#
#### final plot #### 
#------------------#

colours_for_plot <- c("#141899","#9ECCF2","#E09282","#B31310")

ggplot(shp_growth_area)+ 
  geom_spatvector(aes(fill = mean_Dpaw40))+ 
  #scale_fill_binned()+
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 80)) + 
  theme_classic() + 
  theme(legend.title = element_blank())
