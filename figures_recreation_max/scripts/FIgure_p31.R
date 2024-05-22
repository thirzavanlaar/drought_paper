#----------------------------------------------------------------------#
# This script tries to reconcile Figure on page 31  from Gutsch et al. 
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
  maxes <- matrix(NA, nrow = ncol(raw), ncol = 2)
  maxes[,1] <- colnames(raw)
  for (j in 1:ncol(raw)) {
    maxes[j,2]  <- ifelse(!all(is.na(raw[,j])), which.max(raw[,j]), NA)
  }
  files.list[[i]] <- maxes
}

files.list <- ldply(files.list)

colnames(files.list) <- c("traeck", "max_year_Dpaw40")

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
df$max_year_Dpaw40 <- as.numeric(df$max_year_Dpaw40)

#build weighted mean for each forest growing area 
df <- df %>% 
  group_by(Wb) %>%
  summarize(max_year_Dpaw40 = names(which.max(table(max_year_Dpaw40))))

df$max_year_Dpaw40 <- as.numeric(df$max_year_Dpaw40) + 1960

df$max_year_Dpaw40 <- as.character(df$max_year_Dpaw40)


shp_growth_area <- merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 

#------------------#
#### final plot #### 
#------------------#

colours_for_plot <- c("#141899","#9ECCF2","#E09282","#BDBB77", "#57755C", "#985FB3")

ggplot(shp_growth_area)+ 
  geom_spatvector(aes(fill = max_year_Dpaw40))+ 
  #scale_fill_binned()+
  scale_fill_manual(values = colours_for_plot) + 
  theme_classic() + 
  theme(legend.title = element_blank())
