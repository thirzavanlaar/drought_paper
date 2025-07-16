
repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")


values_fast_spruce <- tar_read(values_fast_spruce)
values_fast_pine <- tar_read(values_fast_pine)
values_fast_pinespruce <- tar_read(values_fast_pinespruce)


contribution_fast_pinespruce <- tar_read(contribution_fast_pinespruce)
contribution_fast_spruce <- tar_read(contribution_fast_spruce)
contribution_fast_pine <- tar_read(contribution_fast_pine)




#merge repha and data 
df_pine <- merge(contribution_fast_pine, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df_pine$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df_pine <- merge(df_pine, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)



#merge repha and data 
df_spruce <- merge(contribution_fast_spruce, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df_spruce$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df_spruce <- merge(df_spruce, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)


#merge repha and data 
df_pinespruce <- merge(contribution_fast_pinespruce, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
plots <- df_pinespruce$standid_old
b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)

#merge df with traeck_wb 
df_pinespruce <- merge(df_pinespruce, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)


###########################
# select plots in wuchsgebiet 1

df_pine_1 <- df_pine[df_pine['Wb']==1,]
df_spruce_1 <- df_spruce[df_spruce['Wb']==1,]
df_pinespruce_1 <- df_pinespruce[df_pinespruce['Wb']==1,]


############
# read files for conversion

conversion_spruce <- read.csv('data/input_conversion/df_fast_spruce_4.csv')
conversion_pinespruce <- read.csv('data/input_conversion/df_fast_pinespruce_4.csv')

########################################################
########################################################
########################################################
# Look into test output
climsoil<-read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
climsoil<-climsoil[order(climsoil$id2),]
dayvek<-seq(as.Date("1961/1/1"), as.Date("2023/12/31"), "days")
day<-as.integer(format(dayvek,format="%d"))
month<-as.integer(format(dayvek,format="%m"))
year<-as.integer(format(dayvek,format="%Y"))
year <- c(year) 

tsperc1 <- readRDS("test_combination/output_conversion/outlist_day_14001_21000.rds")
tsperc1_plot <- tsperc1[length(tsperc1)]
soilmm <- tsperc1_plot[[1]][-1,4] #buckroot

nfk <- climsoil$rootNFK[length(tsperc1)]
  
nd.below <- function(x){return(length(x[x<0.4*nfk]))}
dpaw40_conversion <- tapply(soilmm,year,nd.below)
  


tsperc1 <- readRDS("test_combination/output_noconversion/outlist_day_14001_21000.rds")
tsperc1_plot <- tsperc1[length(tsperc1)]
soilmm <- tsperc1_plot[[1]][-1,4] #buckroot

nfk <- climsoil$rootNFK[length(tsperc1)]

nd.below <- function(x){return(length(x[x<0.4*nfk]))}
dpaw40_noconversion <- tapply(soilmm,year,nd.below)

# long ones
tsperc1 <- readRDS("test_combination/output_noconversion_long/outlist_day_14001_21000.rds")
tsperc1_plots <- tsperc1[4470:4475]
soilmm <- tsperc1_plot[[1]][-1,4] #buckroot

nfk <- climsoil$rootNFK[length(tsperc1)]

nd.below <- function(x){return(length(x[x<0.4*nfk]))}
dpaw40_conversion <- tapply(soilmm,year,nd.below)


############################3
# new simulations

get_data <- function(folder, file_start) {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  file_endings <- c("1_7000.rds","7001_14000.rds","14001_21000.rds","21001_28000.rds","28001_35000.rds","35001_42000.rds","42001_48503.rds")
  
  data_all = c()
  for (ending in file_endings){
    print(paste0(folder, file_start, ending))
    data <- readRDS(paste0(folder, file_start, ending))
    data_all <- cbind(data_all, data)
  }
  return(data_all)
}

noconversion <- get_data('data/conversion_scenarios/test_noconversion/','outlist_day40_')
sameconversion <- get_data('data/conversion_scenarios/test_allsameconversion/','outlist_day40_')










