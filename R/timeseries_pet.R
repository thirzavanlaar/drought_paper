rm(list=ls())

simdat<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
simdat<-simdat[order(simdat$id2),]

#library(Kendall)
#library(RColorBrewer)
#library(caTools)
library(ggplot2)

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#4CAF50", yellow = '#ffa500', red='#bf0000' )

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

# load data


pet_gfdl_126 <- readRDS("data/pet_values/ssp126_GFDL-ESM4_pet.rds")

get_avg_germany <- function(dataset) {
  avg_scen <- rep(NA, times=length(dataset[[1]]))
  for (i in seq(1,length(dataset[[1]]))) { #loop over all timesteps
    all_vals <- sapply(dataset, '[[', i)
    spatial_avg <- mean(all_vals, na.rm=T)
    avg_scen[i] <- spatial_avg
  }
  return(avg_scen)
}




scenarios <- all_pet_files[]


get_name <- function(x) {
  name <- strsplit(x, "[_]")[[1]][1]
  return(name)
}

all_names <- sapply(all_pet_files, get_name)



avg_scen <- rep(NA, times=length(pet_gfdl_126[[1]]))
for (i in seq(1,length(pet_gfdl_126[[1]]))) { #loop over all timesteps
  all_vals <- sapply(pet_gfdl_126, '[[', i)
  spatial_avg <- mean(all_vals, na.rm=T)
  avg_scen[i] <- spatial_avg
}





##################

all_pet_files <- list.files("data/pet_values")

models <- c("gfdl", "ipsl", "mpi", "mri", "uke")

all_data <- data.frame(matrix(ncol=20,nrow=31046, dimnames=list(NULL, all_pet_files[6:length(all_pet_files)])))



for (file in all_pet_files[6:length(all_pet_files)]) {
  print(file)
  pet_file <- readRDS(paste0("data/pet_values/",file))
  avg_germany <- get_avg_germany(pet_file)
  if (length(avg_germany)==31046) {
    all_data[, file] <- avg_germany
  } else {
    print('length is different!')
    print(length(avg_germany))
  }
  
}






ssp126_data <- data.frame(ssp126_gfdl, ssp126_ipsl, ssp126_mpi, ssp126_mri, ssp126_uke)
colnames(ssp126_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp126_data$maximum <- apply(ssp126_data, 1, max, na.rm=TRUE)
ssp126_data$minimum <- apply(ssp126_data, 1, min, na.rm=TRUE)




#################################################################

#############################################################################################################################
# make dfs with timeseries

# ssp126
ssp126_data <- data.frame(ssp126_gfdl, ssp126_ipsl, ssp126_mpi, ssp126_mri, ssp126_uke)
colnames(ssp126_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp126_data$maximum <- apply(ssp126_data, 1, max, na.rm=TRUE)
ssp126_data$minimum <- apply(ssp126_data, 1, min, na.rm=TRUE)

# ssp245
ssp245_data <- data.frame(ssp245_gfdl, ssp245_ipsl, ssp245_mpi, ssp245_mri, ssp245_uke)
colnames(ssp245_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp245_data$maximum <- apply(ssp245_data, 1, max, na.rm=TRUE)
ssp245_data$minimum <- apply(ssp245_data, 1, min, na.rm=TRUE)

# ssp370
ssp370_data <- data.frame(ssp370_gfdl, ssp370_ipsl, ssp370_mpi, ssp370_mri, ssp370_uke)
colnames(ssp370_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp370_data$maximum <- apply(ssp370_data, 1, max, na.rm=TRUE)
ssp370_data$minimum <- apply(ssp370_data, 1, min, na.rm=TRUE)

# ssp585
ssp585_data <- data.frame(ssp585_gfdl, ssp585_ipsl, ssp585_mpi, ssp585_mri, ssp585_uke)
colnames(ssp585_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp585_data$maximum <- apply(ssp585_data, 1, max, na.rm=TRUE)
ssp585_data$minimum <- apply(ssp585_data, 1, min, na.rm=TRUE)

# historical
hist_data <- data.frame(hist_gfdl, hist_ipsl, hist_mpi, hist_mri, hist_uke)
colnames(hist_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
hist_data$maximum <- apply(hist_data, 1, max, na.rm=TRUE)
hist_data$minimum <- apply(hist_data, 1, min, na.rm=TRUE)

#write.table(obsclim_data, "obsclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(counterclim_data, "counterclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(dwd_data, "dwd.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(hist_data, "historical.txt", quote=FALSE, row.names = FALSE, sep=",")




#################################################################################################################################
### Make figure 

x_axis1 <- 1901:2014
x_axis2 <- 2015:2099

png("figures_timeseries/timeseries_projection.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2099,1901:2099,type="n",ylim=c(0,200),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F)
axis(1)
axis(2)

# historical:
polygon(c(x_axis1, rev(x_axis1)), c(hist_data$maximum, rev(hist_data$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
#polygon(c(x_axis1, rev(x_axis1)), c(obsclim_data$maximum, rev(obsclim_data$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
# SSPs:
polygon(c(x_axis2, rev(x_axis2)), c(ssp585_data$maximum, rev(ssp585_data$minimum)),lty=0, density=-1,col = col2alpha(mycols['red'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(ssp370_data$maximum, rev(ssp370_data$minimum)),lty=0, density=-1,col = col2alpha(mycols['orange'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(ssp245_data$maximum, rev(ssp245_data$minimum)),lty=0, density=-1,col = col2alpha(mycols['yellow'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(ssp126_data$maximum, rev(ssp126_data$minimum)),lty=0, density=-1,col = col2alpha(mycols['green'], 0.5))
# DWD:
lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)

abline(h=(seq(0,200,25)), col="lightgray", lty="dotted")
abline(v=(seq(1900,2100,25)), col="lightgray", lty="dotted")

legend(1900,200,c("Historical","SSP126","SSP245","SSP370","SSP585","DWD"),
       pch=c(15,15, 15, 15, 15, NA),
       col=c(col2alpha(mycols['lightblue'], 0.5),col2alpha(mycols['green'], 0.5),col2alpha(mycols['yellow'], 0.5),col2alpha(mycols['orange'], 0.5),col2alpha(mycols['red'], 0.5),"black"),
       lty=c(NA,NA,NA,NA,NA,2),
       lwd = c(NA,NA,NA,NA,NA,2),
       bty="n",
       pt.cex = 2,
       cex=0.8)
dev.off()


