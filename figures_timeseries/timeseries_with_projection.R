rm(list=ls())
#setwd("/home/thirza/Documents/Waldspektrum/drought_paper/drought_paper/figures_timeseries")
simdat<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
simdat<-simdat[order(simdat$id2),]

library(Kendall)
library(RColorBrewer)
library(caTools)

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#4CAF50", yellow = '#ffa500', red='#bf0000' )

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

#loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
dwd1<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
dwd2<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
dwd3<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
dwd4<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
dwd5<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
dwd6<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
dwd7<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
dwdall<-cbind(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
dwdweimean<-apply(dwdall*matrix(rep(simdat$repha,length(dwdall[,1])),nrow = length(dwdall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)
rm(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)

#################################################################
# Load future data

file_endings = c("1_7000.rds","7001_14000.rds","14001_21000.rds","21001_28000.rds","28001_35000.rds","35001_42000.rds","42001_48503.rds")

get_data <- function(folder, file_start) {
  data_all = c()
  for (ending in file_endings){
    data = readRDS(paste0(folder, file_start, ending))
    data_all = cbind(data_all, data)
  }
  mean_of_plots = apply(data_all*matrix(rep(simdat$repha,length(data_all[,1])),nrow = length(data_all[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)
}

ssp126_gfdl <- get_data("../data/ssp126_gfdl/","outlist_day40_")
ssp245_gfdl <- get_data("../data/ssp245_gfdl/","outlist_day40_")
ssp370_gfdl <- get_data("../data/ssp370_gfdl/","outlist_day40_")
ssp585_gfdl <- get_data("../data/ssp585_gfdl/","outlist_day40_")

ssp126_ipsl <- get_data("../data/ssp126_ipsl/","outlist_day40_")
ssp245_ipsl <- get_data("../data/ssp245_ipsl/","outlist_day40_")
ssp370_ipsl <- get_data("../data/ssp370_ipsl/","outlist_day40_")
ssp585_ipsl <- get_data("../data/ssp585_ipsl/","outlist_day40_")

ssp126_mri <- get_data("../data/ssp126_mri/","outlist_day40_")
ssp245_mri <- get_data("../data/ssp245_mri/","outlist_day40_")
ssp370_mri <- get_data("../data/ssp370_mri/","outlist_day40_")
ssp585_mri <- get_data("../data/ssp585_mri/","outlist_day40_")

ssp126_mpi <- get_data("../data/ssp126_mpi/","outlist_day40_")
ssp245_mpi <- get_data("../data/ssp245_mpi/","outlist_day40_")
ssp370_mpi <- get_data("../data/ssp370_mpi/","outlist_day40_")
ssp585_mpi <- get_data("../data/ssp585_mpi/","outlist_day40_")

ssp126_uke <- get_data("../data/ssp126_uke/","outlist_day40_")
ssp245_uke <- get_data("../data/ssp245_uke/","outlist_day40_")
ssp370_uke <- get_data("../data/ssp370_uke/","outlist_day40_")
ssp585_uke <- get_data("../data/ssp585_uke/","outlist_day40_")

hist_gfdl <- get_data("../data/hist_gfdl/","outlist_day40_")
hist_ipsl <- get_data("../data/hist_ipsl/","outlist_day40_")
hist_mri <- get_data("../data/hist_mri/","outlist_day40_")
hist_mpi <- get_data("../data/hist_mpi/","outlist_day40_")
hist_uke <- get_data("../data/hist_uke/","outlist_day40_")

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


