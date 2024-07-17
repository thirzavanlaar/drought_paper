rm(list=ls())
#setwd("/home/thirza/Documents/Waldspektrum/drought_paper/drought_paper/figures_timeseries")
simdat<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
simdat<-simdat[order(simdat$id2),]

str(simdat)

library(Kendall)
library(RColorBrewer)
library(caTools)


cols<-c("#1f77b4","#ff7f0e")

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#4CAF50")


col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

#loading weighted trota days (number days below 40% NFK)

#trotascen<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/simulated_trota_hist_fut_scen.rds")
#trota<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6122/allweightedmeanGER_obs_6122_nfk40.txt")


#4 counterfactuals
cf1<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_1_7000.rds")
cf2<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
cf3<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
cf4<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
cf5<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
cf6<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
cf7<-readRDS("../data/counterclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
str(cf1)
cfall<-cbind(cf1,cf2,cf3,cf4,cf5,cf6,cf7)
str(cfall)

cfweimean<-apply(cfall*matrix(rep(simdat$repha,length(cfall[,1])),nrow = length(cfall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfCRv3_W5E5_1<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_1_7000.rds")
cfCRv3_W5E5_2<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
cfCRv3_W5E5_3<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
cfCRv3_W5E5_4<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
cfCRv3_W5E5_5<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
cfCRv3_W5E5_6<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
cfCRv3_W5E5_7<-readRDS("../data/counterclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
cfallCRv3_W5E5<-cbind(cfCRv3_W5E5_1,cfCRv3_W5E5_2,cfCRv3_W5E5_3,cfCRv3_W5E5_4,cfCRv3_W5E5_5,cfCRv3_W5E5_6,cfCRv3_W5E5_7)
str(cfallCRv3_W5E5)
#cfweimeanCRv3_W5E5<-apply(cfallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3_W5E5<-apply(cfallCRv3_W5E5*matrix(rep(simdat$repha,length(cfallCRv3_W5E5[,1])),nrow = length(cfallCRv3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfCRv3_1<-readRDS("../data/counterclim20CRv3/outlist_day40_1_7000.rds")
cfCRv3_2<-readRDS("../data/counterclim20CRv3/outlist_day40_7001_14000.rds")
cfCRv3_3<-readRDS("../data/counterclim20CRv3/outlist_day40_14001_21000.rds")
cfCRv3_4<-readRDS("../data/counterclim20CRv3/outlist_day40_21001_28000.rds")
cfCRv3_5<-readRDS("../data/counterclim20CRv3/outlist_day40_28001_35000.rds")
cfCRv3_6<-readRDS("../data/counterclim20CRv3/outlist_day40_35001_42000.rds")
cfCRv3_7<-readRDS("../data/counterclim20CRv3/outlist_day40_42001_48503.rds")
cfallCRv3<-cbind(cfCRv3_1,cfCRv3_2,cfCRv3_3,cfCRv3_4,cfCRv3_5,cfCRv3_6,cfCRv3_7)
str(cfallCRv3)
#cfweimeanCRv3<-apply(cfallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanCRv3<-apply(cfallCRv3*matrix(rep(simdat$repha,length(cfallCRv3[,1])),nrow = length(cfallCRv3[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

cfGSWP3_W5E5_1<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_1_7000.rds")
cfGSWP3_W5E5_2<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
cfGSWP3_W5E5_3<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
cfGSWP3_W5E5_4<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
cfGSWP3_W5E5_5<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
cfGSWP3_W5E5_6<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
cfGSWP3_W5E5_7<-readRDS("../data/counterclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
cfallGSWP3_W5E5<-cbind(cfGSWP3_W5E5_1,cfGSWP3_W5E5_2,cfGSWP3_W5E5_3,cfGSWP3_W5E5_4,cfGSWP3_W5E5_5,cfGSWP3_W5E5_6,cfGSWP3_W5E5_7)
str(cfallGSWP3_W5E5)
#cfweimeanGSWP3_W5E5<-apply(cfallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
cfweimeanGSWP3_W5E5<-apply(cfallGSWP3_W5E5*matrix(rep(simdat$repha,length(cfallGSWP3_W5E5[,1])),nrow = length(cfallGSWP3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)


#4 obsclim
obs1<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_1_7000.rds")
obs2<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_7001_14000.rds")
obs3<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_14001_21000.rds")
obs4<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_21001_28000.rds")
obs5<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_28001_35000.rds")
obs6<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_35001_42000.rds")
obs7<-readRDS("../data/obsclim20CRv3-ERA5/outlist_day40_42001_48503.rds")
obsall<-cbind(obs1,obs2,obs3,obs4,obs5,obs6,obs7)
str(obsall)
#obsweimean<-apply(obsall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimean<-apply(obsall*matrix(rep(simdat$repha,length(obsall[,1])),nrow = length(obsall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsCRv3_W5E5_1<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_1_7000.rds")
obsCRv3_W5E5_2<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_7001_14000.rds")
obsCRv3_W5E5_3<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_14001_21000.rds")
obsCRv3_W5E5_4<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_21001_28000.rds")
obsCRv3_W5E5_5<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_28001_35000.rds")
obsCRv3_W5E5_6<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_35001_42000.rds")
obsCRv3_W5E5_7<-readRDS("../data/obsclim20CRv3-W5E5/outlist_day40_42001_48503.rds")
obsallCRv3_W5E5<-cbind(obsCRv3_W5E5_1,obsCRv3_W5E5_2,obsCRv3_W5E5_3,obsCRv3_W5E5_4,obsCRv3_W5E5_5,obsCRv3_W5E5_6,obsCRv3_W5E5_7)
str(obsallCRv3_W5E5)
#obsweimeanCRv3_W5E5<-apply(obsallCRv3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3_W5E5<-apply(obsallCRv3_W5E5*matrix(rep(simdat$repha,length(obsallCRv3_W5E5[,1])),nrow = length(obsallCRv3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsCRv3_1<-readRDS("../data/obsclim20CRv3/outlist_day40_1_7000.rds")
obsCRv3_2<-readRDS("../data/obsclim20CRv3/outlist_day40_7001_14000.rds")
obsCRv3_3<-readRDS("../data/obsclim20CRv3/outlist_day40_14001_21000.rds")
obsCRv3_4<-readRDS("../data/obsclim20CRv3/outlist_day40_21001_28000.rds")
obsCRv3_5<-readRDS("../data/obsclim20CRv3/outlist_day40_28001_35000.rds")
obsCRv3_6<-readRDS("../data/obsclim20CRv3/outlist_day40_35001_42000.rds")
obsCRv3_7<-readRDS("../data/obsclim20CRv3/outlist_day40_42001_48503.rds")
obsallCRv3<-cbind(obsCRv3_1,obsCRv3_2,obsCRv3_3,obsCRv3_4,obsCRv3_5,obsCRv3_6,obsCRv3_7)
str(obsallCRv3)
#obsweimeanCRv3<-apply(obsallCRv3*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanCRv3<-apply(obsallCRv3*matrix(rep(simdat$repha,length(obsallCRv3[,1])),nrow = length(obsallCRv3[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

obsGSWP3_W5E5_1<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_1_7000.rds")
obsGSWP3_W5E5_2<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_7001_14000.rds")
obsGSWP3_W5E5_3<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_14001_21000.rds")
obsGSWP3_W5E5_4<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_21001_28000.rds")
obsGSWP3_W5E5_5<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_28001_35000.rds")
obsGSWP3_W5E5_6<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_35001_42000.rds")
obsGSWP3_W5E5_7<-readRDS("../data/obsclimGSWP3-W5E5/outlist_day40_42001_48503.rds")
obsallGSWP3_W5E5<-cbind(obsGSWP3_W5E5_1,obsGSWP3_W5E5_2,obsGSWP3_W5E5_3,obsGSWP3_W5E5_4,obsGSWP3_W5E5_5,obsGSWP3_W5E5_6,obsGSWP3_W5E5_7)
str(obsallGSWP3_W5E5)
#obsweimeanGSWP3_W5E5<-apply(obsallGSWP3_W5E5*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
obsweimeanGSWP3_W5E5<-apply(obsallGSWP3_W5E5*matrix(rep(simdat$repha,length(obsallGSWP3_W5E5[,1])),nrow = length(obsallGSWP3_W5E5[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)

#loading DWD days (number days below 40% NFK)bwi3run/outlist_dwd6122_day40_",quv[i],".rds"
dwd1<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
dwd2<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
dwd3<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
dwd4<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
dwd5<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
dwd6<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
dwd7<-readRDS("../data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
str(dwd1)
dwdall<-cbind(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
str(dwdall)

#dwdweimean<-apply(dwdall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
dwdweimean<-apply(dwdall*matrix(rep(simdat$repha,length(dwdall[,1])),nrow = length(dwdall[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)



#loading DWD till 2023
dwd231<-readRDS("../data/dwd6123_bwi3/outlist_day40_1_7000.rds")
dwd232<-readRDS("../data/dwd6123_bwi3/outlist_day40_7001_14000.rds")
dwd233<-readRDS("../data/dwd6123_bwi3/outlist_day40_14001_21000.rds")
dwd234<-readRDS("../data/dwd6123_bwi3/outlist_day40_21001_28000.rds")
dwd235<-readRDS("../data/dwd6123_bwi3/outlist_day40_28001_35000.rds")
dwd236<-readRDS("../data/dwd6123_bwi3/outlist_day40_35001_42000.rds")
dwd237<-readRDS("../data/dwd6123_bwi3/outlist_day40_42001_48503.rds")
dwd23all<-cbind(dwd231,dwd232,dwd233,dwd234,dwd235,dwd236,dwd237)


#dwdweimean<-apply(dwdall*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
dwdweimean_23<-apply(dwd23all*matrix(rep(simdat$repha,length(dwd23all[,1])),nrow = length(dwd23all[,1]),byrow = T),1,sum,na.rm=T)/sum(simdat$repha)


#############################################################################################################################
# make dfs with timeseries

# obsclim
obsclim_data <- data.frame(obsweimean,c(obsweimeanCRv3_W5E5,NA,NA),c(obsweimeanGSWP3_W5E5,NA,NA),
      c(obsweimeanCRv3,NA,NA,NA,NA,NA,NA))
colnames(obsclim_data) <- c('obs-CRv3_ERA5', 'obs-CRv3_W5E5','obs-GSWP3_W5E5','obs-CRv3')
obsclim_data$maximum <- apply(obsclim_data, 1, max, na.rm=TRUE)
obsclim_data$minimum <- apply(obsclim_data, 1, min, na.rm=TRUE)

# counterclim
counterclim_data <- data.frame(cfweimean,c(cfweimeanCRv3_W5E5,NA,NA),c(cfweimeanGSWP3_W5E5,NA,NA),
                          c(cfweimeanCRv3,NA,NA,NA,NA,NA,NA))
colnames(counterclim_data) <- c('cf-CRv3_ERA5', 'cf-CRv3_W5E5','cf-GSWP3_W5E5','cf-CRv3')
counterclim_data$maximum <- apply(counterclim_data, 1, max, na.rm=TRUE)
counterclim_data$minimum <- apply(counterclim_data, 1, min, na.rm=TRUE)

# dwd
dwd_data <- cbind(1961:2022,dwdweimean)
colnames(dwd_data) <- c('year', 'dwd')

# dwd 2023
dwd_data_23 <- cbind(1961:2023,dwdweimean_23)
colnames(dwd_data_23) <- c('year', 'dwd')


# attribution
attribution_data <- obsclim_data - counterclim_data
attribution_data <- subset(attribution_data, select = -c(maximum, minimum))
attribution_data$maximum <- apply(attribution_data, 1, max, na.rm=TRUE)
attribution_data$minimum <- apply(attribution_data, 1, min, na.rm=TRUE)
attribution_data$avg <- apply(attribution_data, 1, mean, na.rm=TRUE)

attribution_data$max_runmean <- runmean(attribution_data$maximum, 10)
attribution_data$min_runmean <- runmean(attribution_data$minimum, 10)
attribution_data$runmean <- runmean(attribution_data$avg, 10)


#write.table(obsclim_data, "obsclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(counterclim_data, "counterclim.txt", quote=FALSE, row.names = FALSE, sep=",")
#write.table(dwd_data, "dwd.txt", quote=FALSE, row.names = FALSE, sep=",")

####

# remove not needed data

rm(cf1,cf2,cf3,cf4,cf5,cf6,cf7)
rm(cfCRv3_W5E5_1,cfCRv3_W5E5_2,cfCRv3_W5E5_3,cfCRv3_W5E5_4,cfCRv3_W5E5_5,cfCRv3_W5E5_6,cfCRv3_W5E5_7)
rm(cfCRv3_1,cfCRv3_2,cfCRv3_3,cfCRv3_4,cfCRv3_5,cfCRv3_6,cfCRv3_7)
rm(cfGSWP3_W5E5_1,cfGSWP3_W5E5_2,cfGSWP3_W5E5_3,cfGSWP3_W5E5_4,cfGSWP3_W5E5_5,cfGSWP3_W5E5_6,cfGSWP3_W5E5_7)


rm(obs1,obs2,obs3,obs4,obs5,obs6,obs7)
rm(obsCRv3_W5E5_1,obsCRv3_W5E5_2,obsCRv3_W5E5_3,obsCRv3_W5E5_4,obsCRv3_W5E5_5,obsCRv3_W5E5_6,obsCRv3_W5E5_7)
rm(obsCRv3_1,obsCRv3_2,obsCRv3_3,obsCRv3_4,obsCRv3_5,obsCRv3_6,obsCRv3_7)
rm(obsGSWP3_W5E5_1,obsGSWP3_W5E5_2,obsGSWP3_W5E5_3,obsGSWP3_W5E5_4,obsGSWP3_W5E5_5,obsGSWP3_W5E5_6,obsGSWP3_W5E5_7)

rm(dwd1,dwd2,dwd3,dwd4,dwd5,dwd6,dwd7)
rm(dwd231,dwd232,dwd233,dwd234,dwd235,dwd236,dwd237)

#################################################################################################################################
### Make figure 1

x_axis <- 1901:2021

png("figures_timeseries/timeseries_range.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2022,1901:2022,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F)
axis(1)
axis(2)

#lines(x_axis,obsclim_data$maximum,lwd=1.5,col='darkred')
#lines(x_axis,obsclim_data$minimum,lwd=1.5,col='darkred',lty=2)
polygon(c(x_axis, rev(x_axis)), c(counterclim_data$maximum, rev(counterclim_data$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
polygon(c(x_axis, rev(x_axis)), c(obsclim_data$maximum, rev(obsclim_data$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
#polygon(x_axis,pmin(obsclim_data$maximum,obsclim_data$minimum),col="gray")

#polygon(c(x_axis, rev(x_axis)), c(obsclim_data$minimum, rev(counterclim_data$maximum)),col = "grey",lty=0)

#lines(x_axis,obsclim_data$maximum,lwd=1.5,col='darkgreen')
#lines(x_axis,obsclim_data$minimum,lwd=1.5,col='darkgreen')

#lines(x_axis,counterclim_data$maximum,lwd=1,col='darkblue')
#lines(x_axis,counterclim_data$minimum,lwd=1,col='darkblue')

lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
lines(1961:2023,dwdweimean_23,lwd=1.5,col="red",lty=2)

abline(v=c(2018),lty=2)
points(c(2018),dwd_data[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2)
points(c(2003),dwd_data[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2)
points(c(1976),dwd_data[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range obsclim","range counterclim","obs-DWD",'DWD 2023'),pch=c(15,15,NA),
        col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black",'red'),lty=c(NA,NA,2,2),lwd = c(NA,NA,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()


### Make figure 2 - attribution

png("figures_timeseries/timeseries_attribution.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2022,1901:2022,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F)
axis(1)
axis(2)

lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')
polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')

lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(2018))], 121),lty=2)
abline(v=c(2018),lty=2)
points(c(2018),attribution_data$runmean[which(1901:2021 %in% c(2018))],pch=19,col=mycols["orange"])
text(2018,25,"2018",pos=2,cex=0.9)
text(1905,18.5,"18 days",pos=3,cex=0.9)


lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(2003))], 121),lty=2)
abline(v=c(2003),lty=2)
points(c(2003),attribution_data$runmean[which(1901:2021 %in% c(2003))],pch=19,col=mycols["orange"])
text(2003,25,"2003",pos=2,cex=0.9)
text(1905,11,"10 days",pos=3,cex=0.9) #was 11, why is it now 10?


lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(1976))], 121),lty=2)
abline(v=c(1976),lty=2)
points(c(1976),attribution_data$runmean[which(1901:2021 %in% c(1976))],pch=19,col=mycols["orange"])
text(1976,25,"1976",pos=2,cex=0.9)
text(1905,4.5,"4 days",pos=3,cex=0.9)


legend(1900,30,c("range obsclim-counterclim","10-year running mean","annual mean"),pch=c(15,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()

## Figure 1 - first only timeseries

x_axis <- 1901:2021

png("figures_timeseries/figure1_complete.png",width=20,height=15,res=300,pointsize=11,units="cm")
par(mar=c(1,5,0.25,0),mfrow = c(2, 1))
#par(mfrow = c(2, 1), shareX = TRUE)
plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,xaxt='n')
#axis(1, labels = F)
axis(2)

polygon(c(x_axis, rev(x_axis)), c(counterclim_data$maximum, rev(counterclim_data$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
polygon(c(x_axis, rev(x_axis)), c(obsclim_data$maximum, rev(obsclim_data$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
lines(1961:2023,dwdweimean_23,lwd=1.5,col="red",lty=2)

abline(v=c(2018),lty=2)
text(2018,147,"2018",pos=2,cex=0.9)
points(c(2018),dwd_data[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
abline(v=c(2003),lty=2)
text(2003,147,"2003",pos=2,cex=0.9)
points(c(2003),dwd_data[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
abline(v=c(1976),lty=2)
text(1976,147,"1976",pos=2,cex=0.9)
points(c(1976),dwd_data[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])

legend(1900,150,c("range obsclim","range counterclim","obs-DWD",'DWD 2023'),pch=c(15,15,NA),
       col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black",'red'),lty=c(NA,NA,2,2),lwd = c(NA,NA,2,2),bty="n",pt.cex = 2,cex=0.8)

# panel 2
par(mar=c(3,5,0.25,0))
plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,tck = 0.5)
axis(1)
axis(2)

lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')
polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')

lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(2018))], 121),lty=2)
abline(v=c(2018),lty=2)
points(c(2018),attribution_data$runmean[which(1901:2021 %in% c(2018))],pch=19,col=mycols["orange"])
#text(2018,25,"2018",pos=2,cex=0.9)
text(1905,18.5,"18 days",pos=3,cex=0.9)

lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(2003))], 121),lty=2)
abline(v=c(2003),lty=2)
points(c(2003),attribution_data$runmean[which(1901:2021 %in% c(2003))],pch=19,col=mycols["orange"])
#text(2003,25,"2003",pos=2,cex=0.9)
text(1905,11,"10 days",pos=3,cex=0.9) #was 11, why is it now 10?

lines(x_axis,rep(attribution_data$runmean[which(1901:2021 %in% c(1976))], 121),lty=2)
abline(v=c(1976),lty=2)
points(c(1976),attribution_data$runmean[which(1901:2021 %in% c(1976))],pch=19,col=mycols["orange"])
#text(1976,25,"1976",pos=2,cex=0.9)
text(1905,4.5,"4 days",pos=3,cex=0.9)

legend(1900,30,c("range obsclim-counterclim","10-year running mean","annual mean"),pch=c(15,NA,NA),
       col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)

dev.off()





