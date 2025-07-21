rm(list=ls())
#library(ncdf)
library(raster) 
library(ncdf4)
library(fields) 

library(terra)
library(RColorBrewer)
library(PerformanceAnalytics)

library(cowplot)
library(ggplot2)
library(gridGraphics)

# gerpoly<-vect("c:/Users/gutsch/d_lt429/gis/admin/vg250_bld_etrslaea.shp")
# plot(gerpoly)
# gerpoly
# gerpolyWGS<-project(gerpoly,"+proj=lonlat +datum=WGS84")
# plot(gerpolyWGS)


gerpoly<-vect("../shape_germany/de.shp")
gerpolyWGS<-project(gerpoly,"+proj=lonlat +datum=WGS84")
#plot(gerpolyWGS)


mirror<-function (x) #Mirrors a matrix upside-down. 
{
  xx <- as.data.frame(x)
  xx <- rev(xx)
  xx <- as.matrix(xx)
  xx
}


climsoil<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
climsoil<-climsoil[order(climsoil$id2),]
###############################################################
##### SETTINGS ################################################
###############################################################
#SoMo.ml-EU
#daily soil moisture (0-10, 10-30, and 30-50 cm depths)
somo_l1<-readRDS("soildata/test_layer1_ger.rds")
somo_l2<-readRDS("soildata/test_layer2_ger.rds")
somo_l3<-readRDS("soildata/test_layer3_ger.rds")

#4c
c4.mm1<-readRDS("soildata/ergeb4c_1_2003_2020.rds")
c4.mm2<-readRDS("soildata/ergeb4c_2_2003_2020.rds")
c4.mm3<-readRDS("soildata/ergeb4c_3_2003_2020.rds")
c4.mm4<-readRDS("soildata/ergeb4c_4_2003_2020.rds")
c4.mm5<-readRDS("soildata/ergeb4c_5_2003_2020.rds")
c4.mm6<-readRDS("soildata/ergeb4c_6_2003_2020.rds")
c4.mm7<-readRDS("soildata/ergeb4c_7_2003_2020.rds")
indexlist<-list(seq(1,7000),seq(7001,14000),seq(14001,21000),seq(21001,28000),seq(28001,35000),seq(35001,42000),seq(42001,48503))

#plot(c4.mm1[1,])

## Lade GRACE Zeitserien
perc.grace<-readRDS("soildata/grace_2003_2020_GER.rds")

lf<-list.files("soildata/grace_data")
lf<-grep("GRACEDADM",lf,value = T)
dates<-substr(lf,26,33)

 
dv.grace<-as.Date(dates,"%Y%m%d")
year.grace<-as.integer(substr(dates,1,4))
month.grace<-as.integer(substr(dates,5,6))
day.grace<-as.integer(substr(dates,7,8))

datvek<-seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day")
mvec <-  as.integer(sapply(strsplit(as.character(datvek),"-"),function(x){return(x[[2]])}))
yvec <-  as.integer(sapply(strsplit(as.character(datvek),"-"),function(x){return(x[[1]])}))

########################################################################################################################
########################################################################################################################
########################################################################################################################
# MEAN TIMESERIES

# mean somo
somo.mm<-apply(somo_l1,c(1,2),mean,na.rm=T)*100+apply(somo_l2,c(1,2),mean,na.rm=T)*200+apply(somo_l3,c(1,2),mean,na.rm=T)*200
somo.mm
somomm.ts<-integer()
for (i in seq(along=somo.mm[,1])){
  somomm.ts<-c(somomm.ts,round(somo.mm[i,which(!is.na(somo.mm[i,]))],digits = 0))
} 


# mean 4C
c4mean.mm1<-apply(c4.mm1*climsoil$repha[indexlist[[1]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[1]]])
c4mean.mm2<-apply(c4.mm2*climsoil$repha[indexlist[[2]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[2]]])
c4mean.mm3<-apply(c4.mm3*climsoil$repha[indexlist[[3]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[3]]])
c4mean.mm4<-apply(c4.mm4*climsoil$repha[indexlist[[4]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[4]]])
c4mean.mm5<-apply(c4.mm5*climsoil$repha[indexlist[[5]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[5]]])
c4mean.mm6<-apply(c4.mm6*climsoil$repha[indexlist[[6]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[6]]])
c4mean.mm7<-apply(c4.mm7*climsoil$repha[indexlist[[7]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[7]]])
c4mean.mm<-apply(rbind(c4mean.mm1,c4mean.mm2,c4mean.mm3,c4mean.mm4,c4mean.mm5,c4mean.mm6,c4mean.mm7),2,mean,na.rm=T)

# mean grace
mean.pgrace <- apply(perc.grace,c(1),mean,na.rm=T)

# make figure
png("soildata/ts_grace_somo_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,4,2,0.1),las=1,mfrow=c(1,3))
plot(dv.grace,mean.pgrace,type="l",main="GRACE",ylab="percentiles [%]")
plot(datvek,somomm.ts,type="l",main="SOMOml",ylab="soil water [mm]")
plot(datvek,c4mean.mm,type="l",main="4C",ylab="soil water [mm]")
dev.off()

#zscore
zgrace <- (mean.pgrace-mean(mean.pgrace))/sd(mean.pgrace) #what's happening here with all the means?
z4c <- (c4mean.mm-mean(c4mean.mm))/sd(c4mean.mm)
zsomo <- (somomm.ts-mean(somomm.ts))/sd(somomm.ts)

#minvalue per year
zgra.min<-tapply(zgrace,year.grace,min,na.rm=T)
z4c.min<-tapply(z4c,yvec,min,na.rm=T)
zsomo.min<-tapply(zsomo,yvec,min,na.rm=T)
plot(2003:2020,z4c.min,type="n",ylim=c(-3,0))
lines(2003:2020,z4c.min)
lines(2003:2020,zsomo.min,col="green")
lines(2003:2020,zgra.min,col="orange")

vglyear<-data.frame(GRACE=zgra.min,SoMo.ml=zsomo.min,"4C"=z4c.min) # can I do this somehow differently? 
#chart.Correlation(vglyear)

zgrace2<-rep(NA,length(datvek))
zgrace2[datvek %in% dv.grace]<-zgrace #is it really possible to do it like this?

vglday<-data.frame(GRACE=zgrace2,SoMo.ml=zsomo, "4C"=z4c)
#chart.Correlation(vglday)

png("soildata/zval_grace_somo_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,4,0.1,0.1),las=1,mfrow=c(1,2))

plot(datvek,z4c,type="n",ylim=c(-3,3),ylab="z-value")
lines(datvek,z4c)
lines(datvek,zsomo,col="green")
lines(dv.grace,zgrace,col="orange")

plot(2003:2020,z4c.min,type="n",ylim=c(-3.5,-0.5),ylab="annual minimum z-value")
lines(2003:2020,z4c.min)
lines(2003:2020,zsomo.min,col="green")
lines(2003:2020,zgra.min,col="orange")
legend("topright",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")
dev.off()

png("soildata/zval_corplot_day_grace_somo_4c.png",width = 10,height = 10,units = "cm",
    res=300,pointsize = 10)
chart.Correlation(vglday)
dev.off()

png("soildata/zval_corplot_year_grace_somo_4c.png",width = 10,height = 10,units = "cm",
    res=300,pointsize = 10)
chart.Correlation(vglyear)
dev.off()

###################################################################################
##########################################
#map grace summer 2018
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
length(lonGRACE)
length(latGRACE)

x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
          xmax=max(lonlat_grace$lon[lonGRACE]),
          ymin=min(lonlat_grace$lat[latGRACE]),
          ymax=max(lonlat_grace$lat[latGRACE]))
str(x.grace)

values(x.grace) <- t(mirror(gracemap))

plot(x.grace,col=rev(tim.colors()))

################################################################################################################
# map somo summer 2018
year18somo<-seq(from=as.Date("2018/01/01"),to=as.Date("2018/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo_l1[16,indsomo,,])

somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"soildata/layer2/"     # input path
lf<-list.files(inputDir)
ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
print(ncdf_file_1)
# get longitude and latitude
lon <- ncvar_get(ncdf_file_1,"lon")
nlon <- dim(lon)#nrows
lat <- ncvar_get(ncdf_file_1,"lat")
nlat <- dim(lat)#ncols
print(c(nlon,nlat))
indlon<-which(lon>5.75 & lon<15.25)
indlat<-which(lat>47.25 & lat<55.25)
lonGsomo<-lon[indlon]
latGsomo<-lat[indlat]
nc_close(ncdf_file_1)

x.somo <- rast(nrow=length(latGsomo), ncol=length(lonGsomo), xmin=min(lonGsomo),
          xmax=max(lonGsomo),
          ymin=min(latGsomo),
          ymax=max(latGsomo))
str(x.somo)

values(x.somo) <- t(somomap)

plot(x.somo,col=rev(tim.colors()))
zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-zv.rastsomo
plot(copysomo,col=rev(tim.colors()))


#############################################################

str(c4.mm1)
df1<-data.frame(longitude=climsoil$lon[indexlist[[1]]],latitude=climsoil$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil$lon[indexlist[[2]]],latitude=climsoil$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil$lon[indexlist[[3]]],latitude=climsoil$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil$lon[indexlist[[4]]],latitude=climsoil$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil$lon[indexlist[[5]]],latitude=climsoil$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil$lon[indexlist[[6]]],latitude=climsoil$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil$lon[indexlist[[7]]],latitude=climsoil$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
lonlat<-as.matrix(rbind(df1,df2,df3,df4,df5,df6,df7))
df<-data.frame(ID=seq(1:nrow(lonlat)),value=c(df1[,3],df2[,3],df3[,3],df4[,3],df5[,3],df6[,3],df7[,3]))
str(df)
str(lonlat)

#########################################################
# Plotting maps

crdref <- "+proj=lonlat +datum=WGS84"
ptv <- vect(lonlat[,1:2],atts=df, crs=crdref)
ptv

plot(ptv,"value",col=rev(tim.colors()))

out <- rasterize(ptv, x.somo, "value", fun = mean, na.rm=TRUE)
plot(out,col=rev(tim.colors()))
out


#testmask<-rasterize(gerpolyWGS,x.somo,"RS")
testmask<-rasterize(gerpolyWGS,x.somo)
#plot(testmask)
#testmask
#testmask2<-rasterize(gerpolyWGS,x.grace,"RS")
testmask2<-rasterize(gerpolyWGS,x.grace)
#plot(testmask2)
#testmask2

zv.rast4c<-(values(out)-mean(values(out),na.rm=T))/sd(values(out),na.rm=T)
copyout<-out
values(copyout)<-NA
values(copyout)[!is.na(values(testmask))]<-values(out)[!is.na(values(testmask))]
p3<-function(x){
  par(mar=c(3,3,0.5,0.5))
  plot(copyout,col=rev(tim.colors()))
}
zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-NA
values(copysomo)[!is.na(values(testmask))]<-values(x.somo)[!is.na(values(testmask))]
p2<-function(x){
  par(mar=c(3,3,0.5,0.5))
  plot(copysomo,col=rev(tim.colors()))
}
copygrace<-x.grace
values(copygrace)<-NA
values(copygrace)[!is.na(values(testmask2))]<-values(x.grace)[!is.na(values(testmask2))]
p1<-function(x){
  par(mar=c(3,3,0.5,0.5))
  plot(copygrace,col=rev(tim.colors()))
}

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")



png("soildata/rastermap_grace_somo_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
ggdraw() +
  draw_plot(p1, x = 0/3, y = 0, width = 1/3, height = 1) +
  draw_plot(p2, x = 1/3, y = 0, width = 1/3, height = 1) +
  draw_plot(p3, x = 2/3, y = 0, width = 1/3, height = 1) 
  #draw_plot_label(label = c("A", "B", "C"), size = 15,
  #              x = c(0, 0.5, 0), y = c(1, 1, 0.5))
dev.off()

png("soildata/rastermap2_grace_somo_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,2,0.1,0.1),las=1,mfrow=c(1,3))
plot(copygrace,col=rev(tim.colors()),main="GRACE",mar=c(2,2,2,3))
mtext("Percentile [%]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2018", side=3, line=-1, at=13.,cex=0.65)
plot(copysomo,col=rev(tim.colors()),main="SOMOml",mar=c(2,2,2,3))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August2018", side=3, line=-1, at=13.,cex=0.65)
plot(copyout,col=rev(tim.colors()),main="4C",mar=c(2,2,2,3.1))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2018", side=3, line=-1, at=13.,cex=0.65)
dev.off()

##############################################################################################################################
#map minimum 2003
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2003/06/01"),to=as.Date("2003/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
length(lonGRACE)
length(latGRACE)

x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
                xmax=max(lonlat_grace$lon[lonGRACE]),
                ymin=min(lonlat_grace$lat[latGRACE]),
                ymax=max(lonlat_grace$lat[latGRACE]))
str(x.grace)

values(x.grace) <- t(mirror(gracemap))

plot(x.grace,col=rev(tim.colors()))

################################################################################################################


year18somo<-seq(from=as.Date("2003/01/01"),to=as.Date("2003/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo_l1[16,indsomo,,])

somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"soildata/layer2/"     # input path
lf<-list.files(inputDir)
ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
print(ncdf_file_1)
# get longitude and latitude
lon <- ncvar_get(ncdf_file_1,"lon")
nlon <- dim(lon)#nrows
lat <- ncvar_get(ncdf_file_1,"lat")
nlat <- dim(lat)#ncols
print(c(nlon,nlat))
indlon<-which(lon>5.75 & lon<15.25)
indlat<-which(lat>47.25 & lat<55.25)
lonGsomo<-lon[indlon]
latGsomo<-lat[indlat]
nc_close(ncdf_file_1)

x.somo <- rast(nrow=length(latGsomo), ncol=length(lonGsomo), xmin=min(lonGsomo),
               xmax=max(lonGsomo),
               ymin=min(latGsomo),
               ymax=max(latGsomo))
str(x.somo)

values(x.somo) <- t(somomap)

plot(x.somo,col=rev(tim.colors()))
zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-zv.rastsomo
plot(copysomo,col=rev(tim.colors()))

str(c4.mm1)
df1<-data.frame(longitude=climsoil$lon[indexlist[[1]]],latitude=climsoil$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil$lon[indexlist[[2]]],latitude=climsoil$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil$lon[indexlist[[3]]],latitude=climsoil$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil$lon[indexlist[[4]]],latitude=climsoil$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil$lon[indexlist[[5]]],latitude=climsoil$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil$lon[indexlist[[6]]],latitude=climsoil$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil$lon[indexlist[[7]]],latitude=climsoil$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
lonlat<-as.matrix(rbind(df1,df2,df3,df4,df5,df6,df7))
df<-data.frame(ID=seq(1:nrow(lonlat)),value=c(df1[,3],df2[,3],df3[,3],df4[,3],df5[,3],df6[,3],df7[,3]))
str(df)
str(lonlat)

crdref <- "+proj=lonlat +datum=WGS84"
ptv <- vect(lonlat[,1:2],atts=df, crs=crdref)
ptv

plot(ptv,"value",col=rev(tim.colors()))

out <- rasterize(ptv, x.somo, "value", fun = mean, na.rm=TRUE)
plot(out,col=rev(tim.colors()))
out

zv.rast4c<-(values(out)-mean(values(out),na.rm=T))/sd(values(out),na.rm=T)
copyout<-out
values(copyout)<-NA
values(copyout)[!is.na(values(testmask))]<-values(out)[!is.na(values(testmask))]

zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-NA
values(copysomo)[!is.na(values(testmask))]<-values(x.somo)[!is.na(values(testmask))]

copygrace<-x.grace
values(copygrace)<-NA
values(copygrace)[!is.na(values(testmask2))]<-values(x.grace)[!is.na(values(testmask2))]



png("soildata/rastermap2_grace_somo_4c_2003.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,2,0.1,0.1),las=1,mfrow=c(1,3))
plot(copygrace,col=rev(tim.colors()),main="GRACE",mar=c(2,2,2,3))
mtext("Percentile [%]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2003", side=3, line=-1, at=13.,cex=0.65)
plot(copysomo,col=rev(tim.colors()),main="SOMOml",mar=c(2,2,2,3))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August2003", side=3, line=-1, at=13.,cex=0.65)
plot(copyout,col=rev(tim.colors()),main="4C",mar=c(2,2,2,3.1))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2003", side=3, line=-1, at=13.,cex=0.65)
dev.off()

##############################################################################################################################
#map minimum 2004
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2004/06/01"),to=as.Date("2004/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
length(lonGRACE)
length(latGRACE)

x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
                xmax=max(lonlat_grace$lon[lonGRACE]),
                ymin=min(lonlat_grace$lat[latGRACE]),
                ymax=max(lonlat_grace$lat[latGRACE]))
str(x.grace)

values(x.grace) <- t(mirror(gracemap))

plot(x.grace,col=rev(tim.colors()))

################################################################################################################
year18somo<-seq(from=as.Date("2004/01/01"),to=as.Date("2004/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo_l1[16,indsomo,,])

somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"soildata/layer2/"     # input path
lf<-list.files(inputDir)
ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
print(ncdf_file_1)
# get longitude and latitude
lon <- ncvar_get(ncdf_file_1,"lon")
nlon <- dim(lon)#nrows
lat <- ncvar_get(ncdf_file_1,"lat")
nlat <- dim(lat)#ncols
print(c(nlon,nlat))
indlon<-which(lon>5.75 & lon<15.25)
indlat<-which(lat>47.25 & lat<55.25)
lonGsomo<-lon[indlon]
latGsomo<-lat[indlat]
nc_close(ncdf_file_1)

x.somo <- rast(nrow=length(latGsomo), ncol=length(lonGsomo), xmin=min(lonGsomo),
               xmax=max(lonGsomo),
               ymin=min(latGsomo),
               ymax=max(latGsomo))
str(x.somo)

values(x.somo) <- t(somomap)

plot(x.somo,col=rev(tim.colors()))
zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-zv.rastsomo
plot(copysomo,col=rev(tim.colors()))

str(c4.mm1)
df1<-data.frame(longitude=climsoil$lon[indexlist[[1]]],latitude=climsoil$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil$lon[indexlist[[2]]],latitude=climsoil$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil$lon[indexlist[[3]]],latitude=climsoil$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil$lon[indexlist[[4]]],latitude=climsoil$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil$lon[indexlist[[5]]],latitude=climsoil$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil$lon[indexlist[[6]]],latitude=climsoil$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil$lon[indexlist[[7]]],latitude=climsoil$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
lonlat<-as.matrix(rbind(df1,df2,df3,df4,df5,df6,df7))
df<-data.frame(ID=seq(1:nrow(lonlat)),value=c(df1[,3],df2[,3],df3[,3],df4[,3],df5[,3],df6[,3],df7[,3]))
str(df)
str(lonlat)

crdref <- "+proj=lonlat +datum=WGS84"
ptv <- vect(lonlat[,1:2],atts=df, crs=crdref)
ptv

plot(ptv,"value",col=rev(tim.colors()))

out <- rasterize(ptv, x.somo, "value", fun = mean, na.rm=TRUE)
plot(out,col=rev(tim.colors()))
out


zv.rast4c<-(values(out)-mean(values(out),na.rm=T))/sd(values(out),na.rm=T)
copyout<-out
values(copyout)<-NA
values(copyout)[!is.na(values(testmask))]<-values(out)[!is.na(values(testmask))]

zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-NA
values(copysomo)[!is.na(values(testmask))]<-values(x.somo)[!is.na(values(testmask))]

copygrace<-x.grace
values(copygrace)<-NA
values(copygrace)[!is.na(values(testmask2))]<-values(x.grace)[!is.na(values(testmask2))]



png("soildata/rastermap2_grace_somo_4c_2004.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,2,0.1,0.1),las=1,mfrow=c(1,3))
plot(copygrace,col=rev(tim.colors()),main="GRACE",mar=c(2,2,2,3))
mtext("Percentile [%]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2004", side=3, line=-1, at=13.,cex=0.65)
plot(copysomo,col=rev(tim.colors()),main="SOMOml",mar=c(2,2,2,3))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August2004", side=3, line=-1, at=13.,cex=0.65)
plot(copyout,col=rev(tim.colors()),main="4C",mar=c(2,2,2,3.1))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2004", side=3, line=-1, at=13.,cex=0.65)
dev.off()

##############################################################################################################################
#map minimum 2012
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2012/06/01"),to=as.Date("2012/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
length(lonGRACE)
length(latGRACE)

x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
                xmax=max(lonlat_grace$lon[lonGRACE]),
                ymin=min(lonlat_grace$lat[latGRACE]),
                ymax=max(lonlat_grace$lat[latGRACE]))
str(x.grace)

values(x.grace) <- t(mirror(gracemap))

plot(x.grace,col=rev(tim.colors()))

################################################################################################################

year18somo<-seq(from=as.Date("2012/01/01"),to=as.Date("2012/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo_l1[16,indsomo,,])

somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"soildata/layer2/"     # input path
lf<-list.files(inputDir)
ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
print(ncdf_file_1)
# get longitude and latitude
lon <- ncvar_get(ncdf_file_1,"lon")
nlon <- dim(lon)#nrows
lat <- ncvar_get(ncdf_file_1,"lat")
nlat <- dim(lat)#ncols
print(c(nlon,nlat))
indlon<-which(lon>5.75 & lon<15.25)
indlat<-which(lat>47.25 & lat<55.25)
lonGsomo<-lon[indlon]
latGsomo<-lat[indlat]
nc_close(ncdf_file_1)

x.somo <- rast(nrow=length(latGsomo), ncol=length(lonGsomo), xmin=min(lonGsomo),
               xmax=max(lonGsomo),
               ymin=min(latGsomo),
               ymax=max(latGsomo))
str(x.somo)

values(x.somo) <- t(somomap)

plot(x.somo,col=rev(tim.colors()))
zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-zv.rastsomo
plot(copysomo,col=rev(tim.colors()))

str(c4.mm1)
df1<-data.frame(longitude=climsoil$lon[indexlist[[1]]],latitude=climsoil$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil$lon[indexlist[[2]]],latitude=climsoil$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil$lon[indexlist[[3]]],latitude=climsoil$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil$lon[indexlist[[4]]],latitude=climsoil$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil$lon[indexlist[[5]]],latitude=climsoil$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil$lon[indexlist[[6]]],latitude=climsoil$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil$lon[indexlist[[7]]],latitude=climsoil$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
lonlat<-as.matrix(rbind(df1,df2,df3,df4,df5,df6,df7))
df<-data.frame(ID=seq(1:nrow(lonlat)),value=c(df1[,3],df2[,3],df3[,3],df4[,3],df5[,3],df6[,3],df7[,3]))
str(df)
str(lonlat)

crdref <- "+proj=lonlat +datum=WGS84"
ptv <- vect(lonlat[,1:2],atts=df, crs=crdref)
ptv

plot(ptv,"value",col=rev(tim.colors()))

out <- rasterize(ptv, x.somo, "value", fun = mean, na.rm=TRUE)
plot(out,col=rev(tim.colors()))
out


zv.rast4c<-(values(out)-mean(values(out),na.rm=T))/sd(values(out),na.rm=T)
copyout<-out
values(copyout)<-NA
values(copyout)[!is.na(values(testmask))]<-values(out)[!is.na(values(testmask))]

zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-NA
values(copysomo)[!is.na(values(testmask))]<-values(x.somo)[!is.na(values(testmask))]

copygrace<-x.grace
values(copygrace)<-NA
values(copygrace)[!is.na(values(testmask2))]<-values(x.grace)[!is.na(values(testmask2))]



png("soildata/rastermap2_grace_somo_4c_2012.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,2,0.1,0.1),las=1,mfrow=c(1,3))
plot(copygrace,col=rev(tim.colors()),main="GRACE",mar=c(2,2,2,3))
mtext("Percentile [%]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2012", side=3, line=-1, at=13.,cex=0.65)
plot(copysomo,col=rev(tim.colors()),main="SOMOml",mar=c(2,2,2,3))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August2012", side=3, line=-1, at=13.,cex=0.65)
plot(copyout,col=rev(tim.colors()),main="4C",mar=c(2,2,2,3.1))
mtext("Soil water [mm]", side=3, line=0.8, at=17.,cex=0.6)
mtext("daily mean June-August 2012", side=3, line=-1, at=13.,cex=0.65)
dev.off()



