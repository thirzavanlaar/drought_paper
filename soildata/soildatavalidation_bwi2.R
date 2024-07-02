rm(list=ls())
#library(ncdf)
library(raster)
library(ncdf4)
library(fields)
#install.packages('terra', repos='https://rspatial.r-universe.dev')

library(terra)
library(RColorBrewer)

gerpoly<-vect("c:/Users/gutsch/d_lt429/gis/admin/vg250_bld_etrslaea.shp")
plot(gerpoly)
gerpoly
gerpolyWGS<-project(gerpoly,"+proj=lonlat +datum=WGS84")
plot(gerpolyWGS)

mirror<-function (x) #Mirrors a matrix upside-down. 
{
  xx <- as.data.frame(x)
  xx <- rev(xx)
  xx <- as.matrix(xx)
  xx
}


climsoil<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
str(climsoil)
climsoil<-climsoil[order(climsoil$id2),]
climsoil2<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/climsoil_dwd6121_4180_bwi2stands.txt",header=T,sep=";")
str(climsoil2)
climsoil2<-climsoil2[order(climsoil2$id2),]

###############################################################
##### SETTINGS ################################################
###############################################################
#SoMo.ml-EU
#daily soil moisture (0-10, 10-30, and 30-50 cm depths)
somo.l1<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/test_layer1_ger.rds")
somo.l2<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/test_layer2_ger.rds")
somo.l3<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/test_layer3_ger.rds")

#4c
c4.mm1<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_1_2003_2020.rds")
c4.mm2<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_2_2003_2020.rds")
c4.mm3<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_3_2003_2020.rds")
c4.mm4<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_4_2003_2020.rds")
c4.mm5<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_5_2003_2020.rds")
c4.mm6<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_6_2003_2020.rds")
c4.mm7<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_bwi2_7_2003_2020.rds")
indexlist<-list(which(climsoil2$id2 %in% climsoil$id2[1:7000]),
                which(climsoil2$id2 %in% climsoil$id2[7001:14000]),
                which(climsoil2$id2 %in% climsoil$id2[14001:21000]),
                which(climsoil2$id2 %in% climsoil$id2[21001:28000]),
                which(climsoil2$id2 %in% climsoil$id2[28001:35000]),
                which(climsoil2$id2 %in% climsoil$id2[35001:42000]),
                which(climsoil2$id2 %in% climsoil$id2[42001:48503]))

str(c4.mm1)

#plot(c4.mm1[1,])

## Lade GRACE Zeitserien
perc.grace<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/grace_2003_2020_GER.rds")

lf<-list.files("c:/Users/gutsch/Documents/imaestro/climatedata/grace")
lf<-grep("GRACEDADM",lf,value = T)
dates<-substr(lf,26,33)
?as.Date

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
somo.mm<-apply(somo.l1,c(1,2),mean,na.rm=T)*100+apply(somo.l2,c(1,2),mean,na.rm=T)*200+apply(somo.l3,c(1,2),mean,na.rm=T)*200
somo.mm
somomm.ts<-integer()
for (i in seq(along=somo.mm[,1])){
  somomm.ts<-c(somomm.ts,round(somo.mm[i,which(!is.na(somo.mm[i,]))],digits = 0))
} 

plot(datvek,somomm.ts)

str(c4.mm1) #plots must in rows to multiply with repha vector
c4.mm1[20:40,1:12]
climsoil2$repha[indexlist[[1]]][20:40]
c4.mm1[20:40,1:12]*climsoil2$repha[indexlist[[1]]][20:40]

c4mean.mm1<-apply(c4.mm1*climsoil2$repha[indexlist[[1]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[1]]])
c4mean.mm2<-apply(c4.mm2*climsoil2$repha[indexlist[[2]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[2]]])
c4mean.mm3<-apply(c4.mm3*climsoil2$repha[indexlist[[3]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[3]]])
c4mean.mm4<-apply(c4.mm4*climsoil2$repha[indexlist[[4]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[4]]])
c4mean.mm5<-apply(c4.mm5*climsoil2$repha[indexlist[[5]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[5]]])
c4mean.mm6<-apply(c4.mm6*climsoil2$repha[indexlist[[6]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[6]]])
c4mean.mm7<-apply(c4.mm7*climsoil2$repha[indexlist[[7]]],2,sum,na.rm=T)/sum(climsoil2$repha[indexlist[[7]]])
c4mean.mm<-apply(rbind(c4mean.mm1,c4mean.mm2,c4mean.mm3,c4mean.mm4,c4mean.mm5,c4mean.mm6,c4mean.mm7),2,mean,na.rm=T)

plot(datvek,c4mean.mm)

str(perc.grace)
mean.pgrac<-apply(perc.grace,c(1),mean,na.rm=T)
plot(dv.grace,mean.pgrac)

png("c:/Users/gutsch/Documents/drought_study/newsim/ts_grace_somo_4c_bwi2.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(mar=c(2,4,2,0.1),las=1,mfrow=c(1,3))
plot(dv.grace,mean.pgrac,type="l",main="GRACE",ylab="percentiles [%]")
plot(datvek,somomm.ts,type="l",main="SOMOml",ylab="soil water [mm]")
plot(datvek,c4mean.mm,type="l",main="4C",ylab="soil water [mm]")
dev.off()

#zscore
zgrace<-(mean.pgrac-mean(mean.pgrac))/sd(mean.pgrac)
z4c<-(c4mean.mm-mean(c4mean.mm))/sd(c4mean.mm)
zsomo<-(somomm.ts-mean(somomm.ts))/sd(somomm.ts)

#minvalue per year
zgra.min<-tapply(zgrace,year.grace,min,na.rm=T)
z4c.min<-tapply(z4c,yvec,min,na.rm=T)
zsomo.min<-tapply(zsomo,yvec,min,na.rm=T)
plot(2003:2020,z4c.min,type="n",ylim=c(-3,0))
lines(2003:2020,z4c.min)
lines(2003:2020,zsomo.min,col="green")
lines(2003:2020,zgra.min,col="orange")


library(PerformanceAnalytics)
vglyear<-data.frame(GRACE=zgra.min,SoMo.ml=zsomo.min,C4=z4c.min)
chart.Correlation(vglyear)

zgrace2<-rep(NA,length(datvek))
zgrace2[datvek %in% dv.grace]<-zgrace

vglday<-data.frame(GRACE=zgrace2,SoMo.ml=zsomo, C4=z4c)
# my_line <- function(x,y){
#   points(x,y)
#   abline(a = 0,b = 1)
# }
chart.Correlation(vglday)

png("c:/Users/gutsch/Documents/drought_study/newsim/zval_grace_somo_4c_bwi2.png",width = 25,height = 8,units = "cm",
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

png("c:/Users/gutsch/Documents/drought_study/newsim/zval_corplot_day_grace_somo_4c_bwi2.png",width = 10,height = 10,units = "cm",
    res=300,pointsize = 10)
chart.Correlation(vglday)
dev.off()

png("c:/Users/gutsch/Documents/drought_study/newsim/zval_corplot_year_grace_somo_4c_bwi2.png",width = 10,height = 10,units = "cm",
    res=300,pointsize = 10)
chart.Correlation(vglyear)
dev.off()


#map minimum 2018
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/lonlat_europe.rds")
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
str(somo.l1)

year18somo<-seq(from=as.Date("2018/01/01"),to=as.Date("2018/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo.l1[16,indsomo,,])

somomap<-apply(somo.l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo.l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo.l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/layer2/"     # input path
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
df1<-data.frame(longitude=climsoil2$lon[indexlist[[1]]],latitude=climsoil2$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil2$lon[indexlist[[2]]],latitude=climsoil2$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil2$lon[indexlist[[3]]],latitude=climsoil2$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil2$lon[indexlist[[4]]],latitude=climsoil2$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil2$lon[indexlist[[5]]],latitude=climsoil2$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil2$lon[indexlist[[6]]],latitude=climsoil2$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil2$lon[indexlist[[7]]],latitude=climsoil2$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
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
#str(out)
#values(out)
testmask<-rasterize(gerpolyWGS,x.somo,"RS")
plot(testmask)
testmask
testmask2<-rasterize(gerpolyWGS,x.grace,"RS")
plot(testmask2)
testmask2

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

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")

library(cowplot)
library(ggplot2)
library(gridGraphics)

#png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap_grace_somo_4c.png",width = 25,height = 8,units = "cm",
#    res=300,pointsize = 10)
#ggdraw() +
#  draw_plot(p1, x = 0/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p2, x = 1/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p3, x = 2/3, y = 0, width = 1/3, height = 1) 
  #draw_plot_label(label = c("A", "B", "C"), size = 15,
#                x = c(0, 0.5, 0), y = c(1, 1, 0.5))
#dev.off()

png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap2_grace_somo_4c_bwi2.png",width = 25,height = 8,units = "cm",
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


###################### 2003
#map minimum 2003
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2003/06/01"),to=as.Date("2003/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/lonlat_europe.rds")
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
str(somo.l1)

year18somo<-seq(from=as.Date("2003/01/01"),to=as.Date("2003/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo.l1[16,indsomo,,])

somomap<-apply(somo.l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo.l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo.l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/layer2/"     # input path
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
df1<-data.frame(longitude=climsoil2$lon[indexlist[[1]]],latitude=climsoil2$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil2$lon[indexlist[[2]]],latitude=climsoil2$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil2$lon[indexlist[[3]]],latitude=climsoil2$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil2$lon[indexlist[[4]]],latitude=climsoil2$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil2$lon[indexlist[[5]]],latitude=climsoil2$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil2$lon[indexlist[[6]]],latitude=climsoil2$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil2$lon[indexlist[[7]]],latitude=climsoil2$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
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
#str(out)
#values(out)
testmask<-rasterize(gerpolyWGS,x.somo,"RS")
plot(testmask)
testmask
testmask2<-rasterize(gerpolyWGS,x.grace,"RS")
plot(testmask2)
testmask2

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

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")

library(cowplot)
library(ggplot2)
library(gridGraphics)

#png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap_grace_somo_4c.png",width = 25,height = 8,units = "cm",
#    res=300,pointsize = 10)
#ggdraw() +
#  draw_plot(p1, x = 0/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p2, x = 1/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p3, x = 2/3, y = 0, width = 1/3, height = 1) 
#draw_plot_label(label = c("A", "B", "C"), size = 15,
#                x = c(0, 0.5, 0), y = c(1, 1, 0.5))
#dev.off()

png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap2_grace_somo_4c_bwi2_2003.png",width = 25,height = 8,units = "cm",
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


###################### 2004
#map minimum 2004
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2004/06/01"),to=as.Date("2004/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/lonlat_europe.rds")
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
str(somo.l1)

year18somo<-seq(from=as.Date("2004/01/01"),to=as.Date("2004/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo.l1[16,indsomo,,])

somomap<-apply(somo.l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo.l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo.l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/layer2/"     # input path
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
df1<-data.frame(longitude=climsoil2$lon[indexlist[[1]]],latitude=climsoil2$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil2$lon[indexlist[[2]]],latitude=climsoil2$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil2$lon[indexlist[[3]]],latitude=climsoil2$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil2$lon[indexlist[[4]]],latitude=climsoil2$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil2$lon[indexlist[[5]]],latitude=climsoil2$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil2$lon[indexlist[[6]]],latitude=climsoil2$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil2$lon[indexlist[[7]]],latitude=climsoil2$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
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
#str(out)
#values(out)
testmask<-rasterize(gerpolyWGS,x.somo,"RS")
plot(testmask)
testmask
testmask2<-rasterize(gerpolyWGS,x.grace,"RS")
plot(testmask2)
testmask2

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

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")

library(cowplot)
library(ggplot2)
library(gridGraphics)

#png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap_grace_somo_4c.png",width = 25,height = 8,units = "cm",
#    res=300,pointsize = 10)
#ggdraw() +
#  draw_plot(p1, x = 0/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p2, x = 1/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p3, x = 2/3, y = 0, width = 1/3, height = 1) 
#draw_plot_label(label = c("A", "B", "C"), size = 15,
#                x = c(0, 0.5, 0), y = c(1, 1, 0.5))
#dev.off()

png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap2_grace_somo_4c_bwi2_2004.png",width = 25,height = 8,units = "cm",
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



###################### 2012
#map minimum 2012
datvek[datvek %in% dv.grace]
summer18<-seq(from=as.Date("2012/06/01"),to=as.Date("2012/08/31"),by="day")

str(perc.grace)
str(perc.grace[dv.grace %in% summer18,,])

gracemap<-apply(perc.grace[dv.grace %in% summer18,,],c(2,3),mean,na.rm=T)
str(gracemap)
lonlat_grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/lonlat_europe.rds")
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
str(somo.l1)

year18somo<-seq(from=as.Date("2012/01/01"),to=as.Date("2012/12/31"),by="day")
indsomo<-which(year18somo %in% summer18)
str(somo.l1[16,indsomo,,])

somomap<-apply(somo.l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo.l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo.l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200
str(somomap)
inputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/layer2/"     # input path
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
df1<-data.frame(longitude=climsoil2$lon[indexlist[[1]]],latitude=climsoil2$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
str(df1)
df2<-data.frame(longitude=climsoil2$lon[indexlist[[2]]],latitude=climsoil2$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
df3<-data.frame(longitude=climsoil2$lon[indexlist[[3]]],latitude=climsoil2$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
df4<-data.frame(longitude=climsoil2$lon[indexlist[[4]]],latitude=climsoil2$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
df5<-data.frame(longitude=climsoil2$lon[indexlist[[5]]],latitude=climsoil2$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
df6<-data.frame(longitude=climsoil2$lon[indexlist[[6]]],latitude=climsoil2$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
df7<-data.frame(longitude=climsoil2$lon[indexlist[[7]]],latitude=climsoil2$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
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
#str(out)
#values(out)
testmask<-rasterize(gerpolyWGS,x.somo,"RS")
plot(testmask)
testmask
testmask2<-rasterize(gerpolyWGS,x.grace,"RS")
plot(testmask2)
testmask2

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

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation.Rdata")

library(cowplot)
library(ggplot2)
library(gridGraphics)

#png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap_grace_somo_4c.png",width = 25,height = 8,units = "cm",
#    res=300,pointsize = 10)
#ggdraw() +
#  draw_plot(p1, x = 0/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p2, x = 1/3, y = 0, width = 1/3, height = 1) +
#  draw_plot(p3, x = 2/3, y = 0, width = 1/3, height = 1) 
#draw_plot_label(label = c("A", "B", "C"), size = 15,
#                x = c(0, 0.5, 0), y = c(1, 1, 0.5))
#dev.off()

png("c:/Users/gutsch/Documents/drought_study/newsim/rastermap2_grace_somo_4c_bwi2_2012.png",width = 25,height = 8,units = "cm",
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






#try correlation gridcell time series
#somo grace
# distance in km of two locations given by decimal longitude and latitude
# each location is characized by a location vector loc=(lon,lat)
dis <- function(loc1,loc2) {
  round(6371.11*acos(sin(loc1[2]*3.14159/180)*sin(loc2[2]*3.14159/180)+cos(loc2[2]*3.14159/180)*cos(loc1[2]*3.14159/180)*cos(abs(loc1[1]*3.14159/180-loc2[1]*3.14159/180))),2)
}


str(copygrace)
grlonlat<-xyFromCell(copygrace,seq(1,ncell(copygrace)))
somolonlat<-xyFromCell(copysomo,seq(1,ncell(copysomo)))
findall<-function(scell){
  loc1<-c(somolonlat[,1][scell],somolonlat[,2][scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    grlonlat[,1],grlonlat[,2])
  out<-order(check)[1]
  return(out)
}

dis.somo<-sapply(seq(1,ncell(copysomo)),findall)
str(dis.somo)

str(somo.l1)
str(perc.grace)
length(lonGRACE)

lonlat_grace$lon[lonGRACE]
lonlat_grace$lat[latGRACE]  #has to be reverse

#as.vector matrix pro tag und jahr
i<-2003
j<-1
ny<-0
tssomo<-array(NA,dim = c(time=length(datvek),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek,lonGsomo,latGsomo))
str(tssomo)
i<-1
j<-1

for (i in seq(along=lonGsomo)){
  for (j in seq(along=latGsomo)){
  tsx<-c(t(somo.l1[,,i,j]))*100+c(t(somo.l2[,,i,j]))*200+c(t(somo.l3[,,i,j]))*200
  if(all(is.na(tsx))) next
  indNA<-which(is.na(tsx))
  tsx<-tsx[-indNA]
  ztsx<-(tsx-mean(tsx))/sd(tsx)
  tssomo[,i,j]<-ztsx
      }
}
str(tssomo)
length(datvek)
hist(tssomo)
plot(tssomo[,40,30])

str(copysomo)
str(climsoil2)
str(c4.mm1)

somolonlat<-xyFromCell(copysomo,seq(1,ncell(copysomo)))
findall<-function(scell){
  loc1<-c(climsoil2$lon[scell],climsoil2$lat[scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    somolonlat[,1],somolonlat[,2])
  out<-order(check)[1]
  return(out)
}

dis.4c<-sapply(seq(1,length(climsoil2$id2)),findall)
str(dis.4c)
somolonlat[dis.4c[1:10],]
climsoil2[1:10,c("lon","lat")]

#saveRDS(dis.4c,"c:/Users/gutsch/Documents/drought_study/soildata/indexlist_distance_4c_somo_bwi2.rds")
#saveRDS(dis.somo,"c:/Users/gutsch/Documents/drought_study/soildata/indexlist_distance_somo_grace.rds")
str(c4.mm1)
c4all<-rbind(c4.mm1,c4.mm2,c4.mm3,c4.mm4,c4.mm5,c4.mm6,c4.mm7)
str(c4all)
str(apply(c4all,2,mean))
str(somolonlat)

ts4c<-array(NA,dim = c(time=length(datvek),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek,lonGsomo,latGsomo))
indexsomo<-0
for (j in seq(along=latGsomo)){
  for (i in seq(along=lonGsomo)){
    indexsomo<-indexsomo+1
    tmp<-c4all[dis.4c==indexsomo,]
    if (is.null(dim(tmp))) tsx<-tmp
    else tsx<-apply(tmp,2,mean,na.rm=T)
    if(all(is.na(tsx))) next
    ztsx<-(tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
    ts4c[,i,j]<-ztsx
  }
print(i)
}


plot(datvek,tssomo[,20,30])
lines(datvek,ts4c[,20,30])
mod<-summary(lm(tssomo[,40,30]~ts4c[,40,30]))
str(mod)
mod$r.squared

plot(tssomo[,40,30],ts4c[,40,30])

str(somomap)

r2somo.4c<-matrix(NA,nrow=length(lonGsomo),ncol=length(latGsomo))
for (i in seq(along=lonGsomo)){
  for (j in seq(along=latGsomo)){
    y<-tssomo[,i,j]
    x<-ts4c[,i,j]
    if(all(is.na(x))) next
    if(all(is.na(y))) next
    mod<-summary(lm(y~x))
    r2somo.4c[i,j]<-mod$r.squared
  }
  print(i)
}
hist(r2somo.4c)

reg4csomo<-copysomo
values(reg4csomo) <- t(r2somo.4c)

plot(reg4csomo,col=rev(tim.colors()))

#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap_bwi2.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap_bwi2.Rdata")
#annual minimum
str(tssomo)
str(yvec)
i<-20
j<-40
r2somo.4c.amin<-matrix(NA,nrow=length(lonGsomo),ncol=length(latGsomo))
for (i in seq(along=lonGsomo)){
  for (j in seq(along=latGsomo)){
    y<-tapply(tssomo[,i,j],yvec,min,na.rm=T)
    x<-tapply(ts4c[,i,j],yvec,min,na.rm=T)
    if(all(is.na(x)) | all(is.infinite(x))) next
    if(all(is.na(y)) | all(is.infinite(y))) next
    mod<-summary(lm(y~x))
    r2somo.4c.amin[i,j]<-mod$r.squared
  }
  print(i)
}
hist(r2somo.4c.amin)

reg4csomoamin<-copysomo
values(reg4csomoamin) <- t(r2somo.4c.amin)

e <- c(5.5, 15.5, 47, 55)
eleg <- c(16.5, 17, 47.3, 54.3)
plg = list(ext=eleg,title = expression(bold("R²")))

png("c:/Users/gutsch/Documents/drought_study/newsim/corrmap_day_annu_somo_4c_bwi2.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
plot(reg4csomo,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(reg4csomoamin,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(lonGsomo-13))[1]
ilat1<-order(abs(latGsomo-52))[1]
ilon2<-order(abs(lonGsomo-8))[1]
ilat2<-order(abs(latGsomo-48))[1]


r2somo.4c[ilon1,ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_somo_4c_13_52_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(datvek,tssomo[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily")
points(datvek,tssomo[,ilon1,ilat1],pch=4)
lines(datvek,ts4c[,ilon1,ilat1],col="red")
dev.off()

r2somo.4c.amin[ilon1,ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_somo_4c_13_52_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tssomo[,ilon1,ilat1],yvec,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tssomo[,ilon1,ilat1],yvec,min,na.rm=T))
lines(2003:2020,tapply(ts4c[,ilon1,ilat1],yvec,min,na.rm=T),col="red")
dev.off()

r2somo.4c[ilon2,ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_somo_4c_8_48_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(datvek,tssomo[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily")
points(datvek,tssomo[,ilon2,ilat2],pch=4)
lines(datvek,ts4c[,ilon2,ilat2],col="red")
dev.off()

r2somo.4c.amin[ilon2,ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_somo_4c_8_48_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tssomo[,ilon2,ilat2],yvec,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tssomo[,ilon2,ilat2],yvec,min,na.rm=T))
lines(2003:2020,tapply(ts4c[,ilon2,ilat2],yvec,min,na.rm=T),col="red")
dev.off()

## 4C GRACE
longraceAR<-lonlat_grace$lon[lonGRACE]
latgraceAR<-lonlat_grace$lat[latGRACE]  #has to be reverse
str(perc.grace)
length(latgraceAR)

tsgrace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
str(tsgrace)
i<-1
j<-1

for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    if(all(is.na(perc.grace[,i,j]))) next
    indNA<-which(is.na(perc.grace[,i,j]))
    if (length(indNA)>0)tsx<-perc.grace[,i,j][-indNA]
    else tsx<-perc.grace[,i,j]
    ztsx<-(tsx-mean(tsx))/sd(tsx)
    tsgrace[,i,j]<-ztsx
  }
}
str(tsgrace)
length(dv.grace)

hist(tsgrace)
plot(tsgrace[,15,15],type="l")
str(copygrace)

gracelonlat<-xyFromCell(copygrace,seq(1,ncell(copygrace)))

findall<-function(scell){
  loc1<-c(climsoil2$lon[scell],climsoil2$lat[scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    gracelonlat[,1],gracelonlat[,2])
  out<-order(check)[1]
  return(out)
}

dis.4c.grace<-sapply(seq(1,length(climsoil2$id2)),findall)
str(dis.4c.grace)
gracelonlat[dis.4c.grace[1:10],]
climsoil2[1:10,c("lon","lat")]

#saveRDS(dis.4c.grace,"c:/Users/gutsch/Documents/drought_study/soildata/indexlist_distance_4c_grace_bwi2.rds")

str(c4all)
str(apply(c4all,2,mean))
str(somolonlat)
indtime<-which(datvek %in% dv.grace)

ts4c.grace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
indexgrace<-0
for (j in seq(along=latgraceAR)){
  for (i in seq(along=longraceAR)){
    indexgrace<-indexgrace+1
    print(c(i,j,indexgrace))
    tmp<-c4all[dis.4c.grace==indexgrace,indtime]
    if (is.null(dim(tmp))) tsx<-tmp
    else tsx<-apply(tmp,2,mean,na.rm=T)
    if(all(is.na(tsx))) next
    ztsx<-(tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
    ts4c.grace[,i,j]<-ztsx
  }
}


plot(dv.grace,tsgrace[,15,33-15],ylim=c(-3,3))
lines(dv.grace,ts4c.grace[,15,15])
mod<-summary(lm(tsgrace[,15,15]~ts4c.grace[,15,15]))
mod
mod$r.squared

plot(tsgrace[,15,33-15],ts4c.grace[,15,15])

str(gracemap)

# x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
#                 xmax=max(lonlat_grace$lon[lonGRACE]),
#                 ymin=min(lonlat_grace$lat[latGRACE]),
#                 ymax=max(lonlat_grace$lat[latGRACE]))
# str(x.grace)
# 
# values(x.grace) <- t(mirror(gracemap))
# 
# plot(x.grace,col=rev(tim.colors()))

str(somomap)

r2grace.4c<-matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    y<-tsgrace[,i,33-j]
    x<-ts4c.grace[,i,j]
    if(all(is.na(x))) next
    if(all(is.na(y))) next
    mod<-summary(lm(y~x))
    r2grace.4c[i,j]<-mod$r.squared
  }
  print(i)
}
hist(r2grace.4c)

#t(mirror(gracemap))

reg4cgrace<-x.grace
values(reg4cgrace) <- t(r2grace.4c)
copygrace2<-reg4cgrace
values(copygrace2)<-NA
values(copygrace2)[!is.na(values(testmask2))]<-values(reg4cgrace)[!is.na(values(testmask2))]
plot(copygrace2,col=rev(tim.colors()))


#annual minimum
str(tsgrace)
str(year.grace)
i<-15
j<-15
r2grace.4c.amin<-matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    y<-tapply(tsgrace[,i,33-j],year.grace,min,na.rm=T)
    x<-tapply(ts4c.grace[,i,j],year.grace,min,na.rm=T)
    if(all(is.na(x)) | all(is.infinite(x))) next
    if(all(is.na(y)) | all(is.infinite(y))) next
    mod<-summary(lm(y~x))
    r2grace.4c.amin[i,j]<-mod$r.squared
  }
  print(i)
}

hist(r2grace.4c.amin)

reg4cgraceamin<-x.grace
values(reg4cgraceamin) <- t(r2grace.4c.amin)
copygrace3<-reg4cgraceamin
values(copygrace3)<-NA
values(copygrace3)[!is.na(values(testmask2))]<-values(reg4cgraceamin)[!is.na(values(testmask2))]
plot(copygrace3,col=rev(tim.colors()))

e <- c(5.5, 15.5, 47, 55)
eleg <- c(16.5, 17, 47.3, 54.3)
plg = list(ext=eleg,title = expression(bold("R²")))

png("c:/Users/gutsch/Documents/drought_study/newsim/corrmap_day_annu_grace_4c_bwi2.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
plot(copygrace2,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(copygrace3,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(longraceAR-13))[1]
ilat1<-order(abs(latgraceAR-52))[1]
ilon2<-order(abs(longraceAR-8))[1]
ilat2<-order(abs(latgraceAR-48))[1]


r2grace.4c[ilon1,33-ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_grace_4c_13_52_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon1,ilat1],pch=4)
lines(dv.grace,ts4c.grace[,ilon1,33-ilat1],col="red")
dev.off()

r2grace.4c.amin[ilon1,33-ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_grace_4c_13_52_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T))
lines(2003:2020,tapply(ts4c.grace[,ilon1,33-ilat1],year.grace,min,na.rm=T),col="red")
dev.off()

r2grace.4c[ilon2,33-ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_grace_4c_8_48_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon2,ilat2],pch=4)
lines(dv.grace,ts4c.grace[,ilon2,33-ilat2],col="red")
dev.off()

r2grace.4c.amin[ilon2,33-ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_grace_4c_8_48_bwi2.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T))
lines(2003:2020,tapply(ts4c.grace[,ilon2,33-ilat2],year.grace,min,na.rm=T),col="red")
dev.off()


#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap_bwi2.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap_bwi2.Rdata")

## SoMo GRACE
longraceAR<-lonlat_grace$lon[lonGRACE]
latgraceAR<-lonlat_grace$lat[latGRACE]  #has to be reverse
str(perc.grace)
length(latgraceAR)

tsgrace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
str(tsgrace)
i<-1
j<-1

for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    if(all(is.na(perc.grace[,i,j]))) next
    indNA<-which(is.na(perc.grace[,i,j]))
    if (length(indNA)>0)tsx<-perc.grace[,i,j][-indNA]
    else tsx<-perc.grace[,i,j]
    ztsx<-(tsx-mean(tsx))/sd(tsx)
    tsgrace[,i,j]<-ztsx
  }
}
str(tsgrace)
length(dv.grace)

hist(tsgrace)
plot(tsgrace[,15,15],type="l")
str(copygrace)

gracelonlat<-xyFromCell(copygrace,seq(1,ncell(copygrace)))

findall<-function(scell){
  loc1<-c(somolonlat[,1][scell],somolonlat[,2][scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    gracelonlat[,1],gracelonlat[,2])
  out<-order(check)[1]
  return(out)
}

dis.4c.grace<-sapply(seq(1,length(climsoil2$id2)),findall)
str(dis.4c.grace)
gracelonlat[dis.4c.grace[1:10],]
climsoil2[1:10,c("lon","lat")]

#dis.somo<-readRDS("c:/Users/gutsch/Documents/drought_study/soildata/indexlist_distance_somo_grace.rds")
str(dis.somo)

str(tssomo)
indtime<-which(datvek %in% dv.grace)
lonlat.unique<-list(xuni=unique(somolonlat[,1])[order(unique(somolonlat[,1]),decreasing = F)],yuni=unique(somolonlat[,2])[order(unique(somolonlat[,2]),decreasing = T)])
tssomo.grace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
indexgrace<-0
for (j in seq(along=latgraceAR)){
  for (i in seq(along=longraceAR)){
    indexgrace<-indexgrace+1
    print(c(i,j,indexgrace))
    lonindex<-which(lonlat.unique[[1]] %in% somolonlat[dis.somo==indexgrace,1])
    latindex<-which(lonlat.unique[[2]] %in% somolonlat[dis.somo==indexgrace,2])
    tmp<-apply(tssomo[indtime,lonindex,latindex],c(1),mean,na.rm=T)
    if (is.null(dim(tmp))) tsx<-tmp
    else tsx<-tmp
    if(all(is.na(tsx))) next
    ztsx<-(tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
    tssomo.grace[,i,j]<-ztsx
  }
}


plot(dv.grace,tsgrace[,15,33-15],ylim=c(-3,3))
lines(dv.grace,tssomo.grace[,15,15])
mod<-summary(lm(tsgrace[,15,15]~tssomo.grace[,15,15]))
mod
mod$r.squared

plot(tsgrace[,15,33-15],ts4c.grace[,15,15])

str(gracemap)

# x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
#                 xmax=max(lonlat_grace$lon[lonGRACE]),
#                 ymin=min(lonlat_grace$lat[latGRACE]),
#                 ymax=max(lonlat_grace$lat[latGRACE]))
# str(x.grace)
# 
# values(x.grace) <- t(mirror(gracemap))
# 
# plot(x.grace,col=rev(tim.colors()))

str(somomap)

r2grace.somo<-matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    y<-tsgrace[,i,33-j]
    x<-tssomo.grace[,i,j]
    if(all(is.na(x))) next
    if(all(is.na(y))) next
    mod<-summary(lm(y~x))
    r2grace.somo[i,j]<-mod$r.squared
  }
  print(i)
}
hist(r2grace.somo)

#t(mirror(gracemap))

regsomograce<-x.grace
values(regsomograce) <- t(r2grace.somo)
copygrace4<-regsomograce
values(copygrace4)<-NA
values(copygrace4)[!is.na(values(testmask2))]<-values(regsomograce)[!is.na(values(testmask2))]
plot(copygrace4,col=rev(tim.colors()))


#annual minimum
str(tsgrace)
str(year.grace)
i<-15
j<-15
r2grace.somo.amin<-matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
for (i in seq(along=longraceAR)){
  for (j in seq(along=latgraceAR)){
    y<-tapply(tsgrace[,i,33-j],year.grace,min,na.rm=T)
    x<-tapply(tssomo.grace[,i,j],year.grace,min,na.rm=T)
    if(all(is.na(x)) | all(is.infinite(x))) next
    if(all(is.na(y)) | all(is.infinite(y))) next
    mod<-summary(lm(y~x))
    r2grace.somo.amin[i,j]<-mod$r.squared
  }
  print(i)
}

hist(r2grace.somo.amin)

regsomograceamin<-x.grace
values(regsomograceamin) <- t(r2grace.somo.amin)
copygrace5<-regsomograceamin
values(copygrace5)<-NA
values(copygrace5)[!is.na(values(testmask2))]<-values(regsomograceamin)[!is.na(values(testmask2))]
plot(copygrace5,col=rev(tim.colors()))

e <- c(5.5, 15.5, 47, 55)
eleg <- c(16.5, 17, 47.3, 54.3)
plg = list(ext=eleg,title = expression(bold("R²")))

png("c:/Users/gutsch/Documents/drought_study/newsim/corrmap_day_annu_grace_somo.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
plot(copygrace4,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(copygrace5,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(longraceAR-13))[1]
ilat1<-order(abs(latgraceAR-52))[1]
ilon2<-order(abs(longraceAR-8))[1]
ilat2<-order(abs(latgraceAR-48))[1]


r2grace.somo[ilon1,33-ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_grace_somo_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon1,ilat1],pch=4)
lines(dv.grace,tssomo.grace[,ilon1,33-ilat1],col="red")
dev.off()

r2grace.somo.amin[ilon1,33-ilat1]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_grace_somo_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T))
lines(2003:2020,tapply(tssomo.grace[,ilon1,33-ilat1],year.grace,min,na.rm=T),col="red")
dev.off()

r2grace.somo[ilon2,33-ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_day_grace_somo_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon2,ilat2],pch=4)
lines(dv.grace,tssomo.grace[,ilon2,33-ilat2],col="red")
dev.off()

r2grace.somo.amin[ilon2,33-ilat2]
png("c:/Users/gutsch/Documents/drought_study/newsim/correxample_annu_grace_somo_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T))
lines(2003:2020,tapply(tssomo.grace[,ilon2,33-ilat2],year.grace,min,na.rm=T),col="red")
dev.off()


#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")