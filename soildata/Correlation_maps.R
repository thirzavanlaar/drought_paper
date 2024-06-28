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


gerpoly<-vect("../shape_germany/de.shp")
gerpolyWGS<-project(gerpoly,"+proj=lonlat +datum=WGS84")
#plot(gerpolyWGS)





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
c4all<-rbind(c4.mm1,c4.mm2,c4.mm3,c4.mm4,c4.mm5,c4.mm6,c4.mm7)
rm(c4.mm1, c4.mm2, c4.mm3, c4.mm4, c4.mm5, c4.mm6, c4.mm7)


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


lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
length(lonGRACE)
length(latGRACE)

x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE), xmin=min(lonlat_grace$lon[lonGRACE]),
                xmax=max(lonlat_grace$lon[lonGRACE]),
                ymin=min(lonlat_grace$lat[latGRACE]),
                ymax=max(lonlat_grace$lat[latGRACE]))


inputDir<-"soildata/layer2/"     # input path
lf<-list.files(inputDir)
ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))

# This is only 2018?
year18somo<-seq(from=as.Date("2018/01/01"),to=as.Date("2018/12/31"),by="day") # this is not used?
summer18<-seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")
indsomo<-which(year18somo %in% summer18)
somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200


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
rm(ncdf_file_1)

x.somo <- rast(nrow=length(latGsomo), ncol=length(lonGsomo), xmin=min(lonGsomo),
               xmax=max(lonGsomo),
               ymin=min(latGsomo),
               ymax=max(latGsomo))




testmask<-rasterize(gerpolyWGS,x.somo)
testmask2<-rasterize(gerpolyWGS,x.grace)


copygrace<-x.grace
values(copygrace)<-NA
values(copygrace)[!is.na(values(testmask2))]<-values(x.grace)[!is.na(values(testmask2))]

values(x.somo) <- t(somomap)

zv.rastsomo<-(values(x.somo)-mean(values(x.somo),na.rm=T))/sd(values(x.somo),na.rm=T)
copysomo<-x.somo
values(copysomo)<-zv.rastsomo

###############################################################
# all findall functions


findall_4c_somo <- function(scell){
  loc1<-c(climsoil$lon[scell],climsoil$lat[scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    somolonlat[,1],somolonlat[,2])
  out<-order(check)[1]
  return(out)
}

findall_4c_grace <- function(scell){
  loc1<-c(climsoil$lon[scell],climsoil$lat[scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    gracelonlat[,1],gracelonlat[,2])
  out<-order(check)[1]
  return(out)
}

findall_somo_grace<-function(scell){
  loc1<-c(somolonlat[,1][scell],somolonlat[,2][scell])
  check<-mapply(function(x,y){
    return(dis(loc1,c(x,y)))},
    gracelonlat[,1],gracelonlat[,2])
  out<-order(check)[1]
  return(out)
}


#############################################################################################
#############################################################################################
#correlation gridcell time series
#somo 4c
# distance in km of two locations given by decimal longitude and latitude
# each location is characterized by a location vector loc=(lon,lat)
dis <- function(loc1,loc2) {
  round(6371.11*acos(sin(loc1[2]*3.14159/180)*sin(loc2[2]*3.14159/180)+cos(loc2[2]*3.14159/180)*cos(loc1[2]*3.14159/180)*cos(abs(loc1[1]*3.14159/180-loc2[1]*3.14159/180))),2)
}


gracelonlat<-xyFromCell(copygrace,seq(1,ncell(copygrace)))
somolonlat<-xyFromCell(copysomo,seq(1,ncell(copysomo)))

lonlat_grace$lon[lonGRACE]
lonlat_grace$lat[latGRACE]  #has to be reverse

longraceAR<-lonlat_grace$lon[lonGRACE]
latgraceAR<-lonlat_grace$lat[latGRACE]  #has to be reverse




dis.somo<-sapply(seq(1,ncell(copysomo)),findall_somo_grace)
str(dis.somo)




#as.vector matrix pro tag und jahr
tssomo<-array(NA,dim = c(time=length(datvek),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek,lonGsomo,latGsomo))
for (i in seq(along=lonGsomo)){
  for (j in seq(along=latGsomo)){
  tsx<-c(t(somo_l1[,,i,j]))*100+c(t(somo_l2[,,i,j]))*200+c(t(somo_l3[,,i,j]))*200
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



#dis.4c<-sapply(seq(1,length(climsoil$id2)),findall_4c_somo)
#saveRDS(dis.4c,"soildata/indexlist_distance_4c_somo.rds")

dis.4c <- readRDS("soildata/indexlist_distance_4c_somo.rds")
str(dis.4c)
somolonlat[dis.4c[1:10],]
climsoil[1:10,c("lon","lat")]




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


#plot(datvek,tssomo[,20,30])
#lines(datvek,ts4c[,20,30])
#mod<-summary(lm(tssomo[,40,30]~ts4c[,40,30])) # error occurs here
#str(mod)
#mod$r.squared

#plot(tssomo[,40,30],ts4c[,40,30])

#str(somomap)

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

#save.image("soildata/soildatavalidation_corrmap.Rdata")
#load("soildata/soildatavalidation_corrmap.Rdata")
#annual minimum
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
plg = list(ext=eleg,title = expression(bold("R?")))



png("soildata/corrmap_day_annu_somo_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
#plot(reg4csomo,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1), # error here!
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(reg4csomo,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1), # error here!
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
#plot(reg4csomoamin,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(reg4csomoamin,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(lonGsomo-13))[1]
ilat1<-order(abs(latGsomo-52))[1]
ilon2<-order(abs(lonGsomo-8))[1]
ilat2<-order(abs(latGsomo-48))[1]


r2somo.4c[ilon1,ilat1]
png("soildata/correxample_day_somo_4c_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(datvek,tssomo[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily")
points(datvek,tssomo[,ilon1,ilat1],pch=4)
lines(datvek,ts4c[,ilon1,ilat1],col="red")
dev.off()

r2somo.4c.amin[ilon1,ilat1]
png("soildata/correxample_annu_somo_4c_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tssomo[,ilon1,ilat1],yvec,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tssomo[,ilon1,ilat1],yvec,min,na.rm=T))
lines(2003:2020,tapply(ts4c[,ilon1,ilat1],yvec,min,na.rm=T),col="red")
dev.off()

r2somo.4c[ilon2,ilat2]
png("soildata/correxample_day_somo_4c_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(datvek,tssomo[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily")
points(datvek,tssomo[,ilon2,ilat2],pch=4)
lines(datvek,ts4c[,ilon2,ilat2],col="red")
dev.off()

r2somo.4c.amin[ilon2,ilat2]
png("soildata/correxample_annu_somo_4c_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tssomo[,ilon2,ilat2],yvec,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tssomo[,ilon2,ilat2],yvec,min,na.rm=T))
lines(2003:2020,tapply(ts4c[,ilon2,ilat2],yvec,min,na.rm=T),col="red")
dev.off()


#######################################################################################
## 4C GRACE

tsgrace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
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


hist(tsgrace)
plot(tsgrace[,15,15],type="l")
str(copygrace)




#dis.4c.grace<-sapply(seq(1,length(climsoil$id2)),findall_4c_grace)
#saveRDS(dis.4c.grace,"soildata/indexlist_distance_4c_grace.rds")

dis.4c.grace <- readRDS("soildata/indexlist_distance_4c_grace.rds")
str(dis.4c.grace)
gracelonlat[dis.4c.grace[1:10],]
climsoil[1:10,c("lon","lat")]



str(c4all)
#str(apply(c4all,2,mean))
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


reg4cgrace<-x.grace
values(reg4cgrace) <- t(r2grace.4c)
copygrace2<-reg4cgrace
values(copygrace2)<-NA
values(copygrace2)[!is.na(values(testmask2))]<-values(reg4cgrace)[!is.na(values(testmask2))]
plot(copygrace2,col=rev(tim.colors()))


#annual minimum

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
plg = list(ext=eleg,title = expression(bold("R?")))

png("soildata/corrmap_day_annu_grace_4c.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
#plot(copygrace2,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
#plot(copygrace3,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(copygrace2,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
plot(copygrace3,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(longraceAR-13))[1]
ilat1<-order(abs(latgraceAR-52))[1]
ilon2<-order(abs(longraceAR-8))[1]
ilat2<-order(abs(latgraceAR-48))[1]


r2grace.4c[ilon1,33-ilat1]
png("soildata/correxample_day_grace_4c_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon1,ilat1],pch=4)
lines(dv.grace,ts4c.grace[,ilon1,33-ilat1],col="red")
dev.off()

r2grace.4c.amin[ilon1,33-ilat1]
png("soildata/correxample_annu_grace_4c_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T))
lines(2003:2020,tapply(ts4c.grace[,ilon1,33-ilat1],year.grace,min,na.rm=T),col="red")
dev.off()

r2grace.4c[ilon2,33-ilat2]
png("soildata/correxample_day_grace_4c_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon2,ilat2],pch=4)
lines(dv.grace,ts4c.grace[,ilon2,33-ilat2],col="red")
dev.off()

r2grace.4c.amin[ilon2,33-ilat2]
png("soildata/correxample_annu_grace_4c_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T))
lines(2003:2020,tapply(ts4c.grace[,ilon2,33-ilat2],year.grace,min,na.rm=T),col="red")
dev.off()


#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")
##################################################################################
################################################################################
## SoMo GRACE


tsgrace<-array(NA,dim = c(time=length(dv.grace),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace,longraceAR,latgraceAR))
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


hist(tsgrace)
plot(tsgrace[,15,15],type="l")
str(copygrace)

gracelonlat<-xyFromCell(copygrace,seq(1,ncell(copygrace)))


dis.4c.grace<-sapply(seq(1,length(climsoil$id2)),findall_somo_grace) # is this correct?
str(dis.4c.grace)
gracelonlat[dis.4c.grace[1:10],]
climsoil[1:10,c("lon","lat")]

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



regsomograce<-x.grace
values(regsomograce) <- t(r2grace.somo)
copygrace4<-regsomograce
values(copygrace4)<-NA
values(copygrace4)[!is.na(values(testmask2))]<-values(regsomograce)[!is.na(values(testmask2))]
plot(copygrace4,col=rev(tim.colors()))


#annual minimum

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
plg = list(ext=eleg,title = expression(bold("R?")))

png("soildata/corrmap_day_annu_grace_somo.png",width = 25,height = 8,units = "cm",
    res=300,pointsize = 10)
par(las=1,mfrow=c(1,2))
#plot(copygrace4,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
#plot(copygrace5,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
#     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),lty=3,lwd=0.5,col="grey80"),plg=plg)
plot(copygrace4,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
plot(copygrace5,range=c(0,1),col=rev(tim.colors()),grid=T,ext=e,mar=c(2,2,1,1),
     pax=list(xat=seq(5,15,1), yat=seq(47,55,1),col="grey80"),plg=plg)
dev.off()


lonGsomo
ilon1<-order(abs(longraceAR-13))[1]
ilat1<-order(abs(latgraceAR-52))[1]
ilon2<-order(abs(longraceAR-8))[1]
ilat2<-order(abs(latgraceAR-48))[1]


r2grace.somo[ilon1,33-ilat1]
png("soildata/correxample_day_grace_somo_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon1,ilat1],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon1,ilat1],pch=4)
lines(dv.grace,tssomo.grace[,ilon1,33-ilat1],col="red")
dev.off()

r2grace.somo.amin[ilon1,33-ilat1]
png("soildata/correxample_annu_grace_somo_13_52.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon1,ilat1],year.grace,min,na.rm=T))
lines(2003:2020,tapply(tssomo.grace[,ilon1,33-ilat1],year.grace,min,na.rm=T),col="red")
dev.off()

r2grace.somo[ilon2,33-ilat2]
png("soildata/correxample_day_grace_somo_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(dv.grace,tsgrace[,ilon2,ilat2],type="n",xlab="",ylab="zscore daily",ylim=c(-3,3))
points(dv.grace,tsgrace[,ilon2,ilat2],pch=4)
lines(dv.grace,tssomo.grace[,ilon2,33-ilat2],col="red")
dev.off()

r2grace.somo.amin[ilon2,33-ilat2]
png("soildata/correxample_annu_grace_somo_8_48.png",width = 10,height = 7,units = "cm",
    res=300,pointsize = 10)
par(las=1,mar=c(2,4,0.5,0.5))
plot(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T),type="n",ylim=c(-4,0),xlab="",ylab="zscore annual min")
lines(2003:2020,tapply(tsgrace[,ilon2,ilat2],year.grace,min,na.rm=T))
lines(2003:2020,tapply(tssomo.grace[,ilon2,33-ilat2],year.grace,min,na.rm=T),col="red")
dev.off()


#save.image("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")
#load("c:/Users/gutsch/Documents/drought_study/soildata/soildatavalidation_corrmap.Rdata")