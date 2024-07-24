rm(list=ls())
#library(ncdf)
library(ncdf4)
library(fields)
library(terra)
library(RColorBrewer)
mirror<-function (x) #Mirrors a matrix upside-down. 
{
  xx <- as.data.frame(x)
  xx <- rev(xx)
  xx <- as.matrix(xx)
  xx
}

###############################################################
##### SETTINGS ################################################
###############################################################
#SoMo.ml-EU
#daily soil moisture (0-10, 10-30, and 30-50 cm depths)

inputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/layer2/"     # input path
outputDir<-"c:/Users/gutsch/Documents/drought_study/soildata/"  # output path
lf<-list.files(inputDir)
year<-as.integer(substr(lf,19,23))
year<-year[order(year)]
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
lonG<-lon[indlon]
latG<-lat[indlat]

daysDat<-ncvar_get(ncdf_file_1,"time")
intest<-ncvar_get(ncdf_file_1,"layer2")
nc_close(ncdf_file_1)

test<-array(NA,dim = c(length(lf),366,length(indlon),length(indlat)))

i<-1
for (i in seq(along=lf)){
ncdf_file_1<-nc_open(paste0(inputDir,lf[i]))
#print(ncdf_file_1)
# get longitude and latitude
intest<-ncvar_get(ncdf_file_1,"layer2")
nc_close(ncdf_file_1)
for (j in seq(along=intest[1,1,]))
test[i,j,,]<-intest[indlon,indlat,j]
print(i)
}

str(test)
pout<-apply(test,c(3,4),mean,na.rm=T)
str(pout)

image.plot(lon[indlon],rev(lat[indlat]),mirror(pout), col=rev(tim.colors()))
title(main = "Mean root zone soil moisture percentile 2003-2020")

#time series
#saveRDS(test,"c:/Users/gutsch/Documents/drought_study/soildata/test_layer2_ger.rds")


checkts<-test[,,order(abs(lonG-12.05))[1],order(abs(latG-52.05))[1]]
checktsv<-numeric()
for (i in seq(along=checkts[,1])){
  checktsv<-c(checktsv,checkts[i,which(!is.na(checkts[i,]))])
} 

datvek<-seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day")
mvec <-  as.integer(sapply(strsplit(as.character(datvek),"-"),function(x){return(x[[2]])}))
yvec <-  as.integer(sapply(strsplit(as.character(datvek),"-"),function(x){return(x[[1]])}))

datvek[length(datvek)]
length(checktsv)
plot(datvek,checktsv)
mstart<-mean(checktsv[mvec %in% c(1,2)])
abline(h=mstart)

zvek<-(checktsv-mean(checktsv))/sd(checktsv)
plot(datvek,zvek)

dat<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/simout/outlist_day_21001_28000.rds")
soil<-readRDS("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/simout/outlist_soilini_21001_28000.rds")
length(soil)
length(dat)
#simulated with ordered id2=standid_bwi von 1_7000, so if length=7000 then all ok
climsoil<-read.table("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
str(climsoil)
climsoil<-climsoil[order(climsoil$id2),]
idtrae<-climsoil$id
indlook<-27784-21001
dat[[indlook]]
climsoil$nroot_bgr[27784]
climsoil$nroot_default[27784]
climsoil$rootNFK[27784]
soil[[indlook]]
#Layer Depth(cm) F-cap(mm) F-cap(Vol%)   Wiltp(mm) Wiltp(Vol%) Pore vol. Skel.(Vol%) Density  Spheat      pH    Wlam Water(mm) Water(Vol%) Soil-temp. C_opm g/m2 C_hum g/m2 N_opm g/m2 N_hum g/m2 NH4 g/m2 NO3 g/m2  humus part d_mass g/m2  Clay  Silt  Sand
#fcap-wilp->V3-V5
cumsum(soil[[indlook]]$V3-soil[[indlook]]$V5)[2]
#seems to be the same as climsoil rootNFK as it should be
day4c<-seq(from=as.Date("1961/01/01"),to=as.Date("2021/12/31"),by="day")

length(day4c)
length(dat[[indlook]])
check4cts<-dat[[indlook]][-1]
sub4cday<-which(day4c %in% datvek)
daysub<-day4c[sub4cday]
check4csub<-check4cts[sub4cday]
zvek.4c<-(check4csub-mean(check4csub))/sd(check4csub)

par(mfrow=c(2,2))
plot(daysub,check4csub,type="l")
plot(datvek,checktsv,type="l")
plot(daysub,zvek.4c,type="l")
lines(datvek,zvek,col="red")
plot(daysub,zvek.4c-zvek,type="l")
min.test<-tapply(zvek,yvec,min)
min.4c<-tapply(zvek.4c,yvec,min)
plot(year,min.4c,type="l",ylim=c(-3,0))
lines(year,min.test,col="red")
plot(min.4c,min.test)
summary(lm(min.test~min.4c))


##auslesen aller daten
finam<-indexlist<-list("1_7000","7001_14000","14001_21000","21001_28000","28001_35000","35001_42000","42001_48503")
indexlist<-list(seq(1,7000),seq(7001,14000),seq(14001,21000),seq(21001,28000),seq(28001,35000),seq(35001,42000),seq(42001,48503))

i<-1
#dat<-readRDS(paste0("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/simout/outlist_day_",finam[1],".rds"))

#leind<-sapply(dat,function(x)length(x))
matout2<-matrix(NA,ncol=length(sub4cday),nrow=1)
x<-dat[[1]]
plot(x)
plot(x[-1][sub4cday])
test<-sapply(dat[1],
       function(x)return(x[-1][sub4cday]))
plot(test)

for (i in seq(along=finam)){
dat<-readRDS(paste0("c:/Users/gutsch/Documents/drought_study/newsim/dwd6121/simout/outlist_day_",finam[i],".rds"))
print(length(dat))
leind<-sapply(dat,function(x)length(x))
matout<-matrix(NA,nrow=length(dat),ncol=length(sub4cday))
for (j in 1:length(dat)){
if (length(dat[[j]])!= max(leind,na.rm=T)) next
matout[j,]<-dat[[j]][-1][sub4cday]
print(j)}
saveRDS(matout,paste0("c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_",i,"_2003_2020.rds"))
print(i)
}
rm(dat)

str(matout2)
matout2<-matout2[-1,]

#saveRDS(matout2,"c:/Users/gutsch/Documents/drought_study/soildata/ergeb4c_2003_2020.rds")


## Lade GRACE Zeitserien
lf<-list.files("c:/Users/gutsch/Documents/imaestro/climatedata/grace")
lf<-grep("GRACEDADM",lf,value = T)
dates<-substr(lf,26,33)
?as.Date

dv.grace<-as.Date(dates,"%Y%m%d")
year.grace<-as.integer(substr(dates,1,4))
month.grace<-as.integer(substr(dates,5,6))
day.grace<-as.integer(substr(dates,7,8))

#rtzsm_inst
#select_box 0,50 lon, 30,70 lat
#ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
# get longitude and latitude
#lon <- ncvar_get(ncdf_file_1,"lon")
#nlon <- dim(lon)#nrows
#lat <- ncvar_get(ncdf_file_1,"lat")
#nlat <- dim(lat)#ncols
#nc_close(ncdf_file_1)
#indlon<-which(lon>0 & lon<50)
#indlat<-which(lat>30 & lat<70)
#test<-array(NA,dim = c(length(lf),length(indlon),length(indlat)))

lonlat_grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/lonlat_europe.rds")
grace<-readRDS("c:/Users/gutsch/Documents/imaestro/climatedata/grace/analy/rtzsm_array_europe.rds")
str(grace)
str(lonlat_grace)
#indlon<-which(lon>5.75 & lon<15.25)
#indlat<-which(lat>47.25 & lat<55.25)

lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
jvekGRACE<-unique(year.grace)
graceGER<-grace[,lonGRACE,latGRACE]
str(graceGER)
apply(graceGER,c(1),mean,na.rm=T)
