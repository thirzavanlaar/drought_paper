rm(list=ls())
#library(plantecophys)


#climate time series tobias
#De Martonne aridity index is the ratio between the annual amount of precipitation and anual mean of temperature plus 10 Celsius. 
#reference: De Martonne E., 1926. Une nouvelle fonction climatologique: L'indice d'aridité. La Meteorologie, 449-458. 
#model<-c("GFDL-ESM4","IPSL-CM6A-LR","MPI-ESM1-2-HR","MRI-ESM2-0","UKESM1-0-LL")
#scen<-c("ssp126","ssp245","ssp370","ssp585")
#path<-c("/p/projects/imaestro/klimaschutzgutachten/star/")
#model_hist<-c("GFDL-ESM4","IPSL-CM6A-LR","MPI-ESM1-2-HR","MRI-ESM2-0","UKESM1-0-LL","GSWP3-W5E5")
#path_hist<-c("/p/projects/imaestro/drought/run_mg_oct20/clim_data/star/historical/")
#model_counterf<-c("GSWP3-W5E5")
#path_counterf<-c("/p/projects/imaestro/klimaschutzgutachten/star/counterfactual/")
#model_DWD<-c("star")
#path_DWD<-c("c:/Users/gutsch/Documents/drought_study/newsim/")
#scen_DWD<-c("dwd6121")
pathin <- "/p/projects/ou/rd2/fer/climate_data/dwd/star_23_corrected/"
pathout<-"/p/projects/imaestro/drought/climate_data_regression/data/"

#filnam<-paste0(seq(10001,10340),"basz_drought.dat")
filenames <- list.files(pathin,pattern="basz_drought.dat")
##########################################################################
###########################################################
headernames <- c("day", "mon", "year", "tmax", "tmean", "tmin", "pcp", "relh", "airp", "sph", "sun", "cloud", "rad", "wind")



#x<-filnam[1]

getVariables <- function(file){
  dat <- read.table(paste0(pathin,file),header=T)
  names(dat) <- headernames
  # To get rid of the -99.99 values:
  dat$relh[dat$relh<(-50)] <- mean(dat$relh[dat$relh>0])
  dat$tmax[dat$tmax<(-50)] <- mean(dat$tmax[dat$tmax>(-50)])
  dat$tmin[dat$tmin<(-50)] <- mean(dat$tmin[dat$tmin>(-50)])
  dat$tmean[dat$tmean<(-50)] <- mean(dat$tmean[dat$tmean>(-50)])
  dat$pcp[dat$pcp<(-50)] <- mean(dat$pcp[dat$pcp>=0])
  dat$airp[dat$airp<(-50)] <- mean(dat$airp[dat$airp>0])
  dat$rad[dat$rad<(-50)] <- mean(dat$rad[dat$rad>0])
  dat$wind[dat$wind<(-50)] <- mean(dat$wind[dat$wind>0])
  
  pet.pt<-pet.PT.4c(airtemp=dat$tmean,rad=dat$rad,hum=dat$relh,press=dat$airp)  #PET in [mm]
  kwb<-dat$pcp-pet.pt
  vpd.ep <- plantecophys::RHtoVPD(dat$relh, (dat$tmax+dat$tmin)/2, Pa = dat$airp/10) #from hPa to kPa  output vpd in [kPa]
  annT<-tapply(dat$tmean,dat$year,mean,na.rm=T)
  annP<-tapply(dat$pcp,dat$year,sum,na.rm=T)
  annR<-tapply(dat$rad,dat$year,mean,na.rm=T)
  annkwb<-tapply(kwb,dat$year,sum,na.rm=T)
  annvpd<-tapply(vpd.ep,dat$year,mean,na.rm=T)
  vegkwb<-tapply(kwb[dat$mon %in% seq(4,9)],dat$year[dat$mon %in% seq(4,9)],sum,na.rm=T)
  vegvpd<-tapply(vpd.ep[dat$mon %in% seq(4,9)],dat$year[dat$mon %in% seq(4,9)],mean,na.rm=T)
  condday<-tapply(dat$pcp[dat$mon %in% seq(4,9)],dat$year[dat$mon %in% seq(4,9)],consecdays)
  dp0<-tapply(dat$pcp[dat$pcp<=0.1],dat$year[dat$pcp<=0.1],length)
  gdd5<-tapply(dat$tmax,dat$year,gddspring5)

  #print(annT)
  #print(annP)
  #print(annR)
  #print(annkwb)
  #print(condday)
  #print(annvpd)
  #print(dp0)
  #print(vegkwb)
  #print(vegvpd)
  #print(gdd5)

  return(data.frame(MAT=as.numeric(annT),MAP=as.numeric(annP),MAR=as.numeric(annR),mKWB=as.numeric(annkwb),
               con_dday=as.integer(condday), mVPD=as.numeric(annvpd),
               vegKWB=as.numeric(vegkwb),vegVPD=as.numeric(vegvpd),gdd5=as.numeric(gdd5)))
}

#################################
# model after Eccel 2012: Estimating air humidity from temperature and precipitation measures for modelling applications, Meteorol. Appl. 19
humModel <- function(TMIN,TMEAN) {
  
    e <- 6.1078 * exp(17.269 * (TMIN/(TMIN + 237.3)))  #(TG[i]/(TG[i] + 237.3)))
    es <- 6.1078 * exp(17.269 * (TMEAN/(TMEAN + 237.3))) #(TN[i]/(TN[i] + 237.3)))
    rh <- 100 * e/es
    rh[rh>100]<-100
    
  return(rh)
}
#################################
##########################################################################
## Calculation of canopy PET (Priestley Taylor) according to 4C skript PET1 (eva_flag=1)
pet.PT.4c<-function(airtemp,rad,hum,press){
atmp_1 <- 1./(airtemp + 273.3)
svp    <- 6.1078 * exp(17.2694 * airtemp * atmp_1) # saturated vapour pressure (MURRAY, 1967)
vpress <- 0.01 * hum * svp
vpd    <- svp*(1. - hum*0.01)        # vapour pressure deficit

#net radiation according to Federer (1968) and Feddes (1971)
Rnet_fed <- 0.649 * (rad/8.64) - 23    # rad: J/cm2 <-<-> W/m2 
Rnet_fed <- 8.64 * Rnet_fed            # W/m2 <-<-> J/cm2
Rnet_tot <- Rnet_fed
Rnet   <- (Rnet_tot/8.64)              # J/cm2 <-<-> W/m2

alpha <- 1.26 # Priestley-Taylor coefficient
psycro <-0.000662 # psychrometer constant [hPa/K]

gamma  <- psycro * press
delta  <- 239. * 17.4 * svp * atmp_1*atmp_1        # slope of vapour pressure curve
lamb   <- (2.498 - 0.00242*airtemp) * 1E06         # W s /(m2 mm)  J/mm / m2
lamb   <- lamb/86400.      
pet   <- alpha * Rnet * delta/((delta+gamma)*lamb)
return(abs(pet))
}
#####################################################################################
############ maximum length of consecutive days without prec during veg period
#y<-dat$pcp[dat$year==1961]
consecdays<-function(y){
ind0<-which(y<=0.1)
dind0<-diff(ind0)
indp<-which(dind0!=1)
period<-max(diff(indp)-1)
return(period)
}
########################
############
gddspring5<-function(y){
xsub<-sum(y[1:120][y[1:120]>5])
return(xsub)
}
########################

i<-1
j<-1
#x<- filnam[1]

filename <- "62769basz_drought.dat"

#getVariables(filename)


#for (k in seq(along=filenames)) {
#  print(filenames[k])
#  print(getVariables(filenames[k]))
#}

file <- filenames[1]
output <- sapply(filenames,getVariables, simplify=F)
#print(output)
saveRDS(output,paste0(pathout,"dwd23_corrected_newvariables_difens.rds"))
 

for (i in seq(along=model)){
for (j in seq(along=scen)){
  setwd(paste0(path,scen[j],"/",model[i]))
  out<-sapply(filnam,getVariables,simplify = F)
  saveRDS(out,paste0(pathout,scen[j],"_",model[i],"_newvariables_difens.rds"))
  print(i)
}}
out[[1]]
