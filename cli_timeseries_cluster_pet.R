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
##########################################################################
###########################################################
headernames <- c("day", "mon", "year", "tmax", "tmean", "tmin", "pcp", "relh", "airp", "sph", "sun", "cloud", "rad", "wind")

getVariables <- function(file, mod, scen){
  # for historical: 
  dat <- read.table(paste0(pathin,scen,"/",mod,"/",file),header=F, skip=1)
  # for all others:
  #dat <- read.table(paste0(pathin,scen,"/",mod,"/",file),header=T)
  names(dat) <- headernames
  # To get rid of the -99.99 values:
  dat$relh[dat$relh<(-50)] <- mean(dat$relh[dat$relh>0])
  dat$tmean[dat$tmean<(-50)] <- mean(dat$tmean[dat$tmean>(-50)])
  dat$airp[dat$airp<(-50)] <- mean(dat$airp[dat$airp>0])
  dat$rad[dat$rad<(-50)] <- mean(dat$rad[dat$rad>0])
  
  pet.pt<-pet.PT.4c(airtemp=dat$tmean,rad=dat$rad,hum=dat$relh,press=dat$airp)  #PET in [mm]
  #kwb<-dat$pcp-pet.pt
  #vpd.ep <- plantecophys::RHtoVPD(dat$relh, (dat$tmax+dat$tmin)/2, Pa = dat$airp/10) #from hPa to kPa  output vpd in [kPa]

  return(data.frame(PET=as.numeric(pet.pt)))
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

#filename <- "62769basz_drought.dat"

#getVariables(filename)


#for (k in seq(along=filenames)) {
#  print(filenames[k])
#  print(getVariables(filenames[k]))
#}

#file <- filenames[1]
#output <- sapply(filenames,getVariables, simplify=F)
#print(output)
#saveRDS(output,paste0(pathout,"dwd23_corrected_newvariables_difens.rds"))
 
pathin <- "/p/projects/ou/rd2/fer/climate_data/isimip3/star/"
pathout<-"/p/projects/waldspektrum/thirza/drought_paper/pet/"

model<-c("GFDL-ESM4","IPSL-CM6A-LR","MPI-ESM1-2-HR","MRI-ESM2-0","UKESM1-0-LL")
#scen<-c("ssp126","ssp245","ssp370","ssp585","historical")
#scen<-c("ssp126","ssp245","ssp370","ssp585")
scen <- "historical"

#filnam<-paste0(seq(10001,10340),"basz_drought.dat")
#filenames <- list.files(pathin,pattern="basz_drought.dat")

for (i in seq(along=model)){
for (j in seq(along=scen)){
  print(i)
  print(j)
  path <- paste0(pathin, scen[j], "/",model[i])
  #setwd(paste0(path,scen[j],"/",model[i]))
  filenames <- list.files(path,pattern="basz_drought.dat")
  print(filenames[1])
  out <- sapply(filenames,getVariables, model[i], scen[j])
  saveRDS(out,paste0(pathout,scen[j],"_",model[i],"_pet.rds"))
}}
