custom_weighted_mean_mm <- function(row, idxs) {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  result <- weighted.mean(row, repha$repha[idxs], na.rm=T)
}


dis <- function(loc1,loc2) {
  round(6371.11*acos(sin(loc1[2]*3.14159/180)*sin(loc2[2]*3.14159/180)+cos(loc2[2]*3.14159/180)*cos(loc1[2]*3.14159/180)*cos(abs(loc1[1]*3.14159/180-loc2[1]*3.14159/180))),2)
}

get_gerpoly <- function() {
  gerpoly <- vect("../shape_germany/de.shp")
  gerpolyWGS <- project(gerpoly,"+proj=lonlat +datum=WGS84")
  print('check this again...')
  plot(gerpolyWGS)
  return(gerpolyWGS)
}

mirror<-function (x) #Mirrors a matrix upside-down. 
{
  xx <- as.data.frame(x)
  xx <- rev(xx)
  xx <- as.matrix(xx)
  xx
}

###################################################################################

read_somo <- function() {
  #daily soil moisture (0-10, 10-30, and 30-50 cm depths)
  somo_l1<-readRDS("soildata/test_layer1_ger.rds") # Where do these come from?? #TODO
  somo_l2<-readRDS("soildata/test_layer2_ger.rds")
  somo_l3<-readRDS("soildata/test_layer3_ger.rds")
  
  # mean somo
  somo.mm<-apply(somo_l1,c(1,2),mean,na.rm=T)*100+apply(somo_l2,c(1,2),mean,na.rm=T)*200+apply(somo_l3,c(1,2),mean,na.rm=T)*200
  somomm.ts<-integer()
  for (i in seq(along=somo.mm[,1])){
    somomm.ts<-c(somomm.ts,round(somo.mm[i,which(!is.na(somo.mm[i,]))],digits = 0))
  } 
  zsomo <- (somomm.ts-mean(somomm.ts))/sd(somomm.ts)
  
  year18somo<-seq(from=as.Date("2018/01/01"),to=as.Date("2018/12/31"),by="day") 
  summer18<-seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")
  indsomo<-which(year18somo %in% summer18)
  somomap<-apply(somo_l1[16,indsomo,,],c(2,3),mean,na.rm=T)*100+apply(somo_l2[16,indsomo,,],c(2,3),mean,na.rm=T)*200+apply(somo_l3[16,indsomo,,],c(2,3),mean,na.rm=T)*200 #What is the 16?
  
  
  return(list(zsomo, somomap))
}



get_climsoil <- function() {
  climsoil<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  climsoil<-climsoil[order(climsoil$id2),]
  return(climsoil)
}


read_4c_soilmoisture <- function(climsoil) {
  #4c
  indexlist<-list(seq(1,7000),seq(7001,14000),seq(14001,21000),seq(21001,28000),seq(28001,35000),seq(35001,42000),seq(42001,48503))
  
  c4.mm1<-readRDS("soildata/ergeb4c_1_2003_2020_corrected.rds")
  c4mean.mm1 <- apply(c4.mm1, 2, custom_weighted_mean_mm, idxs=indexlist[[1]])
  rm(c4.mm1)
  
  c4.mm2<-readRDS("soildata/ergeb4c_2_2003_2020_corrected.rds")
  c4mean.mm2 <- apply(c4.mm2, 2, custom_weighted_mean_mm, idxs=indexlist[[2]])
  rm(c4.mm2)
  
  c4.mm3<-readRDS("soildata/ergeb4c_3_2003_2020_corrected.rds")
  c4mean.mm3 <- apply(c4.mm3, 2, custom_weighted_mean_mm, idxs=indexlist[[3]])
  rm(c4.mm3)
  
  c4.mm4<-readRDS("soildata/ergeb4c_4_2003_2020_corrected.rds")
  c4mean.mm4 <- apply(c4.mm4, 2, custom_weighted_mean_mm, idxs=indexlist[[4]])
  rm(c4.mm4)
  
  c4.mm5<-readRDS("soildata/ergeb4c_5_2003_2020_corrected.rds")
  c4mean.mm5 <- apply(c4.mm5, 2, custom_weighted_mean_mm, idxs=indexlist[[5]])
  rm(c4.mm5)
  
  c4.mm6<-readRDS("soildata/ergeb4c_6_2003_2020_corrected.rds")
  c4mean.mm6 <- apply(c4.mm6, 2, custom_weighted_mean_mm, idxs=indexlist[[6]])
  rm(c4.mm6)
  
  c4.mm7<-readRDS("soildata/ergeb4c_7_2003_2020_corrected.rds")
  c4mean.mm7 <- apply(c4.mm7, 2, custom_weighted_mean_mm, idxs=indexlist[[7]])
  rm(c4.mm7)
  
  c4mean.mm<-apply(rbind(c4mean.mm1,c4mean.mm2,c4mean.mm3,c4mean.mm4,c4mean.mm5,c4mean.mm6,c4mean.mm7),2,mean,na.rm=T)
  z4c <- (c4mean.mm-mean(c4mean.mm))/sd(c4mean.mm)
  rm(c4mean.mm1, c4mean.mm2, c4mean.mm3, c4mean.mm4, c4mean.mm5, c4mean.mm6, c4mean.mm7)
  
  # c4mean.mm1<-apply(c4.mm1*climsoil$repha[indexlist[[1]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[1]]])
  # c4mean.mm2<-apply(c4.mm2*climsoil$repha[indexlist[[2]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[2]]])
  # c4mean.mm3<-apply(c4.mm3*climsoil$repha[indexlist[[3]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[3]]])
  # c4mean.mm4<-apply(c4.mm4*climsoil$repha[indexlist[[4]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[4]]])
  # c4mean.mm5<-apply(c4.mm5*climsoil$repha[indexlist[[5]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[5]]])
  # c4mean.mm6<-apply(c4.mm6*climsoil$repha[indexlist[[6]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[6]]])
  # c4mean.mm7<-apply(c4.mm7*climsoil$repha[indexlist[[7]]],2,sum,na.rm=T)/sum(climsoil$repha[indexlist[[7]]])
  
  c4.mm1<-readRDS("soildata/ergeb4c_1_2003_2020_corrected.rds")
  c4.mm2<-readRDS("soildata/ergeb4c_2_2003_2020_corrected.rds")
  c4.mm3<-readRDS("soildata/ergeb4c_3_2003_2020_corrected.rds")
  c4.mm4<-readRDS("soildata/ergeb4c_4_2003_2020_corrected.rds")
  c4.mm5<-readRDS("soildata/ergeb4c_5_2003_2020_corrected.rds")
  c4.mm6<-readRDS("soildata/ergeb4c_6_2003_2020_corrected.rds")
  c4.mm7<-readRDS("soildata/ergeb4c_7_2003_2020_corrected.rds")
  c4all<-rbind(c4.mm1,c4.mm2,c4.mm3,c4.mm4,c4.mm5,c4.mm6,c4.mm7)
  return(list(z4c, c4all))
}


read_grace <- function() {
  ## Lade GRACE Zeitserien
  #perc.grace<-readRDS("soildata/grace_2003_2020_GER.rds") # where does this one come from!?!?
  perc.grace <- readRDS("soildata/grace_2003_2020_GER_v3.rds") # from build_grace_df.R (on cluster)
  
  mean.pgrace <- apply(perc.grace,c(1),mean,na.rm=T)
  zgrace <- (mean.pgrace-mean(mean.pgrace))/sd(mean.pgrace) 
  return(list(perc.grace,zgrace))
}

#########################################################################

date_axes_grace <- function() {
  lf<-list.files("soildata/grace_data") #TODO these are still the old files!? (different length of time axis)
  lf<-grep("GRACEDADM",lf,value = T)
  dates<-substr(lf,25,32)
  
  dv.grace<-as.Date(dates,"%Y%m%d")
  year.grace<-as.integer(substr(dates,1,4))
  month.grace<-as.integer(substr(dates,5,6))
  day.grace<-as.integer(substr(dates,7,8))
  
  idx_2020 <- which(year.grace==2021)[1]-1
  
  #datvek<-seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day")
  #Jahre: 2003-2024 (2003-02-03 bis 2024-03-25)
  datvek<-seq(from=as.Date("2003/02/03"),to=as.Date("2024/03/25"),by="day")
  datvek_all<-seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day")
  mvec <-  as.integer(sapply(strsplit(as.character(datvek),"-"),function(x){return(x[[2]])}))
  yvec <-  as.integer(sapply(strsplit(as.character(datvek_all),"-"),function(x){return(x[[1]])}))
  return(list(yvec, year.grace, datvek, dv.grace, idx_2020, datvek_all))
}


plot_yearly_zmin <- function(zgrace, z4c, zsomo, yvec, year.grace, idx_2020) {
  zgra.min<-tapply(zgrace[1:idx_2020],year.grace[1:idx_2020],min,na.rm=T)
  z4c.min<-tapply(z4c,yvec,min,na.rm=T)
  zsomo.min<-tapply(zsomo,yvec,min,na.rm=T)
  
  zmin_yearly <- cbind(zgra.min, z4c.min, zsomo.min)
  
  #cor_4c_grace <- cor(zmin_yearly$zgra.min, zmin_yearly$z4c.min)
  #cor_4c_somo <- cor(zmin_yearly$zsomo.min, zmin_yearly$z4c.min)
  #cor_somo_grace <- cor(zmin_yearly$zgra.min, zmin_yearly$zsomo.min)
  cor_4c_grace <- cor(zmin_yearly[[1]], zmin_yearly[[2]])
  cor_4c_somo <- cor(zmin_yearly[[3]], zmin_yearly[[2]])
  cor_somo_grace <- cor(zmin_yearly[[1]], zmin_yearly[[3]])
  
  saveRDS(zmin_yearly, "plot_input/zmin_yearly.rds")
  
  return(list(cor_somo_grace, cor_4c_grace, cor_4c_somo))
}

plot_daily_zmin <- function(zgrace, zsomo, z4c, datvek_all, dv.grace) {

  zgrace2 <- rep(NA,length(datvek_all))
  zgrace2[datvek_all %in% dv.grace] <- zgrace
  vglday <- data.frame(time=as.Date(datvek_all), GRACE=zgrace2,SoMo.ml=zsomo, "4C"=z4c)
  
  saveRDS(vglday, "plot_input/zmin_daily.rds")
}


####################################################################

make_map_grace <- function(dv.grace, perc.grace, idx_2020) {
  
  summer18 <- seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")
  
  gracemap <- apply(perc.grace[dv.grace[1:idx_2020] %in% summer18,,],c(2,3),mean,na.rm=T)
 
  lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
  lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
  latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
  
  x.grace <- rast(nrow=length(latGRACE), ncol=length(lonGRACE),
                  xmin=min(lonlat_grace$lon[lonGRACE]),
                  xmax=max(lonlat_grace$lon[lonGRACE]),
                  ymin=min(lonlat_grace$lat[latGRACE]),
                  ymax=max(lonlat_grace$lat[latGRACE]))
  
  values(x.grace) <- t(mirror(gracemap))
  saveRDS(x.grace, "plot_input/map_grace.rds")
}

make_map_somo <- function(somomap, gerpolyWGS) {
  inputDir<-"soildata/layer2/"     # input path
  lf<-list.files(inputDir)
  ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
  
  # get longitude and latitude
  lon <- ncvar_get(ncdf_file_1,"lon")
  nlon <- dim(lon)#nrows
  lat <- ncvar_get(ncdf_file_1,"lat")
  nlat <- dim(lat)#ncols
  indlon<-which(lon>5.75 & lon<15.25)
  indlat<-which(lat>47.25 & lat<55.25)
  lonGsomo<-lon[indlon]
  latGsomo<-lat[indlat]
  nc_close(ncdf_file_1)
  rm(ncdf_file_1)
  
  x.somo <- terra::rast(nrow=length(latGsomo), ncol=length(lonGsomo),
                 xmin=min(lonGsomo),
                 xmax=max(lonGsomo),
                 ymin=min(latGsomo),
                 ymax=max(latGsomo))
  
  values(x.somo) <- t(somomap)
  saveRDS(x.somo, "plot_input/map_somo.rds")
  
  mask <- terra::rasterize(gerpolyWGS,x.somo)
  #mask <- raster::rasterize(gerpolyWGS,x.somo)
  
  copysomo <- x.somo
  values(copysomo) <- NA
  values(copysomo)[!is.na(values(mask))] <- values(x.somo)[!is.na(values(mask))]
  
  return(copysomo)
}


make_map_4c <- function(climsoil) {
  summer18 <- seq(from=as.Date("2018/06/01"),to=as.Date("2018/08/31"),by="day")
  datvek <- seq(from=as.Date("2003/01/01"),to=as.Date("2020/12/31"),by="day")
  
  indexlist<-list(seq(1,7000),seq(7001,14000),seq(14001,21000),seq(21001,28000),seq(28001,35000),seq(35001,42000),seq(42001,48503))
  c4.mm1<-readRDS("soildata/ergeb4c_1_2003_2020.rds") #TODO replace these with new ones!
  c4.mm2<-readRDS("soildata/ergeb4c_2_2003_2020.rds")
  c4.mm3<-readRDS("soildata/ergeb4c_3_2003_2020.rds")
  c4.mm4<-readRDS("soildata/ergeb4c_4_2003_2020.rds")
  c4.mm5<-readRDS("soildata/ergeb4c_5_2003_2020.rds")
  c4.mm6<-readRDS("soildata/ergeb4c_6_2003_2020.rds")
  c4.mm7<-readRDS("soildata/ergeb4c_7_2003_2020.rds")
  
  df1 <- data.frame(longitude=climsoil$lon[indexlist[[1]]],latitude=climsoil$lat[indexlist[[1]]],val=apply(c4.mm1[,datvek %in% summer18],1,mean,na.rm=T))
  df2 <- data.frame(longitude=climsoil$lon[indexlist[[2]]],latitude=climsoil$lat[indexlist[[2]]],val=apply(c4.mm2[,datvek %in% summer18],1,mean,na.rm=T))
  df3 <- data.frame(longitude=climsoil$lon[indexlist[[3]]],latitude=climsoil$lat[indexlist[[3]]],val=apply(c4.mm3[,datvek %in% summer18],1,mean,na.rm=T))
  df4 <- data.frame(longitude=climsoil$lon[indexlist[[4]]],latitude=climsoil$lat[indexlist[[4]]],val=apply(c4.mm4[,datvek %in% summer18],1,mean,na.rm=T))
  df5 <- data.frame(longitude=climsoil$lon[indexlist[[5]]],latitude=climsoil$lat[indexlist[[5]]],val=apply(c4.mm5[,datvek %in% summer18],1,mean,na.rm=T))
  df6 <- data.frame(longitude=climsoil$lon[indexlist[[6]]],latitude=climsoil$lat[indexlist[[6]]],val=apply(c4.mm6[,datvek %in% summer18],1,mean,na.rm=T))
  df7 <- data.frame(longitude=climsoil$lon[indexlist[[7]]],latitude=climsoil$lat[indexlist[[7]]],val=apply(c4.mm7[,datvek %in% summer18],1,mean,na.rm=T))
  lonlat <- as.matrix(rbind(df1,df2,df3,df4,df5,df6,df7))
  df <- data.frame(ID=seq(1:nrow(lonlat)),value=c(df1[,3],df2[,3],df3[,3],df4[,3],df5[,3],df6[,3],df7[,3]))
  rm(df1, df2, df3, df4, df5, df6, df7)
  
  crdref <- "+proj=lonlat +datum=WGS84"
  ptv <- vect(lonlat[,1:2],atts=df, crs=crdref)
  
  saveRDS(ptv, "plot_input/map_4c.rds")
  
}

##########################################
### Correlation plots
###########################

make_empty_4c_somo <- function(datvek_all) {
  inputDir<-"soildata/layer2/"     # input path
  lf<-list.files(inputDir)
  ncdf_file_1<-nc_open(paste0(inputDir,lf[1]))
  
  # get longitude and latitude
  lon <- ncvar_get(ncdf_file_1,"lon")
  nlon <- dim(lon)#nrows
  lat <- ncvar_get(ncdf_file_1,"lat")
  nlat <- dim(lat)#ncols
  indlon<-which(lon>5.75 & lon<15.25)
  indlat<-which(lat>47.25 & lat<55.25)
  lonGsomo<-lon[indlon]
  latGsomo<-lat[indlat]
  nc_close(ncdf_file_1)
  rm(ncdf_file_1)
  
  ts_somo_4c_empty <- array(NA,dim = c(time=length(datvek_all),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek_all,lonGsomo,latGsomo))
  
  return(ts_somo_4c_empty)
}


make_empty_4c_grace <- function(dv.grace, idx_2020) {
  lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
  
  lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
  latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
  
  longraceAR <- lonlat_grace$lon[lonGRACE]
  latgraceAR <- lonlat_grace$lat[latGRACE]  #has to be reverse
  
  ts_grace_4c_empty <- array(NA,dim = c(time=length(dv.grace[1:idx_2020]),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace[1:idx_2020],longraceAR,latgraceAR))
  
  return(ts_grace_4c_empty)
}




get_dis4c <- function(climsoil) {
  print("calculating dis.4c, this one takes a while...")
  findall_4c_somo <- function(scell){
    loc1<-c(climsoil$lon[scell],climsoil$lat[scell])
    check<-mapply(function(x,y){
      return(dis(loc1,c(x,y)))},
      somolonlat[,1],somolonlat[,2])
    out<-order(check)[1]
    return(out)
  }
  
  gerpoly <- vect("../shape_germany/de.shp")
  gerpolyWGS <- project(gerpoly,"+proj=lonlat +datum=WGS84")
  
  x.somo <- readRDS("plot_input/map_somo.rds")
  mask <- terra::rasterize(gerpolyWGS,x.somo)
  copysomo <- x.somo
  values(copysomo) <- NA
  values(copysomo)[!is.na(values(mask))] <- values(x.somo)[!is.na(values(mask))]
  somolonlat <- raster::xyFromCell(copysomo,seq(1,ncell(copysomo)))
  
  #dis.somo <- sapply(seq(1,ncell(copysomo)),findall_somo_grace)
  #print('after dis.somo')
  dis.4c <- sapply(seq(1,length(climsoil$id2)),findall_4c_somo)
 
  return(dis.4c)
}

make_tssomo <- function(ts_somo_4c_empty) { 
  somo_l1<-readRDS("soildata/test_layer1_ger.rds") # Where do these come from?? #TODO
  somo_l2<-readRDS("soildata/test_layer2_ger.rds")
  somo_l3<-readRDS("soildata/test_layer3_ger.rds")
  
  #as.vector matrix pro tag und jahr
  #tssomo <- array(NA,dim = c(time=length(datvek),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek,lonGsomo,latGsomo))
  tssomo <- ts_somo_4c_empty
  for (i in seq(along=ts_somo_4c_empty[1,,1])){
    for (j in seq(along=ts_somo_4c_empty[1,1,])){
      tsx <- c(t(somo_l1[,,i,j]))*100+c(t(somo_l2[,,i,j]))*200+c(t(somo_l3[,,i,j]))*200
      if(all(is.na(tsx))) next
      indNA <- which(is.na(tsx))
      tsx <- tsx[-indNA]
      ztsx <- (tsx-mean(tsx))/sd(tsx)
      tssomo[,i,j] <- ztsx
    }
  }
  return(tssomo)
  
} 

make_ts4c <- function(c4all, ts_somo_4c_empty, dis.4c) {
  
  #ts4c <- array(NA,dim = c(time=length(datvek),lon=length(lonGsomo),lat=length(latGsomo)),dimnames = list(datvek,lonGsomo,latGsomo))
  ts4c <- ts_somo_4c_empty
  indexsomo <- 0
  for (j in seq(along=ts_somo_4c_empty[1,1,])){
    for (i in seq(along=ts_somo_4c_empty[1,,1])){
      indexsomo <- indexsomo+1
      tmp <- c4all[dis.4c==indexsomo,]
      if (is.null(dim(tmp))) tsx <- tmp
      else tsx <- apply(tmp,2,mean,na.rm=T)
      if(all(is.na(tsx))) next
      ztsx <- (tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
      ts4c[,i,j] <- ztsx
    }
    print(j)
  }
  
  return(ts4c)
}

make_tsgrace <- function(ts_grace_4c_empty, perc.grace, idx_2020) {
  tsgrace <- ts_grace_4c_empty
  for (i in seq(along=ts_grace_4c_empty[1,,1])){
    for (j in seq(along=ts_grace_4c_empty[1,1,])){
      if (all(is.na(perc.grace[,i,j]))) next
      indNA <- which(is.na(perc.grace[1:idx_2020,i,j]))
      if (length(indNA)>0)tsx <- perc.grace[1:idx_2020,i,j][-indNA]
      else tsx <- perc.grace[1:idx_2020,i,j]
      ztsx <- (tsx-mean(tsx))/sd(tsx)
      tsgrace[,i,j] <- ztsx
    }
  }
  return(tsgrace)
}


get_dis4c_grace <- function(climsoil) {
  gerpoly <- vect("../shape_germany/de.shp")
  gerpolyWGS <- project(gerpoly,"+proj=lonlat +datum=WGS84")
  
  x.grace <- readRDS("plot_input/map_grace.rds")
  mask2 <- terra::rasterize(gerpolyWGS,x.grace)
  copygrace <- x.grace
  values(copygrace) <- NA
  values(copygrace)[!is.na(values(mask2))] <- values(x.grace)[!is.na(values(mask2))]
  
  gracelonlat <- xyFromCell(copygrace,seq(1,ncell(copygrace)))
  
  findall_4c_grace <- function(scell){
    loc1 <- c(climsoil$lon[scell],climsoil$lat[scell])
    check <- mapply(function(x,y){
      return(dis(loc1,c(x,y)))},
      gracelonlat[,1],gracelonlat[,2])
    out <- order(check)[1]
    return(out)
  }
  
  dis.4c.grace<-sapply(seq(1,length(climsoil$id2)),findall_4c_grace)
  
  return(dis.4c.grace)
}


get_dis_somo <- function() {
  
  findall_somo_grace <- function(scell){
    loc1 <- c(somolonlat[,1][scell],somolonlat[,2][scell])
    check <- mapply(function(x,y){
      return(dis(loc1,c(x,y)))},
      gracelonlat[,1],gracelonlat[,2])
    out <- order(check)[1]
    return(out)
  }
  
  gerpoly <- vect("../shape_germany/de.shp")
  gerpolyWGS <- project(gerpoly,"+proj=lonlat +datum=WGS84")
  
  x.somo <- readRDS("plot_input/map_somo.rds")
  mask <- terra::rasterize(gerpolyWGS,x.somo)
  copysomo <- x.somo
  values(copysomo) <- NA
  values(copysomo)[!is.na(values(mask))] <- values(x.somo)[!is.na(values(mask))]
  somolonlat <- raster::xyFromCell(copysomo,seq(1,ncell(copysomo)))
  
  x.grace <- readRDS("plot_input/map_grace.rds")
  mask2 <- terra::rasterize(gerpolyWGS,x.grace)
  copygrace <- x.grace
  values(copygrace) <- NA
  values(copygrace)[!is.na(values(mask2))] <- values(x.grace)[!is.na(values(mask2))]
  
  gracelonlat <- xyFromCell(copygrace,seq(1,ncell(copygrace)))
  
  dis.somo <- sapply(seq(1,ncell(copysomo)),findall_somo_grace)
  
  return(dis.somo)
}




make_regsomo4c <- function(ts4c, tssomo, ts_somo_4c_empty) {
  
  r2somo.4c<-matrix(NA,nrow=length(ts_somo_4c_empty[1,,1]),ncol=length(ts_somo_4c_empty[1,1,]))
  for (i in seq(along=ts_somo_4c_empty[1,,1])){
    for (j in seq(along=ts_somo_4c_empty[1,1,])){
      y<-tssomo[,i,j]
      x<-ts4c[,i,j]
      if(all(is.na(x))) next
      if(all(is.na(y))) next
      #mod<-summary(lm(y~x))
      #r2somo.4c[i,j]<-mod$r.squared
      r2somo.4c[i,j] <- cor(x, y)
    }
  }
  
  saveRDS(r2somo.4c, "plot_input/correlation_4c_somo.rds")
  
  return(r2somo.4c)
}


make_ts_4c_grace <- function(ts_grace_4c_empty, perc.grace, c4all, dis.4c.grace, datvek_all, dv.grace, idx_2020) {
  
  indtime <- which(datvek_all %in% dv.grace[1:2020])
  ts4c.grace <- ts_grace_4c_empty
  indexgrace <- 0
  for (j in seq(along=ts_grace_4c_empty[1,1,])){
    for (i in seq(along=ts_grace_4c_empty[1,,1])){
      indexgrace <- indexgrace + 1
      tmp <- c4all[dis.4c.grace==indexgrace,indtime]
      if (is.null(dim(tmp))) tsx <- tmp
      else tsx <- apply(tmp,2,mean,na.rm=T)
      if(all(is.na(tsx))) next
      ztsx <- (tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
      ts4c.grace[,i,j] <- ztsx
    }
  }
  return(ts4c.grace)
}



make_reggrace4c <- function(tsgrace, ts4c.grace) {
  lonlat_grace<-readRDS("soildata/lonlat_europe.rds")
  
  lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
  latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
  
  longraceAR <- lonlat_grace$lon[lonGRACE]
  latgraceAR <- lonlat_grace$lat[latGRACE]  #has to be reverse
  
  r2grace.4c <- matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
  
  for (i in seq(along=longraceAR)){
    for (j in seq(along=latgraceAR)){
      y <- tsgrace[,i,33-j]
      x <- ts4c.grace[,i,j]
      if(all(is.na(x))) next
      if(all(is.na(y))) next
      #mod <- summary(lm(y~x))
      #r2grace.4c[i,j] <- mod$r.squared
      r2grace.4c[i,j] <- cor(x, y)
    }
  }
  
  saveRDS(r2grace.4c, "plot_input/correlation_4c_grace.rds")
  
  return(r2grace.4c)
  
}

make_empty_somo_grace <- function(dv.grace, idx_2020) {
  # TODO is this one different than emtpy 4c grace?
  lonlat_grace<-readRDS("soildata/lonlat_europe.rds") #TODO dont read this one everywhere
  
  lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
  latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
  
  longraceAR <- lonlat_grace$lon[lonGRACE]
  latgraceAR <- lonlat_grace$lat[latGRACE]  #has to be reverse
  
  ts_somo_grace_empty <- array(NA,dim = c(time=length(dv.grace[1:idx_2020]),lon=length(longraceAR),lat=length(latgraceAR)),dimnames = list(dv.grace[1:idx_2020],longraceAR,latgraceAR))
  
  return(ts_somo_grace_empty)
}


make_ts_somo_grace <- function(datvek_all, dv.grace, ts_somo_grace_empty, tssomo, dis.somo, idx_2020) {
  gerpoly <- vect("../shape_germany/de.shp")
  gerpolyWGS <- project(gerpoly,"+proj=lonlat +datum=WGS84")
  
  x.somo <- readRDS("plot_input/map_somo.rds")
  mask <- terra::rasterize(gerpolyWGS,x.somo)
  copysomo <- x.somo
  values(copysomo) <- NA
  values(copysomo)[!is.na(values(mask))] <- values(x.somo)[!is.na(values(mask))]
  somolonlat <- raster::xyFromCell(copysomo,seq(1,ncell(copysomo)))
  
  indtime <- which(datvek_all %in% dv.grace[1:idx_2020])
  lonlat.unique <- list(xuni=unique(somolonlat[,1])[order(unique(somolonlat[,1]),decreasing = F)],yuni=unique(somolonlat[,2])[order(unique(somolonlat[,2]),decreasing = T)])
  tssomo.grace <- ts_somo_grace_empty
  
  indexgrace <- 0
  for (j in seq(along=ts_somo_grace_empty[1,1,])){
    for (i in seq(along=ts_somo_grace_empty[1,,1])){
      indexgrace <- indexgrace+1
      lonindex <- which(lonlat.unique[[1]] %in% somolonlat[dis.somo==indexgrace,1])
      latindex <- which(lonlat.unique[[2]] %in% somolonlat[dis.somo==indexgrace,2])
      tmp <- apply(tssomo[indtime,lonindex,latindex],c(1),mean,na.rm=T)
      if (is.null(dim(tmp))) tsx <- tmp
      else tsx <- tmp
      if(all(is.na(tsx))) next
      ztsx <- (tsx-mean(tsx,na.rm=T))/sd(tsx,na.rm=T)
      tssomo.grace[,i,j] <- ztsx
    }
  }
  
  return(tssomo.grace)
}

make_reggracesomo <- function(tsgrace, tssomo.grace) {
  #needed: longraceAR, latgraceAR, tsgrace, tssomo.grace
  lonlat_grace<-readRDS("soildata/lonlat_europe.rds") #TODO dont read this one everywhere
  
  lonGRACE<-which(lonlat_grace$lon <15.25 & lonlat_grace$lon>5.75)
  latGRACE<-which(lonlat_grace$lat <55.25 & lonlat_grace$lat>47.25)
  
  longraceAR <- lonlat_grace$lon[lonGRACE]
  latgraceAR <- lonlat_grace$lat[latGRACE]  #has to be reverse
  
  r2grace.somo <- matrix(NA,nrow=length(longraceAR),ncol=length(latgraceAR))
  for (i in seq(along=longraceAR)){
    for (j in seq(along=latgraceAR)){
      y <- tsgrace[,i,33-j]
      x <- tssomo.grace[,i,j]
      if(all(is.na(x))) next
      if(all(is.na(y))) next
      #mod <- summary(lm(y~x))
      #r2grace.somo[i,j] <- mod$r.squared
      r2grace.somo[i,j] <- cor(x, y)
    }
  }
  
  saveRDS(r2grace.somo, "plot_input/correlation_somo_grace.rds")
  
  return(r2grace.somo)  
}



