# create Grace timeseries

library(ncdf4)

# first try to recreate perc.grace in soildata/grace_2003_2020_GER.rds

lf <- list.files("soildata/grace_data")
lf <- grep("GRACEDADM",lf,value = T)


dates <- substr(lf,26,33)
dv.grace<-as.Date(dates,"%Y%m%d")
year.grace<-as.integer(substr(dates,1,4))


# get info on coordinates first
file1 <- nc_open(paste0("soildata/grace_data/",lf[1]))

lon_array <- ncvar_get(file1,"lon")
lat_array <- ncvar_get(file1,"lat")

lonmin <- 5.75
lonmax <- 15.25
latmin <- 47.25
latmax <- 55.25

idx_lon_ger <- which(lon_array<lonmax & lon_array>lonmin)
idx_lat_ger <- which(lat_array<latmax & lat_array>latmin)


# loop over all files and fill 3D array
rtzsm_germany <- array(NaN, dim=c(length(lf),length(idx_lon_ger),length(idx_lat_ger)))

for (file_nr in seq(1,length(lf))) {
  print(file_nr)
  file <- nc_open(paste0("soildata/grace_data/",lf[file_nr]))
  rtzsm_array <- ncvar_get(file,"rtzsm_inst")  
  rtzsm_germany[file_nr,,] <- rtzsm_array[idx_lon_ger, idx_lat_ger]
  nc_close(file)
}

saveRDS(rtzsm_germany, "soildata/grace_2003_2020_GER_forcomparison.rds")


perc.grace<-readRDS("soildata/grace_2003_2020_GER.rds")

difference <- perc.grace - rtzsm_germany
difference_small <- perc.grace[1,,] - rtzsm_germany[1,,]

sum(difference, na.rm = TRUE)


######
# now for the new data






