rm(list=ls())

simdat<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
simdat<-simdat[order(simdat$id2),]


library(ggplot2)
library(dplyr)
library(reshape2)

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#4CAF50", yellow = '#ffa500', red='#bf0000' )

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

# load data



get_avg_germany <- function(dataset) {
  avg_scen <- rep(NA, times=length(dataset[[1]]))
  for (i in seq(1,length(dataset[[1]]))) { #loop over all timesteps
    all_vals <- sapply(dataset, '[[', i)
    spatial_avg <- mean(all_vals, na.rm=T)
    avg_scen[i] <- spatial_avg
  }
  return(avg_scen)
}

get_name <- function(x) {
  name <- strsplit(x, "[_]")[[1]][1]
  return(name)
}


dates <- seq((ISOdate(2015,01,01)),ISOdate(2099,12,31),"day")
dates_historical <- seq((ISOdate(1901,01,01)),ISOdate(2014,12,31),"day")
years <- format(dates, format="%Y")
years_historical <- format(dates_historical, format="%Y")
#mon<-format(dat1,format="%m")

##################

all_pet_files <- list.files("data/pet_values")
all_names <- sapply(all_pet_files, get_name)

models <- c("gfdl", "ipsl", "mpi", "mri", "uke")

all_data <- data.frame(matrix(ncol=20,nrow=31046, dimnames=list(NULL, all_pet_files[6:length(all_pet_files)])))
for (file_nr in seq(6,length(all_pet_files))) {
  print(file)
  pet_file <- readRDS(paste0("data/pet_values/",all_pet_files[file_nr]))
  avg_germany <- get_avg_germany(pet_file)
  all_data[, file_nr-5] <- avg_germany[1:31046]
}

# historical has a different length, so do separately
data_historical <- data.frame(matrix(ncol=5,nrow=41638, dimnames=list(NULL, all_pet_files[1:5])))
for (file_nr in seq(1,5)) {
  print(file)
  pet_file <- readRDS(paste0("data/pet_values/",all_pet_files[file_nr]))
  avg_germany <- get_avg_germany(pet_file)
  data_historical[, file_nr] <- avg_germany
}


models <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
# ssp126
ssp126_data <- all_data[,1:5]
colnames(ssp126_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp126_data$year <- years

yearly_sum_126 <- ssp126_data %>%
  group_by(year) %>%
  summarise(sum_gfdl = sum(gfdl, na.rm=TRUE),
            sum_ipsl = sum(ipsl, na.rm=TRUE),
            sum_mpi = sum(mpi, na.rm=TRUE),
            sum_mri = sum(mri, na.rm=TRUE),
            sum_uke = sum(uke, na.rm=TRUE))
yearly_sum_126 <- subset(yearly_sum_126, select = -year)
yearly_sum_126$maximum <- apply(yearly_sum_126, 1, max, na.rm=TRUE)
yearly_sum_126$minimum <- apply(yearly_sum_126, 1, min, na.rm=TRUE)

# ssp245
ssp245_data <- all_data[,6:10]
colnames(ssp245_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp245_data$year <- years

yearly_sum_245 <- ssp245_data %>%
  group_by(year) %>%
  summarise(sum_gfdl = sum(gfdl, na.rm=TRUE),
            sum_ipsl = sum(ipsl, na.rm=TRUE),
            sum_mpi = sum(mpi, na.rm=TRUE),
            sum_mri = sum(mri, na.rm=TRUE),
            sum_uke = sum(uke, na.rm=TRUE))
yearly_sum_245 <- subset(yearly_sum_245, select = -year)
yearly_sum_245$maximum <- apply(yearly_sum_245, 1, max, na.rm=TRUE)
yearly_sum_245$minimum <- apply(yearly_sum_245, 1, min, na.rm=TRUE)

# ssp370
ssp370_data <- all_data[,11:15]
colnames(ssp370_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp370_data$year <- years

yearly_sum_370 <- ssp370_data %>%
  group_by(year) %>%
  summarise(sum_gfdl = sum(gfdl, na.rm=TRUE),
            sum_ipsl = sum(ipsl, na.rm=TRUE),
            sum_mpi = sum(mpi, na.rm=TRUE),
            sum_mri = sum(mri, na.rm=TRUE),
            sum_uke = sum(uke, na.rm=TRUE))
yearly_sum_370 <- subset(yearly_sum_370, select = -year)
yearly_sum_370$maximum <- apply(yearly_sum_370, 1, max, na.rm=TRUE)
yearly_sum_370$minimum <- apply(yearly_sum_370, 1, min, na.rm=TRUE)

# ssp585
ssp585_data <- all_data[,16:20]
colnames(ssp585_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
ssp585_data$year <- years

yearly_sum_585 <- ssp585_data %>%
  group_by(year) %>%
  summarise(sum_gfdl = sum(gfdl, na.rm=TRUE),
            sum_ipsl = sum(ipsl, na.rm=TRUE),
            sum_mpi = sum(mpi, na.rm=TRUE),
            sum_mri = sum(mri, na.rm=TRUE),
            sum_uke = sum(uke, na.rm=TRUE))
yearly_sum_585 <- subset(yearly_sum_585, select = -year)
yearly_sum_585$maximum <- apply(yearly_sum_585, 1, max, na.rm=TRUE)
yearly_sum_585$minimum <- apply(yearly_sum_585, 1, min, na.rm=TRUE)

# historical
hist_data <- data_historical
colnames(hist_data) <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')
hist_data$year <- years_historical

yearly_sum_hist <- hist_data %>%
  group_by(year) %>%
  summarise(sum_gfdl = sum(gfdl, na.rm=TRUE),
            sum_ipsl = sum(ipsl, na.rm=TRUE),
            sum_mpi = sum(mpi, na.rm=TRUE),
            sum_mri = sum(mri, na.rm=TRUE),
            sum_uke = sum(uke, na.rm=TRUE))
yearly_sum_hist <- subset(yearly_sum_hist, select = -year)
yearly_sum_hist$maximum <- apply(yearly_sum_hist, 1, max, na.rm=TRUE)
yearly_sum_hist$minimum <- apply(yearly_sum_hist, 1, min, na.rm=TRUE)


#################################################################



first_date <- ISOdate(1901,01,01)
last_date <- ISOdate(2099,12,31)

hist_data$date <- dates_historical

####
# values per year
ssp126_data$year <- years
ssp126_max <- ssp126_data %>%
  group_by(year) %>%
  summarise(max = max(maximum, na.rm=TRUE))
ssp126_min <- ssp126_data %>%
  group_by(year) %>%
  summarise(min = min(minimum, na.rm=TRUE))

ssp245_data$year <- years
ssp245_max <- ssp245_data %>%
  group_by(year) %>%
  summarise(max = max(maximum, na.rm=TRUE))
ssp245_min <- ssp245_data %>%
  group_by(year) %>%
  summarise(min = min(minimum, na.rm=TRUE))

ssp370_data$year <- years
ssp370_max <- ssp370_data %>%
  group_by(year) %>%
  summarise(max = max(maximum, na.rm=TRUE))
ssp370_min <- ssp370_data %>%
  group_by(year) %>%
  summarise(min = min(minimum, na.rm=TRUE))

ssp585_data$year <- years
ssp585_max <- ssp585_data %>%
  group_by(year) %>%
  summarise(max = max(maximum, na.rm=TRUE))
ssp585_min <- ssp585_data %>%
  group_by(year) %>%
  summarise(min = min(minimum, na.rm=TRUE))

hist_data$year <- years_historical
hist_max <- hist_data %>%
  group_by(year) %>%
  summarise(max = max(maximum, na.rm=TRUE))
hist_min <- hist_data %>%
  group_by(year) %>%
  summarise(min = min(minimum, na.rm=TRUE))


#################################################################################################################################
### Make figure 

positions_cf <- data.frame(
  xcf = c(maxallcf[maxallcf <= 800], rev(minallcf[minallcf <= 800])),
  ycf = c(return_levels[maxallcf <= 800], rev(return_levels[minallcf <= 800]))
)

x_axis1 <- 1901:2015
x_axis2 <- 2015:2099

positions_hist <- data.frame(
  x_hist = c(x_axis1, rev(x_axis1)),
  y_hist = c(hist_min$min, hist_min$min[114], rev(hist_max$max), hist_max$max[1])
)

positions_ssp <- data.frame(
  x_ssp = c(x_axis2, rev(x_axis2)),
  y_126 = c(ssp126_min$min, rev(ssp126_max$max)),
  y_245 = c(ssp245_min$min, rev(ssp245_max$max)),
  y_370 = c(ssp370_min$min, rev(ssp370_max$max)),
  y_585 = c(ssp585_min$min, rev(ssp585_max$max))
)
ssp_for_plot <- melt(positions_ssp, id="x_ssp")



pa <- ggplot() +
  #geom_polygon(data=positions_hist, aes(x = x_hist, y = y_hist, fill="historical"), color = col2alpha(mycols['lightblue'], 0.5)) +
  geom_polygon(data=ssp_for_plot, aes(x=x_ssp, y=value, group=variable, color=variable)) +
  scale_fill_manual(name="legend",
                  values = c(col2alpha(mycols['lightblue'], 0.5),col2alpha(mycols['green'], 0.5),col2alpha(mycols['yellow'], 0.5),col2alpha(mycols['orange'], 0.5),col2alpha(mycols['red'], 0.5)),
                  labels = c("historical","SSP126","SSP245","SSP370","SSP585")) 
pa




png("_targets/user/figures/timeseries_pet.png",width=20,height=10,res=300,pointsize=11,units="cm")
par(mar=c(3,5,0.25,0))
plot(1901:2099,1901:2099,type="n",ylim=c(400,800),xlab="",ylab="PET [mm]",axes=F)
axis(1)
axis(2)

# historical:
polygon(c(x_axis1, rev(x_axis1)), c(yearly_sum_hist$minimum, yearly_sum_hist$minimum[114], rev(yearly_sum_hist$maximum), yearly_sum_hist$maximum[1]),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
#polygon(c(x_axis1, rev(x_axis1)), c(obsclim_data$maximum, rev(obsclim_data$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
# SSPs:
polygon(c(x_axis2, rev(x_axis2)), c(yearly_sum_585$minimum, rev(yearly_sum_585$maximum)),lty=0, density=-1,col = col2alpha(mycols['red'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(yearly_sum_370$minimum, rev(yearly_sum_370$maximum)),lty=0, density=-1,col = col2alpha(mycols['orange'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(yearly_sum_245$minimum, rev(yearly_sum_245$maximum)),lty=0, density=-1,col = col2alpha(mycols['yellow'], 0.5))
polygon(c(x_axis2, rev(x_axis2)), c(yearly_sum_126$minimum, rev(yearly_sum_126$maximum)),lty=0, density=-1,col = col2alpha(mycols['green'], 0.5))
# DWD:

legend(1900,800,c("Historical","SSP126","SSP245","SSP370","SSP585"),
       pch=c(15,15, 15, 15, 15),
       col=c(col2alpha(mycols['lightblue'], 0.5),col2alpha(mycols['green'], 0.5),col2alpha(mycols['yellow'], 0.5),col2alpha(mycols['orange'], 0.5),col2alpha(mycols['red'], 0.5)),
       lty=c(NA,NA,NA,NA,NA),
       lwd = c(NA,NA,NA,NA,NA),
       bty="n",
       pt.cex = 2,
       cex=0.8)
dev.off()


