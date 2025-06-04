library(ggplot2)
library(cowplot)
#library(RColorBrewer)
library(raster)
library(tidyterra)
library(terra)
library(dplyr)
library(reshape2)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}


# Soil moisture figures
mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

zmin_yearly <- as.data.frame(readRDS("plot_input/zmin_yearly.rds"))
zmin_yearly <- zmin_yearly[1:18,]

cor_4c_grace_yearly <- cor(zmin_yearly$zgra.min, zmin_yearly$z4c.min)
cor_somo_grace_yearly <- cor(zmin_yearly$zsomo.min, zmin_yearly$zgra.min)
cor_4c_somo_yearly <- cor(zmin_yearly$zsomo.min, zmin_yearly$z4c.min)

datetime_year <- seq(as.Date("2003-01-01"), as.Date("2020-01-01"), by="year")

data_yearly <- zmin_yearly
data_yearly$time <- datetime_year
data_yearly_plot <- melt(data_yearly, id="time")

label4csomo_yearly <- format(paste0("4C-SoMo.ml: ",format(cor_4c_somo_yearly, digits=2)), width=19, justify="l")
label4cgrace_yearly <- format(paste0("4C-GRACE: ", format(cor_4c_grace_yearly, digits=2)), width=19, justify="l")
labelsomograce_yearly <- format(paste0("SoMo.ml-GRACE: ", format(cor_somo_grace_yearly, digits=2)), width=19, justify="l")



pa_new <- ggplot() +
  geom_line(data=data_yearly_plot, aes(x=time, y=value, group=variable, color=variable)) +
  scale_color_manual(name = "legend",
                     values=c(col2alpha(mycols["orange"],1),col2alpha(mycols["green"],1), col2alpha(mycols["darkblue"],1)),
                     labels=c("GRACE","SoMo.ml", "4C")) +
  geom_vline(xintercept = as.Date("2018-01-01"), linetype="dashed", color = "grey50", linewidth=0.2) +
  annotate("text", x=as.Date("2017-01-01"), y=0.1, label="2018") +
  annotate("text", x=as.Date("2012-01-01"), y=-2.6, label=substitute(paste(bold("Correlation coefficient")))) +
  annotate("text", x=as.Date("2012-01-01"), y=-2.8, label=label4csomo_yearly) +
  annotate("text", x=as.Date("2012-01-01"), y=-3.0, label=label4cgrace_yearly) +
  annotate("text", x=as.Date("2012-01-01"), y=-3.2, label=labelsomograce_yearly) +
  # labels and legend
  labs(x = "", y= "Minimum z-value") +
  guides(colour = guide_legend(position="inside")) +
  theme_classic() +
  theme(legend.position.inside = c(0.15, 0.9),legend.title=element_blank())
pa_new



plot.new()
par(mar=c(2,4,0,0))
plot(datetime_year,datetime_year,type="n",ylim=c(-3.5,-0.5),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1,xaxt="n")
axis(2)

lines(datetime_year,zmin_yearly$z4c.min,col=mycols["darkblue"])
lines(datetime_year,zmin_yearly$zsomo.min,col=mycols["green"],lwd=1.0)
lines(datetime_year,zmin_yearly$zgra.min,col=mycols["orange"])
abline(v=as.Date("2018-01-01"),lty=2,col='grey50')
abline(v=as.Date("2003-01-01"),lty=2,col='grey50')

axis.Date(1, at=seq(min(datetime_year), max(datetime_year), by="1 year"), format="%Y")
legend("bottom",c("GRACE","SoMo.ml","4C"),lty=1,col=c(mycols["orange"],mycols["green"],mycols["darkblue"]),lwd=2,bty="n")
pa <- recordPlot()

#########################################################################

zmin_daily <- as.data.frame(readRDS("plot_input/zmin_daily.rds"))

datetime=seq(min(zmin_daily$time), max(zmin_daily$time), by="day")

#grace_short <- zmin_daily$GRACE[!is.na(zmin_daily$GRACE)]
#grace_time <- zmin_daily$time[!is.na(zmin_daily$GRACE)]

idx_grace <- which(!is.na(zmin_daily$GRACE))
grace_short <- zmin_daily$GRACE[idx_grace]
grace_time <- zmin_daily$time[idx_grace]


data_daily_plot <- melt(select(zmin_daily, c(time, SoMo.ml, X4C)), id="time")

zmin_daily_short <- zmin_daily[idx_grace,]
cor_4c_grace_daily <- cor(zmin_daily_short$GRACE, zmin_daily_short$X4C)
cor_somo_grace_daily <- cor(zmin_daily_short$SoMo.ml, zmin_daily_short$GRACE)
cor_4c_somo_daily <- cor(zmin_daily$SoMo.ml, zmin_daily$X4C)

label4csomo_daily <- format(paste0("4C-SoMo.ml: ",format(cor_4c_somo_daily, digits=2)), width=19, justify="l")
label4cgrace_daily <- format(paste0("4C-GRACE: ", format(cor_4c_grace_daily, digits=2)), width=19, justify="l")
labelsomograce_daily <- format(paste0("SoMo.ml-GRACE: ", format(cor_somo_grace_daily, digits=2)), width=19, justify="l")


pb_new <- ggplot() +
  geom_line(data=data.frame(grace_short), aes(x=grace_time, y=grace_short, color=mycols["orange"])) +
  geom_line(data=data_daily_plot, aes(x=time, y=value, group=variable, color=variable)) +
  scale_color_manual(name = "legend",
                     values=c(col2alpha(mycols["green"],1), col2alpha(mycols["darkblue"],1),col2alpha(mycols["orange"],1)),
                     labels=c("SoMo.ml", "4C","GRACE")) +
  geom_vline(xintercept = as.Date("2018-08-30"), linetype="dashed", color = "grey50", linewidth=0.2) +
  annotate("text", x=as.Date("2017-09-01"), y=2.8, label="2018") +
  annotate("text", x=as.Date("2012-01-01"), y=-2.3, label=substitute(paste(bold("Correlation coefficient")))) +
  annotate("text", x=as.Date("2012-01-01"), y=-2.6, label=label4csomo_daily) +
  annotate("text", x=as.Date("2012-01-01"), y=-2.9, label=label4cgrace_daily) +
  annotate("text", x=as.Date("2012-01-01"), y=-3.2, label=labelsomograce_daily) +
  # labels and legend
  labs(x = "", y= "") +
  #guides(colour = guide_legend(position="none")) +
  theme_classic() +
  theme(legend.position="none",legend.title=element_blank())
pb_new



par(mar=c(2,2,0,0))
plot(datetime,datetime,type="n",ylim=c(-4.,4.5),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1,xaxt="n")
axis(2)

lines(datetime,zmin_daily$SoMo.ml,col=mycols["green"])
lines(datetime,zmin_daily$X4C,col=mycols["darkblue"])
lines(grace_time,grace_short,col=mycols["orange"])

abline(v=as.Date("2018-08-30"),lty=2,col='grey50')
abline(v=as.Date("2003-08-30"),lty=2,col='grey50')

legend("topleft",c("Grace","SoMo.ml","4C"),lty=1,col=c(mycols["orange"],mycols["green"],mycols["darkblue"]),lwd=2,bty="n")
axis.Date(1, at=seq(min(datetime), max(datetime), by="1 year"), format="%Y")
pb <- recordPlot()

##################################################
png("_targets/user/figures/figure_soilmoisture_timeseries_both.png",width=35,height=10,units="cm",res=300)
plot_grid(pa, pb,
          labels = 'AUTO',
          hjust = 0, vjust = 1, # location of the labels
          rel_widths = c(1.5,1)) # fix this later #TODO
dev.off()

####
# library(egg)      
# ggarrange(pa, pb,ncol = 2)
# 
# 
# 
# png("_targets/user/figures/figure_soilmoisture_timeseries.png",width=15,height=10,units="cm",res=300)
# pa
# dev.off()
# 
# 
# plot_grid(pa,pb)


png("_targets/user/figures/figure_soilmoisture_timeseries_both2.png",width=25,height=10,units="cm",res=300)
plot_grid(pa_new, pb_new,
          labels = 'auto', hjust = -1, vjust = 1,
          align = "h", rel_widths = c(1.0,1.0))
dev.off()


###############
#### Maps #####
###############
map_colors <- c('#ffffcc','#c7e9b4','#7fcdbb','#41b6c4','#1d91c0','#225ea8','#0c2c84')
gerpoly <- terra::vect("../shape_germany/de.shp")
gerpolyWGS <- terra::project(gerpoly,"+proj=lonlat +datum=WGS84")


# panel Grace

x.grace_rds <- readRDS("plot_input/map_grace.rds")

#plot(x.grace_rds,col=rev(tim.colors()))

mask2_rds <- terra::rasterize(gerpolyWGS,x.grace_rds)


copygrace_rds <- x.grace_rds
values(copygrace_rds) <- NA
values(copygrace_rds)[!is.na(values(mask2_rds))] <- values(x.grace_rds)[!is.na(values(mask2_rds))]
p1<-function(x){
  par(mar=c(3,3,0.5,0.5))
  plot(copygrace_rds,col=rev(tim.colors()))
}

p_grace <- ggplot() +
  geom_spatraster(data = copygrace_rds, aes(fill = lyr.1)) +
  labs(fill = "Percentile [%]") +
  theme_classic(base_size = 2) + 
  ggtitle("GRACE") +
  scale_fill_gradientn(colours=map_colors,na.value = NA) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))
p_grace

############################
# panel somo

x.somo_rds <- readRDS("plot_input/map_somo.rds")


mask_rds <- rasterize(gerpolyWGS,x.somo_rds)

#zv.rastsomo_rds <- (values(x.somo_rds)-mean(values(x.somo_rds),na.rm=T))/sd(values(x.somo_rds),na.rm=T)
copysomo_rds<-x.somo_rds
values(copysomo_rds)<-NA
values(copysomo_rds)[!is.na(values(mask_rds))] <- values(x.somo_rds)[!is.na(values(mask_rds))]
p2<-function(x){
  par(mar=c(3,3,0.5,0.5))
  plot(copysomo_rds,col=rev(tim.colors()))
}



p_somo <- ggplot() +
  geom_spatraster(data = copysomo_rds, aes(fill = lyr.1)) +
  labs(fill = "Soil water [mm]") +
  theme_classic(base_size = 2) + 
  ggtitle("SoMo.ml") +
  scale_fill_gradientn(colours=map_colors,na.value = NA, limits = c(0, 250)) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))
p_somo

#########################
# Panel 4c 

x.4c <- readRDS("plot_input/map_4c.rds")
out <- rasterize(x.4c, x.somo_rds, "value", fun = mean, na.rm=TRUE)
#plot(out,col=rev(tim.colors()))


copyout<-out
values(copyout)<-NA
values(copyout)[!is.na(values(mask_rds))] <- values(out)[!is.na(values(mask_rds))]

p_4c <- ggplot() +
  geom_spatraster(data = copyout, aes(fill = mean)) +
  labs(fill = "Soil water [mm]") +
  theme_classic(base_size = 2) + 
  ggtitle("4C") +
  scale_fill_gradientn(colours=map_colors,na.value = NA, limits = c(0, 250)) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))

##########

png("_targets/user/figures/figure_soilmoisture_maps.png",width=30,height=10,units="cm",res=300)
plot_grid(p_grace, p_somo, p_4c,
          labels = 'auto', nrow = 1,
          hjust = -1, vjust = 1, rel_widths = c(1,1, 1)) 
dev.off()

#########################
### Correlation plots ###
#########################

#colors_correlation <- rev(c("#009933","#339933","#669933","#999933","#CC9933","#FF9933"))
colors_correlation <- rev(c("#339933","#669933","#999933","#CC9933","#FF9933"))

# Panel 4c-somo
correlation_4c_somo <- readRDS("plot_input/correlation_4c_somo.rds")

reg4csomo <- copysomo_rds
values(reg4csomo) <- t(correlation_4c_somo)

#plot(reg4csomo,col=rev(tim.colors()))

p_4csomo <- ggplot() +
  geom_spatraster(data = reg4csomo, aes(fill = lyr.1)) +
  labs(fill = "Pearson") +
  theme_classic(base_size = 2) + 
  ggtitle("4C vs SoMo.ml") +
  scale_fill_gradientn(colours = rev(terrain.colors(7)), na.value = NA, limits = c(0, 1)) +
  #scale_fill_gradientn(colours=colors_correlation,na.value = NA, limits = c(0, 1)) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))
p_4csomo


#Panel 4c-grace

correlation_4c_grace <- readRDS("plot_input/correlation_4c_grace.rds")

reg4cgrace <- x.grace_rds
values(reg4cgrace) <- t(correlation_4c_grace)
copygrace2 <- reg4cgrace
values(copygrace2) <- NA
values(copygrace2)[!is.na(values(mask2_rds))] <- values(reg4cgrace)[!is.na(values(mask2_rds))]
#plot(copygrace2,col=rev(tim.colors()))

p_4cgrace <- ggplot() +
  geom_spatraster(data = copygrace2, aes(fill = lyr.1)) +
  labs(fill = "Pearson") +
  theme_classic(base_size = 2) + 
  ggtitle("4C vs GRACE") +
  scale_fill_gradientn(colours = rev(terrain.colors(7)), na.value = NA, limits = c(0, 1)) +
  #scale_fill_gradientn(colours=colors_correlation,na.value = NA, limits = c(0, 1)) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))
p_4cgrace


#Panel somo-grace

correlation_somo_grace <- readRDS("plot_input/correlation_somo_grace.rds")

regsomograce <- x.grace_rds
values(regsomograce) <- t(correlation_somo_grace)
copygrace4 <- regsomograce
values(copygrace4) <- NA
values(copygrace4)[!is.na(values(mask2_rds))] <- values(regsomograce)[!is.na(values(mask2_rds))]
#plot(copygrace4, col=rev(tim.colors()))

p_somograce <- ggplot() +
  geom_spatraster(data = copygrace4, aes(fill = lyr.1)) +
  labs(fill = "Pearson") +
  theme_classic(base_size = 2) + 
  ggtitle("SoMo.ml vs GRACE") +
  scale_fill_gradientn(colours = rev(terrain.colors(7)), na.value = NA, limits = c(0, 1)) +
  #scale_fill_gradientn(colours=colors_correlation,na.value = NA, limits = c(0, 1)) +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.background = element_rect(fill='transparent', color=NA),
        plot.title=element_text(size=20, hjust = 0.5))
p_somograce

##########

png("_targets/user/figures/figure_soilmoisture_correlation.png",width=30,height=10,units="cm",res=300)
plot_grid(p_somograce, p_4csomo, p_4cgrace,
          labels = 'auto', nrow = 1,
          hjust = -1, vjust = 1, rel_widths = c(1,1, 1)) 
dev.off()
