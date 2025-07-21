library(ggplot2)
library(cowplot)
#library(RColorBrewer)
library(raster)
library(tidyterra)
library(terra)
library(egg)
library(reshape2)


# Soil moisture figures
mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

zmin_yearly <- as.data.frame(readRDS("plot_input/zmin_yearly.rds"))

cor_4c_grace <- cor(zmin_yearly$zgra.min, zmin_yearly$z4c.min)
cor_somo_grace <- cor(zmin_yearly$zsomo.min, zmin_yearly$zgra.min)
cor_4c_somo <- cor(zmin_yearly$zsomo.min, zmin_yearly$z4c.min)

datetime_year <- seq(as.Date("2003-01-01"), as.Date("2020-01-01"), by="year")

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
legend("bottom",c("GRACE","SOMOml","4C"),lty=1,col=c(mycols["orange"],mycols["green"],mycols["darkblue"]),lwd=2,bty="n")
pa <- recordPlot()

#########################################################################

zmin_daily <- as.data.frame(readRDS("plot_input/zmin_daily.rds"))

datetime=seq(min(zmin_daily$time), max(zmin_daily$time), by="day")

grace_short <- zmin_daily$GRACE[!is.na(zmin_daily$GRACE)]
grace_time <- zmin_daily$time[!is.na(zmin_daily$GRACE)]

par(mar=c(2,2,0,0))
plot(datetime,datetime,type="n",ylim=c(-4.,4.5),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1,xaxt="n")
axis(2)

lines(datetime,zmin_daily$SoMo.ml,col=mycols["green"])
lines(datetime,zmin_daily$X4C,col=mycols["darkblue"])
lines(grace_time,grace_short,col=mycols["orange"])

abline(v=as.Date("2018-08-30"),lty=2,col='grey50')
abline(v=as.Date("2003-08-30"),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c(mycols["orange"],mycols["green"],mycols["darkblue"]),lwd=2,bty="n")
axis.Date(1, at=seq(min(datetime), max(datetime), by="1 year"), format="%Y")
pb <- recordPlot()

##################################################

zmin_yearly$time <- datetime_year
yearly_long <- melt(zmin_yearly, id='time')

zmin_daily_grace <- data.frame(
  time = grace_time,
  grace = grace_short
)



pb <- ggplot() +
  geom_line(data=zmin_yearly, aes(x=time, y=z4c.min, color="4C")) +
  geom_line(data=zmin_yearly, aes(x=time, y=zsomo.min, color="SOMOml")) +
  geom_line(data=zmin_yearly, aes(x=time, y=zgra.min, color="GRACE")) +
  theme(axis.line = element_line(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank()) +
  labs(tag = "B",
       x = NULL, 
       y = "", 
       colour = NULL,) +
  scale_color_manual(name="",
                     breaks=c('4C', 'SOMOml', 'GRACE'),
                     values=c('4C'="darkblue", 'SOMOml'="green", 'GRACE'="orange")) +
  geom_vline(xintercept=as.Date("2018-01-01"), linetype='dashed', color='grey', size=1) +
  geom_vline(xintercept=as.Date("2003-01-01"), linetype='dashed', color='grey', size=1) +
  annotate("text", x=as.Date("2003-12-30"), y=-0.5, label= "2003") +
  annotate("text", x=as.Date("2018-12-30"), y=-0.5, label= "2018")
pb

pa <- ggplot() +
  geom_line(data=zmin_daily, aes(x=time, y=X4C), col="darkblue") +
  geom_line(data=zmin_daily, aes(x=time, y=SoMo.ml), col="green") + 
  geom_line(data=zmin_daily_grace, aes(x=time, y=grace), col="orange") +
  theme(axis.line = element_line(),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_blank(),
        panel.background = element_blank()) +
  labs(tag = "A",
       x = NULL, 
       y = "Minimum z-value", 
       colour = NULL,)+
  geom_vline(xintercept=as.Date("2018-08-30"), linetype='dashed', color='grey', size=1) +
  geom_vline(xintercept=as.Date("2003-08-30"), linetype='dashed', color='grey', size=1) +
  annotate("text", x=as.Date("2004-10-30"), y=3.5, label= "2003") +
  annotate("text", x=as.Date("2019-10-30"), y=3.5, label= "2018")
pa

png("_targets/user/figures/figure_soilmoisture_correlation2.png",width=30,height=10,units="cm",res=300)
ggarrange(pa, pb,ncol = 2, labels=c("a", "b"))
#pab
#ggsave(plot = pab, width = 5, height = 3, dpi = 300, filename = "timeseries.pdf")
dev.off()