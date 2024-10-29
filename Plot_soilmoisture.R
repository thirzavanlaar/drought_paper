library(ggplot2)
library(cowplot)
library(RColorBrewer)

# Soil moisture figures

zmin_yearly <- as.data.frame(readRDS("plot_input/zmin_yearly.rds"))

datetime_year <- seq(as.Date("2003-01-01"), as.Date("2020-01-01"), by="year")

plot.new()
par(mar=c(2,4,0,0))
plot(datetime_year,datetime_year,type="n",ylim=c(-3.5,0),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1,xaxt="n")
axis(2)


lines(datetime_year,zmin_yearly$z4c.min)
lines(datetime_year,zmin_yearly$zsomo.min,col="green")
lines(datetime_year,zmin_yearly$zgra.min,col="orange")
abline(v=as.Date("2018-01-01"),lty=2,col='grey50')
abline(v=as.Date("2003-01-01"),lty=2,col='grey50')

axis.Date(1, at=seq(min(saldt), max(saldt), by="1 year"), format="%Y")
legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")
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

lines(datetime,zmin_daily$SoMo.ml,col="green")
lines(datetime,zmin_daily$X4C)
lines(grace_time,grace_short,col="orange")

abline(v=as.Date("2018-08-30"),lty=2,col='grey50')
abline(v=as.Date("2003-08-30"),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")
axis.Date(1, at=seq(min(datetime), max(Sdatetime), by="1 year"), format="%Y")
pb <- recordPlot()

##################################################
png("_targets/user/figures/figure_soilmoisture_timeseries.png",width=45,height=10,units="cm",res=300)
plot_grid(pa, pb,
          labels = 'AUTO',
          hjust = 0, vjust = 1, rel_widths = c(2,1)) # fix this later #TODO
dev.off()


plot_grid(pa,pb)

