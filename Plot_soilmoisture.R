# Soil moisture figures

zmin_yearly <- as.data.frame(readRDS("plot_input/zmin_yearly.rds"))


#par(mar=c(4.8,5,0.25,0))
plot(2003:2020,2003:2020,type="n",ylim=c(-3.5,0),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1)
axis(2)


lines(2003:2020,zmin_yearly$z4c.min)
lines(2003:2020,zmin_yearly$zsomo.min,col="green")
lines(2003:2020,zmin_yearly$zgra.min,col="orange")
abline(v=c(2018),lty=2,col='grey50')
abline(v=c(2003),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")


#########################################################################

zmin_daily <- as.data.frame(readRDS("plot_input/zmin_daily.rds"))

datetime=seq(min(zmin_daily$time), max(zmin_daily$time), by="day")

grace_short <- zmin_daily$GRACE[!is.na(zmin_daily$GRACE)]
grace_time <- zmin_daily$time[!is.na(zmin_daily$GRACE)]

#par(mar=c(4.8,5,0.25,0))
plot(datetime,datetime,type="n",ylim=c(-4.,4.5),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1,xaxt="n")
axis(2)

lines(datetime,zmin_daily$SoMo.ml,col="green")
lines(datetime,zmin_daily$X4C)
lines(grace_time,grace_short,col="orange")

abline(v=as.Date("2018-08-30"),lty=2,col='grey50')
abline(v=as.Date("2003-08-30"),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")
axis.Date(1, at=seq(min(saldt), max(saldt), by="1 year"), format="%Y")





