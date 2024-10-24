# Soil moisture figures

zmin_yearly <- as.data.frame(readRDS("plot_input/zmin_yearly.rds"))


#par(mar=c(4.8,5,0.25,0))
plot(2003:2020,2003:2020,type="n",ylim=c(-3.5,0),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1)
axis(2)


lines(2003:2020,zmin_yearly[,2])
lines(2003:2020,zmin_yearly[,3],col="green")
lines(2003:2020,zmin_yearly[,1],col="orange")
abline(v=c(2018),lty=2,col='grey50')
abline(v=c(2003),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")


#########################################################################

zmin_daily <- as.data.frame(readRDS("plot_input/zmin_daily.rds"))


#par(mar=c(4.8,5,0.25,0))
plot(datvek,datvek,type="n",ylim=c(-3.5,2.5),xlab="",ylab='Minimum z values',axes=F,xaxt='n')
axis(1)
axis(2)


lines(datvek,zmin_daily[,3])
lines(datvek,zmin_daily[,2],col="green")
lines(datvek,zmin_daily[,1],col="orange")
#abline(v=c(2018),lty=2,col='grey50')
#abline(v=c(2003),lty=2,col='grey50')

legend("topleft",c("Grace","SOMOml","4C"),lty=1,col=c("orange","green","black"),lwd=2,bty="n")



