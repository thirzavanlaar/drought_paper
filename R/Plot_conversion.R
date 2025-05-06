col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

####
# read data

results_conversion <- read.table("data/results_conversion_scenarios.csv",sep=",",header=T)
results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_dpaw0_4",]
results_conversion <- results_conversion[results_conversion$scenario!="fast_pine_nfk10_4",]
results_conversion <- results_conversion[results_conversion$scenario!="slow_pine_withoutage_4",]

results_combination <- read.table("data/results_combination_conversion.csv",sep=",",header=T)

dwd_original <- results_conversion$avg_dpaw40[results_conversion$scenario=="dwd_23_corrected"]
slow_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_spruce", results_conversion$scenario, fixed=TRUE))])
fast_spruce <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_spruce", results_conversion$scenario, fixed=TRUE))])
slow_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("slow_pine", results_conversion$scenario, fixed=TRUE))])
fast_pine <- c(dwd_original, results_conversion$avg_dpaw40[which(grepl("fast_pine", results_conversion$scenario, fixed=TRUE))])


#############
# make figure

time_axis <- c(0, 15, 20, 25, 30)

plot(0:30,0:30,type="n",ylim=c(115,140),ylab="Dpaw40",xlab="Years after conversion",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, slow_spruce, col="red", type = "b", pch = 19)
lines(time_axis, fast_spruce, col="green", type = "b", pch = 19)
lines(time_axis, slow_pine, col="blue", type = "b", pch = 19)
lines(time_axis, fast_pine, col="purple", type = "b", pch = 19)
lines(time_axis, c(dwd_original, results_combination$combination_fast), col="orange", type = "b", pch = 19)
lines(time_axis, c(dwd_original, results_combination$combination_slow), col="yellow", type = "b", pch = 19)

legend(0,125,c("Current rate spruce","Ambitious rate spruce", "Current rate pine", "Ambitious rate pine","combination fast", "combination slow"),
       col=c("red","green", "blue", "purple","orange","yellow"),lty=c(1,1,1, 1),lwd = c(2,2,2, 2),bty="n",pt.cex = 2,cex=0.8)



#############
# make figure only spruce

mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")

#time_axis <- c(2012, 2027, 2032, 2037, 2042)
time_axis <- c(0, 15, 20, 25, 30)

plot(0:30,0:30,type="n",ylim=c(128,138),ylab="Dpaw40",xlab="Years after conversion",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, slow_spruce, col=col2alpha(mycols['darkblue']), type = "b", pch = 19)
lines(time_axis, fast_spruce, col=col2alpha(mycols['green']), type = "b", pch = 19)

legend(0,131,c("Current rate","Ambitious rate"),
       col=c(col2alpha(mycols['darkblue']),col2alpha(mycols['green'])),lty=c(1,1,1),lwd = c(2,2,2),bty="n",pt.cex = 2,cex=0.8)


