
rm(list=ls())

compute_avg <- function(data) {
  avg_value <- apply(
    data * matrix(rep(simdat$repha, length(data[, 1])),
                  nrow = length(data[, 1]), byrow = T),
    1,
    sum,
    na.rm = T) / sum(simdat$repha)
  return(avg_value)
}

simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")

without_conversion <- readRDS("data/outlist_day40_1_48503.rds")
without_conversion_2017 <- readRDS("data/outlist_day40_1_48503_start2017.rds")
without_conversion_2016 <- readRDS("data/outlist_day40_1_48503_start2016.rds")

conversion1 <- readRDS("data/outlist_day40_1_48503_conversion1.rds")
conversion2 <- readRDS("data/outlist_day40_1_48503_conversion2.rds")
conversion3 <- readRDS("data/outlist_day40_1_48503_conversion3.rds")
conversion4 <- readRDS("data/outlist_day40_1_48503_conversion4.rds")

conversion1_slow <- readRDS("data/outlist_day40_1_48503_conversion1_slow.rds")
conversion2_slow <- readRDS("data/outlist_day40_1_48503_conversion2_slow.rds")
conversion3_slow <- readRDS("data/outlist_day40_1_48503_conversion3_slow.rds")
conversion4_slow <- readRDS("data/outlist_day40_1_48503_conversion4_slow.rds")

# compute average values over the whole country
noconversion_avg <- compute_avg(without_conversion)
noconversion_avg_2017 <- compute_avg(without_conversion_2017)[2]
noconversion_avg_2016 <- compute_avg(without_conversion_2016)[3]

conversion1_avg <- compute_avg(conversion1)
conversion2_avg <- compute_avg(conversion2)
conversion3_avg <- compute_avg(conversion3)
conversion4_avg <- compute_avg(conversion4)

conversion1_slow_avg <- compute_avg(conversion1_slow)
conversion2_slow_avg <- compute_avg(conversion2_slow)
conversion3_slow_avg <- compute_avg(conversion3_slow)
conversion4_slow_avg <- compute_avg(conversion4_slow)

#############
# make figure

time_axis <- c(2012, 2027, 2032, 2037, 2042)
timeseries_fast <- c(noconversion_avg, conversion1_avg, conversion2_avg, conversion3_avg, conversion4_avg)
timeseries_slow <- c(noconversion_avg, conversion1_slow_avg, conversion2_slow_avg, conversion3_slow_avg, conversion4_slow_avg)

results_summary <- data.frame(
  year = time_axis,
  conversion_fast = timeseries_fast,
  conversion_slow = timeseries_slow
)



plot(2012:2042,2012:2042,type="n",ylim=c(128,138),xlab="",ylab="Dpaw40",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, timeseries_slow, col="red", type = "b", pch = 19)
lines(time_axis, timeseries_fast, col="green", type = "b", pch = 19)







