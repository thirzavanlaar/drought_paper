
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

without_conversion <- readRDS("data/conversion_scenarios/outlist_day40_1_48503.rds")
without_conversion_2017 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_start2017.rds")
without_conversion_2016 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_start2016.rds")
without_conversion_2008 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_start2008.rds") #is actually 2009
without_conversion_1999 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_start1999.rds")

without_conversion_ini <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_test_ini.rds")

conversion1 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion1.rds")
conversion2 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion2.rds")
conversion3 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion3.rds")
conversion4 <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion4.rds")

conversion1_slow <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion1_slow.rds")
conversion2_slow <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion2_slow.rds")
conversion3_slow <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion3_slow.rds")
conversion4_slow <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion4_slow.rds")

conversion1_random <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion1_random.rds")
conversion2_random <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion2_random.rds")
conversion3_random <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion3_random.rds")
conversion4_random <- readRDS("data/conversion_scenarios/outlist_day40_1_48503_conversion4_random.rds")

# compute average values over the whole country
noconversion_avg <- compute_avg(without_conversion)
noconversion_avg_2017 <- compute_avg(without_conversion_2017)[2]
noconversion_avg_2016 <- compute_avg(without_conversion_2016)[3]
noconversion_avg_2009 <- compute_avg(without_conversion_2008)[10]
noconversion_avg_1999 <- compute_avg(without_conversion_1999)[20]

noconversion_avg_ini <- compute_avg(without_conversion_ini)

conversion1_avg <- compute_avg(conversion1)
conversion2_avg <- compute_avg(conversion2)
conversion3_avg <- compute_avg(conversion3)
conversion4_avg <- compute_avg(conversion4)

conversion1_slow_avg <- compute_avg(conversion1_slow)
conversion2_slow_avg <- compute_avg(conversion2_slow)
conversion3_slow_avg <- compute_avg(conversion3_slow)
conversion4_slow_avg <- compute_avg(conversion4_slow)

conversion1_random_avg <- compute_avg(conversion1_random)
conversion2_random_avg <- compute_avg(conversion2_random)
conversion3_random_avg <- compute_avg(conversion3_random)
conversion4_random_avg <- compute_avg(conversion4_random)

#############
# make figure

time_axis <- c(2012, 2027, 2032, 2037, 2042)
timeseries_fast <- c(noconversion_avg, conversion1_avg, conversion2_avg, conversion3_avg, conversion4_avg)
timeseries_slow <- c(noconversion_avg, conversion1_slow_avg, conversion2_slow_avg, conversion3_slow_avg, conversion4_slow_avg)
timeseries_random <- c(noconversion_avg, conversion1_random_avg, conversion2_random_avg, conversion3_random_avg, conversion4_random_avg)


results_summary <- data.frame(
  year = time_axis,
  conversion_fast = timeseries_fast,
  conversion_slow = timeseries_slow,
  conversion_random = timeseries_random
)



plot(2012:2042,2012:2042,type="n",ylim=c(110,140),xlab="",ylab="Dpaw40",axes=F,tck = 0.5)
axis(1)
axis(2)

lines(time_axis, timeseries_slow, col="red", type = "b", pch = 19)
lines(time_axis, timeseries_fast, col="green", type = "b", pch = 19)
lines(time_axis, timeseries_random, col="blue", type = "b", pch = 19)

legend(2012,120,c("slow","fast","random"),
       col=c("red","green","blue"),lty=c(1,1,1),lwd = c(2,2,2),bty="n",pt.cex = 2,cex=0.8)


######################
# check long simulation

long_part1 <- readRDS("data/conversion_scenarios/outlist_day40_1_18000_part1.rds")
long_part2 <- readRDS("data/conversion_scenarios/outlist_day40_18001_36000_part2.rds")
long_part3 <- readRDS("data/conversion_scenarios/outlist_day40_36001_48503_part3.rds")
long_all <- cbind(long_part1, long_part2, long_part3)

avg_allparts <- compute_avg(long_all)[58]

# ok, this is bad, doesn´t compare with this

original1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
original2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
original3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
original4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
original5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
original6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
original7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
original_all <- cbind(original1, original2, original3, original4, original5, original6, original7)

avg_original <- compute_avg(original_all)[58]

# fast_fichte_1

fastfichte1 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_1_7000.rds")
fastfichte2 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_7001_14000.rds")
fastfichte3 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_14001_21000.rds")
fastfichte4 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_21001_28000.rds")
fastfichte5 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_28001_35000.rds")
fastfichte6 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_35001_42000.rds")
fastfichte7 <- readRDS("data/conversion_scenarios/fast_fichte_1/outlist_day40_42001_48503.rds")
fast_fichte_1_all <- cbind(fastfichte1, fastfichte2, fastfichte3, fastfichte4, fastfichte5, fastfichte6, fastfichte7)

avg_fast_fichte_1 <- compute_avg(fast_fichte_1_all)[58]


