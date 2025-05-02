# compare the plots that are replaced



#df_random <- as.data.frame(read.table("data/input_conversion/df_fast_random_4.csv", header=T, sep=","))
#df_spruce <- as.data.frame(read.table("data/input_conversion/df_fast_spruce_4.csv", header=T, sep=","))
#df_pine <- as.data.frame(read.table("data/input_conversion/df_fast_pine_4.csv", header=T, sep=","))
                          
df_spruce_ordered <- tar_read(df_spruce_ordered)
df_pine_ordered <- tar_read(df_pine_ordered)


area_converted_pine <- sum(df_pine_ordered$repha)
area_converted_spruce <- sum(df_spruce_ordered$repha)

avg_dpaw_spruce <- mean(df_spruce_ordered$dpaw, na.rm=T)
avg_dpaw_pine <- mean(df_pine_ordered$dpaw, na.rm=T)

sum_dpaw_spruce <- sum(df_spruce_ordered$dpaw, na.rm=T)
sum_dpaw_pine <- sum(df_pine_ordered$dpaw, na.rm=T)

avg_age_spruce <- mean(df_spruce_ordered$age, na.rm=T)
avg_age_pine <- mean(df_pine_ordered$age, na.rm=T)

hist(df_spruce_ordered$dpaw)
hist(df_pine_ordered$dpaw)


plot(df_pine_ordered$age, df_pine_ordered$dpaw)
plot(df_spruce_ordered$age, df_spruce_ordered$dpaw)
