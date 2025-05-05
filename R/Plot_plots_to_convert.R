
library(terra)
library(ggplot2)
library(dplyr)
# Using conversion_df and simdat from plot_selection_conversion.R






df_coordinates <- left_join(conversion_df, select(simdat, c(id2, lat, lon)), join_by(plot_to_convert==id2))

#plot(df_coordinates$lon, df_coordinates$lat)

#######################
shp_growth_area <- vect("data/wuchsgebiete_shp/wuchsgebiete_2011.shp")
shp_growth_area <- sf::st_as_sf(shp_growth_area)


shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")

shp_growth_area_wg <- raster::shapefile("data/wuchsgebiete_shp/wuchsgebiete_2011.shp")
shp_growth_area_wg <- sf::st_as_sf(shp_growth_area_wg)

ggplot(shp_growth_area) +
  geom_sf(aes(fill = diff), key_glyph = "polygon3") + 
  geom_point(data=df_coordinates,
             aes(x=lon, y=lat, colour=start_year))
#ggsave('plots_to_convert_fast.png', path = '_targets/user/figures')  


ggplot(shp_growth_area_wg) + geom_sf()


#######
# plot difference between dwd original and after conversion

# maybe first just the points

original1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
original2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
original3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
original4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
original5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
original6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
original7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
original_all <- cbind(original1, original2, original3, original4, original5, original6, original7)

original_2018 <- original_all[58,]
rm(original1, original2, original3, original4, original5, original6, original7, original_all)



fastspruce1 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_1_7000.rds")
fastspruce2 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_7001_14000.rds")
fastspruce3 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_14001_21000.rds")
fastspruce4 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_21001_28000.rds")
fastspruce5 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_28001_35000.rds")
fastspruce6 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_35001_42000.rds")
fastspruce7 <- readRDS("data/conversion_scenarios/fast_spruce_4/outlist_day40_42001_48503.rds")
fastspruce_all <- cbind(fastspruce1, fastspruce2, fastspruce3, fastspruce4, fastspruce5, fastspruce6, fastspruce7)

fastspruce <- fastspruce_all[58,]
rm(fastspruce1, fastspruce2, fastspruce3, fastspruce4, fastspruce5, fastspruce6, fastspruce7)



diff_fastspruce <- original_2018 - fastspruce

df_fastspruce <- data.frame(
  plot=seq(1,48503),
  dpaw_diff = diff_fastspruce
)
df_fastspruce_coordinates <- left_join(df_fastspruce, select(simdat, c(id2, lat, lon)), join_by(plot==id2))
df_fastspruce_coordinates <- df_fastspruce_coordinates[!is.na(df_fastspruce_coordinates$dpaw_diff),]


ggplot(shp_growth_area_wg) + geom_sf() +
  geom_point(data=df_fastspruce_coordinates,
             aes(x=lon, y=lat, colour=dpaw_diff))
#ggsave('plots_to_convert_fast.png', path = '_targets/user/figures')  


df_fastspruce_actual <- df_fastspruce_coordinates[df_fastspruce_coordinates$dpaw_diff!=0,]
df_fastspruce_positive <- df_fastspruce_coordinates[df_fastspruce_coordinates$dpaw_diff>0,]
ggplot(shp_growth_area_wg) + geom_sf() +
  geom_point(data=df_fastspruce_positive,
             aes(x=lon, y=lat, colour=dpaw_diff))


##############
fastpine1 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_1_7000.rds")
fastpine2 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_7001_14000.rds")
fastpine3 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_14001_21000.rds")
fastpine4 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_21001_28000.rds")
fastpine5 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_28001_35000.rds")
fastpine6 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_35001_42000.rds")
fastpine7 <- readRDS("data/conversion_scenarios/fast_pine_4/outlist_day40_42001_48503.rds")
fastpine_all <- cbind(fastpine1, fastpine2, fastpine3, fastpine4, fastpine5, fastpine6, fastpine7)

fastpine <- fastpine_all[58,]
rm(fastpine1, fastpine2, fastpine3, fastpine4, fastpine5, fastpine6, fastpine7)

diff_fastpine <- original_2018 - fastpine

df_fastpine <- data.frame(
  plot=seq(1,48503),
  dpaw_diff = diff_fastpine
)
df_fastpine_coordinates <- left_join(df_fastpine, select(simdat, c(id2, lat, lon)), join_by(plot==id2))
df_fastpine_coordinates <- df_fastpine_coordinates[!is.na(df_fastpine_coordinates$dpaw_diff),]

ggplot(shp_growth_area) +
  geom_point(data=df_fastpine_coordinates,
             aes(x=lon, y=lat, colour=dpaw_diff))

df_fastpine_actual <- df_fastpine_coordinates[df_fastpine_coordinates$dpaw_diff!=0,]
df_fastpine_positive <- df_fastpine_coordinates[df_fastpine_coordinates$dpaw_diff>0,]

ggplot(shp_growth_area) +
  geom_point(data=df_fastpine_positive,
             aes(x=lon, y=lat, colour=dpaw_diff))

df_fastpine_negative <- df_fastpine_coordinates[df_fastpine_coordinates$dpaw_diff<0,]
df_fastspruce_negative <- df_fastspruce_coordinates[df_fastspruce_coordinates$dpaw_diff<0,]


ggplot(shp_growth_area_wg) + geom_sf() +
  geom_point(data=df_fastpine_negative,
             aes(x=lon, y=lat, colour=dpaw_diff)) +
  geom_point(data=df_fastspruce_negative,
             aes(x=lon, y=lat, colour=dpaw_diff))