
library(terra)
library(ggplot2)
# Using conversion_df and simdat from plot_selection_conversion.R

df_coordinates <- left_join(conversion_df, select(simdat, c(id2, lat, lon)), join_by(plot_to_convert==id2))

#plot(df_coordinates$lon, df_coordinates$lat)

#######################
shp_growth_area <- vect("data/wuchsgebiete_shp/wuchsgebiete_2011.shp")
shp_growth_area <- sf::st_as_sf(shp_growth_area)

ggplot(shp_growth_area) +
  geom_point(data=df_coordinates,
             aes(x=lon, y=lat, colour=start_year))
#ggsave('plots_to_convert_fast.png', path = '_targets/user/figures')  

