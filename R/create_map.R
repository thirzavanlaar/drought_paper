
calculate_b3_ecke_raum <- function() {
  b3_ecke_raum <- read.csv("figures_recreation_max/data/input_data/b3_ecke_raum.csv") #data from NFI 
  b3_ecke_raum <- subset(b3_ecke_raum, select = c(Tnr, Enr, Wb))
  b3_ecke_raum$traeck <- paste0(b3_ecke_raum$Tnr, "x", b3_ecke_raum$Enr)
  #b3_ecke_raum$Wb <- as.integer(gsub('.{2}$', '', b3_ecke_raum$Wb))
  b3_ecke_raum$Wb <- as.integer(gsub('.{2}$', '', b3_ecke_raum$Wb))
  #b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)
  
  return(b3_ecke_raum)
}

get_shp_growth_area <- function() {
  #shp_growth_area <- raster::shapefile("data/wgwb_wuchsbezirke_2011.shp")
  shp_growth_area <- raster::shapefile("data/wuchsgebiete_shp/wuchsgebiete_2011.shp")
  return(shp_growth_area)
}



create_map_object <- function(input_data, b3_ecke_raum, shp_growth_area, var_to_merge, var_out, store_data=FALSE, filename="") {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  
  #merge repha and data 
  df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
  plots <- df$standid_old
  b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)
  
  #merge df with traeck_wb 
  df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
  df <- subset(df, standid_old %in% plots)
  df[[var_out]] <- as.numeric(df[[var_out]])
  
  #build weighted mean for each forest growing area 
  df <- df %>% 
    group_by(Wb) %>%
    dplyr::summarize(var_of_interest = weighted.mean(!! sym(var_out), repha, na.rm = TRUE))
    colnames(df) <- c("Wb", var_out)
  
  shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 
  #shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
  shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
  
  if (store_data) {
    saveRDS(shp_growth_area_mergeddata, filename)
  }
  
  return(shp_growth_area_mergeddata)
}


create_map_object_driest <- function(input_data, b3_ecke_raum, shp_growth_area, var_to_merge, var_out, store_data=FALSE, filename="") {
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  
  #merge repha and data 
  df <- merge(input_data, repha, by.x = var_to_merge, by.y = "standid_bwi", all.x = TRUE)
  plots <- df$standid_old
  b3_ecke_raum <- subset(b3_ecke_raum, traeck %in% plots)
  
  #merge df with traeck_wb 
  df <- merge(df, b3_ecke_raum, by.x = "standid_old", by.y = "traeck", all.x = TRUE)
  df <- subset(df, standid_old %in% plots)
  df[[var_out]] <- as.numeric(df[[var_out]])
  
  #get year that most often occurs in this wuchsgebiet 
  df <- df %>% 
    group_by(Wb) %>%
    #dplyr::summarize(var_of_interest = weighted.mean(!! sym(var_out), repha, na.rm = TRUE))
    dplyr::summarize(max_year_Dpaw40 = names(which.max(table(max_year_Dpaw40))))
  colnames(df) <- c("Wb", var_out)
  
  shp_growth_area_merged <- terra::merge(shp_growth_area, df, by.x = "wg_bu", by.y = "Wb") 
  #shp_growth_area_merged@data$id <- rownames(shp_growth_area_merged@data)
  shp_growth_area_mergeddata <- sf::st_as_sf(shp_growth_area_merged)
  
  if (store_data) {
    saveRDS(shp_growth_area_mergeddata, filename)
  }
  
  return(shp_growth_area_mergeddata)
}


