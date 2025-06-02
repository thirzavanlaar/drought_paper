
get_simdat <- function() {
  simdat <- read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  simdat <- simdat[order(simdat$id2),]
  
  #remove climate stations that were based on the data till 2022
  simdat <- subset(simdat, select = -c(WSTAT, WLAT, WLON, WHEIGHT, pdis, HEIDIFF))
  # load and add climate station data for simulations till 2023
  map_plot_to_climatestation <- read.table("data/zuordn_drought_dwd6123_4180_bwi3.txt", sep=";", header=TRUE)
  simdat <- merge(simdat, map_plot_to_climatestation, by.x = "id2", by.y = "plot")
  
  repha <- read.csv("figures_recreation_max/data/input_data/repha_new.csv")
  simdat$repha <- repha$repha
  return(simdat)
}

get_weham <- function() {
  weham <- readRDS("data/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
  weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
  weham <- weham[!is.na(weham$Ba3),] # get rid of plots without data BWI3
  return(weham)
}

get_dwdall_2023 <- function() {
  dwd1 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6123_bwi3_corrected/outlist_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  return(dwdall)
}


make_df_weham <- function(wehamdata) {
  # basal area all
  gfAL <-  wehamdata %>% group_by(id) %>%
    summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  # basal area needle 
  gf_nadel <- wehamdata %>% filter(Ba3 < 100) %>% group_by(id) %>%
    summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  
  # basal area spruce -> which code is spruce? 10-19
  gf_spruce <- wehamdata %>% filter(Ba3<20 & Ba3>=10) %>% group_by(id) %>%
    summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  
  # basal area pine
  gf_pine <- wehamdata %>% filter(Ba3<30 & Ba3>=20) %>% group_by(id) %>%
    summarise(area = sum((Bhd3**2 * pi / 4) * N_ha3 / 1000000))
  
  # make one df
  gf_new <- left_join(gfAL  %>% rename(area_total=area) , gf_nadel %>% rename(area_nadel=area), join_by(id))
  gf_new <- left_join(gf_new, gf_spruce %>% rename(area_spruce=area), join_by(id))
  gf_new <- left_join(gf_new, gf_pine %>% rename(area_pine=area), join_by(id))
  
  gf_new$area_nadel[is.na(gf_new$area_nadel)] <- 0.0
  gf_new$area_spruce[is.na(gf_new$area_spruce)] <- 0.0
  gf_new$area_pine[is.na(gf_new$area_pine)] <- 0.0
  
  gf_new$proportion_nadel <- gf_new$area_nadel / gf_new$area_total
  gf_new$proportion_spruce <- gf_new$area_spruce / gf_new$area_total
  gf_new$proportion_pine <- gf_new$area_pine / gf_new$area_total
  
  ageAl <- wehamdata %>% group_by(id) %>%
    summarise(age = mean(Al_ba3, na.rm=T))
  gf_new <- left_join(gf_new, ageAl, join_by(id))
  
  # add elevation
  #all_plots <- unique(wehamdata$id)
  #idx_plots <- match(all_plots,wehamdata$id) # first occurrence
  #elevation <- wehamdata$Hoehe3[idx_plots]
  #elevation_df <- data.frame(plot_id=all_plots, elevation=elevation)
  
  #df_weham <- left_join(gf_new, elevation_df, join_by(id==plot_id))
  df_weham <- gf_new
  
  return(df_weham)
}


complete_df <- function(simdat, dwdall, df_weham) {
  # add dpaw40 to simdat and combine everything
  
  all_years <- seq(1961, 2023)
  idx_2018 <- which(all_years==2018)
  
  df_dpaw <- data.frame(
    plot_id2 = rep(seq(1, length(simdat$id2))),
    dpaw40 = dwdall[idx_2018,]
  )
  
  simdat$dpaw <- dwdall[idx_2018,]
  simdat_relevant <- select(simdat, c(id, id2, dpaw, repha, wgeb, rootNFK, hoeNN))
  
  df_for_selection <- left_join(simdat_relevant, df_weham, join_by(id==id))
  df_for_selection <- df_for_selection[!is.na(df_for_selection$id2),]
  
  return(df_for_selection)
}

make_df_spruce <- function(df_for_selection) {
  # now do the sorting, first select Fichte plots under 600 m -> how many ha?
  # then sort in the order: Age, Dpaw40, Fichte Anteil
  
  df_spruce_selection <- df_for_selection[df_for_selection$hoeNN<=600,]
  df_spruce_selection <- df_spruce_selection[df_spruce_selection$proportion_spruce>0.75,]
  df_spruce_selection <- df_spruce_selection[!is.na(df_spruce_selection$repha),]
  
  # which order do I use?
  df_spruce_ordered <- df_spruce_selection[order(-df_spruce_selection$age, -df_spruce_selection$dpaw, -df_spruce_selection$proportion_spruce), ]
  
  return(df_spruce_ordered)
}

make_df_pine <- function(df_for_selection) {
  df_pine_selection <- df_for_selection[df_for_selection$proportion_pine>0.75,]
  df_pine_selection <- df_pine_selection[!is.na(df_pine_selection$repha),]
  df_pine_selection <- df_pine_selection[df_pine_selection$rootNFK>60 & df_pine_selection$rootNFK<120,]
  #or:
  #df_pine_selection <- df_pine_selection[df_pine_selection$rootNFK<90,]
  
  df_pine_ordered <- df_pine_selection[order(-df_pine_selection$age, -df_pine_selection$dpaw, -df_pine_selection$proportion_pine), ]
  total_area_pine_plots <- sum(df_pine_selection$repha, na.rm=TRUE) 
  
  return(df_pine_ordered)
}


make_df_all_pine <- function(df_for_selection) {
  df_pine_selection <- df_for_selection[df_for_selection$proportion_pine>0.75,]
  df_pine_selection <- df_pine_selection[!is.na(df_pine_selection$repha),]
  
  total_area_pine_plots <- sum(df_pine_selection$repha, na.rm=TRUE) 
  
  return(df_pine_selection)
}


make_df_pinespruce <- function(df_spruce_ordered, df_pine_ordered) {
  df_total <- rbind(df_pine_ordered, df_spruce_ordered)
  df_pinespruce_ordered <- df_total[order(-df_total$age, -df_total$dpaw, -df_total$proportion_nadel), ]
  
  return(df_pinespruce_ordered)
}




make_df_pine_withoutage <- function(df_for_selection) {
  df_pine_selection <- df_for_selection[df_for_selection$proportion_pine>0.75,]
  df_pine_selection <- df_pine_selection[!is.na(df_pine_selection$repha),]
  
  df_pine_ordered <- df_pine_selection[order(-df_pine_selection$dpaw, -df_pine_selection$age, -df_pine_selection$proportion_pine), ]
  total_area_pine_plots <- sum(df_pine_selection$repha, na.rm=TRUE) 
  
  return(df_pine_ordered)
}


make_df_random <- function(df_for_selection) {
  df_all_nadel <- df_for_selection[df_for_selection$proportion_nadel>0.75,]
  df_all_nadel <- df_all_nadel[!is.na(df_all_nadel$repha),]
  df_all_nadel <- df_all_nadel[sample(nrow(df_all_nadel)),] #shuffle the rows around
  
  return(df_all_nadel)
}


plot_selection <- function(df_ordered, scenario, species, df_all_pine) {
  # slow rate for pine
  total_area_pine <- sum(df_all_pine$repha, na.rm=TRUE) 
  area_brandenburg <- 0.7 * 1.1E6 #70% of 1.1 million ha
  slowrate_pine <- 1500/area_brandenburg * total_area_pine
  
  # compute all rates
  total_area_plots <- sum(df_ordered$repha, na.rm=TRUE) 
  if (species=='spruce') {
    if (scenario=='fast') {
      rate <- total_area_plots/30
      print(paste0('total area spruce: ', total_area_plots))
      print(paste0('fast rate of conversion spruce: ', rate))
    } else { #slow rate
      rate <- 22000 #ha/year
    }
  } else if (species=='pine') {
    if (scenario=='fast') {
      rate <- total_area_plots/30
      print(paste0('total area pine: ', total_area_plots))
      print(paste0('fast rate of conversion pine: ', rate))
    } else { #slow rate
      rate <- slowrate_pine
      #print(paste0('total area pine: ', total_area_plots))
      print(paste0('slow rate of conversion pine: ', rate))
      }
  } else if (species=='random') {
    if (scenario=='fast') {
      #rate <- total_area_plots/30
      rate <- 51735
      print(paste0('total area random (>0.75 needle): ', total_area_plots))
      print(paste0('fast rate of random: ', rate))
    }
  } else if (species=='both') {
    if (scenario=='fast') {
      rate <- total_area_plots/30
      print(paste0('total area combination: ', total_area_plots))
      print(paste0('fast rate of combination: ', rate))
    } else { #slow rate
      rate <- slowrate_pine + 22000
      print(paste0('slow rate of combination: ', rate))
    }
  }
  
  
  df_ordered$cumsum <- cumsum(df_ordered$repha)
  
  conversion_df <- data.frame(matrix(ncol=3, nrow=0))
  names(conversion_df) <- c("plot_to_convert", "start_year")
  
  years_for_loop <- seq(15, 30, 5)
  max_idx_previous <- c() 
  for (year in years_for_loop) {
    total_area <- year*rate
    max_idx_all <- df_ordered$id2[df_ordered$cumsum<total_area]
    
    if (length(max_idx_previous)>0) {
      max_idx_new <- max_idx_all[!(max_idx_all %in% max_idx_previous)]
    } else {
      max_idx_new <- max_idx_all
    }
    max_idx_previous <- max_idx_all
    
    df_new <- data.frame(
      plot_to_convert = max_idx_new,
      start_year = year)
    conversion_df <- rbind(conversion_df, df_new)
  }
  
  return(conversion_df)
}



get_df_laub <- function(df_for_selection, nadel_cutoff) {
  
  df_all_laub <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
  
  return(df_all_laub)
}



make_df_conversion1_ranked <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion1 <- conversion_df[conversion_df$start_year==15,]
  
  for (plot in df_conversion1[,1]) {
    #print(plot)
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_ranked <- data.frame(
      id2 = df_for_plot$id2)
    
    df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
    df_age_rank$age_rank <- 1:nrow(df_age_rank)
    
    df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
    df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
    
    df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
    df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
    df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
    df_ranked <- df_ranked[order(df_ranked$avg_rank),]
    
    df_conversion1$convert_to[df_conversion1$plot_to_convert==plot] <- df_ranked$id2[1]
  }
  
  write.csv(df_conversion1, paste0("data/input_conversion/",filename))
  return(df_conversion1)
}

make_df_conversion2_ranked <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion2 <- conversion_df[conversion_df$start_year<=20,]
  
  for (plot in df_conversion2[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 20
    } else {
      year_to_plant <- 15 
    }
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    
    df_ranked <- data.frame(
      id2 = df_for_plot$id2)
    
    df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
    df_age_rank$age_rank <- 1:nrow(df_age_rank)
    
    df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
    df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
    
    df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
    df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
    df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
    df_ranked <- df_ranked[order(df_ranked$avg_rank),]
    
    df_conversion2$convert_to[df_conversion2$plot_to_convert==plot] <- df_ranked$id2[1]
  }
  write.csv(df_conversion2, paste0("data/input_conversion/",filename))
  return(df_conversion2)
}


make_df_conversion3_ranked <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion3 <- conversion_df[conversion_df$start_year<=25,]
  
  for (plot in df_conversion3[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 25
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_ranked <- data.frame(
      id2 = df_for_plot$id2)
    
    df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
    df_age_rank$age_rank <- 1:nrow(df_age_rank)
    
    df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
    df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
    
    df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
    df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
    df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
    df_ranked <- df_ranked[order(df_ranked$avg_rank),]
    
    df_conversion3$convert_to[df_conversion3$plot_to_convert==plot] <- df_ranked$id2[1]
  }
  write.csv(df_conversion3, paste0("data/input_conversion/",filename))
  return(df_conversion3)
}


make_df_conversion4_ranked <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {

  df_conversion4 <- conversion_df[conversion_df$start_year<=30,]
  
  for (plot in df_conversion4[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 30
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 25 
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_ranked <- data.frame(
      id2 = df_for_plot$id2)
    
    df_age_rank <- df_for_plot[order(df_for_plot$age_difference),]
    df_age_rank$age_rank <- 1:nrow(df_age_rank)
    
    df_nfk_rank <- df_for_plot[order(df_for_plot$nfk_difference),]
    df_nfk_rank$nfk_rank <- 1:nrow(df_nfk_rank)
    
    df_ranked <- merge(df_ranked, df_age_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank)
    df_ranked <- merge(df_ranked, df_nfk_rank, by.x="id2", by.y="id2") %>% select(id2, age_rank, nfk_rank)
    df_ranked$avg_rank <- (df_ranked$age_rank + df_ranked$nfk_rank) / 2
    df_ranked <- df_ranked[order(df_ranked$avg_rank),]
    
    df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_ranked$id2[1]
  }
  
  write.csv(df_conversion4, paste0("data/input_conversion/",filename))
  return(df_conversion4)
  }


make_df_conversion1 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion1 <- conversion_df[conversion_df$start_year==15,]
  
  for (plot in df_conversion1[,1]) {
    #print(plot)
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot <- df_for_plot[sample(nrow(df_for_plot)),] #shuffle the rows around
   
    df_conversion1$convert_to[df_conversion1$plot_to_convert==plot] <- df_for_plot$id2[1]
  }
  
  write.csv(df_conversion1, paste0("data/input_conversion/",filename))
  return(df_conversion1)
}

make_df_conversion2 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion2 <- conversion_df[conversion_df$start_year<=20,]
  
  for (plot in df_conversion2[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 20
    } else {
      year_to_plant <- 15 
    }
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot <- df_for_plot[sample(nrow(df_for_plot)),] #shuffle the rows around
    
    df_conversion2$convert_to[df_conversion2$plot_to_convert==plot] <- df_for_plot$id2[1]
  }
  write.csv(df_conversion2, paste0("data/input_conversion/",filename))
  return(df_conversion2)
}

make_df_conversion3 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion3 <- conversion_df[conversion_df$start_year<=25,]
  
  for (plot in df_conversion3[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 25
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot <- df_for_plot[sample(nrow(df_for_plot)),] #shuffle the rows around
    
    df_conversion3$convert_to[df_conversion3$plot_to_convert==plot] <- df_for_plot$id2[1]
  }
  write.csv(df_conversion3, paste0("data/input_conversion/",filename))
  return(df_conversion3)
}

make_df_conversion4 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion4 <- conversion_df[conversion_df$start_year<=30,]
  
  for (plot in df_conversion4[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 30
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 25 
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot <- df_for_plot[sample(nrow(df_for_plot)),] #shuffle the rows around
    
    df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_for_plot$id2[1]
  }
  
  write.csv(df_conversion4, paste0("data/input_conversion/",filename))
  return(df_conversion4)
}

make_df_conversion4_withoutnfk <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion4 <- conversion_df[conversion_df$start_year<=30,]
  
  for (plot in df_conversion4[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    #plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 30
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 25 
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    #df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      #df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0,]
    }
    
    df_for_plot <- df_for_plot[sample(nrow(df_for_plot)),] #shuffle the rows around
    
    df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_for_plot$id2[1]
  }
  
  write.csv(df_conversion4, paste0("data/input_conversion/",filename))
  return(df_conversion4)
}

#######################################################3
#########################################################
###########################################################

make_df_conversion1_dpaw0 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion1 <- conversion_df[conversion_df$start_year==15,]
  
  for (plot in df_conversion1[,1]) {
    #print(plot)
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot_dpaw <- df_for_plot[df_for_plot$dpaw==0,]
    if (nrow(df_for_plot_dpaw)==0) { #rank and take the one with the least drought days
      df_for_plot_dpaw <- df_for_plot[order(df_for_plot$dpaw),]
      df_conversion1$convert_to[df_conversion1$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    } else {
      df_for_plot_dpaw <- df_for_plot_dpaw[sample(nrow(df_for_plot_dpaw)),] #shuffle the rows around
      df_conversion1$convert_to[df_conversion1$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    }
  }
  
  write.csv(df_conversion1, paste0("data/input_conversion/",filename))
  return(df_conversion1)
}

make_df_conversion2_dpaw0 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion2 <- conversion_df[conversion_df$start_year<=20,]
  
  for (plot in df_conversion2[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 20
    } else {
      year_to_plant <- 15 
    }
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot_dpaw <- df_for_plot[df_for_plot$dpaw==0,]
    if (nrow(df_for_plot_dpaw)==0) { #rank and take the one with the least drought days
      df_for_plot_dpaw <- df_for_plot[order(df_for_plot$dpaw),]
      df_conversion2$convert_to[df_conversion2$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    } else {
      df_for_plot_dpaw <- df_for_plot_dpaw[sample(nrow(df_for_plot_dpaw)),] #shuffle the rows around
      df_conversion2$convert_to[df_conversion2$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    }
  }
  write.csv(df_conversion2, paste0("data/input_conversion/",filename))
  return(df_conversion2)
}

make_df_conversion3_dpaw0 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  df_conversion3 <- conversion_df[conversion_df$start_year<=25,]
  
  for (plot in df_conversion3[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 25
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    df_for_plot_dpaw <- df_for_plot[df_for_plot$dpaw==0,]
    if (nrow(df_for_plot_dpaw)==0) { #rank and take the one with the least drought days
      df_for_plot_dpaw <- df_for_plot[order(df_for_plot$dpaw),]
      df_conversion3$convert_to[df_conversion3$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    } else {
      df_for_plot_dpaw <- df_for_plot_dpaw[sample(nrow(df_for_plot_dpaw)),] #shuffle the rows around
      df_conversion3$convert_to[df_conversion3$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    }
  }
  write.csv(df_conversion3, paste0("data/input_conversion/",filename))
  return(df_conversion3)
}


make_df_conversion4_dpaw0 <- function(conversion_df, df_for_selection, nadel_cutoff, filename) {
  
  df_conversion4 <- conversion_df[conversion_df$start_year<=30,]
  
  for (plot in df_conversion4[,1]) {
    plot_age <- df_for_selection$age[plot]
    plot_wg <- df_for_selection$wgeb[plot]
    plot_nfk <- df_for_selection$rootNFK[plot]
    
    df_for_plot <- df_for_selection[df_for_selection$wgeb==plot_wg & df_for_selection$proportion_nadel<nadel_cutoff,]
    if (nrow(df_for_plot)==0) {
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
    }
    
    if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==15) {
      year_to_plant <- 30
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==20) {
      year_to_plant <- 25 
    } else if (conversion_df$start_year[conversion_df$plot_to_convert==plot]==25) {
      year_to_plant <- 20 
    } else {
      year_to_plant <- 15
    }
    
    df_for_plot$age_difference <- abs(df_for_plot$age - year_to_plant)
    df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
    
    df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
    df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    
    if (nrow(df_for_plot)==0) { #if no plot fullfills the conditions, look for a plot anywhere (not just the wg)
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0 & df_for_plot$nfk_difference<=30.0,]
    }
    
    if (nrow(df_for_plot)==0) {
      # remove nfk criterium
      df_for_plot <- df_for_selection[df_for_selection$proportion_nadel<nadel_cutoff,]
      df_for_plot$age_difference <- abs(df_for_plot$age - conversion_df$start_year[conversion_df$plot_to_convert==plot])
      df_for_plot$nfk_difference <- abs(df_for_plot$rootNFK - plot_nfk)
      
      df_for_plot <- df_for_plot[!is.na(df_for_plot$repha),]
      df_for_plot <- df_for_plot[df_for_plot$age_difference<=3.0,]
    }
    
    df_for_plot_dpaw <- df_for_plot[df_for_plot$dpaw==0,]
    if ((nrow(df_for_plot))==0) {
      print('no rows!')
      print(plot)
    }
    
    if (nrow(df_for_plot_dpaw)==0) { #rank and take the one with the least drought days
      df_for_plot_dpaw <- df_for_plot[order(df_for_plot$dpaw),]
      df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    } else {
      df_for_plot_dpaw <- df_for_plot_dpaw[sample(nrow(df_for_plot_dpaw)),] #shuffle the rows around
      df_conversion4$convert_to[df_conversion4$plot_to_convert==plot] <- df_for_plot_dpaw$id2[1]
    }
  }
  
  write.csv(df_conversion4, paste0("data/input_conversion/",filename))
  return(df_conversion4)
}



