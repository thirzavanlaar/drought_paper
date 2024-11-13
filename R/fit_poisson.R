# steps:
#1. build df with all data:
# 3D -> time x plots x variables?
# Or do I first do a weighted average over the whole country?
# Fit on DWD data? Historic data? Both?
# Dummy var for needle vs broadleaf

##################
# Questions:
#- Fit per Wuchsgebiet? Or over all data, everything all together?
#- Data split in two (conifer vs broadleaf) -> instead use a dummy variable
#- Can I then see per tree species how much each variable contributes? Or which variable causes the difference?
#- Fit on dwd data and/or historic data and then use that model for the future scenarios?
#- Does it matter that it is timeseries? (not independent) Or how to do this? What does my df with data look like?
#- Age and basal area from weham data or from 4C output!?!?
#- Interaction terms - read documentation in R
#- Input var nfk -> -> isn't this weird since I target var is directly based on this? (nfk<40% is a drought day)

###################
# Original script: figures_conversion/ndh_lbh_diff_droughtdays_newlogmodel.R



get_simdat <- function() {
  climsoil<-read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  climsoil<-climsoil[order(climsoil$id2),]
  
  return(climsoil)
}

get_weham <- function() {
  weham <- readRDS("../uebergabe/figure5_ready/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
  weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
  
  return(weham)
}