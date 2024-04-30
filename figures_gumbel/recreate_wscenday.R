# Recreate wscenday.rds

#rm(list=ls())

setwd("/home/thirza/Documents/Waldspektrum/drought_paper/figure2_3")

simdat<-read.table("../climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
simdat<-simdat[order(simdat$id2),]


file_endings = c('1_7000.rds', '7001_14000.rds', '14001_21000.rds','21001_28000.rds', '28001_35000.rds','35001_42000.rds','42001_48503.rds')


get_data <- function(folder){
  data_all = c()
  for (ending in file_endings){
    data = readRDS(paste0(folder,file_start,ending))
    data_all = cbind(data_all, data)
  }
  mean_of_plots = apply(data_all*simdat$repha,1,sum,na.rm=T)/sum(simdat$repha)
}

# get all data
ssp126_gfdl <- get_data('../data/ssp126_gfdl/')
ssp245_gfdl <- get_data('../data/ssp245_gfdl/')
ssp370_gfdl <- get_data('../data/ssp370_gfdl/')
ssp585_gfdl <- get_data('../data/ssp585_gfdl/')

ssp126_ipsl <- get_data('../data/ssp126_ipsl/')
ssp245_ipsl <- get_data('../data/ssp245_ipsl/')
ssp370_ipsl <- get_data('../data/ssp370_ipsl/')
ssp585_ipsl <- get_data('../data/ssp585_ipsl/')

ssp126_mri <- get_data('../data/ssp126_mri/')
ssp245_mri <- get_data('../data/ssp245_mri/')
ssp370_mri <- get_data('../data/ssp370_mri/')
ssp585_mri <- get_data('../data/ssp585_mri/')

ssp126_mpi <- get_data('../data/ssp126_mpi/')
ssp245_mpi <- get_data('../data/ssp245_mpi/')
ssp370_mpi <- get_data('../data/ssp370_mpi/')
ssp585_mpi <- get_data('../data/ssp585_mpi/')

ssp126_uke <- get_data('../data/ssp126_uke/')
ssp245_uke <- get_data('../data/ssp245_uke/')
ssp370_uke <- get_data('../data/ssp370_uke/')
ssp585_uke <- get_data('../data/ssp585_uke/')

# Historic data is still old, new simulations on the way
hist_gfdl <- get_data('../data/hist_gfdl/')
hist_uke <- get_data('../data/hist_uke/')
hist_ipsl <- get_data('../data/hist_ipsl/')
hist_mri <- get_data('../data/hist_mri/')
hist_mpi <- get_data('../data/hist_mpi/')

# put it all in a dataframe


