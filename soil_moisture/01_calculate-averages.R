

models <- c('gfdl', 'ipsl', 'mpi', 'mri', 'uke')

# load data files and calcualte daily average over all territories, then save to disk.
for (model_name in models) {
  print(model_name)
  running_sum <- rep(0, 41638)
  nas_per_day <- rep(0, 41638)
  n_points <- 0
  
  index_list <- c("1_7000", "7001_14000", "14001_21000", "21001_28000",
                  "28001_35000", "35001_42000", "42001_48503")
  
  for (idx in index_list) {
    print(idx)
    fname <- sprintf('data/hist_%s/outlist_soilmm_%s.rds', model_name, idx)
    current <- readRDS(fname)
    running_sum <- running_sum + apply(current, 2, sum, na.rm=T)
    nas_per_day <- nas_per_day + apply(current, 2, function(x) sum(is.na(x)))
    n_points <- n_points + dim(current)[1]
  }
  
  daily_average <- running_sum / (n_points - nas_per_day)
  fname_out <- sprintf('data/hist_%s/daily_average_soilm.rds', model_name)
  saveRDS(daily_average, fname_out)
}
