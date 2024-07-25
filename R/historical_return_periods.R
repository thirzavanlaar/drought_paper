

calculate_return_periods <- function(dataset) {
  
  return_levels <- seq(1, 365)
  
  if (dim(dataset)[2] > 1) {
    return_periods <- list()
    for (name in colnames(dataset)) {
      fit_params <- fitdist(as.vector(na.omit(dataset[[name]])), 'gamma')
      return_periods[[name]] <-
        1 / (1 - pgamma(return_levels,
                        shape=fit_params$estimate[['shape']],
                        rate=fit_params$estimate[['rate']]))
    }
    fit_params <- fitdist(rowMeans(dataset, na.rm=T), 'gamma')
    return_periods[['all']] <- 
      1 / (1 - pgamma(return_levels,
                      shape=fit_params$estimate[['shape']],
                      rate=fit_params$estimate[['rate']]))
  } else {
    fit_params <- fitdist(dataset$value, 'gamma')
    return_periods <- 
      1 / (1 - pgamma(return_levels,
                      shape=fit_params$estimate[['shape']],
                      rate=fit_params$estimate[['rate']]))
  }
  return (return_periods)
}