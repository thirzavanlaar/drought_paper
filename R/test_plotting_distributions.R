

Ihist <- which(seq(1901, 2022) %in% seq(2014, by = -1, length.out = 114))
Issp <- which(seq(2015, 2099) %in% seq(2099, by = -1, length.out = 85))

sim_names <- c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm')

dataset_hist <- t(wscenday[1:5, Ihist]) %>%
    data.frame() %>%
    setNames(sim_names)

dataset_126 <- t(wscenday[6:10, Issp]) %>%
    data.frame() %>%
    setNames(sim_names)

dataset_245 <- t(wscenday[11:15, Issp]) %>%
    data.frame() %>%
    setNames(sim_names)

dataset_370 <- t(wscenday[16:20, Issp]) %>%
    data.frame() %>%
    setNames(sim_names)

dataset_585 <- t(wscenday[21:25, Issp]) %>%
    data.frame() %>%
    setNames(sim_names)

#########################
df_colours <- data.frame(
  models = c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'),
  colours = c('blue', 'green', 'red', 'hotpink', 'grey')
)

df_colours_obs <- data.frame(
  models = c('era5', 'CRv3_W5E5', 'CRv3', 'GSWP3_W5E5'),
  colours = c('green', 'red', 'hotpink', 'grey')
)

x_axis <- seq(1, 200)


png(filename='gamma_distributions.png',width=20,height=20,units="cm",res=300)
par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('SSP126')

for (name in colnames(dataset_126)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_126[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
         rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.025,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('SSP245')

for (name in colnames(dataset_245)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_245[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.025,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('SSP370')

for (name in colnames(dataset_370)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_370[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.025,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)


#################################
plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('SSP585')

for (name in colnames(dataset_585)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_585[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.025,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)


#################################
plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('Hist')

for (name in colnames(dataset_hist)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_hist[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.025,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

####################################

plot(x_axis,x_axis,type="n",ylim=c(0,0.025),xlab="dpaw40",ylab='density',axes=F)
axis(1)
axis(2)
title('DWD + reanalysis')

for (name in colnames(obs_weighted_mean)) {
  fit_params <- fitdist(as.vector(na.omit(obs_weighted_mean[[name]])), 'gamma')
  lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours_obs[df_colours_obs['models']==name][2])
}

fit_params <- fitdist(dwd_weighted_mean$value, 'gamma')
lines(dgamma(x_axis,shape=fit_params$estimate[['shape']],
             rate=fit_params$estimate[['rate']]), col='blue',lwd=2)

legend(110,0.025,c('era5', 'CRv3_W5E5', 'CRv3', 'GSWP3_W5E5','DWD'), col=c('green', 'red', 'hotpink', 'grey','blue'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 3,cex=1.1)



dev.off()
  
#######################################
### Same, but now cumulative ##########
#######################################
  
png(filename='gamma_distributions_cumulative.png',width=20,height=20,units="cm",res=300)
par(mfrow = c(3, 2), mar = c(4, 4, 2, 1))

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,1),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('SSP126')

for (name in colnames(dataset_126)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_126[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.9,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,1),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('SSP245')

for (name in colnames(dataset_245)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_245[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.8,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

#################################
plot(x_axis,x_axis,type="n",ylim=c(0,1),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('SSP370')

for (name in colnames(dataset_370)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_370[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.8,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)


#################################
plot(x_axis,x_axis,type="n",ylim=c(0,1),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('SSP585')

for (name in colnames(dataset_585)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_585[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.8,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)


#################################
plot(x_axis,x_axis,type="n",ylim=c(0.9,1),xlim=c(50,150),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('Hist')

for (name in colnames(dataset_hist)) {
  fit_params <- fitdist(as.vector(na.omit(dataset_hist[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours[df_colours['models']==name][2])
}
legend(110,0.8,c('gfdl', 'ipsl', 'mpi', 'mri', 'ukesm'), col=c('blue', 'green', 'red', 'hotpink', 'grey'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 2,cex=1.1)

fit_params <- fitdist(dwd_weighted_mean$value, 'gamma')
lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
             rate=fit_params$estimate[['rate']]), col='black',lwd=2)

fit_params <- fitdist(as.vector(na.omit(dataset_hist[['mpi']])), 'gamma')
denscomp(fit_params, xlim=c(0,150))
title('mpi')

fit_params <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'gamma')
denscomp(fit_params, xlim=c(0,150))

fit_params <- fitdist(dwd_weighted_mean$value, 'gamma')
denscomp(fit_params, xlim=c(0,150))
####################################

plot(x_axis,x_axis,type="n",ylim=c(0,1),xlab="dpaw40",ylab='CDF',axes=F)
axis(1)
axis(2)
title('DWD + reanalysis')

for (name in colnames(obs_weighted_mean)) {
  fit_params <- fitdist(as.vector(na.omit(obs_weighted_mean[[name]])), 'gamma')
  lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
               rate=fit_params$estimate[['rate']]), col=df_colours_obs[df_colours_obs['models']==name][2])
}

fit_params <- fitdist(dwd_weighted_mean$value, 'gamma')
lines(pgamma(x_axis,shape=fit_params$estimate[['shape']],
             rate=fit_params$estimate[['rate']]), col='blue',lwd=2)

legend(110,0.8,c('era5', 'CRv3_W5E5', 'CRv3', 'GSWP3_W5E5','DWD'), col=c('green', 'red', 'hotpink', 'grey','blue'),
       lty=c(1,1,1,1,1),bty="n",pt.cex = 3,cex=1.1)



dev.off()


#########################
# calculate Kullback-leibler
library(philentropy)
dgumbel <- function(x, a, b) 1/b * exp((a-x)/b) * exp(-exp((a-x)/b))
pgumbel <- function(q, a, b) exp(-exp((a-q)/b))
qgumbel <- function(p, a, b) a-b*log(-log(p))


fit_dwd <- fitdist(dwd_weighted_mean$value, 'gamma')
fit_dwd_gumbel <- fitdist(dwd_weighted_mean$value, 'gumbel', start=list(a=10, b=10))
fit_dwd_weibull <- fitdist(dwd_weighted_mean$value, 'weibull')
fit_dwd_logn <- fitdist(dwd_weighted_mean$value, 'lnorm')
pdf_dwd <- dgamma(x_axis,shape=fit_dwd$estimate[['shape']],
       rate=fit_dwd$estimate[['rate']])

fit_mpi <- fitdist(as.vector(na.omit(dataset_hist[['mpi']])), 'gamma')
fit_mpi_gumbel <- fitdist(as.vector(na.omit(dataset_hist[['mpi']])), 'gumbel', start=list(a=10, b=10))
fit_mpi_weibull <- fitdist(as.vector(na.omit(dataset_hist[['mpi']])), 'weibull')
fit_mpi_logn <- fitdist(as.vector(na.omit(dataset_hist[['mpi']])), 'lnorm')
pdf_mpi <- dgamma(x_axis,shape=fit_mpi$estimate[['shape']],
                  rate=fit_mpi$estimate[['rate']])

fit_ukesm <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'gamma')
fit_ukesm_gumbel <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'gumbel', start=list(a=10, b=10))
fit_ukesm_weibull <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'weibull')
fit_ukesm_logn <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'lnorm')
pdf_ukesm <- dgamma(x_axis,shape=fit_ukesm$estimate[['shape']],
                  rate=fit_ukesm$estimate[['rate']])


return_levels <- seq(1, 365)
fit_ukesm_weibull <- fitdist(as.vector(na.omit(dataset_hist[['ukesm']])), 'weibull')
pdf_ukesm_weibull <- pweibull(return_levels,shape=fit_ukesm_weibull$estimate[['shape']])
test_rp <- 1 / (1 - pweibull(return_levels,
                  shape=fit_ukesm_weibull$estimate[['shape']],
                scale=fit_ukesm_weibull$estimate[['scale']]))


fit_gfdl <- fitdist(as.vector(na.omit(dataset_hist[['gfdl']])), 'gamma')
fit_gfdl_gumbel <- fitdist(as.vector(na.omit(dataset_hist[['gfdl']])), 'gumbel', start=list(a=10, b=10))
fit_gfdl_weibull <- fitdist(as.vector(na.omit(dataset_hist[['gfdl']])), 'weibull')
fit_gfdl_logn <- fitdist(as.vector(na.omit(dataset_hist[['gfdl']])), 'lnorm')
pdf_gfdl <- dgamma(x_axis,shape=fit_gfdl$estimate[['shape']],
                    rate=fit_gfdl$estimate[['rate']])

fit_ipsl <- fitdist(as.vector(na.omit(dataset_hist[['ipsl']])), 'gamma')
fit_ipsl_gumbel <- fitdist(as.vector(na.omit(dataset_hist[['ipsl']])), 'gumbel', start=list(a=10, b=10))
fit_ipsl_weibull <- fitdist(as.vector(na.omit(dataset_hist[['ipsl']])), 'weibull')
fit_ipsl_logn <- fitdist(as.vector(na.omit(dataset_hist[['ipsl']])), 'lnorm')
pdf_ipsl <- dgamma(x_axis,shape=fit_ipsl$estimate[['shape']],
                   rate=fit_ipsl$estimate[['rate']])

fit_mri <- fitdist(as.vector(na.omit(dataset_hist[['mri']])), 'gamma')
fit_mri_gumbel <- fitdist(as.vector(na.omit(dataset_hist[['mri']])), 'gumbel', start=list(a=10, b=10))
fit_mri_weibull <- fitdist(as.vector(na.omit(dataset_hist[['mri']])), 'weibull')
fit_mri_logn <- fitdist(as.vector(na.omit(dataset_hist[['mri']])), 'lnorm')
pdf_mri <- dgamma(x_axis,shape=fit_mri$estimate[['shape']],
                   rate=fit_mri$estimate[['rate']])

fit_w5e5 <- fitdist(as.vector(na.omit(obs_weighted_mean[['GSWP3_W5E5']])), 'gamma')
fit_w5e5_gumbel <- fitdist(as.vector(na.omit(obs_weighted_mean[['GSWP3_W5E5']])), 'gumbel', start=list(a=10, b=10))
fit_w5e5_weibull <- fitdist(as.vector(na.omit(obs_weighted_mean[['GSWP3_W5E5']])), 'weibull')
fit_w5e5_logn <- fitdist(as.vector(na.omit(obs_weighted_mean[['GSWP3_W5E5']])), 'lnorm')
pdf_w5e5 <- dgamma(x_axis,shape=fit_w5e5$estimate[['shape']],
                  rate=fit_w5e5$estimate[['rate']])


#############
x_mpi <- rbind(pdf_dwd,pdf_mpi)
x_ukesm <- rbind(pdf_dwd,pdf_ukesm)
x_gfdl <- rbind(pdf_dwd,pdf_gfdl)
x_ipsl <- rbind(pdf_dwd,pdf_ipsl)
x_mri <- rbind(pdf_dwd,pdf_mri)
x_w5e5 <- rbind(pdf_dwd,pdf_w5e5)

#calculate KL divergence
KL_mpi <- KL(x_mpi, unit='log')
KL_ukesm <- KL(x_ukesm, unit='log')
KL_gfdl <- KL(x_gfdl, unit='log')
KL_ipsl <- KL(x_ipsl, unit='log')
KL_mri <- KL(x_mri, unit='log')
KL_w5e5 <- KL(x_w5e5, unit='log')

#####

gofstat(fit_dwd_gumbel)













  