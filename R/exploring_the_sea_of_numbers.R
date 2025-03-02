library(ggplot2)
library(gridExtra)
library(dplyr)


# make figures for inalldf from script fit_poisson_split_by_population.R

inalldf_small <- inalldf

inalldf_small$prop_lb[which(inalldf_small$prop_nb==1.0)] <- 0.0
inalldf_small$prop_nb[which(inalldf_small$prop_lb==1.0)] <- 0.0

inalldf_small$age_nb[which(is.na(inalldf_small$age_nb))] <- inalldf_small$age_lb[which(is.na(inalldf_small$age_nb))]
inalldf_small$age_lb[which(is.na(inalldf_small$age_lb))] <- inalldf_small$age_nb[which(is.na(inalldf_small$age_lb))]

inalldf_small <- subset(inalldf_small, select = -c(WSTAT, trae, year, prop_lb))


#plot(inalldf_small, pch=20, cex=1.5, col='steelblue')

inalldf_laub <- inalldf_small[inalldf_small$prop_nb==0.0,]
inalldf_nadel <- inalldf_small[inalldf_small$prop_nb==1.0,]

inalldf_anova <- inalldf_small[inalldf_small$prop_nb==1.0 | inalldf_small$prop_nb==0.0,]


#inalldf_nadel <- inalldf_nadel[inalldf_nadel$dr>0,]

#plot(inalldf_nadel, pch=20, cex=1.5, col='steelblue')



aov.model <- aov(inalldf_anova$dr ~ inalldf_anova$prop_nb)
summary(aov.model)





#par( mfrow= c(2,2) ) 

plot1 <- ggplot(inalldf_nadel, aes(x=MAP, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot2 <- ggplot(inalldf_nadel, aes(x=MAT, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot3 <- ggplot(inalldf_nadel, aes(x=basal_area, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot4 <- ggplot(inalldf_nadel, aes(x=vegKWB, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot5 <- ggplot(inalldf_nadel, aes(x=gdd5, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot6 <- ggplot(inalldf_nadel, aes(x=nfk, y=dr) ) +
  geom_bin2d() +
  theme_bw()

plot7 <- ggplot(inalldf_nadel, aes(x=age_nb, y=dr) ) +
  geom_bin2d() +
  theme_bw()

grid.arrange(plot1, plot2, plot3, plot4, plot5, plot6, plot7, ncol=2)
