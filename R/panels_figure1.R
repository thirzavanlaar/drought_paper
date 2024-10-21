
draw_key_polygon3 <- function(data, params, size) {
  lwd <- min(data$size, min(size) / 4)
  
  grid::rectGrob(
    width = grid::unit(0.6, "npc"),
    height = grid::unit(0.6, "npc"),
    gp = grid::gpar(
      col = data$colour,
      fill = alpha(data$fill, data$alpha),
      lty = data$linetype,
      lwd = lwd * .pt,
      linejoin = "mitre"
    ))
}


create_panel1_figure1 <- function(obsclim_time, counterclim_time, dwdweimean_23) {
  # this should actually go somewhere else?
  dwd_data_23 <- cbind(1961:2023,dwdweimean_23)
  colnames(dwd_data_23) <- c('year', 'dwd')
  
  
  mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
  x_axis <- 1901:2023
  
  par(mar=c(4.6,5,0.25,0))
  plot(1901:2023,1901:2023,type="n",ylim=c(0,160),xlab="",ylab=expression(paste(italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,xaxt='n')
  #axis(1, labels = F)
  axis(2)
  
  polygon(c(x_axis, rev(x_axis)), c(counterclim_time$maximum, rev(counterclim_time$minimum)),lty=0,density = -1,col = col2alpha(mycols['lightblue'], 0.5))
  polygon(c(x_axis, rev(x_axis)), c(obsclim_time$maximum, rev(obsclim_time$minimum)),lty=0,col = col2alpha(mycols['darkblue'], 0.5))
  #lines(1961:2022,dwdweimean,lwd=1.5,col="black",lty=2)
  #lines(1961:2023,dwdweimean_23,lwd=1.5,col="black",lty=2)
  
  abline(v=c(2018),lty=2)
  text(2018,147,"2018",pos=2,cex=0.9)
  points(c(2018),dwd_data_23[which(1961:2021 %in% c(2018)),2],pch=19,col=mycols["orange"])
  abline(v=c(2003),lty=2)
  text(2003,147,"2003",pos=2,cex=0.9)
  points(c(2003),dwd_data_23[which(1961:2021 %in% c(2003)),2],pch=19,col=mycols["orange"])
  abline(v=c(1976),lty=2)
  text(1976,147,"1976",pos=2,cex=0.9)
  points(c(1976),dwd_data_23[which(1961:2021 %in% c(1976)),2],pch=19,col=mycols["orange"])
  
  legend(1900,150,c("range obsclim","range counterclim","obs-DWD"),pch=c(15,15,NA),
         col=c(col2alpha(mycols['darkblue'], 0.5),col2alpha(mycols['lightblue'], 0.5),"black"),lty=c(NA,NA,2),lwd = c(NA,NA,2),bty="n",pt.cex = 2,cex=0.8)
  p1 <- recordPlot()
  
  return(p1)
}

create_testpanel <- function() {
  x_axis <- seq(1,10)
  y_axis <- seq(1,10)
  plot(x_axis, y_axis)
  
  
  gridGraphics::grid.echo()
  p2 <- grid::grid.grab()
  #return(p2)
}


create_panel2_figure1 <- function(attribution_data) {
  plot.new()
  x_axis <- 1901:2023
  mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
  
  par(mar=c(3,5,0,0))
  #plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,tck = 0.5)
  plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab="test",axes=F,tck = 0.5)
  axis(1)
  axis(2)
  
  lines(x_axis[1:123],attribution_data$avg[1:123],lwd=0.5,col='grey50')
  polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
  lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
  #lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2018))], 123),lty=2)
  abline(v=c(2018),lty=2)
  points(c(2018),attribution_data$avg[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
  #text(2018,25,"2018",pos=2,cex=0.9)
  text(1905,17.5,"17 days",pos=3,cex=0.9)
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2003))], 123),lty=2)
  abline(v=c(2003),lty=2)
  points(c(2003),attribution_data$avg[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
  #text(2003,25,"2003",pos=2,cex=0.9)
  text(1905,14.5,"14 days",pos=3,cex=0.9) #was 11, why is it now 10?
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(1976))], 123),lty=2)
  abline(v=c(1976),lty=2)
  points(c(1976),attribution_data$avg[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
  #text(1976,25,"1976",pos=2,cex=0.9)
  text(1905,6.5,"6 days",pos=3,cex=0.9)
  
  legend(1900,30,c("range obsclim-counterclim","5-year running mean","annual mean"),pch=c(15,NA,NA),
         col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)
  
  p2 <- recordPlot()  
  return(p2)
}


create_panel3_figure1 <- function(shp_growth_area_mergeddata_obs) {
  colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
  
  
  p3 <- ggplot(shp_growth_area_mergeddata_obs) +
    geom_sf(aes(fill = mean_Dpaw40)) +
    scale_fill_stepsn(colours = colours_for_plot,
                      limits = c(0, 120),
                      n.breaks = 5 ) +
                      #name = expression(paste(italic(D[paw40])," [",days %*% year^-1,"]"))) +
                      #name = expression(paste(atop(italic(D[paw40]),"\n[days/year]")))) +
    theme_classic(base_size = 2) + 
    theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
          #legend.key.size = unit(1.5, "cm"),
          legend.key = element_rect(color = NA, fill = NA),
          legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
          legend.key.height= unit(0.5, 'cm'),
          legend.key.width= unit(1, 'cm'),
          #legend.spacing.y = unit(1, "cm"), 
          axis.line=element_blank(),
          axis.text.x=element_blank(),
          axis.text.y=element_blank(),
          axis.ticks=element_blank(),
          plot.margin = margin(t = 0,  # Top margin
                               r = 0,  # Right margin
                               b = 2,  # Bottom margin
                               l = 0,  # Left margin
                               unit = "cm"))  
  
  return(p3)
  }


create_panel4_figure1 <- function(shp_growth_area_mergeddata_att) {
  
  colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
  
  p4 <- ggplot(data = shp_growth_area_mergeddata_att)+
    geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
    scale_fill_stepsn(colours = colours_for_plot,
                      limits = c(-1, 40), 
                      n.breaks = 7 ) +
                      #name = expression(paste(atop("Attributed ", italic(D[paw40]),"\n[days/year]")))) +
    theme_classic(base_size = 2) + 
    theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
          legend.key.size = unit(1.5, "cm"),
          legend.key = element_rect(color = NA, fill = NA),
          legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
          legend.key.height= unit(0.5, 'cm'),
          legend.key.width= unit(1, 'cm'),
          axis.line=element_blank(),
          axis.text.x=element_blank(),
          axis.text.y=element_blank(),axis.ticks=element_blank()) 
  
  
  return(p4)
  
}


plot_figure1 <- function(p1, attribution_data, p3, p4) {
  x_axis <- 1901:2023
  mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
  
  par(mar=c(3,5,0,0))
  #plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab=expression(paste("Attributed ",italic(D[paw40])," [",days %*% year^-1,"]")),axes=F,tck = 0.5)
  plot(1901:2023,1901:2023,type="n",ylim=c(0,30),xlab="",ylab="test",axes=F,tck = 0.5)
  axis(1)
  axis(2)
  
  lines(x_axis[1:123],attribution_data$avg[1:123],lwd=0.5,col='grey50')
  polygon(c(x_axis, rev(x_axis)), c(attribution_data$max_runmean, rev(attribution_data$min_runmean)),lty=0,col = col2alpha(mycols['green'], 0.5))
  lines(x_axis,attribution_data$runmean,lwd=1.0,col='black',lty=2)
  #lines(x_axis[1:119],attribution_data$avg[1:119],lwd=0.5,col='grey50')
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2018))], 123),lty=2)
  abline(v=c(2018),lty=2)
  points(c(2018),attribution_data$avg[which(1901:2023 %in% c(2018))],pch=19,col=mycols["orange"])
  #text(2018,25,"2018",pos=2,cex=0.9)
  text(1905,17.5,"17 days",pos=3,cex=0.9)
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(2003))], 123),lty=2)
  abline(v=c(2003),lty=2)
  points(c(2003),attribution_data$avg[which(1901:2023 %in% c(2003))],pch=19,col=mycols["orange"])
  #text(2003,25,"2003",pos=2,cex=0.9)
  text(1905,14.5,"14 days",pos=3,cex=0.9) #was 11, why is it now 10?
  
  lines(x_axis,rep(attribution_data$avg[which(1901:2023 %in% c(1976))], 123),lty=2)
  abline(v=c(1976),lty=2)
  points(c(1976),attribution_data$avg[which(1901:2023 %in% c(1976))],pch=19,col=mycols["orange"])
  #text(1976,25,"1976",pos=2,cex=0.9)
  text(1905,6.5,"6 days",pos=3,cex=0.9)
  
  legend(1900,30,c("range obsclim-counterclim","5-year running mean","annual mean"),pch=c(15,NA,NA),
         col=c(col2alpha(mycols['green'], 0.5),"black","grey50"),lty=c(NA,2,1),lwd = c(NA,2,2),bty="n",pt.cex = 2,cex=0.8)
  p2 <- recordPlot()  
  
  
  plot.new()
  final_figure <- plot_grid(p1, p3, p2, p4,
            labels = 'AUTO',
            hjust = 0, vjust = 1, rel_widths = c(1.3,0.7,1.3,0.7))
  cowplot::save_plot("_targets/user/figures/figure1_test.png", final_figure, base_height = 8.5, base_width = 11)
  
  #Figs <- grid.arrange(p2, p3, p4,
  #                     layout_matrix = rbind(c(1,1,1,2,2), c(1,1,1,2,2), c(3,3,3,3,3)))
  
  #fig1 <- gridExtra::grid.arrange(create_panel2_figure1(attribution_data), p3, p4, nrow = 2)
  
  #fig1 <- gridExtra::grid.arrange(create_testpanel(), p3, p4, nrow = 2)
  #return(fig1)
  
}

