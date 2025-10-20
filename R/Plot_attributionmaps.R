# Maps attribution for all models

library(ggplot2)
library(cowplot)
library(RColorBrewer)
library(dplyr)
library(reshape2)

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

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}


###############
### Panel a ###
###############

shp_growth_area_mergeddata_att <- readRDS("plot_input/map_20CRv3-W5E5.rds")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
legendtitle <- expression(paste(atop(italic(D[paw40])," [days/year]")))
legendtitle_test <- expression(atop(paste("Attributed ", italic(D[paw40])), "[days/year]"))

pa <- ggplot(data = shp_growth_area_mergeddata_att)+
  geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 40), 
                    n.breaks = 7 ) +
                    #name = expression(paste(atop("Attributed ", atop(italic(D[paw40]),"\n[days/year]"))))) +
                    #name = expression(str_wrap(paste("Attributed", italic(D[paw40]),"[days/year]"))), width=20) +
  labs(fill = legendtitle_test) +
  theme_classic(base_size = 2) + 
  ggtitle("20CRv3-W5E5") +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        plot.title=element_text(size=20, hjust = 0.5),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank())
pa

shp_growth_area_mergeddata_att <- readRDS("plot_input/map_GSWP3-W5E5.rds")
pb <- ggplot(data = shp_growth_area_mergeddata_att)+
  geom_sf(aes(fill = diff), key_glyph = "polygon3")+ 
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(-1, 40), 
                    n.breaks = 7 ) +
  labs(fill = legendtitle_test) +
  theme_classic(base_size = 2) + 
  ggtitle("GSWP3-W5E5") +
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        plot.title=element_text(size=20, hjust = 0.5),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank())
pb



###########################
### All panels together ###
###########################

png("_targets/user/figures/attribution_maps.png",width=30,height=20,units="cm",res=300)
plot_grid(pa, pb,
          labels = 'auto', nrow = 1,
          hjust = -1, vjust = 6, rel_widths = c(1,1)) 
dev.off()







