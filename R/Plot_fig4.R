

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
library(ggplot2)
library(cowplot)
library(RColorBrewer)
##################

shp_growth_area_mergeddata_hist <- readRDS("plot_input/map_rp_hist.rds")

p_hist <- ggplot(shp_growth_area_mergeddata_hist) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 10000),
                    n.breaks = 5 ) +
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

p_hist

######################################
shp_growth_area_mergeddata_ssp585 <- readRDS("plot_input/map_rp_ssp585.rds")

p_585 <- ggplot(shp_growth_area_mergeddata_hist) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 10000),
                    n.breaks = 5 ) +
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

p_585

