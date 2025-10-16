
rm(list = ls())

library(ggplot2)
library(tidyterra)

shp_growth_area_mergeddata_driest <- readRDS("plot_input/map_driest.rds")


colours_for_plot <- c("#141899","black","#E09282","#BDBB77", "#57755C", "#985FB3","#9ECCF2","grey","orange")

p_dry <- ggplot(shp_growth_area_mergeddata_driest)+ 
  geom_spatvector(aes(fill = factor(max_year_Dpaw40)))+ 
  scale_fill_manual(values = colours_for_plot, name = 'Driest year') + 
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key=element_rect(color = NA, fill = NA),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))


png("_targets/user/figures/map_2018_driest.png",width=10,height=10,units="cm",res=300)
dev.off()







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
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  




