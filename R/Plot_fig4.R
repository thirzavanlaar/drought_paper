

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
library(ggplot2)
library(cowplot)
library(RColorBrewer)
##################

shp_growth_area_mergeddata_hist <- readRDS("plot_input/map_rp_hist.rds")

shp_growth_area_mergeddata_hist$rp_2018[is.infinite(shp_growth_area_mergeddata_hist$rp_2018)] <- 100000
p_hist <- ggplot(shp_growth_area_mergeddata_hist) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 1000),
                    n.breaks = 5 ) +
  theme_classic(base_size = 2) +
  labs(fill='Return period [year]') +
  theme(legend.text = element_text(size = 20, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=20, margin = margin(b = 20, unit = "pt"), hjust = 0.5),
        legend.key.height= unit(1, 'cm'),
        legend.key.width= unit(2, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
  #theme(legend.position = "none") +
  ggtitle("Historical")


p_hist_plot <- p_hist + theme(legend.position = "none")

p_hist

######################################
shp_growth_area_mergeddata_ssp126 <- readRDS("plot_input/map_rp_ssp126.rds")

shp_growth_area_mergeddata_ssp126$rp_2018[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_126 <- ggplot(shp_growth_area_mergeddata_ssp126) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 1000),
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
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
  theme(legend.position = "none") +
  ggtitle("SSP126")

p_126

######################################
shp_growth_area_mergeddata_ssp245 <- readRDS("plot_input/map_rp_ssp245.rds")

shp_growth_area_mergeddata_ssp245$rp_2018[is.infinite(shp_growth_area_mergeddata_ssp245$rp_2018)] <- 100000
shp_growth_area_mergeddata_ssp245$rp_2018[is.na(shp_growth_area_mergeddata_ssp245$rp_2018)] <- 100000
p_245 <- ggplot(shp_growth_area_mergeddata_ssp245) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 1000),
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
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
  theme(legend.position = "none") +
  ggtitle("SSP245")

p_245

######################################
shp_growth_area_mergeddata_ssp370 <- readRDS("plot_input/map_rp_ssp370.rds")

shp_growth_area_mergeddata_ssp370$rp_2018[is.infinite(shp_growth_area_mergeddata_ssp370$rp_2018)] <- 100000
p_370 <- ggplot(shp_growth_area_mergeddata_ssp370) +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 1000),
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
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
  theme(legend.position = "none") +
  ggtitle("SSP370")

p_370

######################################
shp_growth_area_mergeddata_ssp585 <- readRDS("plot_input/map_rp_ssp585.rds")

#my_breaks = c(0,100,200,500,1000,100000)
shp_growth_area_mergeddata_ssp585$rp_2018[is.infinite(shp_growth_area_mergeddata_ssp585$rp_2018)] <- 100000
p_585 <- ggplot(shp_growth_area_mergeddata_ssp585) +
  ggtitle("SSP585") +
  geom_sf(aes(fill = rp_2018)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 1000),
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
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
          theme(legend.position = "none")
p_585

#sc <- scale_colour_gradientn(colours = myPalette(100), limits=c(1, 8))

##################################################

legend <- get_legend(p_hist)


final_figure <- plot_grid(p_hist_plot, p_126, p_245, legend, p_370, p_585,
                          labels = c('a', 'b', 'c', '', 'd', 'e'),
                          hjust = 0, vjust = 1)
cowplot::save_plot("_targets/user/figures/figure4.png", final_figure, base_height = 8.5, base_width = 11)


########################################################
# difference in rp because of conversion
colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
########################################################

shp_growth_area_mergeddata <- readRDS("plot_input/map_rp_diff_hist_fastpinespruce.rds")
#shp_growth_area_mergeddata$rp_diff[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_hist_legend <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = rp_diff)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 200),
                    n.breaks = 8 ) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
#theme(legend.position = "none") +
ggtitle("Historical")
#p_hist

p_hist <- p_hist_legend + theme(legend.position = "none")



shp_growth_area_mergeddata <- readRDS("plot_input/map_rp_diff_ssp126_fastpinespruce.rds")
#shp_growth_area_mergeddata$rp_diff[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_126 <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = rp_diff)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 200),
                    n.breaks = 8 ) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
theme(legend.position = "none") +
ggtitle("SSP126") 
#p_126


shp_growth_area_mergeddata <- readRDS("plot_input/map_rp_diff_ssp245_fastpinespruce.rds")
#shp_growth_area_mergeddata$rp_diff[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_245 <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = rp_diff)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 200),
                    n.breaks = 8 ) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
theme(legend.position = "none") +
ggtitle("SSP245")
#p_245


shp_growth_area_mergeddata <- readRDS("plot_input/map_rp_diff_ssp370_fastpinespruce.rds")
#shp_growth_area_mergeddata$rp_diff[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_370 <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = rp_diff)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 200),
                    n.breaks = 8 ) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
theme(legend.position = "none") +
ggtitle("SSP370")
#p_370


shp_growth_area_mergeddata <- readRDS("plot_input/map_rp_diff_ssp585_fastpinespruce.rds")
#shp_growth_area_mergeddata$rp_diff[is.infinite(shp_growth_area_mergeddata_ssp126$rp_2018)] <- 100000
p_585 <- ggplot(shp_growth_area_mergeddata) +
  geom_sf(aes(fill = rp_diff)) +
  scale_fill_stepsn(colours = colours_for_plot,
                    limits = c(0, 200),
                    n.breaks = 8 ) +
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, unit = "pt")),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),axis.ticks=element_blank(),
        plot.title=element_text(size=20, hjust = 0.5)) +
theme(legend.position = "none") +
ggtitle("SSP585")
#p_585


legend <- get_legend(p_hist_legend)
final_figure <- plot_grid(p_hist, p_126, p_245, legend, p_370, p_585,
                          labels = c('a', 'b', 'c', '', 'd', 'e'),
                          hjust = 0, vjust = 1)
cowplot::save_plot("_targets/user/figures/figure4_conversion.png", final_figure, base_height = 8.5, base_width = 11)




