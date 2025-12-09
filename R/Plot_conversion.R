library(ggplot2)
library(cowplot)
library(reshape2)
library(targets)
library(ggpattern)

col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}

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



####
# read data
timeseries_combination_fast <- tar_read(timeseries_combination_fast, store = "conversion")
timeseries_combination_slow <- tar_read(timeseries_combination_slow, store = "conversion")
timeseries_pine_fast <- tar_read(timeseries_pine_fast, store = "conversion")
timeseries_pine_slow <- tar_read(timeseries_pine_slow, store = "conversion")
timeseries_spruce_fast <- tar_read(timeseries_spruce_fast, store = "conversion")
timeseries_spruce_slow <- tar_read(timeseries_spruce_slow, store = "conversion")

dwd_original <- tar_read(threshold_2018, store="main")
#dwd_original <- results_conversion$avg_dpaw40[results_conversion$scenario=="dwd_23_corrected"]
fast_pinespruce <- c(dwd_original, timeseries_combination_fast)
slow_pinespruce <- c(dwd_original, timeseries_combination_slow)
fast_pine <- c(dwd_original, timeseries_pine_fast)
slow_pine <- c(dwd_original, timeseries_pine_slow)
fast_spruce <- c(dwd_original, timeseries_spruce_fast)
slow_spruce <- c(dwd_original, timeseries_spruce_slow)

all_results <- data.frame(
  year = c(0, 15, 20, 25, 30),
  slow_spruce = slow_spruce,
  fast_spruce = fast_spruce,
  slow_pine = slow_pine,
  fast_pine = fast_pine,
  slow_combined = slow_pinespruce,
  fast_combined = fast_pinespruce
)
all_results <- melt(all_results, id="year")


#############

# make figure timeseries
blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")
oranges_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
cols_in_plot <- c(oranges_plot[2], oranges_plot[4], blues_plot[2], blues_plot[4], greens_plot[2],greens_plot[4])

p_time <- ggplot(data=all_results, aes(x=year, y=value, color=variable)) +
  geom_line() + geom_point() +
  scale_color_manual(values = cols_in_plot,
                     labels = c("Current rate Norway spruce","Ambitious rate Norway spruce","Current rate Scots pine","Ambitious rate Scots pine","Combination current rate", "Combination ambitious rate")) +
  # labels and legend
  labs(x = "Years after conversion", y= expression(paste(italic(D[paw40])," [days/year]"))) +
  guides(colour = guide_legend(position="inside")) +
  theme_classic() +
  theme(legend.position.inside = c(0.22, 0.25),legend.title=element_blank())
p_time

png("_targets/user/figures/figure5_timeseries.png",width=15,height=10,units="cm",res=300)
plot_grid(p_time, nrow=1)
dev.off()

#################################################
#################################################
# Maps

shp_fast_pinespruce <- readRDS("plot_input/map_fast_pinespruce.rds")
shp_fast_spruce <- readRDS("plot_input/map_fast_spruce.rds")
shp_fast_pine <- readRDS("plot_input/map_fast_pine.rds")

shp_fast_spruce$pattern <- 'A'
shp_fast_spruce$pattern[shp_fast_spruce$contribution==0.00] <- 'B'
shp_fast_pine$pattern <- 'A'
shp_fast_pine$pattern[shp_fast_pine$contribution==0.00] <- 'B'
shp_fast_pinespruce$pattern <- 'A'
shp_fast_pinespruce$pattern[shp_fast_pinespruce$contribution==0.00] <- 'B'


shp_fast_pinespruce$contribution <- shp_fast_pinespruce$contribution*100
shp_fast_spruce$contribution <- shp_fast_spruce$contribution*100.0
shp_fast_pine$contribution <- shp_fast_pine$contribution*100.0

shp_fast_pinespruce$contribution[shp_fast_pinespruce$contribution==0.00] <- 0.001
shp_fast_spruce$contribution[shp_fast_spruce$contribution==0.00] <- 0.001
shp_fast_pine$contribution[shp_fast_pine$contribution==0.00] <- 0.001


colours_for_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
legendtitle <- "Norway spruce [%]"


fs_legend <- ggplot(data = shp_fast_spruce)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = colours_for_plot[2:6],
                    limits = c(0, 100),
                    breaks = c(0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(values = c('none', 'stripe')) +
  labs(fill = legendtitle) +
  guides(pattern = "none")+
  theme_classic(base_size = 2) + 
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title = element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        #legend.box.just = "center",
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fs <- fs_legend + theme(legend.position = "none")
fs_legend







colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- "Scots pine [%]"
fp_legend <- ggplot(data = shp_fast_pine)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = c('grey',colours_for_plot[2:6]),
                    limits = c(-25, 100.0),
                    breaks = c(-25, 0.0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(values = c('none', 'stripe')) +
  labs(fill = legendtitle, title = "Ambitious rate") +
  theme_classic(base_size = 2) + 
  guides(pattern = "none")+
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.title = element_text(size=16, hjust=0.5),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fp <- fp_legend + theme(legend.position = "none")
fp
fp_legend

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
legendtitle <- "Combined [%]"
fc_legend <- ggplot(data = shp_fast_pinespruce)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-25, 100),
                    breaks = c(-25, 0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(name = legendtitle, values = c('none', 'stripe'), labels="no conversion") +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
  guides(pattern = "none")+
  #guides(fill = guide_legend(order=1),
  #       pattern = guide_legend(order=2))+
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
fc <- fc_legend + theme(legend.position = "none")


######################################################################
# map slow
shp_slow_pinespruce <- readRDS("plot_input/map_slow_pinespruce.rds")
shp_slow_spruce <- readRDS("plot_input/map_slow_spruce.rds")
shp_slow_pine <- readRDS("plot_input/map_slow_pine.rds")

shp_slow_spruce$pattern <- 'A'
shp_slow_spruce$pattern[shp_slow_spruce$contribution==0.00] <- 'B'
shp_slow_pine$pattern <- 'A'
shp_slow_pine$pattern[shp_slow_pine$contribution==0.00] <- 'B'
shp_slow_pinespruce$pattern <- 'A'
shp_slow_pinespruce$pattern[shp_slow_pinespruce$contribution==0.00] <- 'B'

shp_slow_pinespruce$contribution <- shp_slow_pinespruce$contribution*100.0
shp_slow_spruce$contribution <- shp_slow_spruce$contribution*100.0
shp_slow_pine$contribution <- shp_slow_pine$contribution*100.0

shp_slow_pinespruce$contribution[shp_slow_pinespruce$contribution==0.00] <- 0.001
shp_slow_spruce$contribution[shp_slow_spruce$contribution==0.00] <- 0.001
shp_slow_pine$contribution[shp_slow_pine$contribution==0.00] <- 0.001

colours_for_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
legendtitle <- "Spruce [%]"


ss_legend <- ggplot(data = shp_slow_spruce)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = colours_for_plot[2:6],
                    limits = c(0, 100),
                    breaks = c(0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(values = c('none', 'stripe')) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
  guides(pattern = "none")+
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        legend.box.just = "center",
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
ss <- ss_legend + theme(legend.position = "none")
ss

colours_for_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
legendtitle <- "Pine [%]"
sp_legend <- ggplot(data = shp_slow_pine)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-25, 100),
                    breaks = c(-25, 0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(values = c('none', 'stripe')) +
  labs(fill = legendtitle, title="Current rate") +
  theme_classic(base_size = 2) + 
  guides(pattern = "none")+
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.title = element_text(size=16, hjust=0.5),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
sp <- sp_legend + theme(legend.position = "none")

colours_for_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
legendtitle <- "Combined [%]"
sc_legend <- ggplot(data = shp_slow_pinespruce)+
  geom_sf_pattern(aes(fill = contribution, pattern = pattern), key_glyph = "polygon3", size=0.2, pattern_fill='black', pattern_density=0.005, pattern_spacing=0.02)+ 
  scale_fill_stepsn(colours = c("grey",colours_for_plot[2:6]),
                    limits = c(-25, 100),
                    breaks = c(-25, 0, 25, 50, 75, 100),
                    na.value = 'grey') +
  scale_pattern_manual(values = c('none', 'crosshatch')) +
  labs(fill = legendtitle) +
  theme_classic(base_size = 2) + 
  guides(pattern = "none")+
  theme(legend.text = element_text(size = 12, colour = "black",margin = margin(l = 10, unit = "pt")), 
        legend.key.size = unit(1.5, "cm"),
        legend.key = element_rect(color = NA, fill = NA),
        legend.title=element_text(size=12, margin = margin(b = 15, r=20, unit = "pt"), hjust=0.5),
        legend.key.height= unit(0.5, 'cm'),
        legend.key.width= unit(1, 'cm'),
        axis.line=element_blank(),
        axis.text.x=element_blank(),
        axis.text.y=element_blank(),
        axis.ticks=element_blank(),
        plot.margin = margin(t = 0,  # Top margin
                             r = 0,  # Right margin
                             b = 0,  # Bottom margin
                             l = 0,  # Left margin
                             unit = "cm"))  
sc <- sc_legend + theme(legend.position = "none")
sc_legend #+ guides(pattern = "none")

##############
# combine maps
legend_spruce <- get_legend(fs_legend)
prow_spruce <- plot_grid(
  ss, fs,
  align = 'vh',
  nrow = 1,
  labels = c('c','d')
)
row_spruce <- plot_grid(prow_spruce, legend_spruce, rel_widths = c(3, 0.7))

legend_pine <- get_legend(fp_legend)
prow_pine <- plot_grid(
  sp, fp,
  align = 'vh',
  nrow = 1,
  labels = c('a','b'),
  vjust = 3.5
)
row_pine <- plot_grid(prow_pine, legend_pine, rel_widths = c(3, 0.7))

legend_combination <- get_legend(fc_legend)
prow_combination <- plot_grid(
  sc, fc,
  align = 'vh',
  nrow = 1,
  labels = c('e','f')
)
row_combination <- plot_grid(prow_combination, legend_combination, rel_widths = c(3,0.7))
allmaps <- plot_grid(row_pine, row_spruce, row_combination, nrow=3, align = 'vh')



png("_targets/user/figures/figure5_maps.png",width=15,height=20,units="cm",res=300)
plot_grid(allmaps, nrow=1)
dev.off()


png("_targets/user/figures/figure5_complete.png",width=30,height=20,units="cm",res=300)
plot_grid(p_time, allmaps, nrow=1)
dev.off()

