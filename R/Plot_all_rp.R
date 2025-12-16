library("gridExtra")
library(targets)
library(ggplot2)
library(cowplot)
library(ggbreak) 


col2alpha <- function(col, alpha) {
  col_rgb <- col2rgb(col)/255
  rgb(col_rgb[1], col_rgb[2], col_rgb[3], alpha = alpha)
}
mycols <- c(lightblue = "#64B5F6", blue = '#2196F3', darkblue='#1976D2', orange = "#ff7f0e", green = "#57C254")
blues_plot <- c("#eff3ff", "#c6dbef", "#9ecae1", "#6baed6", "#4292c6", "#2171b5", "#084594")
greens_plot <- c("#D5F5D0", "#97DB95", "#57C254", "#51A845", "#3E802C", "#2B661A", "#0B3304")
oranges_plot <- c('#feedde','#fdd0a2','#fdae6b','#fd8d3c','#f16913','#d94801','#8c2d04')
other_cols <- c("#fb607f","#f2c649","#ff7f0e","#ff3300")

############
### ggplot objects from tar pipeline 
pa <- tar_read(return_periods_plot_all_sims)
pb <- tar_read(scenario_return_periods)
pc <- tar_read(scenario_return_periods_conversion)

png("_targets/user/figures/all_rp.png",width=40,height=12,units="cm",res=300)
grid.arrange(pa, pb, pc, nrow=1) 
dev.off()


#### try new version with table

df_pa <- data.frame(
  #header = c("return level", "return period"),
  DWD = c(136, 203),
  factual = c(139,168),
  counterfactual = c(121,408)
)




new_df_pa <- as.data.frame(t(df_pa))
names(new_df_pa) <- c("return level [days]", "return period [years]")
table_a <- tableGrob(new_df_pa)

###
df_pb <- data.frame(
  DWD = c(136, 203),
  historical = c(127,316),
  SSP126 = c(127,568),
  SSP245 = c(141,118),
  SSP370 = c(140,124),
  SSP585 = c(156,30)
)

new_df_pb <- as.data.frame(t(df_pb))
names(new_df_pb) <- c("return leveln [days]", "return period [years]")
table_b <- tableGrob(new_df_pb)

###
df_pc <- data.frame(
  DWD = c(136, 203),
  SSP126 = c(111,10386),
  SSP245 = c(125,571),
  SSP370 = c(123,1004),
  SSP585 = c(144,86)
)

new_df_pc <- as.data.frame(t(df_pc))
names(new_df_pc) <- c("return level [days]", "return period [years]")
table_c <- tableGrob(new_df_pc)



png("_targets/user/figures/all_rp_tables.png",width=30,height=36,units="cm",res=300)
grid.arrange(pa, table_a, pb, table_b, pc, table_c, nrow=3) #do these ratios for the horizontal
dev.off()

#########################
# Try something else:

df_pab <- data.frame(
  scenario = c("Factual", "Counterfactual"),
  return_period = c(143,384),
  return_level = c(143,122)
)

df_future <- data.frame(
  scenario = c("Historical", "SSP126", "SSP245", "SSP370", "SSP585"),
  return_period = c(316, 568, 118, 124, 30),
  return_level = c(127, 127, 141, 140, 156),
  management = c( "No conversion", "No conversion", "No conversion", "No conversion", "No conversion")
)

df_conversion <- data.frame(
  scenario = c("Historical", "SSP126", "SSP245", "SSP370", "SSP585"),
  return_period = c(1000, 1000, 571, 1000, 86),
  return_level = c(104, 111, 125, 123, 144),
  management = c("Conversion", "Conversion", "Conversion", "Conversion", "Conversion")
)

df_total <- rbind(df_future, df_conversion)

###
# All panels

pa <- ggplot(df_pab) + 
  geom_col(aes(x = scenario, y = return_level, fill=col2alpha(greens_plot[3], 0.5)),width = 0.5) +
  scale_x_discrete(limits = c("Factual", "Counterfactual")) +
  geom_hline(yintercept = 136, linetype="dashed", color = "grey50", linewidth=0.2) +
  scale_fill_manual(values = oranges_plot[3]) +
  labs(x = "", y= "Return level [days]") +
  labs(title="Climate change attribution") +
  ylim(c(0, 160)) +
  theme_classic() +
  theme(legend.position="none",
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        #axis.line.x=element_blank(),axis.text.x = element_blank(),axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),axis.ticks.x = element_blank(),
        plot.title = element_text(size=16, hjust=0.5),
        plot.margin=unit(c(0,0.9,0,0), 'cm'))
pa


pb <- ggplot(df_total) + 
  geom_col(aes(x = scenario, y = return_level, fill=management),position = position_dodge2(reverse=TRUE))+
  geom_hline(yintercept = 136, linetype="dashed", color = "grey50", linewidth=0.2) +
  scale_fill_manual(values = c(greens_plot[4],blues_plot[4]),
                    breaks = c("No conversion", "Conversion"), 
                    labels = c("No conversion", "Conversion")) +
  #labels = c("Conversion", "No Conversion")) +
  labs(x = "", y= "") +
  labs(title="Future scenarios - conversion attribution") +
  annotate("text", x = I(1.11), y = I(0.82), label="DWD reference level") +
  ylim(c(0, 160)) +
  coord_cartesian(clip = 'off') +
  theme_classic() +
  theme(legend.title=element_blank(),
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        legend.text = element_text(size = 12, colour = "black"),
        #axis.line.x=element_blank(),axis.text.x = element_blank(),axis.ticks.x = element_blank(),
        axis.text.x = element_blank(),axis.ticks.x = element_blank(),
        plot.title = element_text(size=16, hjust=0.5),
        plot.margin=unit(c(0,0,0,0), 'cm'))
pb


pc <- ggplot(df_pab) + 
  geom_col(aes(x = scenario, y = return_period, fill=col2alpha(blues_plot[3], 0.5)),width = 0.5) +
  scale_x_discrete(limits = c("Factual", "Counterfactual")) +
  geom_hline(yintercept = 200, linetype="dashed", color = "grey50", linewidth=0.2) +
  scale_fill_manual(values = oranges_plot[3]) +
  labs(x = "", y= "Return period [years]") +
  ylim(c(0, 1000)) +
  theme_classic() +
  theme(legend.position="none",
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        #axis.line.x=element_blank(),axis.ticks.x = element_blank(),
        plot.margin=unit(c(0,0.9,0,0), 'cm'))
pc





pd <- ggplot(df_total) + 
  geom_col(aes(x = scenario, y = return_period, fill=management),position = position_dodge2(reverse=TRUE))+
  geom_hline(yintercept = 200, linetype="dashed", color = "grey50", linewidth=0.2) +
  scale_fill_manual(values = c(greens_plot[4],blues_plot[4]),
                    breaks = c("No conversion", "Conversion"), 
                    labels = c("No conversion", "Conversion")) +
  labs(x = "", y= "") +
  annotate("text", x = I(1.12), y = I(0.225), label="DWD reference period") +
  annotate("text", x = I(0.155), y = I(0.99), label="19,029") +
  annotate("text", x = I(0.345), y = I(0.99), label="10,386") +
  annotate("text", x = I(0.73), y = I(0.99), label="1,004") +
  #scale_y_break(c(1005, 10250), ticklabels=c(10250, 10500)) +
  #scale_y_break(c(10550, 19000), scales = 0.1, ticklabels=c(19000,19030)) +
  #scale_y_break(c(10550, 19000, ticklabels=c(19250))) +
  ylim(c(0, 1060)) +
  coord_cartesian(clip = 'off') +
  theme_classic() +
  geom_segment(aes(x=I(0.16), y=I(0.87), xend=I(0.16), yend=I(0.95)), arrow = arrow(length = unit(0.2, "cm"), type = "closed")) +
  geom_segment(aes(x=I(0.35), y=I(0.87), xend=I(0.35), yend=I(0.95)), arrow = arrow(length = unit(0.2, "cm"), type = "closed")) +
  geom_segment(aes(x=I(0.735), y=I(0.87), xend=I(0.735), yend=I(0.95)), arrow = arrow(length = unit(0.2, "cm"), type = "closed")) +
  theme(legend.title=element_blank(),
        legend.text = element_text(size = 12, colour = "black"),
        axis.text=element_text(size=12),
        axis.title=element_text(size=12),
        #axis.line.x=element_blank(),axis.ticks.x = element_blank(),
        plot.margin=unit(c(0,0,0,0), 'cm'))
pd


png("_targets/user/figures/return_level_period_bar.png",width=30,height=16,units="cm",res=300)
plot_grid(pa, pb, pc, pd,
          labels = 'auto', hjust = 0, vjust = 3,
          align = "hv", axis="l",rel_widths = c(0.5,1.5,0.5,1.5))
dev.off()
