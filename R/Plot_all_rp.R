library("gridExtra")
library(targets)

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


