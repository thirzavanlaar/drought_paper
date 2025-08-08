library("gridExtra")


############
### ggplot objects from tar pipeline 
pa <- tar_read(return_periods_plot_all_sims)
pb <- tar_read(scenario_return_periods)
pc <- tar_read(scenario_return_periods_conversion)


# png("_targets/user/figures/all_rp.png",width=40,height=12,units="cm",res=300)
# plot_grid(pa, pb, pc,
#           labels = 'auto', hjust = -1, vjust = 1,
#           align = "hv", axis="l",rel_widths = c(1,1,1), ncol = 3)
# dev.off()


png("_targets/user/figures/all_rp.png",width=40,height=12,units="cm",res=300)
grid.arrange(pa, pb, pc, nrow=1) 
dev.off()