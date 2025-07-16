# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) 

# target objects computed by the main pipeline that are needed here
b3_ecke_raum <- tar_read(b3_ecke_raum, store = "main")
shp_growth_area <- tar_read(shp_growth_area, store = "main")
input_map_attribution <- tar_read(input_map_attribution, store = "main")
input_map_dwd <- tar_read(input_map_dwd, store = "main")

tar_option_set(
  # Packages that your targets need for their tasks.
  packages = c("terra",
               "dplyr")
)

# R source code.
tar_source("R/plot_selection_conversion.R")
tar_source("R/combine_conversion_scenarios.R")
tar_source("R/create_map.R")
tar_source("R/data_preprocessing.R")


# Target list.
tar_plan(
  #################
  ### Figure 5 ####
  #################
  
  simdat = get_simdat(), # or is this double with another targets file?
  wehamdata = get_weham(),
  dwdall = get_dwdall_2023(),
  
  df_weham = make_df_weham(wehamdata),
  df_for_selection = complete_df(simdat, dwdall, df_weham),
  df_spruce_ordered = make_df_spruce(df_for_selection),
  df_pine_ordered = make_df_pine(df_for_selection),
  df_pinespruce_ordered = make_df_pinespruce(df_spruce_ordered, df_pine_ordered),
  df_pine_ordered_withoutage = make_df_pine_withoutage(df_for_selection),
  df_needle_random = make_df_random(df_for_selection),
  df_all_pine = make_df_all_pine(df_for_selection),
  
  
  nadel_cutoff = 0.25,
  df_all_laub = get_df_laub(df_for_selection, nadel_cutoff),
  spruce_fast_tobeconverted = plot_selection(df_spruce_ordered, scenario='fast', species='spruce', df_all_pine),
  spruce_slow_tobeconverted = plot_selection(df_spruce_ordered, scenario='slow', species='spruce', df_all_pine),
  pine_fast_tobeconverted = plot_selection(df_pine_ordered, scenario='fast', species='pine', df_all_pine),
  #pine_fast_tobeconverted_withoutage = plot_selection(df_pine_ordered_withoutage, scenario='fast', species='pine'),
  pine_slow_tobeconverted = plot_selection(df_pine_ordered, scenario='slow', species='pine', df_all_pine),
  #pine_slow_tobeconverted_withoutage = plot_selection(df_pine_ordered_withoutage, scenario='slow', species='pine'),
  #random_fast_tobeconverted = plot_selection(df_needle_random, scenario='fast', species='random'),
  pinespruce_fast_tobeconverted = plot_selection(df_pinespruce_ordered, scenario='fast', species='both', df_all_pine),
  pinespruce_slow_tobeconverted = plot_selection(df_pinespruce_ordered, scenario='slow', species='both', df_all_pine),
  
  
  #fastspruce1_ranked = make_df_conversion1_ranked(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_ranked_1.csv"),
  #fastspruce2_ranked = make_df_conversion2_ranked(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_ranked_2.csv"),
  #fastspruce3_ranked = make_df_conversion3_ranked(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_ranked_3.csv"),
  #fastspruce4_ranked = make_df_conversion4_ranked(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_ranked_4.csv"),
  
  # fastspruce1 = make_df_conversion1(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_1.csv"),
  # fastspruce2 = make_df_conversion2(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_2.csv"),
  # fastspruce3 = make_df_conversion3(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_3.csv"),
  # fastspruce4 = make_df_conversion4(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_4.csv"),
  # fastspruce4_dpaw0 = make_df_conversion4_dpaw0(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_sprucedpaw0_4.csv"),
  # 
  # slowspruce1 = make_df_conversion1(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_1.csv"),
  # slowspruce2 = make_df_conversion2(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_2.csv"),
  # slowspruce3 = make_df_conversion3(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_3.csv"),
  # slowspruce4 = make_df_conversion4(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_4.csv"),
  # slowspruce4_dpaw0 = make_df_conversion4_dpaw0(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_sprucedpaw0_4.csv"),
  # 
  # fastpine1 = make_df_conversion1(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_1.csv"),
  # fastpine2 = make_df_conversion2(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_2.csv"),
  # fastpine3 = make_df_conversion3(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_3.csv"),
  # fastpine4 = make_df_conversion4(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_4.csv"),
  # fastpine4_dpaw0 = make_df_conversion4_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinedpaw0_4.csv"),
  # 
  # slowpine1 = make_df_conversion1(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_1.csv"),
  # slowpine2 = make_df_conversion2(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_2.csv"),
  # slowpine3 = make_df_conversion3(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_3.csv"),
  # slowpine4 = make_df_conversion4(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_4.csv"),
  # slowpine4_dpaw0 = make_df_conversion4_dpaw0(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinedpaw0_4.csv"),
  # 
  #fastrandom4 = make_df_conversion4(random_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_random_4.csv"),
  #fastrandom4_withoutnfk = make_df_conversion4_withoutnfk(random_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_random_withoutnfk_4.csv"),
  #fastpinewithoutage4 = make_df_conversion4(pine_fast_tobeconverted_withoutage, df_for_selection, nadel_cutoff, "df_fast_pine_withoutage_4.csv"),
  #slowpinewithoutage4 = make_df_conversion4(pine_slow_tobeconverted_withoutage, df_for_selection, nadel_cutoff, "df_slow_pine_withoutage_4.csv"),
  #fastpinedpaw04 = make_df_conversion4_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_dpaw0_4.csv"),
  
  # dpaw scenarios
  fastspruce1 = make_df_conversion1_dpaw0(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_1.csv"),
  fastspruce2 = make_df_conversion2_dpaw0(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_2.csv"),
  fastspruce3 = make_df_conversion3_dpaw0(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_3.csv"),
  fastspruce4 = make_df_conversion4_dpaw0(spruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_spruce_4.csv"),

  slowspruce1 = make_df_conversion1_dpaw0(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_1.csv"),
  slowspruce2 = make_df_conversion2_dpaw0(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_2.csv"),
  slowspruce3 = make_df_conversion3_dpaw0(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_3.csv"),
  slowspruce4 = make_df_conversion4_dpaw0(spruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_spruce_4.csv"),
  
  fastpine1 = make_df_conversion1_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_1.csv"),
  fastpine2 = make_df_conversion2_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_2.csv"),
  fastpine3 = make_df_conversion3_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_3.csv"),
  fastpine4 = make_df_conversion4_dpaw0(pine_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pine_4.csv"),

  slowpine1 = make_df_conversion1_dpaw0(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_1.csv"),
  slowpine2 = make_df_conversion2_dpaw0(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_2.csv"),
  slowpine3 = make_df_conversion3_dpaw0(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_3.csv"),
  slowpine4 = make_df_conversion4_dpaw0(pine_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pine_4.csv"),
  
  #fastpinespruce4 = make_df_conversion4(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinespruce_4.csv"),
  #slowpinespruce4 = make_df_conversion4(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinespruce_4.csv"),
  fastpinespruce1 = make_df_conversion1_dpaw0(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinespruce_1.csv"),
  fastpinespruce2 = make_df_conversion2_dpaw0(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinespruce_3.csv"),
  fastpinespruce3 = make_df_conversion3_dpaw0(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinespruce_3.csv"),
  fastpinespruce4 = make_df_conversion4_dpaw0(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinespruce_4.csv"),
  
  slowpinespruce1 = make_df_conversion1_dpaw0(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinespruce_1.csv"),
  slowpinespruce2 = make_df_conversion2_dpaw0(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinespruce_2.csv"),
  slowpinespruce3 = make_df_conversion3_dpaw0(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinespruce_3.csv"),
  slowpinespruce4 = make_df_conversion4_dpaw0(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinespruce_4.csv"),
  
  
  #fastpinespruce4_dpaw0 = make_df_conversion4_dpaw0(pinespruce_fast_tobeconverted, df_for_selection, nadel_cutoff, "df_fast_pinesprucedpaw0_4.csv"),
  #slowpinespruce4_dpaw0 = make_df_conversion4_dpaw0(pinespruce_slow_tobeconverted, df_for_selection, nadel_cutoff, "df_slow_pinesprucedpaw0_4.csv"),
  
  
  
  # results for combined scenarios, old method
  fast_pinespruce_4 = combine_scenarios("fast_pine_4", "fast_spruce_4", fastspruce4, fastpine4, simdat),
  fast_pinespruce_3 = combine_scenarios("fast_pine_3", "fast_spruce_3", fastspruce3, fastpine3, simdat),
  fast_pinespruce_2 = combine_scenarios("fast_pine_2", "fast_spruce_2", fastspruce2, fastpine2, simdat),
  fast_pinespruce_1 = combine_scenarios("fast_pine_1", "fast_spruce_1", fastspruce1, fastpine1, simdat),

  slow_pinespruce_4 = combine_scenarios("slow_pine_4", "slow_spruce_4", slowspruce4, slowpine4, simdat),
  slow_pinespruce_3 = combine_scenarios("slow_pine_3", "slow_spruce_3", slowspruce3, slowpine3, simdat),
  slow_pinespruce_2 = combine_scenarios("slow_pine_2", "slow_spruce_2", slowspruce2, slowpine2, simdat),
  slow_pinespruce_1 = combine_scenarios("slow_pine_1", "slow_spruce_1", slowspruce1, slowpine1, simdat),

  timeseries_combination_fast = make_timeseries_combination(fast_pinespruce_1, fast_pinespruce_2, fast_pinespruce_3, fast_pinespruce_4),
  timeseries_combination_slow = make_timeseries_combination(slow_pinespruce_1, slow_pinespruce_2, slow_pinespruce_3, slow_pinespruce_4),
  #combination_fast = c(fast_pinespruce_1[[1]], fast_pinespruce_2[[1]], fast_pinespruce_3[[1]], fast_pinespruce_4[[1]]),
  #combination_slow = c(slow_pinespruce_1[[1]], slow_pinespruce_2[[1]], slow_pinespruce_3[[1]], slow_pinespruce_4[[1]]),

  #results_combination = make_overview_results(combination_fast, combination_slow),
  
  #values_fast_spruce = get_valuesallplots_scenario("fast_spruce_4"),
  #values_fast_pine = get_valuesallplots_scenario("fast_pine_4"),
  #values_slow_spruce = get_valuesallplots_scenario("slow_spruce_4"),
  #values_slow_pine = get_valuesallplots_scenario("slow_pine_4"),
  
  ###############################
  # Values for maps
  values_fast_spruce = get_data("data/conversion_scenarios/fast_spruce_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),
  values_fast_pine = get_data("data/conversion_scenarios/fast_pine_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),
  values_slow_spruce = get_data("data/conversion_scenarios/slow_spruce_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),
  values_slow_pine = get_data("data/conversion_scenarios/slow_pine_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),
  values_slow_pinespruce = get_data("data/conversion_scenarios/slow_pinespruce_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),
  values_fast_pinespruce = get_data("data/conversion_scenarios/fast_pinespruce_4/", "outlist_day40_", spatial_average=FALSE, only2018=TRUE),

  #contribution_fast_pinespruce = make_map_attribution_offset(values_fast_pinespruce, input_map_attribution, input_map_dwd),
  contribution_fast_pinespruce = make_map_attribution_offset(fast_pinespruce_4$dpaw_new, input_map_attribution, input_map_dwd),
  contribution_fast_spruce = make_map_attribution_offset(values_fast_spruce, input_map_attribution, input_map_dwd),
  contribution_fast_pine = make_map_attribution_offset(values_fast_pine, input_map_attribution, input_map_dwd),

  #contribution_slow_pinespruce = make_map_attribution_offset(values_slow_pinespruce, input_map_attribution, input_map_dwd),
  contribution_slow_pinespruce = make_map_attribution_offset(slow_pinespruce_4$dpaw_new, input_map_attribution, input_map_dwd),
  contribution_slow_spruce = make_map_attribution_offset(values_slow_spruce, input_map_attribution, input_map_dwd),
  contribution_slow_pine = make_map_attribution_offset(values_slow_pine, input_map_attribution, input_map_dwd),

  # Make map objects
  tar_target(map_fast_pinespruce,
             create_map_object(
               input_data=contribution_fast_pinespruce,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_fast_pinespruce.rds")),
  tar_target(map_fast_spruce,
             create_map_object(
               input_data=contribution_fast_spruce,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_fast_spruce.rds")),
  tar_target(map_fast_pine,
             create_map_object(
               input_data=contribution_fast_pine,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_fast_pine.rds")),
  tar_target(map_slow_pinespruce,
             create_map_object(
               input_data=contribution_slow_pinespruce,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_slow_pinespruce.rds")),
  tar_target(map_slow_spruce,
             create_map_object(
               input_data=contribution_slow_spruce,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_slow_spruce.rds")),
  tar_target(map_slow_pine,
             create_map_object(
               input_data=contribution_slow_pine,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="plot",
               var_out="contribution",
               store_data=TRUE,
               filename="plot_input/map_slow_pine.rds")),
  
  )









