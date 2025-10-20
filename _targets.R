# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) # Load other packages as needed.

# Set target options:
tar_option_set(
  # Packages that your targets need for their tasks.
  packages = c("tibble", 
               "fitdistrplus", 
               "tidyverse", 
               "RColorBrewer", 
               "caTools",
               "terra",
               "dplyr",
               "plyr",
               "sf",
               "ncdf4",
               "raster",
               "fields",
               "sp",
               "reshape2")
  # format = "qs", # Optionally set the default storage format. qs is fast.
  #
  # Pipelines that take a long time to run may benefit from
  # optional distributed computing. To use this capability
  # in tar_make(), supply a {crew} controller
  # as discussed at https://books.ropensci.org/targets/crew.html.
  # Choose a controller that suits your needs. For example, the following
  # sets a controller that scales up to a maximum of two workers
  # which run as local R processes. Each worker launches when there is work
  # to do and exits if 60 seconds pass with no tasks to run.
  #
  #   controller = crew::crew_controller_local(workers = 2, seconds_idle = 60)
  #
  # Alternatively, if you want workers to run on a high-performance computing
  # cluster, select a controller from the {crew.cluster} package.
  # For the cloud, see plugin packages like {crew.aws.batch}.
  # The following example is a controller for Sun Grid Engine (SGE).
  # 
  #   controller = crew.cluster::crew_controller_sge(
  #     # Number of workers that the pipeline can scale up to:
  #     workers = 10,
  #     # It is recommended to set an idle time so workers can shut themselves
  #     # down if they are not running tasks.
  #     seconds_idle = 120,
  #     # Many clusters install R as an environment module, and you can load it
  #     # with the script_lines argument. To select a specific verison of R,
  #     # you may need to include a version string, e.g. "module load R/4.3.2".
  #     # Check with your system administrator if you are unsure.
  #     script_lines = "module load R"
  #   )
  #
  # Set other options as needed.
)

# R source code.
tar_source("R/data_preprocessing.R")
tar_source("R/distribution_comparison.R")
tar_source("R/historical_return_periods.R")
tar_source("R/preprocessing_maps.R")
tar_source("R/create_map.R")
tar_source("R/create_tables.R")


# Target list.
tar_plan(
  ##################
  ### Figure 2/3 ###
  ##################
  # Calculate daily weighted means of Germany-wide data.
  cf_weighted_mean = calculate_wmean_counterfactuals(),
  obs_weighted_mean = calculate_wmean_observed(),
  dwd_weighted_mean = calculate_wmean_dwd(),
  # Compare fit of different distributions to historical data.
  tar_target(compare_cf,
             plot_comparison(
               dataset=cf_weighted_mean$era5,
               filename='_targets/user/figures/cf_compare_plot.png')),
  tar_target(compare_obs,
             plot_comparison(
               dataset=obs_weighted_mean$era5,
               filename='_targets/user/figures/obs_compare_plot.png')),
  tar_target(compare_dwd,
             plot_comparison(
               dataset=dwd_weighted_mean$value,
               filename='_targets/user/figures/dwd_compare_plot.png')),
  # Calculate return periods for historical data.
  dwd_return_periods = calculate_return_periods(dwd_weighted_mean),
  cf_return_periods = calculate_return_periods(cf_weighted_mean),
  obs_return_periods = calculate_return_periods(obs_weighted_mean),
  max_events = get_extremes(
    dwd=dwd_weighted_mean,
    cf=cf_weighted_mean,
    obs=obs_weighted_mean),
  tar_target(return_periods_plot_all_sims,
             plot_return_periods(
               dwd=dwd_return_periods,
               cf=cf_return_periods,
               obs=obs_return_periods,
               max_events=max_events,
               filename='_targets/user/figures/return_periods.png'
             )),
  # Calculate return periods for historical and future scenarios.
  ssp_data = read_ssp_data(conversion=FALSE),
  ssp_data_conversion = read_ssp_data(conversion=TRUE),
  hist_data = read_hist(),
  hist_data_conversion = read_hist(conversion=TRUE),
  wscenday = make_new_wscenday(hist_data, ssp_data), 
  wscenday_conversion = make_new_wscenday(hist_data_conversion, ssp_data_conversion), 
  #tar_file_read(wscenday, "data/wscenday_fig3_new.rds", readRDS(!!.x)),
  
  Ihist = which(seq(1901, 2022) %in% seq(2014, by = -1, length.out = 114)),
  Issp = which(seq(2015, 2099) %in% seq(2099, by = -1, length.out = 85)),
  sim_names = c('one', 'two', 'three', 'four', 'five'),

  return_periods_hist = calculate_return_periods(
    t(wscenday[1:5, Ihist]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp26 = calculate_return_periods(
    t(wscenday[6:10, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp45 = calculate_return_periods(
    t(wscenday[11:15, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp70 = calculate_return_periods(
    t(wscenday[16:20, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp85 = calculate_return_periods(
    t(wscenday[21:25, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  ### for conversion scenarios
  return_periods_hist_conversion = calculate_return_periods(
    t(wscenday_conversion[1:5, Ihist]) %>% # should be wscenday_conversion
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp26_conversion = calculate_return_periods(
    t(wscenday_conversion[6:10, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp45_conversion = calculate_return_periods(
    t(wscenday_conversion[11:15, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp70_conversion = calculate_return_periods(
    t(wscenday_conversion[16:20, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  return_periods_ssp85_conversion = calculate_return_periods(
    t(wscenday_conversion[21:25, Issp]) %>%
      data.frame() %>%
      setNames(sim_names), distribution='weibull'
  ),
  tar_target(scenario_return_periods,
             plot_scenario_return_periods(
               datasets=list(
                 "obs"=obs_return_periods,
                 "historical"=return_periods_hist,
                 "ssp26"=return_periods_ssp26,
                 "ssp45"=return_periods_ssp45,
                 "ssp70"=return_periods_ssp70,
                 "ssp85"=return_periods_ssp85
               ),
               dwd_return_periods,
               max_events=max_events,
               filename='_targets/user/figures/scenario_return_periods.png')
    ),
  tar_target(scenario_return_periods_conversion,
             plot_scenario_return_periods_conversion(
               datasets=list(
                 "ssp26"=return_periods_ssp26,
                 "ssp45"=return_periods_ssp45,
                 "ssp70"=return_periods_ssp70,
                 "ssp85"=return_periods_ssp85,
                 "ssp26_conversion"=return_periods_ssp26_conversion,
                 "ssp45_conversion"=return_periods_ssp45_conversion,
                 "ssp70_conversion"=return_periods_ssp70_conversion,
                 "ssp85_conversion"=return_periods_ssp85_conversion
               ),
               dwd_return_periods,
               max_events=max_events,
               filename='_targets/user/figures/scenario_return_periods_conversion.png')
    ),
  tar_target(table_individual_models,
             get_values_inidividual_models(
               datasets=list(
                 "obs"=obs_return_periods,
                 "historical"=return_periods_hist,
                 "ssp26"=return_periods_ssp26,
                 "ssp45"=return_periods_ssp45,
                 "ssp70"=return_periods_ssp70,
                 "ssp85"=return_periods_ssp85
               ),
               dwd_return_periods,
               max_events=max_events
             )),


  # Generate input for table 1
  ssp_data_short = make_ssp_short(ssp_data),
  hist_short = make_hist_short(hist_data),
  table1_avgs = create_avg_table1(hist_short, ssp_data_short), #ssp_data_short
  table1_stds = create_std_table1(hist_short, ssp_data_short), #ssp_data_short
  table1_maxs = create_max_table1(hist_short, ssp_data_short), #ssp_data_shortt
  threshold_2018 = get_nr_days(2018, dwd_weighted_mean),
  table1_gt18 = create_gt18_table1(hist_short, ssp_data_short, threshold_2018), #ssp_data_short
  all_dwd_values = create_dwd_values(dwd_weighted_mean, threshold_2018),
  table1_easyreading = print_table1(table1_avgs, table1_stds, table1_maxs, table1_gt18, all_dwd_values),
  # Generate input for table 2
  rp_dwd_max = get_return_period_extreme_dwd(dwd_return_periods, max_events), 
  table2_rp = create_table2_rp(datasets=list(
    "historical"=return_periods_hist,
    "ssp26"=return_periods_ssp26,
    "ssp45"=return_periods_ssp45,
    "ssp70"=return_periods_ssp70,
    "ssp85"=return_periods_ssp85
  ), max_events[['dwd']]),
  table2_rl = create_table2_rl(datasets=list(
    "historical"=return_periods_hist,
    "ssp26"=return_periods_ssp26,
    "ssp45"=return_periods_ssp45,
    "ssp70"=return_periods_ssp70,
    "ssp85"=return_periods_ssp85
  ), rp_dwd_max),
  
  table2_rp_conversion = create_table2_rp(datasets=list(
    "historical"=return_periods_hist_conversion,
    "ssp26"=return_periods_ssp26_conversion,
    "ssp45"=return_periods_ssp45_conversion,
    "ssp70"=return_periods_ssp70_conversion,
    "ssp85"=return_periods_ssp85_conversion
  ), max_events[['dwd']]),
  table2_rl_conversion = create_table2_rl(datasets=list(
    "historical"=return_periods_hist_conversion,
    "ssp26"=return_periods_ssp26_conversion,
    "ssp45"=return_periods_ssp45_conversion,
    "ssp70"=return_periods_ssp70_conversion,
    "ssp85"=return_periods_ssp85_conversion
  ), rp_dwd_max),

  ################
  ### Figure 1 ###
  ################
  # Add min and max to timeseries and compute attribution
  obs_min_max = add_min_max(obs_weighted_mean),
  cf_min_max = add_min_max(cf_weighted_mean),
  attribution_weighted_mean = calculate_wmean_attribution(obs_min_max, cf_min_max),
  save_data_fig1 = write_to_rds(obs_min_max, cf_min_max, dwd_weighted_mean, attribution_weighted_mean),
  # Create dataframes for maps
  input_map_dwd = create_map_dwd(),
  input_map_obsclim = create_map_obsclim("20CRv3-ERA5_2023"),
  input_map_counterclim = create_map_counterclim("20CRv3-ERA5_2023"),
  input_map_attribution = create_map_attribution(input_map_obsclim, input_map_counterclim),
  # Create maps out of dataframes
  b3_ecke_raum = calculate_b3_ecke_raum(),
  shp_growth_area = get_shp_growth_area(),
  tar_target(map_dwd,
             create_map_object(
               input_data=input_map_dwd,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="traeck",
               var_out="mean_Dpaw40",
               store_data=TRUE,
               filename="plot_input/map_dwd.rds")),
  tar_target(map_attribution,
             create_map_object(
               input_data=input_map_attribution,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="names",
               var_out="diff",
               store_data=TRUE,
               filename="plot_input/map_attribution.rds")), 
  # now run Plot_fig1.R separately
  ########
  #### Attribution figures in supporting material ####
  #######
  input_map_obsclim_20CRv3W5E5 = create_map_obsclim("20CRv3-W5E5"),
  input_map_counterclim_20CRv3W5E5 = create_map_counterclim("20CRv3-W5E5"),
  input_map_attribution_20CRv3W5E5 = create_map_attribution(input_map_obsclim_20CRv3W5E5, input_map_counterclim_20CRv3W5E5),
  tar_target(map_attribution_20CRv3W5E5,
             create_map_object(
               input_data=input_map_attribution_20CRv3W5E5,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="names",
               var_out="diff",
               store_data=TRUE,
               filename="plot_input/map_20CRv3-W5E5.rds")), 
  input_map_obsclim_GSWP3W5E5 = create_map_obsclim("GSWP3-W5E5"),
  input_map_counterclim_GSWP3W5E5 = create_map_counterclim("GSWP3-W5E5"),
  input_map_attribution_GSWP3W5E5 = create_map_attribution(input_map_obsclim_GSWP3W5E5, input_map_counterclim_GSWP3W5E5),
  tar_target(map_attribution_GSWP3W5E5,
             create_map_object(
               input_data=input_map_attribution_GSWP3W5E5,
               b3_ecke_raum=b3_ecke_raum,
               shp_growth_area=shp_growth_area,
               var_to_merge="names",
               var_out="diff",
               store_data=TRUE,
               filename="plot_input/map_GSWP3-W5E5.rds")), 
  
  # make map with driest years
  driest_input = get_data("data/dwd6123_bwi3_corrected/", "outlist_day40_", spatial_average=FALSE),
  driest_years = find_driest_years(driest_input),
  map_driest_object = create_map_object_driest(driest_years, b3_ecke_raum, shp_growth_area, "traeck", "max_year_Dpaw40", store_data=TRUE, filename="plot_input/map_driest.rds"), 
  
)

  

  

  












