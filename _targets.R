# Created by use_targets().
# Follow the comments below to fill in this target script.
# Then follow the manual to check and run the pipeline:
#   https://books.ropensci.org/targets/walkthrough.html#inspect-the-pipeline

# Load packages required to define the pipeline:
library(targets)
library(tarchetypes) # Load other packages as needed.

# Set target options:
tar_option_set(
  packages = c("tibble", "fitdistrplus") # Packages that your targets need for their tasks.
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

# Target list.
tar_plan(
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
             ))
  
)

