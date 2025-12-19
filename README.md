# Attributing extreme forest drought stress to climate change and effects of converting forests in Germany
<img width="191" height="20" alt="image" src="https://github.com/user-attachments/assets/7a358ffe-790b-42fa-b275-708e686446a8" />

## Getting started

Data can be found here: /p/projects/waldspektrum/thirza/drought_paper/simulations/reruns_thirza/data
To run everything and create all figures download the data folder and place it at the same level as the _targets*.R files.
Then, run all_pipelines_and_figures.sh. This will create all target objects and figures. 

## About the targets package and how to run parts of the code:

To run the main pipeline in _targets.R, first set the environment variable to the correct project name:
Sys.setenv(TAR_PROJECT = "main")

tar_make()

Same for running any other pipeline/targets script, e.g. to run the one that produces maps of the return periods (maps_rp):
Sys.setenv(TAR_PROJECT = "maps_rp")

tar_make()

The names for different projects can be found in _targets.yaml and are set in make_yaml.R

More info here: https://books.ropensci.org/targets/projects.html

