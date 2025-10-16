# Run all pipelines

library(targets)
library(tarchetypes)

print('main pipeline:')
Sys.setenv(TAR_PROJECT = "main")
tar_make()
print('maps_rp pipeline:')
Sys.setenv(TAR_PROJECT = "maps_rp")
tar_make()
print('conversion pipeline:')
Sys.setenv(TAR_PROJECT = "conversion")
tar_make()
print('soil moisture validation pipeline:')
Sys.setenv(TAR_PROJECT = "soilvalidation")
tar_make()

