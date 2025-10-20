#!/bin/bash

Rscript run_all_pipelines.R

Rscript R/Plot_fig1.R
Rscript R/Plot_attributionmaps.R
Rscript R/Plot_driestyear.R
Rscript R/Plot_all_rp.R
Rscript R/Plot_conversion.R
Rscript R/Plot_fig4.R
Rscript R/Plot_soilmoisture.R
Rscript R/timeseries_pet.R
