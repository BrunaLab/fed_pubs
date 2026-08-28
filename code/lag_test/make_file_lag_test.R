library(tidyverse)
library(here)

# library(fs)
# library(data.table)
library(viridis)
library(gghighlight)

# SCRAPE DATA FROM SCOPUS 

# `02_scopus_api_lag_test.R`


###########################################################################
###########################################################################



# chose data download date and max month  ---------------------------------



PM_max<-12 # using december - lag time of 3 moinths = ~3-5% underestimate
PY_max<-2026
PY_min_dataset<-2020
PY_min_analyses<-2020
author_position<-"first"
PM_last_yr<-8
# author_position<-"anywhere"


# within year: bind csvs for the scopus IDs -------------------------------

cat<-"lag_test"
source("./code/lag_test/csv_binder_within_year_lag.R")
csv_binder_within_year_lag(cat)


# across years: bind the annual csvs --------------------------------------

source("./code/lag_test/csv_binder_across_years_lag.R")
csv_binder_across_years_lag(cat)

# clean up the composite files --------------------------------------------

##### Need to update fix_usgs_affils to get most recent usgs



# Uni Files
source("./code/lag_test/clean_lagtest.R")
clean_lagtest(cat)


source("./code/lag_test/lag_test_figs.R")
lag_test_figs(cat)

# 
# # prep datasets for analyses and make overall summaries
# 
# # NOTE THE FOLLOWING ARE EXCLUDING *ONLY* BOOK CHAPTERS 
# # IF YOU WANT BOOK CHAPTERS NEED TO UNCOMMENT
# # AND ALSO
# # NOT EXCLUDING ANY BY FLAG WORDS
# 
# source("./code/lag_test/prep_analysis_datasets_fed.R")
# prep_analysis_datasets_fed(date, PM_max,PY_min_dataset,PY_max)
# 
# source("./code/lag_test/prep_analysis_datasets_uni.R")
# prep_analysis_datasets_uni(date, PM_max, PY_min_dataset, PY_max)
# 

# 
# # figures and summaries of results ----------------------------------------
# 
# source("./code/lag_test/make_figs_fed.R")
# make_figs_fed(date,PM_max,PY_min_analyses,PY_max,author_position,PM_last_yr)
# 
# source("./code/lag_test/make_figs_uni.R")
# make_figs_uni(date,PM_max,PY_min_analyses,PY_max,author_position,PM_last_yr)
# 
# 
# 
# # bootstrapping -----------------------------------------------------------
# 
# source("./code/lag_test/bootstrap_npubs_fed.R")
# bootstrap_npubs_fed(date,PM_max,author_position)
# 
# source("./code/lag_test/bootstrap_npubs_uni.R")
# bootstrap_npubs_uni(date,PM_max,author_position)
# 
# # render MS ^ Supplementary Information File -------------------------------
# 
# 
# # rmarkdown::render('./docs/Bruna_MS.Rmd'),params=list(args = myarg))
# 
# # rmarkdown::render('./docs/Bruna_Supporting_Info.Rmd'),params=list(args = myarg))
# 
# 
# ###########################################################################
# ###########################################################################
# 
# 
# # lag test ----------------------------------------------------------------
# 
# 
# 
# # lag test ----------------------------------------------------------------
# library(here)
# source(here("code","lag_test.R"))
# lag_test_output<-lag_test()
# lag_data<-as.data.frame(lag_test_output[1])
# lag_fig<-lag_test_output[2]
# # lag_fig<-lag_fig[[1]]
# sum(lag_data$n_lag)
# # date1<-"20250901"
# # date2<-"20251010"
# # 
# # 
# # source("./code/lag_test/lag_test_fed.R")
# # lag_test_uni(date1, date2,PM_max)
# # 
# # 
# # source("./code/lag_test/lag_test_uni.R")
# # lag_test_uni(cat, date,PM_max)
# 
