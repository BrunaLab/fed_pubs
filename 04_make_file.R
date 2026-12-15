library(janitor)
library(tidyverse)
library(progress)
library(fs)
library(data.table)
library(here)


library(gghighlight)
library(kableExtra)
library(ggrepel)
library(forcats)
library(cowplot)

# SCRAPE DATA FROM SCOPUS 
# 
# `01a_scopus_API_fed.R`
# `01b_scopus_API_uni.R`

# DOWNLOAD DATA FROM USGS PUBLICATIONS WAREHOUSE
# https://pubs.usgs.gov/
# save as usgs_YYYYMMDD.csv in './data_raw/usgs_warehouse_downloads'

# process the usgs publication file downloaded from their website ---------

# api_code<-"abc6828fe082f034bb608b168f0340e6"
# usgs_mostrecent<-"usgs_20260812.csv"
# # Process with `process_usgs.R`
# source("./code/process_usgs.R")
# process_usgs(usgs_mostrecent,api_code)

 
###########################################################################
###########################################################################

# to fix: 60002746_2017_04-1

# chose data download date and max month  ---------------------------------


PM_max<-12 # using december - lag time of 3 moinths = ~3-5% underestimate
PY_max<-2026
PY_min_dataset<-2020
PY_min_analyses<-2020
author_position<-"first"
cutoff<-84
affils_searched_fed<-"./data_clean/affils/feds_all_clean_2026-12-10.csv"
affils_searched_uni<-"./data_clean/affils/api_uni_affils_searched_2026-11-25.csv"
PM_last_yr<-12
# this is the month_id 
# 84 = 12 2026
# 83 = 11 2026
# 82 = 10 2026
# 81 = 9 2026
# 80 = 8 2026
# 79 = 7 2026
# 78 = 6 2026
# 77 = 5 2026

# author_position<-"anywhere"

# process federal records -------------------------------------------------

# within year: bind csvs for the scopus IDs -------------------------------




source("./code/csv_binder_within_year.R")
cat<-"fed"
csv_binder_within_year(cat)

cat<-"uni"
csv_binder_within_year(cat)
# across years: bind the annual csvs --------------------------------------


source("./code/csv_binder_across_years.R")
cat<-"uni"
csv_binder_across_years(cat)

cat<-"fed"
csv_binder_across_years(cat)



# clean up the composite files --------------------------------------------

##### Need to update fix_usgs_affils to get most recent usgs


# Fed Files
source("./code/clean_fed.R")
clean_fed(affils_searched_fed,PY_min_dataset)

source("./code/clean_uni.R")
clean_uni(affils_searched_uni,PY_min_dataset)
# 
# #######--------------------------------------------------------##########
# # Uni Files
# 
# main_search <- tibble(affil_id=c(
#   60013959,
#   60009982,
#   60025778,
#   60029445,
#   60003500,
#   60006297,
#   60012708,
#   60027550,
#   60030612,
#   60023691,
#   60025111,
#   60156837
# )
# )
# pattern <- paste0("(?<![0-9])(", paste(main_search$affil_id, collapse = "|"), ")(?![0-9])")
# 
# primary_papers<-read_csv(here("data_raw","uni_main_20261201","all_papers_df_uni_main.csv"))
# secondary_papers<-read_csv(here("data_raw","uni_secondary_20261201","all_papers_df_uni_secondary.csv")) 
# all_papers_df_uni<-bind_rows(primary_papers,secondary_papers) 
# # |> distinct(scopus_article_id,.keep_all = TRUE) 
#   
# # all_papers_df_uni <- bind_rows(primary_papers, secondary_papers) |>
# #   distinct(scopus_article_id, .keep_all = TRUE) |>
# #   mutate(cat = if_else(str_detect(refID, pattern), "main", "secondary",
# #                        missing = "secondary"),.before=1)
# 
# # summary(as.factor(all_papers_df_uni$cat))
# 
# 
# write_csv(all_papers_df_uni,here("data_raw","uni_20261201","all_papers_df_uni.csv"))
# rm(secondary_papers,primary_papers,all_papers_df_uni)
# 
# primary_affils<-read_csv(here("data_raw","archive (Selective Sync Conflict)","uni_main_20261201","all_affils_df_uni_main.csv")) 
# # |> 
# #   mutate(cat="main")
# secondary_affils<-read_csv(here("data_raw","archive (Selective Sync Conflict)","uni_secondary_20261201","all_affils_df_uni_secondary.csv")) 
# # |> 
# #   mutate(cat="secondary")
# all_affils_df_uni<-bind_rows(primary_affils,secondary_affils) 
# # |> distinct(c(affil_id, affiliation),.keep_all = TRUE)
# write_csv(all_affils_df_uni,here("data_raw","uni_20261201","all_affils_df_uni.csv"))
# 
# 
# rm(secondary_affils,primary_affils,all_affils_df_uni)
# 
# primary_authors<-read_csv(here("data_raw","archive (Selective Sync Conflict)","uni_main_20261201","all_authors_df_uni_main.csv")) |> 
#   mutate(cat="main")
# secondary_authors<-read_csv(here("data_raw","archive (Selective Sync Conflict)","uni_secondary_20261201","all_authors_df_uni_secondary.csv")) |> 
#   mutate(cat="secondary")
# all_authors_df_uni<-bind_rows(primary_authors,secondary_authors) 
# # |> distinct(c(author_order,SID,AF),.keep_all = TRUE)
# write_csv(all_authors_df_uni,here("data_raw","uni_20261201","all_authors_df_uni.csv"))
# rm(secondary_authors,primary_authors,all_authors_df_uni)
# 
# 
# date<-"20261201"
# 
# 
# 
# 
# #######--------------------------------------------------------##########

# prep datasets for analyses and make overall summaries

# NOTE THE FOLLOWING ARE EXCLUDING *ONLY* BOOK CHAPTERS 
# IF YOU WANT BOOK CHAPTERS NEED TO UNCOMMENT
# AND ALSO
# NOT EXCLUDING ANY BY FLAG WORDS

source("./code/prep_analysis_datasets_fed.R")
prep_analysis_datasets_fed(PM_max,PY_min_dataset,PY_max,affils_searched_fed)
source("./code/prep_analysis_datasets_uni.R")
prep_analysis_datasets_uni(PM_max, PY_min_dataset, PY_max,affils_searched_uni)


# figures and summaries of results ----------------------------------------

source("./code/make_figs_fed.R")
make_figs_fed(PM_max,PY_min_analyses,PY_max,author_position,cutoff)

source("./code/make_figs_uni.R")
make_figs_uni(PM_max,PY_min_analyses,PY_max,author_position,cutoff,affils_searched_uni)


# bootstrapping -----------------------------------------------------------

source("./code/bootstrap_npubs_fed.R")
bootstrap_npubs_fed(PY_max,PM_last_yr,author_position)

source("./code/bootstrap_npubs_uni.R")
bootstrap_npubs_uni(PY_max,PM_last_yr,author_position)

# render MS ^ Supplementary Information File -------------------------------


# rmarkdown::render('./docs/Bruna_MS.Rmd'),params=list(args = myarg))
# rmarkdown::render('./docs/Bruna_Supporting_Info.Rmd'),params=list(args = myarg))


###########################################################################
###########################################################################


# lag test ----------------------------------------------------------------



# # lag test ----------------------------------------------------------------

# go to lag test folder, now a make_file

# library(here)
# source(here("code","lag_test","lag_test.R"))
# lag_test_output<-lag_test()
# lag_data<-as.data.frame(lag_test_output[1])
# lag_fig<-lag_test_output[2]
# # lag_fig<-lag_fig[[1]]
# sum(lag_data$n_lag)
# date1<-"20250901"
# date2<-"20251010"
# 
# 
# source("./code/lag_test_fed.R")
# lag_test_uni(date1, date2,PM_max)
# 
# 
# source("./code/lag_test_uni.R")
# lag_test_uni(cat, date,PM_max)

