# install.packages("rscopus")
# install.packages("tidyverse")


library(rscopus)
library(tidyverse)
library(data.table)
library(purrr)


library(furrr)
library(future)
# help --------------------------------------------------------------------

# rscopus: https://cran.r-project.org/web/packages/rscopus/vignettes/multi_author.html

# load packages -----------------------------------------------------------

# 
api<-"abc6828fe082f034bb608b168f0340e6"
api_key<-api
set_api_key(api)

# date_folder_for_files<-"fed_20251010"
# date_folder_for_files<-"fed_20251210"
date_folder_for_files<-"lag_test"


# res<-get_api_key()
# print(res, reveal = TRUE)

# token is from Scopus dev
# hdr = inst_token_header(token)
# res = author_df(last_name = "Muschelli", first_name = "John", verbose = FALSE, general = FALSE, headers = hdr)

# source("./code/generate_fed_affils_to_search.R")
# affils_to_search<-generate_fed_affils_to_search()

# affils_to_search<-read_csv("./data_clean/api_fed_affils_searched_2025-09-01.csv")


# lag fed affils ----------------------------------------------------------

# 
# 
# # AFFILS ORIGINALLY SEARCHED
# affils_to_search_original<-read_csv("data_clean/api_fed_affils_searched_2025-11-04.csv") %>% 
#   select(affil_id,agency_primary) %>% 
#   distinct()
# 
# 
# 
# # FINAL LIST OF AFFILIATIONS FOUND IN DEC AFTER ANALYSIS
# 
# affils_to_search_followup <- readRDS("data_clean/affils_df_clean_fed_20251210.rds") %>% 
#   filter(federal==TRUE) %>% 
#   select(affil_id, agency_primary) %>% 
#   distinct() %>% 
#   arrange(agency_primary)
# 
# 
# 
# affils_to_search_all<-full_join(affils_to_search_original,
#                                 affils_to_search_followup) %>% 
#   distinct()
# 
# 
# 
# # SOME NEW ONES AFTER MOST RECENT SEARCH. NEED ALL OF THESE FROM START TO PRESENT
# # May 4, 2026
# affils_to_search_followup_2 <- readRDS("data_clean/affils_df_clean_fed_20260101.rds") %>%
#   filter(federal==TRUE) %>%
#   select(affil_id, agency_primary) %>%
#   distinct() %>%
#   arrange(agency_primary) %>%
#   anti_join(affils_to_search_all)
# # 
# # 
# affils_to_search_all<-bind_rows(affils_to_search_all,affils_to_search_followup_2)
# 
# write_csv(affils_to_search_all,"data_clean/api_fed_affils_searched.csv")
# 
# 
# 
# 
# # VA and HHS
# search_term_over5K <- as_tibble(c(60014232,
#                                   60006577)) %>%  
#   rename(affil_id=value)
# 



# lag uni affils ----------------------------------------------------------


# AFFILS ORIGINALLY SEARCHED
affils_to_search_original<-read_csv("./data_clean/api_uni_affils_searched_2025-10-18.csv") %>% 
  select(affil_id,uni) %>% 
  distinct() %>% 
  mutate(cat="original")

focal_uni<-affils_to_search_original %>% select(uni) %>% distinct() %>% filter(uni!="mass_general")

# FINAL LIST OF AFFILIATIONS FOUND IN DEC AFTER ANALYSIS

affils_to_search_followup <- readRDS("data_clean/affils_df_clean_uni_20251210.rds") %>% 
  select(affil_id, uni) %>% 
  distinct() %>% 
  filter(uni%in%focal_uni$uni) %>% 
  arrange(uni) %>% 
  mutate(cat="followup")


affils_to_search_all<-bind_rows(affils_to_search_original,affils_to_search_followup) %>% 
  distinct() %>%
  arrange(uni)


# SOME NEW ONES AFTER MOST RECENT SEARCH. NEED ALL OF THESE FROM START TO PRESENT
# May 4, 2026
affils_to_search_followup_2 <- readRDS("data_clean/affils_df_clean_uni_20260101.rds") %>% 
  filter(uni%in%focal_uni$uni) %>% 
  select(affil_id, uni) %>%
  distinct() %>%
  arrange(uni) %>%
  mutate(cat="followup") %>% 
  anti_join(affils_to_search_all)
# 
# 
affils_to_search_all<-bind_rows(affils_to_search_all,affils_to_search_followup_2) %>% 
  distinct(affil_id,.keep_all = TRUE) 



# date range --------------------------------------------------------------



pub_year <- 2023
final_study_yr <- 2026
date_range <- seq(pub_year - 5, final_study_yr)

# create the folders for download -----------------------------------------



# setting up the main directory
main_dir <- paste("data_raw/scopus_downloads/",date_folder_for_files,sep="")
sub_dir <- paste(main_dir,"/papers/",date_range[1],sep="")
if (!dir.exists(sub_dir)){
  dir.create(main_dir, recursive = TRUE)
} 



year <- seq_along(date_range)


for (j in year) {
  
  # setting up the sub directories
  
  # papers
  # check if sub directory exists 
  sub_dir <- paste(main_dir,"/papers/",date_range[j],sep="")
  # Check if subdirectory exists
  if (dir.exists(sub_dir)) {
    print("The folder exists!")
  } else {
    # Create a new subdirectory inside the main path
    dir.create(sub_dir, recursive = TRUE)
    print("Subdirectory created.")
  }
  
  # Authors
  sub_dir <- paste(main_dir,"/authors/",date_range[j],sep="")
  # Check if subdirectory exists
  if (dir.exists(sub_dir)) {
    print("The folder exists!")
  } else {
    # Create a new subdirectory inside the main path
    dir.create(sub_dir, recursive = TRUE)
    print("Subdirectory created.")
  }
  sub_dir <- paste(main_dir,"/affils/",date_range[j],sep="")
  # Check if subdirectory exists
  if (dir.exists(sub_dir)) {
    print("The folder exists!")
  } else {
    # Create a new subdirectory inside the main path
    dir.create(sub_dir, recursive = TRUE)
    print("Subdirectory created.")
  }
  
}




# IF YOU CAN PARALLELIZE, USE THIS ----------------------------------------


library(furrr)
library(future)

# Set up parallel processing
plan(multisession, workers = 2)  # Adjust based on API limits and CPU cores

# "harvard"      
# "mass_general"      "minn"         "ohio_state"   "penn"         "stanford"    
# "ucla"         "ucsd"         "ucsf"         "unc_ch"       "uscd"         "washington" 

# Prepare search grid
search_term_all <- affils_to_search_all %>% 
  filter(uni=="harvard")
  # filter(uni=="minn"|uni=="florida"|uni=="michigan") 

# %>% 
#   slice(3:81)

# %>% 
#   slice_head(n=2)


# Set up parallel processing (adjust workers based on your CPU cores)


# lag test starts here ----------------------------------------------------





# pub_year <- 2024
# date_range <- seq(pub_year - 5, final_study_yr)
unique(search_term_all$uni)

search_term <- search_term_all$affil_id
months <- sprintf("%02d", 1:12)


search_df <- expand_grid(search_term, months, date_range) %>% 
  rename(load_mo = months,
         load_yr = date_range) %>% 
  arrange(search_term, load_yr, load_mo) %>%
  mutate(row_id = row_number())

# search_df<-new_search_df

plan(multisession, workers = 2)  # Use 4 cores, adjust as needed

# Define the processing function
process_search <- function(row_data, pub_year, api, date_folder_for_files) {
  
  j <- row_data$row_id
  
  # Progress reporting (will show in each worker)
  if (j %% 12 == 0) {
    cat("Progress: term / month / year :", 
        paste(row_data$search_term, row_data$load_mo, row_data$load_yr, sep = "-"), "\n")
  }
  
  # Calculate dates
  start_date <- paste0(row_data$load_yr, row_data$load_mo, "01")
  
  if (row_data$load_mo != "12") {
    next_month <- sprintf("%02d", as.numeric(row_data$load_mo) + 1)
    end_date <- paste0(row_data$load_yr, next_month, "02")
  } else {
    end_date <- paste0(row_data$load_yr + 1, "01", "02")
  }
  
  # Build query
  a <- paste0("(AF-ID('", row_data$search_term, "') AND (DOCTYPE(ar) OR DOCTYPE(re) OR DOCTYPE(ch) OR DOCTYPE(ed) OR DOCTYPE(le) OR DOCTYPE(dp) OR DOCTYPE(no))")
  b <- paste0(" AND PUBYEAR IS ", pub_year)
  c <- paste0(" AND ORIG-LOAD-DATE > ", start_date, " AND ORIG-LOAD-DATE < ", end_date, ")")
  query_string <- paste0(a, b, c)
  
  # API call with error handling
  tryCatch({
    scopus_data <- rscopus::scopus_search(
      query_string,
      max_count = 8000,
      verbose = FALSE,
      view = "COMPLETE",
      api_key = api
    )
    
    scopus_data_raw <- gen_entries_to_df(scopus_data$entries)
    
    # Check if valid data
    if (nrow(scopus_data_raw$df) == 1 & ncol(scopus_data_raw$df) == 3) {
      return(NULL)  # Skip empty results
    }
    
    # Extract data
    scopus_papers <- scopus_data_raw$df
    scopus_affiliations <- scopus_data_raw$affiliation
    scopus_authors <- scopus_data_raw$author
    
    # Create file paths
    term_for_file <- paste0("scopus_affil_", row_data$search_term, "_", 
                            row_data$load_yr, "_", row_data$load_mo)
    
    papers_path <- paste0("data_raw/scopus_downloads/", date_folder_for_files, 
                          "/papers/", pub_year, "/", term_for_file, "_papers.csv")
    affils_path <- paste0("data_raw/scopus_downloads/", date_folder_for_files, 
                          "/affils/", pub_year, "/", term_for_file, "_affils.csv")
    authors_path <- paste0("data_raw/scopus_downloads/", date_folder_for_files, 
                           "/authors/", pub_year, "/", term_for_file, "_author.csv")
    
    # Write files
    write_csv(scopus_papers, papers_path)
    write_csv(scopus_affiliations, affils_path)
    write_csv(scopus_authors, authors_path)
    
    return(list(success = TRUE, term = row_data$search_term, 
                month = row_data$load_mo, year = row_data$load_yr))
    
  }, error = function(e) {
    return(list(success = FALSE, term = row_data$search_term, 
                month = row_data$load_mo, year = row_data$load_yr, 
                error = e$message))
  })
}

# Run in parallel
results <- future_map(
  split(search_df, 1:nrow(search_df)),
  ~ process_search(.x, pub_year, api, date_folder_for_files),
  .options = furrr_options(seed = TRUE),
  .progress = TRUE
)

# Summarize results
successful <- sum(sapply(results, function(x) !is.null(x) && x$success))
failed <- sum(sapply(results, function(x) !is.null(x) && !x$success))

cat("\nCompleted:", successful, "successful,", failed, "failed\n")

# Clean up
plan(sequential)


failed<-tibble(row_id=which(sapply(results, function(x) !is.null(x) && !x$success)))


if (nrow(failed) > 0) {
  
  
  new_search_df<-search_df %>% 
    filter(row_id%in%failed$row_id) %>% 
    mutate(row_id = row_number())
  
  cat("\nFailed items:\n")
  print(failed)
  
}else{
  print("Done! No terms failed in the API call.")
}




