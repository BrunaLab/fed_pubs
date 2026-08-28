clean_lagtest <- function(cat) {

library(janitor)
library(tidyverse)
library(progress)
library(fs)

  date<-"20260101"
  cat<-"lag_test"  

  
  # create folders for output -----------------------------------------------
  
  
  # setting up the main directory
  main_dir1 <- "./docs"
  
  # setting up the sub directory
  sub_dir1 <- "summary_info"
  # 
  # # check if sub directory exists 
  # if (file.exists(sub_dir1)){
  #   
  #   # specifying the working directory
  #   setwd(file.path(main_dir1, sub_dir1))
  # } else {
  #   
  #   # create a new sub directory inside
  #   # the main path
  #   dir.create(file.path(main_dir1, sub_dir1))
  #   
  # }
  
  
  
  
  # setting up the main directory
  main_dir2 <- paste(main_dir1,"/",sub_dir1,sep="")
  
  # setting up the sub directory
  sub_dir2 <- paste(cat,date,sep="_")
  
  # check if sub directory exists 
  if (file.exists(sub_dir2)){
    
    # specifying the working directory
    setwd(file.path(main_dir2, sub_dir2))
  } else {
    
    # create a new sub directory inside
    # the main path
    dir.create(file.path(main_dir2, sub_dir2))
    
  }
  
  save_dir<-paste(main_dir2,sub_dir2,sep="/")
  
  
  


# read the files   --------------------------------------

message("STEP 1/6: loading the files of papers, affiliations, and authors...")
  
papers_df<-read_csv("./data_raw/lag_test/all_papers_df_lag_test.csv")

affils_df<-read_csv("./data_raw/lag_test/all_affils_df_lag_test.csv")

authors_df<-read_csv("./data_raw/lag_test/all_authors_df_lag_test.csv")




# add univ affiliations ---------------------------------------------------

message("STEP 2/6: tagging focal university affiliations...")

date<-"20260101"
source("./code/ID_univ_affiliations.R")
affils_df<-ID_univ_affiliations(affils_df, date)




# # search scopus for any remaining -----------------------------------------
# 
#

  
# STANDARDIZE AUTHOR NAMES & ADDRESSES ------------------------------------

  message("STEP 3/6: standardizing author names and addresses...")

  source("./code/author_name_cleaner.R")

  authors_df<-author_name_cleaner(authors_df) 
  
  affils_df<-affils_df %>%  
    mutate(uni=case_when(
      # uni == "unc_ch"~"other",
      # uni == "ohio_state"~"other",
      uni == "mass_general"~"other",
      uni == "uscd"~"ucsd",
      uni == "minnesota"~"minn",
      # uni=="beth israel deaconess medical center"~"harvard",
      # uni=="boston children’s hospital"~"harvard",
      # uni=="brigham and women’s hospital"~"harvard",
      # uni=="cambridge health alliance"~"harvard",
      # uni=="dana-farber cancer institute"~"harvard",
      # uni=="harvard pilgrim health care institute"~"harvard",
      # uni=="hebrew senior life"~"harvard",
      # uni=="joslin diabetes center"~"harvard",
      # uni=="judge baker children’s center"~"harvard",
      # uni=="massachusetts eye and ear | schepens eye research institute"~"harvard",
      # uni=="massachusetts general hospital"~"harvard",
      # uni=="mclean hospital"~"harvard",
      # uni=="mount auburn hospital"~"harvard",
      # uni=="spaulding rehabilitation hospital"~"harvard",
      # uni=="va boston healthcare system"~"harvard",
      is.na(uni) ~ "other",
      .default = as.character(uni)
    )) 
  
  
  

# final clean up ----------------------------------------------------------

  authors_df<-authors_df %>% 
    select(
      # -`@_fa`,
           -`afid.@_fa`) %>% 
    remove_empty(c("rows","cols")) %>% 
    distinct()
    
  
  affils_df<-affils_df %>% 
    # select(
    #   # -`@_fa`,
    #        -document_count) %>% 
    remove_empty(c("rows","cols")) %>% 
    distinct()
  
  
  papers_df<-papers_df %>% 
    remove_empty(c("rows","cols")) %>% 
    distinct()
  
  
  
  

# duplicates --------------------------------------------------------------

  message("STEP 4/6: checking for duplicates...")
  
  papers_df_trim<-
    papers_df %>% 
    filter(PY>2018) %>% 
    # filter(!is.na(DI)) %>% 
    filter(!is.na(DT)) %>% 
    tibble()
  
  papers_df_trim<-papers_df_trim %>% 
    distinct(SO,PY,DI,TI,.keep_all = TRUE) %>% 
    mutate(PM=
             case_when(
               # those without a PM early online. one option is to randomly allocate:
               # is.na(PM) ~ sample(c(1:12), 1, replace = TRUE),
               # the other option is to put all in 12
               is.na(PM) ~ 12,
               .default = as.numeric(PM)
             )
    ) %>% 
    mutate(PT=if_else(PT=="j","journal",PT))
  
  
  dup_titles<-papers_df_trim %>%
    group_by(SO,PY,TI) %>% 
    tally() %>% 
    filter(n>1) %>% 
    arrange(desc(n))
  
  
  unique_refid<-papers_df_trim %>% 
    tibble() %>% 
    select(refID)
  
  # filter the authors and affils to the deduplicated refiD
  
  authors_df_trim<-authors_df %>% 
    filter(refID %in% unique_refid$refID)
  
  affils_df_trim<-affils_df %>% 
    filter(refID %in% unique_refid$refID)
  

  

  
  affil_vector<-authors_df_trim %>% select(affil_id) %>% distinct()
  
  affil_vector<-affils_df_trim %>% 
    filter(affil_id%in%affil_vector$affil_id) %>% 
    select(affil_id,affiliation,uni) %>% 
    distinct()
  
  
  # affil_vector$affil_id<-as.character(affil_vector$affil_id)
  
  authors_df_trim <-authors_df_trim  %>% 
    left_join(affil_vector,by="affil_id") 
  
  authors_df_trim<-authors_df_trim %>% distinct()
  
  
  

# make sure articles have an author from focal uni ------------------------

  
  
  
  message("STEP 5/6: making sure articles have at least 1 author from focal university (this takes a while)...")
  
  
  
  
  # chose publication types or titles to remove -----------------------------
  
  # unique(papers_df$DT)
  # ARTICLE TYPES - KEEP
  # "book chapter"
  # "article"
  # "review"
  # "note"
  # "data paper"
  # ARTICLE TYPES - REMOVE
  # "letter" # excluded below
  # "editorial" # excluded below" 
  
  # papers_df %>% filter(DT=="editorial") %>% select(TI)
  # authors_df %>% filter(is.na(agency)) %>% group_by(federal) %>% tally()
  
  papers_cat<-c("article","book chapter","data paper","note","review")
  
  papers_df_trim <- papers_df_trim %>% 
    filter(DT%in%papers_cat) 
  
  authors_df<-authors_df_trim %>% 
    filter(refID%in%papers_df_trim$refID)
  
  rm(papers_cat)
  
  # this calclulates how many papers have authors from each institution
  papers_by_uni<-authors_df_trim %>% 
    select(refID,uni,author_order) %>% 
    group_by(refID) %>% 
    count(uni) %>% 
    pivot_wider(names_from = uni, values_from = n) %>% 
    replace(is.na(.), 0)
  
  # But wait! SCOPUS returned articles that included focal agency 
  # as any affiliation (2nd, 3rd, etc). for instance for refID = 60000650_2021-13,
  # the primary affiliation of all authors is 'Brigham and Women's Hospital' but 
  # harvard medical school or harvard college are secondary affiliations.
  # Need to 2x these to make sure should keep (i.e.) do we treat BW, Mass General
  # etc as harvard or not. 
  # Decision: NO primary affil only.
  
  
  NA_only_pubs<-papers_by_uni %>% 
    ungroup() %>% 
    rowwise() %>%
    mutate(flag = `NA` > 0 && all(c_across(-c(refID, `NA`)) == 0)) %>%
    ungroup() %>% 
    filter(flag==TRUE)
  
  
  if(nrow(NA_only_pubs)>0){
    
    # Filter out the ones where fed isn't primary affil
    authors_df_trim<-authors_df_trim %>% filter(!refID%in%NA_only_pubs$refID) 
    
    papers_df_trim<-papers_df_trim %>% filter(!refID%in%NA_only_pubs$refID) 
    
    papers_by_uni<-authors_df_trim %>% 
      select(refID,uni,author_order) %>% 
      group_by(refID) %>% 
      count(uni) %>% 
      pivot_wider(names_from = uni, values_from = n) %>% 
      replace(is.na(.), 0)
    
  }
  
  
  # can now count how many papers by university (note - no fractional authorship)
  counts<-papers_by_uni %>% 
    ungroup() %>% 
    select(-refID) %>% 
    summarise(across(everything(), ~ sum(. > 0))) %>% 
    pivot_longer(everything(),names_to="uni", values_to = "total_papers")
  
  # write_csv(counts,"./docs/summary_info/total_papers_by_uni.csv")
  write_csv(counts,paste(save_dir,"/","total_papers_by_lag_test.csv",sep=""))
  
  
  
  

# end dedupe --------------------------------------------------------------

    
  
  
# SAVE CLEAN FILES --------------------------------------------------------

  message("STEP 6/6: saving cleaned-up files...")
  
  
affils_df_uni<-affils_df_trim %>% 
    select(affil_id,uni,affiliation) %>% 
    distinct(affil_id,.keep_all = TRUE) %>% 
    replace_na(list(uni="other")) %>% 
    arrange(uni)
  

  write_rds(papers_df_trim,paste("./data_clean/lag_test/papers_df_clean","_",cat,"_",date,".rds",sep=""))
  
  write_rds(authors_df_trim,paste("./data_clean/lag_test/authors_df_clean","_",cat,"_",date,".rds",sep=""))
  
  write_rds(affils_df_uni,paste("./data_clean/lag_test/affils_df_clean","_",cat,"_",date,".rds",sep=""))
  

}


