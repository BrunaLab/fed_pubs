bootstrap_npubs_uni <- function(date,PY_max,PM_last_yr,author_position) {
  
  
library(tidyverse)
library(janitor)
library(gghighlight)
library(kableExtra)
library(cowplot)
library(ggrepel)
# library(knitr)
library(progress)
library(fs)
library(data.table)

cat<-"uni"


# create folders for output -----------------------------------------------


# setting up the main directory
main_dir1 <- "./docs"

# setting up the sub directory
sub_dir1 <- "summary_info"

# check if sub directory exists 
if (file.exists(sub_dir1)){
  
  # specifying the working directory
  setwd(file.path(main_dir1, sub_dir1))
} else {
  
  # create a new sub directory inside
  # the main path
  dir.create(file.path(main_dir1, sub_dir1))
  
}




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





# check if sub directory exists 
if (author_position=="anywhere"){
  
  # specifying the working directory
  
  # papers_dataset<-read_csv("./data_clean/for_pub/papers_df_uni_anywhere.csv") 
  papers_dataset<-read_csv("./data_clean/for_pub/papers_df_analysis_uni.csv") 
  papers_dataset<-as.data.frame(papers_dataset)
  # authors_dataset<-read_csv("./data_clean/for_pub/authors_df_uni_anywhere.csv")
  authors_dataset<-read_csv("./data_clean/for_pub/authors_df_analysis_uni.csv")
  authors_dataset<-as.data.frame(authors_dataset)
  
  
}else if(author_position=="first"){ 
  
  # papers_dataset<-read_csv("./data_clean/for_pub/papers_df_uni_first.csv") 
  papers_dataset<-read_rds("./data_clean/for_pub/papers_df_analysis_uni_first.rds") 
  papers_dataset<-as.data.frame(papers_dataset)
  
  # authors_dataset<-read_csv("./data_clean/for_pub/authors_df_uni_first.csv") 
  authors_dataset<-read_rds("./data_clean/for_pub/authors_df_analysis_uni.rds") 
  authors_dataset<-as.data.frame(authors_dataset)
  
}else{
  print("you chose a dataset that doesn't exist")
}



# LOAD THE DATA -----------------------------------------------
# 
# papers_df  <- setDT(read_rds(paste("./data_clean/papers_df_clean_",cat,"_",date,".rds",sep=""))) %>% 
#   filter(PY<2026) %>% 
#   filter(if_else(PY==2025, PM<=PM_last_yr,PM<=12)) 
# # 
# papers_df_analysis  <- setDT(read_rds("./data_clean/papers_df_analysis_uni.rds")) %>% 
#   mutate(PM=
#            case_when(
#              is.na(PM) ~ sample(c(1:12), 1, replace = TRUE),
#              .default = as.numeric(PM)
#            )
#   ) %>% 
#   mutate(PT=if_else(PT=="j","journal",PT))
# 
# 
# papers_df <- papers_df_analysis %>% 
#   filter(DT!="editorial") %>% 
#   filter(DT!="letter") 
# 

# make rds of papers with fed 1st author ----------------------------------

# 
# 
# # papers_df %>% filter(is.na(PM))
# authors_df  <- setDT(read_rds(paste("./data_clean/authors_df_clean_",cat,"_",date,".rds",sep=""))) %>% 
#   mutate(uni=case_when(
#     # uni == "unc_ch"~"other",
#     # uni == "ohio_state"~"other",
#     uni == "mass_general"~"other",
#     uni == "uscd"~"ucsd",
#     uni == "minnesota"~"minn",
#     # uni=="beth israel deaconess medical center"~"harvard",
#     # uni=="boston children’s hospital"~"harvard",
#     # uni=="brigham and women’s hospital"~"harvard",
#     # uni=="cambridge health alliance"~"harvard",
#     # uni=="dana-farber cancer institute"~"harvard",
#     # uni=="harvard pilgrim health care institute"~"harvard",
#     # uni=="hebrew senior life"~"harvard",
#     # uni=="joslin diabetes center"~"harvard",
#     # uni=="judge baker children’s center"~"harvard",
#     # uni=="massachusetts eye and ear | schepens eye research institute"~"harvard",
#     # uni=="massachusetts general hospital"~"harvard",
#     # uni=="mclean hospital"~"harvard",
#     # uni=="mount auburn hospital"~"harvard",
#     # uni=="spaulding rehabilitation hospital"~"harvard",
#     # uni=="va boston healthcare system"~"harvard",
#     is.na(uni) ~ "other",
#     .default = as.character(uni)
#   )) 
# 
# # authors_df<-authors_df_analysis
# unique(authors_df$uni)
# 
# 
# 
# # chose any publication types or titles to remove -------------------------
# # TITLE WORDS
# # editor's
# # preface
# # foreward
# #  - reply
# 
# # ARTICLE TYPE
# # unique(papers_df$DT)
# # "book chapter"
# # "article"
# # "letter"
# # "review"
# # "note"
# # "data paper"
# # "editorial" 
# 
# 

focal_first_authors <- authors_dataset %>%
  remove_empty(c("rows","cols")) %>%
  filter(uni != "other") %>%
  # # filter(uni != "unc_ch") %>%
  # # filter(uni != "ohio_state") %>%
  # filter(uni != "mass_general") %>%
  # filter(!is.na(uni)) %>%
  filter(author_order == 1) 
  
  
# 
# unique(focal_first_authors$uni)
# 
# papers_with_focaluni_first<-papers_df %>% 
#   filter(refID%in%focal_first_authors$refID) %>% 
#   distinct(scopus_article_id,.keep_all=TRUE) 
# 
# 


papers_dataset1<-papers_dataset %>% 
  filter(PY<PY_max)
papers_dataset2<-papers_dataset %>% 
  filter(PY==PY_max) %>% 
  filter(PM<=PM_last_yr)  

papers_dataset<-bind_rows(papers_dataset2,papers_dataset1)
rm(papers_dataset2,papers_dataset1)



PY_for_authors_df<-papers_dataset %>%
  select(refID,PY,PM)

focal_first_authors <- focal_first_authors %>%
  left_join(PY_for_authors_df)
# 
# 
# # 
# # uni_first_authors %>% 
# #   tally()
# 
# papers_with_focaluni_first %>% 
#   group_by(PY) %>% 
#   tally()
# 
# 
# all_authors_df_for_focaluni_1st_papers<-authors_df %>% 
#   filter(refID%in%focal_first_authors$refID) %>% 
#   left_join(PY_for_authors_df)
# 
# rm(PY_for_authors_df)
# 

# set focal datasets ------------------------------------------------------

# 
# papers_dataset<-papers_with_focaluni_first
# 
# authors_dataset<-focal_first_authors


# publications per month --------------------------------------------------

library(forcats)

# month<-data.frame(month_name=month.name,PM=seq(1:12)) %>% 

month<-data.frame(month_name=month.abb,PM=seq(1:12)) %>% 
  mutate(month_name=as.factor(month_name)) 



pubs_mo <-
  papers_dataset %>%
  group_by(PM, PY) %>%
  tally() %>%
  mutate(PM=as.numeric(PM),
         PY=as.numeric(PY)) %>% 
  arrange(PY, PM) %>% 
  ungroup() %>% 
  mutate(month=row_number()) %>% 
  left_join(month) %>% 
  mutate(month_name=reorder(month_name,PM))
# 
# pubs_mo %>% arrange(desc(PY))





first_authors<-focal_first_authors %>% 
  drop_na(PY)


mo_data<-focal_first_authors %>% 
  group_by(PY,PM,uni) %>% 
  # group_by(PY,PM) %>% 
  tally() %>% 
  arrange(PM,uni) %>% 
  filter(PM<=PM_last_yr)

# mo_data %>% arrange(desc(PY),desc(PM))


rm(
  # all_authors_df_for_fed_1st_papers,
  authors_dataset,
  # authors_df_complete,
  first_authors,
  papers_dataset,
  # papers_df,
  # papers_df_complete,
  # papers_with_fed_first,
  PY_for_authors_df
)

gc() # free up memory

# mo_data %>% 
#   group_by(PM) %>% 
#   slice_sample(n=1)

# The bootstrap is of the mean for 2019-2024 to see if
# the 2025 value falls outside CIs

# data_for_boot<-mo_data %>% 
#   filter(PY!=2025)




# data_for_boot<-mo_data

data_for_boot<-mo_data %>% filter(PM<=PM_last_yr)
# data_for_boot %>% arrange(desc(PY),desc(PM))
set.seed(20250111)
runs <- 1000
yr<-1 # can set this up so that each run does X years) 
run_no<-seq(1:runs)
yr_no<-seq(1:yr)
bs_data<-list()


for (i in run_no){
  yrs_df<-list()  
  run_data_all<-data.frame()
  
  
  for (j in yr_no){
    run_data<-
      data_for_boot %>% 
      group_by(uni,PM) %>% 
      # group_by(PM) %>% 
      slice_sample(n=1,replace=TRUE) %>% 
      mutate(yr=j) %>% 
      group_by(yr,uni) %>% 
      mutate(cum_uni=cumsum(n))
    run_data_all<-bind_rows(run_data,run_data_all)
    # run_data<- yrs_df%>% map(~as_tibble(.)) %>% bind_rows(.id="index")
  }
  
  
  bs_data[[i]] <-  run_data_all
}

bs_output<-bs_data %>% 
  map(~as_tibble(.)) %>% 
  bind_rows(.id="run") %>% 
  mutate(run=as.integer(run)) %>% 
  rename(PY_selected=PY) %>% 
  # group_by(run,yr,PM) %>% 
  # mutate(overall_cumul_pubs=cumsum(n)) %>% 
  arrange(run,yr,uni,PM) 


# write_csv(bs_output, "./data_clean/bootstrap_output_uni.csv")

write_csv(bs_output,paste("./data_clean/bootstrap_output_uni_",date,".csv",sep=""))
# bs_output<-read_csv("./data_clean/bootstrap_output.csv")
# bs_stats<-bs_output %>% 
#   arrange(run,yr) %>% 
#   filter(PM==6) %>% 
#   group_by(run) %>% 
#   mutate(avg_cumulative=mean(cumul_pubs),
#          min_numulative=(min(cumul_pubs)),
#          max_numulative=(max(cumul_pubs))
#          )  %>% 
#   select(run,avg_cumulative, min_numulative,max_numulative) %>% 
#   distinct() %>% 
#   mutate(bs_dif=avg_cumulative-min_numulative) %>% 
#   arrange(bs_dif)
#   



# plot of diff values -----------------------------------------------------

# c_pubs_26<-mo_data %>% 
#   filter(PY==2025) %>% 
#   group_by(PM) %>% 
#   summarize(n=sum(n)) %>% 
#   mutate(n_c_26=cumsum(n)) %>% 
#   rename(n25=n)
# 

c_pubs_26<-mo_data %>%
  filter(PY==PY_max) %>%
  filter(PM<=PM_last_yr) %>% 
  group_by(PM) %>% 
  summarize(n=sum(n)) %>% 
  mutate(n_c_26=cumsum(n)) %>% 
  rename(n26=n)


# averegae cumulative publications by month 2019-2024
avg_cum_obs<-mo_data %>% 
  filter(PM<=PM_last_yr) %>% 
  # filter(PY!=2025) %>% 
  group_by(PY,PM) %>% 
  summarize(month_total=sum(n)) %>% 
  group_by(PM) %>% 
  mutate(avg19_26=mean(month_total)) %>% 
  select(-month_total)

# avg_cum_obs %>% arrange(desc(PY),desc(PM))

bs_output_run_cml<-
  bs_output %>% 
  # filter(PM==PM_max) %>% 
  filter(PM==PM_last_yr) %>% 
  # group_by(run,yr,PM) %>% 
  # filter(cumul_pubs==max(cumul_pubs)) %>% 
  # select(run,PY,PM,yr,index,cumul_pubs) %>% 
  group_by(run) %>% 
  mutate(cumul_pubs=sum(cum_uni)) %>% 
  select(run,yr,cumul_pubs) %>% 
  distinct()
# write_csv(bs_output_run_cml, "./data_clean/bs_output_run_cml.csv")

# bs_output_run_cml<-read_csv("./data_clean/bs_output_run_cml.csv")

bs_stats<-bs_output_run_cml %>% 
  ungroup() %>% 
  # select(-yr,-index) %>% 
  # group_by(PM) %>% 
  summarize(mean_bs_c_pubs=mean(cumul_pubs),
            median_bs_c_pubs=median(cumul_pubs),
            max_bs_c_pubs=max(cumul_pubs),
            min_bs_c_pubs=min(cumul_pubs)) 

# %>% 
# 
#   left_join(avg_cum_obs) %>% 
#   left_join(c_pubs_26)

bs_stats
avg_cum_obs
c_pubs_26

x1<-c_pubs_26 %>% 
  filter(PM==PM_last_yr) %>% 
  select(n_c_26) %>% 
  mutate(n_c_26=as.numeric(n_c_26-2000)) %>% 
  mutate(n_c_26=round(n_c_26,-3))


x1<-as.numeric(x1)


x2<-bs_output_run_cml %>% 
  ungroup() %>% 
  select(cumul_pubs) %>% 
  filter(cumul_pubs==max(cumul_pubs)) %>% 
  mutate(cumul_pubs=as.numeric(cumul_pubs+1000)) %>% 
  mutate(cumul_pubs=round(cumul_pubs,-3))
x2<-as.numeric(x2)

min_max<-c(x1,x2)
min_max<-sort(min_max)
x_min<-min_max[1]
x_max<-min_max[2]

final_bs_n<-bs_output_run_cml %>% 
  # filter(PM==PM_max) %>% 
  ggplot(aes(cumul_pubs)) +
  geom_histogram(color="darkgray", 
                 fill="white",
                 bins=50)+
  theme_classic()+
  labs(x = paste("Cumulative publications (N = ",runs," Bootstrap Runs)",sep=""), size=5)+
  labs(y = "No. of Bootstrap runs", size=5)+
  geom_segment(x = as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)), 
               y= 0 , 
               xend = as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)), 
               yend = 100, 
               colour = "darkred",
               linetype = 2,
               linewidth = 1)+
  annotate(geom="text", x=as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)),
           y=120,
           label=paste("No. Publications\n","Jan-",month[PM_last_yr,1], " 2026",sep=""),
           color="darkred",
           size=3)+
  theme(axis.text.y = element_text(size = 6))+
  # theme(axis.text.x =element_text(size = 6))+
  theme(axis.title.y = element_text(size = 8,face = "bold"))+
  # theme(axis.title.x =element_text(size = 8,face = "bold"))+
  theme(axis.title.x = element_blank())+
  # theme(axis.text.x = element_blank())+
  theme(strip.text.x = element_text(face = "bold"))+
  expand_limits(y= c(0,150))
# +
# +
#   # expand_limits(x= c(x_min,x_max))+
#   
#   scale_x_continuous(limits = c(x_min,
#                                 x_max),
#                      breaks = seq(x_min, x_max,by = 2500))



final_bs_n

# ggsave("./docs/images/final_bs_n_uni.png", width = 8, height = 8, units = "in", device='png', dpi=700)
# 


ggsave(paste(save_dir,"/","final_bs_n_uni.png",sep=""),
       width = 8, height =8, units = "in",
       device='png', dpi=700)  



# 

# Percent < 2025


obs<-c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)


n_runs_less_than_obs_cml<-bs_output_run_cml %>% 
  # filter(PM==PM_last_yr) %>% 
  ungroup() %>% 
  select(cumul_pubs) %>% 
  arrange(cumul_pubs) %>% 
  mutate(less_than_obs=if_else(cumul_pubs<as.numeric(obs),TRUE,FALSE)) 

n_runs_less_than_obs_cml<-n_runs_less_than_obs_cml%>% tally(less_than_obs)


percent_below_cml<-n_runs_less_than_obs_cml/runs*100















# LESS conservative bootstrap (any month selected) ------------------------

# 
# data_for_boot_2<-mo_data %>% 
#   filter(PY!=2025)

data_for_boot_2<-mo_data %>% 
  filter(PM<=PM_last_yr)


# set.seed(20250111)
# runs <- 1000

yr<-1 # can set this up so that each run does X years) 
run_no<-seq(1:runs)
yr_no<-seq(1:yr)
bs_data<-list()


for (i in run_no){
  yrs_df<-list()  
  run_data_all<-data.frame()
  
  
  for (j in yr_no){
    run_data<-
      data_for_boot_2 %>% 
      group_by(uni) %>% 
      # group_by(PM) %>% 
      slice_sample(n=PM_last_yr,replace=TRUE) %>% 
      arrange(uni) %>% 
      mutate(yr=j) %>% 
      group_by(yr,uni) %>% 
      mutate(cum_uni=cumsum(n))
    run_data_all<-bind_rows(run_data,run_data_all)
    # run_data<- yrs_df%>% map(~as_tibble(.)) %>% bind_rows(.id="index")
  }
  
  
  bs_data[[i]] <-  run_data_all
}

bs_output_less_conservative<-bs_data %>% 
  map(~as_tibble(.)) %>% 
  bind_rows(.id="run") %>% 
  mutate(run=as.integer(run)) %>% 
  group_by(run,yr,uni) %>% 
  arrange(run,yr,uni) %>% 
  rename(PY_selected=PY,
         PM_selected=PM) %>% 
  group_by(run,yr,uni) %>% 
  
  mutate(PM_bs=row_number()) %>% 
  select(run,PM_bs,PY_selected,PM_selected,uni,n,cum_uni)


# write_csv(bs_output_less_conservative, "./data_clean/bootstrap_output_less_conservative_uni.csv")
write_csv(bs_output_less_conservative,paste("./data_clean/bs_output_less_conservative_uni_",date,".csv",sep=""))
# bs_output_less_conservative<-read_csv("./data_clean/bootstrap_output_less_conservative.csv")




bs_output_run_cml_less_conservative<-
  bs_output_less_conservative %>% 
  filter(PM_bs==PM_last_yr) %>% 
  ungroup() %>% 
  group_by(run,yr) %>% 
  mutate(cumul_pubs=sum(cum_uni)) %>% 
  select(run,yr,cumul_pubs) %>% 
  distinct()

# 
#   filter(cum_uni==max(cum_uni)) %>% 
#   select(run,yr,uni,cum_uni) %>% 
#   group_by(run) %>% 
#   mutate(cumul_pubs=sum(cum_uni)) %>% 
#   select(run,cumul_pubs) %>% 
#   group_by(run) %>% 
#   slice_head(n=1)
# write_csv(bs_output_run_cml_less_conservative, "./data_clean/bs_output_run_cml_less_conservative.csv")

# bs_output_run_cml<-read_csv("./data_clean/bs_output_run_cml.csv")

bs_stats_2<-bs_output_run_cml_less_conservative %>% 
  ungroup() %>% 
  # select(-yr,-index) %>% 
  # filter(PM_bs==PM_last_yr) %>% 
  # group_by(run) %>% 
  # mutate(cumul_pubs=sum(cum_uni)) %>% 
  # select(cumul_pubs) %>% 
  # distinct() %>% 
  # ungroup() %>% 
  summarize(mean_bs_c_pubs=mean(cumul_pubs),
            median_bs_c_pubs=median(cumul_pubs),
            max_bs_c_pubs=max(cumul_pubs),
            min_bs_c_pubs=min(cumul_pubs)) 

# %>% 
# 
#   left_join(avg_cum_obs) %>% 
#   left_join(c_pubs_26)

bs_stats_2
avg_cum_obs
c_pubs_26

x1<-c_pubs_26 %>% 
  filter(PM==PM_last_yr) %>% 
  select(n_c_26) %>% 
  mutate(n_c_26=as.numeric(n_c_26-2000)) %>% 
  mutate(n_c_26=round(n_c_26,-3))
x1<-as.numeric(x1)


x2<-bs_output_run_cml_less_conservative %>% 
  ungroup() %>% 
  select(cumul_pubs) %>% 
  filter(cumul_pubs==max(cumul_pubs)) %>% 
  mutate(cumul_pubs=as.numeric(cumul_pubs+2000)) %>% 
  mutate(cumul_pubs=round(cumul_pubs,-3))
x2<-as.numeric(x2)



min_max<-c(x1,x2)
min_max<-sort(min_max)
x_min<-min_max[1]
x_max<-min_max[2]

final_bs_n_less_conservative<-bs_output_run_cml_less_conservative %>% 
  # filter(PM==PM_last_yr) %>% 
  ggplot(aes(cumul_pubs)) +
  geom_histogram(color="darkgray", 
                 fill="white",
                 bins=50)+
  theme_classic()+
  labs(x = paste("Cumulative publications (N = ",runs," Bootstrap Runs)",sep=""), size=5)+
  labs(y = "No. of Bootstrap runs", size=5)+
  geom_segment(x = as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)), 
               y= 0 , 
               xend = as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)), 
               yend = 100, 
               colour = "darkred",
               linetype = 2,
               linewidth = 1)+
  annotate(geom="text", x=as.numeric(c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)),
           y=110,
           label=paste("No. Publications\n","Jan-",month[PM_last_yr,1], " 2026",sep=""),
           color="darkred",
           size=3)+
  theme(axis.text.y = element_text(size = 6))+
  theme(axis.text.x = element_text(size = 6))+
  theme(axis.title.y = element_text(size = 8,face = "bold"))+
  theme(axis.title.x =element_text(size = 8,face = "bold"))+
  theme(strip.text.x = element_text(face = "bold"))+
  expand_limits(x= c(x_min,x_max))+
  expand_limits(y= c(0,150))

# +
#   scale_x_continuous(limits = c(x_min,
#                                 x_max),
#                      breaks = seq(x_min, x_max,by = 2500))



final_bs_n_less_conservative


# ggsave("./docs/images/final_bs_n_less_conservative_uni.png", width = 8, height = 8, units = "in", device='png', dpi=700)
# 

ggsave(paste(save_dir,"/","final_bs_n_less_conservative_uni.png",sep=""),
       width = 8, height =8, units = "in",
       device='png', dpi=700)  

# Percent < 2025

obs<-c_pubs_26 %>% filter(PM==PM_last_yr) %>% select(n_c_26)


less_than_obs_cml_less_conservative<-bs_output_run_cml_less_conservative %>% 
  arrange(cumul_pubs) %>% 
  # filter(PM==PM_last_yr) %>% 
  ungroup() %>% 
  select(cumul_pubs) %>% 
  mutate(less_than_obs=if_else(cumul_pubs<as.numeric(obs),TRUE,FALSE)) 


n_runs_less_than_obs_cml_less_conservative<-less_than_obs_cml_less_conservative %>% tally(less_than_obs)

percent_below_cml_less_conservative<-n_runs_less_than_obs_cml_less_conservative/runs*100





bs_stats<-bs_stats %>% 
  mutate(bs_cat="strict",
         perc_below_obs=percent_below_cml$n)


bs_stats_2<-bs_stats_2%>% 
  mutate(bs_cat="open",
         perc_below_obs=percent_below_cml_less_conservative$n)

bs_stats_all<-bind_rows(bs_stats,bs_stats_2)

# write_csv(bs_stats_all,"./docs/summary_info/bs_stats_all_uni.csv")
write_csv(bs_stats_all,paste(save_dir,"/","bs_stats_all_uni.csv",sep=""))




bs_composite_fig<-plot_grid(final_bs_n, final_bs_n_less_conservative, labels=c("A", "B"), ncol = 1, nrow = 2)

# 
# ggsave("./docs/images/bs_composite_fig_uni.png", width = 4, height = 6, units = "in", device='png', dpi=700)
# 


ggsave(paste(save_dir,"/","bs_composite_fig_uni.png",sep=""),
       width = 4, height = 6, units = "in",
       device='png', dpi=700)  


}


#########

# mo_data<-first_authors %>% 
#   group_by(PY,PM,uni) %>% 
#   # group_by(PY,PM) %>% 
#   tally() %>% 
#   arrange(PM,uni) %>% 
#   filter(PM<PM_last_yr+1)
# 
# 
# # https://mac-theobio.github.io/QMEE/lectures/permutation_examples.notes.html
# 
# 
# 
# 
# perm_data<-mo_data %>% 
#   filter(PY > 2023)
# 
# set.seed(101)
# nsim <- 5
# 
# # Initialize results dataframe
# res <- data.frame(
#   simulation = 1:nsim,
#   n_24 = numeric(nsim),
#   n_25 = numeric(nsim),
#   diff = numeric(nsim)
# )
# 
# # Run permutation simulations
# for (i in 1:nsim) {
#   # Scramble the n values
#   scrambled_data <- perm_data %>%
#     ungroup() %>% 
#     select(n,PM) %>% 
#     group_by(PM) %>% 
#     slice_sample(n=2)
#   scrambled_data$PY=rep(c("2024","2025"),12)
#   
#   
#   # Calculate sum by year
#   year_totals <- scrambled_data %>%
#     group_by(PY) %>%
#     summarise(total = sum(n), .groups = "drop")
#   
#   # Add the values for each year  and add to df
#   res$n_24[i] <- year_totals$total[year_totals$PY == "2024"] 
#   
#   res$n_25[i] <- year_totals$total[year_totals$PY == "2025"] 
#   
#   
#   # Calculate difference between years and add to df
#   
#   res$diff[i] <- year_totals$total[year_totals$PY == "2025"]-
#     year_totals$total[year_totals$PY == "2024"]
# }
# 
# res<-res %>% 
#   mutate(simulation=as.character(simulation))
# # Observed difference
# obs <- perm_data %>%
#   group_by(PY) %>%
#   summarise(total = sum(n), .groups = "drop") %>%
#   pivot_wider(names_from = PY, values_from = total) %>%
#   rename(n_25=`2025`,
#          n_24=`2024`) %>% 
#   mutate(simulation="observed") %>% 
#   mutate(diff = n_25-n_24) 
# 
# 
# # res <- bind_rows(res,obs)
# ggplot(res, aes(x = diff)) +
#   geom_histogram(fill = "gray", color = "black") +
#   geom_vline(xintercept = obs$diff, color = "red", linewidth = 1) +
#   theme_classic() +
#   labs(title = "", x = "Difference (2025-2024)", y = "Frequency")
# 
# 
# 
# nrow(res %>% filter(diff<obs$diff))/nrow(res)




#######
# 
# mo_data2<-first_authors %>% 
#   group_by(PY,PM,affiliation,uni) %>% 
#   # group_by(PY,PM) %>% 
#   tally() %>% 
#   arrange(PM,uni) %>% 
#   filter(PM<PM_last_yr+1)
# 
# 
# 
# perm_data <- mo_data2 %>%
#   filter(PY > 2023)
# 
# 
# 
# complete_data <- perm_data %>% 
#   as_tibble() %>% 
#   complete(PM,PY, uni,affiliation) %>% 
#   replace_na(list(n=0))
# 
# 
# set.seed(101)
# nsim <- 5
# 
# # Initialize results dataframe
# res2 <- data.frame(
#   simulation = 1:nsim,
#   n_24 = numeric(nsim),
#   n_25 = numeric(nsim),
#   diff = numeric(nsim)
# )
# 
# # Run permutation simulations
# for (i in 1:nsim) {
#   # Scramble the n values
#   
#   
#   scrambled_data <- complete_data %>%
#     ungroup() %>% 
#     select(n,PM,uni,affiliation) %>% 
#     group_by(PM,uni,affiliation) %>% 
#     slice_sample(n=2)
#   scrambled_data$PY=rep(c("2024","2025"),12)
#   
#   
#   
#   
#   # Calculate sum by year
#   year_totals <- scrambled_data %>%
#     group_by(PY) %>%
#     summarise(total = sum(n), .groups = "drop")
#   
#   # Add the values for each year  and add to df
#   res2$n_24[i] <- year_totals$total[year_totals$PY == "2024"] 
#   
#   res2$n_25[i] <- year_totals$total[year_totals$PY == "2025"] 
#   
#   
#   # Calculate difference between years and add to df
#   
#   res2$diff[i] <- year_totals$total[year_totals$PY == "2025"]-
#     year_totals$total[year_totals$PY == "2024"]
# }
# 
# res2<-res2 %>% 
#   mutate(simulation=as.character(simulation))
# # Observed difference
# obs <- perm_data %>%
#   group_by(PY) %>%
#   summarise(total = sum(n), .groups = "drop") %>%
#   pivot_wider(names_from = PY, values_from = total) %>%
#   rename(n_25=`2025`,
#          n_24=`2024`) %>% 
#   mutate(simulation="observed") %>% 
#   mutate(diff = n_25-n_24) 
# 
# 
# # res <- bind_rows(res,obs)
# ggplot(res2, aes(x = diff)) +
#   geom_histogram(fill = "gray", color = "black") +
#   geom_vline(xintercept = obs$diff, color = "red", linewidth = 1) +
#   theme_classic() +
#   labs(title = "", x = "Difference (2025-2024)", y = "Frequency")
# 
# 
# 
# nrow(res %>% filter(diff<obs$diff))/nrow(res)
