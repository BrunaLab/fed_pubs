lag_test_figs <- function(cat) {

library(janitor)

  
  
  
papers_uni<-read_rds("./data_clean/lag_test/papers_df_clean_lag_test_20260101.rds") %>% 
    mutate(cat="uni")
  
  

papers_cat<-c("article",
              # "book chapter",
              # "data paper",
              "note",
              "review")
papers_title<-c("editorial comment",
                "editorial commentary",
                "a quick glance at selected topics in this issue",
                "reply by authors",
                "conclusion",
                "preface",
                "a word from olaw and usda",
                "introduction",
                "editorial comment",
                "editorial commentary",
                "a quick glance at selected topics in this issue",
                "conclusion",
                "reply by authors",
                "preface",
                "a word from olaw and usda",
                "author reply",
                "a word from olaw",
                "comment",
                "commentary",
                "conclusions",
                "a word from usda and olaw",
                "overview",
                "introduction")
papers_all<-papers_uni

papers_all <- papers_all %>%
  # filter(PY<2025) %>% 
  filter(DT%in%papers_cat) %>% # KEEP the categories
  filter(!TI%in%papers_title) # EXCLUDE the titles




lag_data_23<-papers_all %>% 
  # filter(SO=="science") %>% 
  filter(PY==2023)

lag_data_24<-papers_all %>% 
  filter(PY==2024) 
  # filter(SO=="science") 
# time_df<-expand_grid(PY=seq(2015,2026,by=1),PM=seq(1,12,by=1)) %>% 
# mutate(counter_pub=row_number()) 
# 
# 
# 
# time_df2<-expand_grid(upload_yr=seq(2015,2026,by=1),upload_mo=seq(1,12,by=1)) %>% 
#   mutate(counter_lag=row_number()) 

lag_data <- function(papers_df) {
  
  lag_data_all<-papers_df %>% 
    select(DT,SO,PY,PM,original_source_file,refID,cat) %>% 
    mutate(original_source_file_tosplit=original_source_file) %>%
    mutate(DT=factor(DT, ordered = TRUE, 
                     levels = c("article", "review", "note","book chapter"))) %>% 
  
    separate_wider_delim(original_source_file_tosplit, 
                       "_", 
                       names = c("affil_id","upload_yr","upload_mo"), 
                       too_many = "merge",
                       too_few="align_start") %>% 
    filter(affil_id!="usgs") %>% 
    filter(!is.na(upload_mo)) %>% 
    mutate(upload_yr=as.numeric(upload_yr)) %>% 
    mutate(upload_mo=as.numeric(upload_mo)) 
  
  
  
  time_df<-expand_grid(PY=seq(min(lag_data_all$upload_yr),max(lag_data_all$upload_yr),by=1),PM=seq(1,12,by=1)) %>% 
    mutate(counter_pub=row_number()) 
  
  
  time_df2<-expand_grid(upload_yr=seq(min(lag_data_all$upload_yr),max(lag_data_all$upload_yr),by=1),upload_mo=seq(1,12,by=1)) %>% 
    mutate(counter_lag=row_number()) 
  
  lag_data_all<-lag_data_all %>% 
    left_join(time_df) %>% 
    relocate(counter_pub,.after=PM) %>% 
    left_join(time_df2) %>% 
    relocate(counter_lag,.after=counter_pub) %>% 
    mutate(counter_lag=counter_lag-min(counter_pub)+1) %>% 
    mutate(counter_pub=counter_pub-min(counter_pub)+1) %>% 
    
    arrange(counter_pub) %>% 
    mutate(lag=counter_lag-counter_pub,.after="counter_lag") %>% 
    mutate(lag=if_else(lag<=0,0,lag))  %>% 
    
  # 
  # %>% 
  #   mutate(lag=if_else(upload_yr<=PY,0,NA)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+1,upload_mo,lag)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+2,12+upload_mo,lag)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+3,24+upload_mo,lag)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+4,36+upload_mo,lag)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+5,48+upload_mo,lag)) %>% 
  #   mutate(lag=if_else(upload_yr==PY+6,60+upload_mo,lag)) %>% 
  #   mutate(lag2=counter_lag-counter_pub) %>% 
    relocate(c(original_source_file,
               affil_id,
               refID, 
               PM,
               PY,
               upload_mo,
               upload_yr,
               counter_pub,
               counter_lag,
               lag
               ),.before=1) 
return(lag_data_all)
}
# lag_data_all %>% filter(SO=="nature")
# 

lag_data_23<-lag_data(lag_data_23)
lag_data_24<-lag_data(lag_data_24)
max(lag_data_24$counter_pub)
max(lag_data_23$counter_pub)



count_totals<-lag_data_23 |> group_by(PY,PM) |> tally()

time_df_3<-expand_grid(upload_yr=seq(2023,max(lag_data_23$upload_yr),by=1),upload_mo=seq(1,12,by=1)) |> mutate(upload_month_counter=row_number())



# THIS TELLS YOU HOW MANY OF THE ARTICLES WITH A GIVEN COVER MONTH 
# HAVE BEEN INDEXED IF YOU SEARCH IN THAT COVER MONTH. IT IS AN INDICATOR
# OF HOW MANY ARTICLES PUBLISHED BY A GIVEN MONTH YOU WILL FIND IF YOU SEARCH
# THAT GIVEN MONTH. EG SOME ARTICLES WITH FEB COVER DATE WONT BE UPLOADED UNTIL
# APRIL OR OCTOBER

# THIS TELLS YOU THE UNDERESTIMATE IN PRODUCTIVTY TO DATE. 
# HOW MUCH OF A YEARS PRODUCTIVITY TO SEARCH MONTH HAVE YOU CAPTURED

# lag_data<-lag_data_23
cumulative_lag_calc_alt <- function(lag_data) {
  
  
  plot_data <- data.frame(
    "PY"=integer(),
    "DT" = ordered(character(), levels = c("article", "review","note", "book chapter","all categories")),
    "search_month"=integer(),
    "n_uploaded"=integer(),
    "n_published"=integer(),
    "perc_uploaded"=numeric())
  
  
  time_df_3<-expand_grid(upload_yr=seq(min(lag_data$upload_yr),max(lag_data_23$upload_yr),by=1),upload_mo=seq(1,12,by=1))
  
  
  
  add<-time_df_3 |> filter(upload_yr>min(lag_data$PY)) |> mutate(counter=row_number()+12)
  
  time_df_3<-time_df_3 |> left_join(add) |> 
    mutate(counter=coalesce(counter,upload_mo)) |> 
    mutate(counter=if_else(upload_yr<min(lag_data$PY),1,counter))
  
  lag_data<-lag_data |> left_join(time_df_3)
  
  
  
  PY<-lag_data %>% 
    select(PY) %>% 
    distinct()
  
  for (z in 1:max(lag_data$counter)) {
    
    
    cum_by_cover_month<-lag_data %>% 
      filter(counter_pub <= z) %>% 
      group_by(DT) %>% 
      tally() |> 
      adorn_totals("row",name="all categories") |>  # this from janotir adds the total of a column as new row. saves troble of binding row
      rename(n_published=n)
    #   
    # 
    # cum_by_cover_month_all<-lag_data %>% 
    #   # filter(counter_pub<=z) %>% 
    #   # tally() %>% 
    #   # as_tibble() %>% 
    #   mutate(DT="all categories")
    
    # cum_by_cover_month<-bind_rows(cum_by_cover_month,cum_by_cover_month_all) %>% 
    #   rename(n_published=n)
    
    cum_actually_uploaded<-lag_data %>% 
      filter(counter<=z & counter_pub<=z) %>% 
      group_by(DT) %>% 
      tally() |> 
      adorn_totals("row",name="all categories") |> 
      rename(n_uploaded=n)
    
    
    # cum_actually_uploaded<-bind_rows(cum_actually_uploaded,cum_actually_uploaded_all) %>% 
    #   rename(n_uploaded=n)
    # 
    data<-full_join(cum_actually_uploaded,cum_by_cover_month)
    
    data<-data %>% 
      mutate(perc_uploaded=n_uploaded/n_published*100) %>% 
      mutate(PY=PY$PY,
             search_month=z)
    
    # data<-data.frame("PY"=PY,
    #                  "DT"=factor(),
    #                  "cover_month"=z,
    #                  "cum_actually_uploaded"=n_uploaded,
    #                  "cum_by_cover_month"=n_published,
    #                  "perc_uploaded"=perc_uploaded)
    plot_data<-add_row(plot_data,data)
    
  }
  
  
  plot_data<-plot_data %>% 
    filter(perc_uploaded!="NaN")
return(plot_data)
}

# plot_data_23<-cumulative_lag_calc_alt(lag_data_23) |> filter(DT=="all categories")
# plot_data_24<-cumulative_lag_calc_alt(lag_data_24) |> filter(DT=="all categories")
# 
# 

# 
# 
# 

# THIS VERSION TELLS YOU HOW MUCH OF THE YEARS PRODUCTIVITY HAVE BEEN INDEXED
# BYA GIVEN SEARCH MONTH. IT TAKES INTO ACCOUNT THE LAG IN UPLOADING, EG
# IF YOU SEARCH IN MAY YOU WILL NOT SEE SOME MAY ARTICLES YET BECAUSE
# THEY ARE ONLY INDEXED IN JULY OR OCTOBER.

# THIS ALLOWS YOU TO ESTIMATE END OF YEAR PRODUCTIVITY GIVEN MONTH OF SEARCH
# BECAUSE THE % UNDERESTIMATE IUNCLUDES THOSE NOT YET INDEXED THAT SHOULD BE 

# lag_data<-lag_data_23
cumulative_lag_calc <- function(lag_data) {

  plot_data <- data.frame(
    "PY"=integer(),
    "DT" = ordered(character(), levels = c("article", "review","note", "book chapter","all categories")),
    "cover_month"=integer(),
    "n_uploaded"=integer(),
    "n_published"=integer(),
    "perc_uploaded"=numeric())

  for (z in 1:max(lag_data$counter_lag)) {

    PY<-lag_data %>%
      select(PY) %>%
      distinct()

    cum_for_yr<-lag_data %>%
      # filter(counter_pub<=z) %>%
      group_by(DT) %>%
      tally() |> 
      adorn_totals("row",name="all categories") |>  
      rename(n_published=n)
    # 
    # cum_by_cover_month_all<-lag_data %>%
    #   # filter(counter_pub<=z) %>%
    #   tally() %>%
    #   as_tibble() %>%
    #   mutate(DT="all categories")
    # 
    # cum_by_cover_month<-bind_rows(cum_for_yr,cum_by_cover_month_all) %>%
    #   rename(n_published=n)

    cum_actually_uploaded_by_mo<-lag_data %>%
      # filter(counter_pub==z&lag==0|counter_pub<z&lag<z) %>%
      filter(counter_lag<=z) %>%
      group_by(DT) %>%
      tally() |> 
      adorn_totals("row",name="all categories") |>  
      rename(n_uploaded=n)
    # 
    # cum_actually_uploaded_all<-lag_data %>%
    #   filter(counter_pub==z&lag==0|counter_pub<z&lag<z) %>%
    #   tally() %>%
    #   as_tibble() %>%
    #   mutate(DT="all categories")
    # 
    # cum_actually_uploaded<-bind_rows(cum_actually_uploaded,cum_actually_uploaded_all) %>%
    #   rename(n_uploaded=n)

    data<-full_join(cum_for_yr,cum_actually_uploaded_by_mo)

    data<-data %>%
      mutate(perc_uploaded=n_uploaded/n_published*100) %>%
      mutate(PY=PY$PY,
             cover_month=z)

    # data<-data.frame("PY"=PY,
    #                  "DT"=factor(),
    #                  "cover_month"=z,
    #                  "cum_actually_uploaded"=n_uploaded,
    #                  "cum_by_cover_month"=n_published,
    #                  "perc_uploaded"=perc_uploaded)
    plot_data<-add_row(plot_data,data)

  }


  plot_data<-plot_data %>%
    filter(perc_uploaded!="NaN")
  return(plot_data)
}

# ESTIMATE OF YEAR --------------------------------------------------------


# THIS ALLOWS YOU TO ESTIMATE YEARS PRODUCTIVITY GIVEN MONTH OF SEARCH
plot_data_23<-cumulative_lag_calc(lag_data_23)
plot_data_24<-cumulative_lag_calc(lag_data_24) 


months<-as.data.frame(month.abb) %>% 
  mutate(month_2=row_number())

plot_data<-bind_rows(plot_data_23,plot_data_24) %>% 
  # mutate(month_2=cover_month) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # left_join(months) %>% 
  mutate(cover_month_2=paste(cover_month," (",month.abb," ",PY,")",sep="")) %>% 
  mutate(perc_missing=100-perc_uploaded)




lag_plot1<-plot_data %>% 
  # filter(PY<=2024) %>% 
  mutate(PY=as.factor(PY)) %>%
  ggplot(aes(x=cover_month, y=perc_missing,group=PY,color=PY,shape=PY)) +
  scale_color_brewer(palette="Paired")+
  # scale_color_viridis(discrete = TRUE,option="B", begin = 0.2, end = 0.9) +
  # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
  labs(x = "Month of Search", size=5)+
  labs(y = "Published articles yet to be indexed (%)", size=5)+
  geom_line() + 
  geom_point(size=0.1) + 
  facet_wrap(~DT,  ncol=1)+
  # geom_point()+
  # expand_limits(y = 0)+
  theme_classic()+
  # scale_x_continuous( breaks=seq(1,12,by=1))+
  # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
  theme(axis.text.y = element_text(size = 8))+
  theme(axis.text.x =element_text(size = 8))+
  theme(axis.title.y = element_text(size = 10))+
  theme(axis.title.x =element_text(size = 10))+
  # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
  scale_y_continuous(n.breaks = 10, limits = c(0,90))+
  # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
  # scale_x_continuous(breaks = seq(1,max(plot_data$cover_month),by=3), limits = c(0,max(plot_data$cover_month)),expand = c(0,0))+
  scale_x_continuous(breaks = seq(1,18,by=1), limits = c(0.8,18),expand = c(0,0))+
  geom_hline(yintercept = 2.5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 0, linetype = "solid", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 10, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_hline(yintercept = 100, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
  geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.3)

lag_plot1



plot_data2<-plot_data %>% 
  filter(DT=="all categories") %>% 
  # arrange(desc(PY),desc(month_2)) %>% 
  mutate(cover_month_2=as.factor(cover_month_2)) %>% 
  mutate(cover_month_2=fct_reorder(cover_month_2,cover_month))

plot_data2

plot_data2$cover_month_2



lag_plot2<-plot_data2 %>% 
  filter(DT=="all categories") %>% 
  rename(`Cover Year`=PY) %>% 
  mutate(`Cover Year`=as.factor(`Cover Year`)) %>%
  ggplot(aes(x=cover_month, 
             y=perc_missing,
             group=`Cover Year`,
             color=`Cover Year`,
             shape=`Cover Year`)) +
  scale_color_brewer(palette="Paired")+
  # scale_color_viridis(discrete = TRUE,option="B", begin = 0.2, end = 0.9) +
  # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
  labs(x = "Month of Search", size=5)+
  labs(y = "Underestimate of articles published to date in focal year (%) \n(articles published but not yet indexed) ", size=5)+
  geom_line() + 
  geom_point(size=1.2) + 
  # facet_wrap(~`Cover Year`,  ncol=1)+
  # geom_point()+
  # expand_limits(y = 0)+
  theme_classic()+
  theme(axis.text.y = element_text(size = 8))+
  theme(axis.text.x =element_text(size = 8,angle=0,hjust=-0.1))+
  theme(axis.title.y = element_text(size = 10))+
  theme(axis.title.x =element_text(size = 10))+
  scale_y_continuous(n.breaks = 20, limits = c(0,90))+
  # theme(legend.title=element_blank())+
  guides(fill = guide_legend(title = "Year of Publication"))+
  scale_x_continuous(breaks = seq(1,24,by=1), limits = c(0.8,24),expand = c(0,0))+
  geom_hline(yintercept = 10, linetype = "dotted", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 2.5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.3)+
  # geom_hline(yintercept = 100, linetype = "solid", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
  # geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_vline(xintercept = 12, linetype = "dashed", color = "darkblue", size = 0.3)+
  annotate("text", x = 7, y = 30,
           label = "Focal Year ",
           size=3)+
  annotate("text", x = 15.5, y = 30,
           label = "Following Year",
           size=3)
# geom_label(aes(label = `Cover Year`))
# geom_label(data = plot_data %>% filter(perc_uploaded>99.99999), aes(label = as.numeric(`Cover Year`))
# position="jitter",
# nudge_y = 0.8,
# nudge_x = 0.55,
# size =3.5,
# fill=NA,
# border.color = "white")
# label.size = unit(0,"mm")
# gghighlight(min(n) < 50)
# gghighlight(`Cover Year`==2023, line_label_type = c("ggrepel_text"))
lag_plot2

all_lag_data<-bind_rows(lag_data_23,lag_data_24)
summary_counts<-all_lag_data %>% 
  group_by(DT,PY) %>% 
  tally() %>% 
  group_by(PY) %>% 
  mutate(total=sum(n)) %>% 
  ungroup() %>% 
  mutate(perc=n/total*100) %>%
  arrange(PY)



# estimate by month -------------------------------------------------------




# THIS TELLS YOU THE UNDERESTIMATE IN PRODUCTIVTY TO GIVEN SEARCH MONTH (NOT ALL FROM THAT MONTH AND PRIOR UPLOADED YT)
plot_data_23<-cumulative_lag_calc_alt(lag_data_23)
plot_data_24<-cumulative_lag_calc_alt(lag_data_24)


months<-as.data.frame(month.abb) %>% 
  mutate(month_2=row_number())

plot_data<-bind_rows(plot_data_23,plot_data_24) %>%
  # mutate(month_2=search_month) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # mutate(month_2=if_else(month_2>12,month_2-12,month_2)) %>% 
  # left_join(months) %>% 
  # mutate(search_month=paste(search_month," (",month.abb," ",PY,")",sep="")) %>% 
  mutate(perc_missing=100-perc_uploaded) 




lag_plot1<-plot_data %>% 
  # filter(PY<=2024) %>% 
  mutate(PY=as.factor(PY)) %>%
  ggplot(aes(x=search_month, y=perc_missing,group=PY,color=PY,shape=PY)) +
  scale_color_brewer(palette="Paired")+
  # scale_color_viridis(discrete = TRUE,option="B", begin = 0.2, end = 0.9) +
  # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
  labs(x = "Month of Search", size=5)+
  labs(y = "Published articles yet to be indexed (%)", size=5)+
  geom_line() + 
  geom_point(size=0.1) + 
  facet_wrap(~DT,  ncol=1)+
  # geom_point()+
  # expand_limits(y = 0)+
  theme_classic()+
  # scale_x_continuous( breaks=seq(1,12,by=1))+
  # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
  theme(axis.text.y = element_text(size = 8))+
  theme(axis.text.x =element_text(size = 8))+
  theme(axis.title.y = element_text(size = 10))+
  theme(axis.title.x =element_text(size = 10))+
  # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
  scale_y_continuous(n.breaks = 10, limits = c(0,90))+
  # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
  # scale_x_continuous(breaks = seq(1,max(plot_data$cover_month),by=3), limits = c(0,max(plot_data$cover_month)),expand = c(0,0))+
  scale_x_continuous(breaks = seq(1,18,by=1), limits = c(0.8,18),expand = c(0,0))+
  geom_hline(yintercept = 2.5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 0, linetype = "solid", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 10, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_hline(yintercept = 100, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
  geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.3)

lag_plot1



plot_data2<-plot_data %>% 
  filter(DT=="all categories")
# %>% 
#   # arrange(desc(PY),desc(month_2)) %>% 
#   mutate(cover_month_2=as.factor(cover_month_2)) %>% 
#   mutate(cover_month_2=fct_reorder(cover_month_2,cover_month))

plot_data2

plot_data2$cover_month_2



lag_plot2<-plot_data2 %>% 
  filter(DT=="all categories") %>% 
  rename(`Cover Year`=PY) %>% 
  mutate(`Cover Year`=as.factor(`Cover Year`)) %>%
  ggplot(aes(x=search_month, 
             y=perc_missing,
             group=`Cover Year`,
             color=`Cover Year`,
             shape=`Cover Year`)) +
  scale_color_brewer(palette="Paired")+
  # scale_color_viridis(discrete = TRUE,option="B", begin = 0.2, end = 0.9) +
  # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
  labs(x = "Month of Search", size=5)+
  labs(y = "Underestimate of articles published to date in focal year (%) \n(articles published but not yet indexed) ", size=5)+
  geom_line() + 
  geom_point(size=1.2) + 
  # facet_wrap(~`Cover Year`,  ncol=1)+
  # geom_point()+
  # expand_limits(y = 0)+
  theme_classic()+
  theme(axis.text.y = element_text(size = 8))+
  theme(axis.text.x =element_text(size = 8,angle=0,hjust=-0.1))+
  theme(axis.title.y = element_text(size = 10))+
  theme(axis.title.x =element_text(size = 10))+
  scale_y_continuous(n.breaks = 20, limits = c(0,85))+
  # theme(legend.title=element_blank())+
  guides(fill = guide_legend(title = "Year of Publication"))+
  scale_x_continuous(breaks = seq(1,24,by=1), limits = c(0.8,24),expand = c(0,0))+
  geom_hline(yintercept = 10, linetype = "dotted", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 2.5, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_hline(yintercept = 0, linetype = "solid", color = "black", size = 0.3)+
  # geom_hline(yintercept = 100, linetype = "solid", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
  # geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.3)+
  # geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.3)+
  geom_vline(xintercept = 12, linetype = "dashed", color = "darkblue", size = 0.3)+
  annotate("text", x = 7, y = 30,
           label = "Focal Year ",
           size=3)+
  annotate("text", x = 15.5, y = 30,
           label = "Following Year",
           size=3)
# geom_label(aes(label = `Cover Year`))
# geom_label(data = plot_data %>% filter(perc_uploaded>99.99999), aes(label = as.numeric(`Cover Year`))
# position="jitter",
# nudge_y = 0.8,
# nudge_x = 0.55,
# size =3.5,
# fill=NA,
# border.color = "white")
# label.size = unit(0,"mm")
# gghighlight(min(n) < 50)
# gghighlight(`Cover Year`==2023, line_label_type = c("ggrepel_text"))
lag_plot2

all_lag_data<-bind_rows(lag_data_23,lag_data_24)
summary_counts<-all_lag_data %>% 
  group_by(DT,PY) %>% 
  tally() %>% 
  group_by(PY) %>% 
  mutate(total=sum(n)) %>% 
  ungroup() %>% 
  mutate(perc=n/total*100) %>%
  arrange(PY)


lag_data_summary<-bind_rows(plot_data_23,plot_data_24)


write_csv(plot_data,"data_clean/lag_test/summary_lag_data.csv")
ggsave("data_clean/lag_test/lag_plot.png",
       width = 6, height = 8, units = "in",
       device='png', dpi=700)  


# lag_plot



return(list(lag_data_summary,lag_plot1,lag_plot2))

}

# 
# # journal lags ------------------------------------------------------------
# 
# cumulative_lag_calc <- function(datafile) {
# 
#   plot_data <- data.frame(
#     "PY"=integer(),
#     "SO"=factor(),
#     "cover_month"=integer(),
#     "n_uploaded"=integer(),
#     "n_published"=integer(),
#     "perc_uploaded"=numeric())
# 
#   for (z in 1:max(datafile$lag)) {
# 
#     PY<-datafile %>%
#       select(PY) %>%
#       distinct()
# 
#     cum_by_cover_month<-datafile %>%
#       filter(counter_pub<=z) %>%
#       group_by(SO) %>%
#       tally()
# 
#     cum_by_cover_month_all<-datafile %>%
#       filter(counter_pub<=z) %>%
#       tally() %>%
#       as_tibble() %>%
#       mutate(SO="all jrnls")
#     
#     cum_by_cover_month<-bind_rows(cum_by_cover_month,cum_by_cover_month_all) %>%
#       rename(n_published=n)
# 
#     cum_actually_uploaded<-datafile %>%
#       filter(counter_pub==z&lag==0|counter_pub<z&lag<z) %>%
#       group_by(SO) %>%
#       tally()
# 
#     cum_actually_uploaded_all<-datafile %>%
#       filter(counter_pub==z&lag==0|counter_pub<z&lag<z) %>%
#       tally() %>%
#       as_tibble() %>%
#       mutate(SO="all jrnls")
#     cum_actually_uploaded<-bind_rows(cum_actually_uploaded,cum_actually_uploaded_all) %>%
#       rename(n_uploaded=n)
# 
#     data<-full_join(cum_actually_uploaded,cum_by_cover_month)
# 
#     data<-data %>%
#       mutate(perc_uploaded=n_uploaded/n_published*100) %>%
#       mutate(PY=PY$PY,
#              cover_month=z)
# 
#     # data<-data.frame("PY"=PY,
#     #                  "DT"=factor(),
#     #                  "cover_month"=z,
#     #                  "cum_actually_uploaded"=n_uploaded,
#     #                  "cum_by_cover_month"=n_published,
#     #                  "perc_uploaded"=perc_uploaded)
#     plot_data<-add_row(plot_data,data)
# 
#   }
#   plot_data<-plot_data %>%
#     filter(!is.na(perc_uploaded))
#   return(plot_data)
# }
# all_lag_data
# jrnl_counts<-all_lag_data %>% group_by(SO) %>% tally() %>% arrange(desc(n)) %>% slice_head(n=50)
# jrnls<-jrnl_counts %>% select(SO)
# jrnl_lag_data<-all_lag_data %>% filter(SO%in%jrnls$SO)
# 
# # 
# # 
# # 
# jrnl_lag_data_23<-jrnl_lag_data %>%
#   filter(PY==2023)
# 
# 
# jrnl_lag_data_24<-jrnl_lag_data %>%
#   filter(PY==2024)
# 
# jrnl_plot_data_23<-cumulative_lag_calc(jrnl_lag_data_23)
# unique(jrnl_plot_data_23$SO)
# jrnl_plot_data_24<-cumulative_lag_calc(jrnl_lag_data_24) %>%
#   mutate(cover_month=cover_month-12)
# 
# # 
# # 
# # 
# jrnls_lag_plot<-jrnl_plot_data_23 %>%
#   filter(SO!="all jrnls") %>%
#   # filter(SO=="all jrnls") %>%
#   mutate(PY=as.factor(PY)) %>%
#   ggplot(aes(x=cover_month, y=perc_uploaded,group=SO,color=SO)) +
#   # scale_color_brewer(palette="Paired")+
#   # scale_color_viridis(discrete = TRUE,option="B", begin = 0.2, end = 0.9) +
#   # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
#   labs(x = "Publication Lag (Months after Cover Date)", size=5)+
#   labs(y = "Cumulative percentage of year's publications", size=5)+
#   theme_classic()+
#   theme(legend.position="none")+
# 
#   geom_line()
# jrnls_lag_plot
# 
# +
#   geom_point(size=0.1) +
#   facet_wrap(~SO,  ncol=4)+
#   # geom_point()+
#   # expand_limits(y = 0)+
# 
#   # scale_x_continuous( breaks=seq(1,12,by=1))+
#   # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
#   theme(axis.text.y = element_text(size = 8))+
#   theme(axis.text.x =element_text(size = 8))+
#   theme(axis.title.y = element_text(size = 10))+
#   theme(axis.title.x =element_text(size = 10))+
#   # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
#   scale_y_continuous(n.breaks = 10, limits = c(30,100))+
#   # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
#   scale_x_continuous(breaks = seq(0,15,by=3), limits = c(0,15),expand = c(0,0))+
#   geom_hline(yintercept = 98, linetype = "dashed", color = "darkgray", size = 0.3)+
#   geom_hline(yintercept = 90, linetype = "dashed", color = "darkgray", size = 0.3)+
#   geom_hline(yintercept = 100, linetype = "dashed", color = "darkgray", size = 0.3)+
#   # geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.3)+
#   geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.3)
# 
# # 
# # 
# PY_counts_per_lag2<-jrnl_plot_data_23 %>%
#   group_by(SO,PY,lag2) %>%
#   tally() %>%
#   rename(n_lag=n) %>%
#   replace_na(list(n_lag=0)) %>%
#   left_join(counts_per_PY,by=c("DT","PY")) %>%
#   mutate(perc=n_lag/n_PY*100) %>%
#   group_by(DT,PY) %>%
#   mutate(perc_uploaded=cumsum(perc)) %>%
#   mutate(perc_uploaded=round(perc_uploaded,2)) %>%
#   filter(perc_uploaded!=0)
# 
# 
# lag_plot2<-PY_counts_per_lag2 %>%
#   filter(PY!=2025) %>%
#   mutate(PY=as.factor(PY)) %>%
#   ggplot(aes(x=lag2, y=perc_uploaded,group=PY,color=PY)) +
#   scale_color_viridis(discrete = TRUE,option="A", begin = 0.2, end = 0.9) +
#   # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
#   labs(x = "Lag (Months after PY)", size=5)+
#   labs(y = "Cumulative percentage of papers downloaded in January 2025", size=5)+
#   geom_line() +
#   facet_wrap(~DT,  ncol=1)+
#   # geom_point()+
#   expand_limits(y = 0)+
#   theme_classic()+
#   # scale_x_continuous( breaks=seq(1,12,by=1))+
#   # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
#   theme(axis.text.y = element_text(size = 8))+
#   theme(axis.text.x =element_text(size = 8))+
#   theme(axis.title.y = element_text(size = 10))+
#   theme(axis.title.x =element_text(size = 10))+
#   # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
#   scale_y_continuous(n.breaks = 10, limits = c(0,100))+
#   # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
#   scale_x_continuous(breaks = seq(-15,75,by=10), limits = c(-15,75))+
#   geom_hline(yintercept = 98, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 96, linetype = "dashed", color = "darkgray", size = 0.5)+
#   # geom_hline(yintercept = 94, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.5)
# # geom_label(aes(label = PY))
# # geom_label(data = plot_data %>% filter(perc_uploaded>99.99999), aes(label = as.numeric(PY))
# # position="jitter",
# # nudge_y = 0.8,
# # nudge_x = 0.55,
# # size =3.5,
# # fill=NA,
# # border.color = "white")
# # label.size = unit(0,"mm")
# # gghighlight(min(n) < 50)
# # +gghighlight(PY==2020, line_label_type = c("ggrepel_text"))
# lag_plot2
# # 
# # 
# # 
# 


# Create a separate data frame with custom labels and their positions




# 
# 
# 
# # LAG BY DT & YEAR ALL AFFILS COMBINED
# 
# counts_per_PY_SO<-lag_data %>% 
#   group_by(SO,PY) %>% 
#   tally() %>% 
#   replace_na(list(n=0)) %>% 
#   rename(n_PY=n)
# 
# 
# PY_counts_per_lag_SO<-lag_data %>% 
#   group_by(SO,PY,lag) %>% 
#   tally() %>% 
#   rename(n_lag=n) %>% 
#   replace_na(list(n_lag=0)) %>% 
#   left_join(counts_per_PY,by=c("SO","PY")) %>% 
#   mutate(perc=n_lag/n_PY*100) %>% 
#   group_by(SO,PY) %>% 
#   mutate(perc_uploaded=cumsum(perc)) %>% 
#   mutate(perc_uploaded=round(perc_uploaded,2))
# 
# 
# top_jrnls_2022<-counts_per_PY_SO %>% 
#   filter(PY==2022) %>% 
#   arrange(desc(n_PY)) %>% 
#   ungroup() %>%
#   slice_head(n=1)
# 
# 
# PY_counts_per_lag_SO_plot <-
# PY_counts_per_lag_SO %>% 
#   filter(PY==2022) %>% 
#   filter(SO%in%top_jrnls_2022$SO) %>% 
#   arrange(SO,lag)
# 
# 
# 
# 
# # PLOT
# # plot_data<-affil_counts_per_lag
# plot_data<-PY_counts_per_lag_SO_plot
# 
# plot_data %>% 
#   group_by(SO) %>% 
#   summarize(n=sum(n_lag)) %>% 
#   mutate(perc=n/sum(n)*100) %>% 
#   arrange(desc(perc))
# 
# lag_plot_SO<-plot_data %>% 
#   mutate(PY=as.factor(PY)) %>%
#   ggplot(aes(x=lag, y=perc_uploaded,group=SO,color=SO)) +
#   scale_color_viridis(discrete = TRUE,option="A", begin = 0.2, end = 0.9) +
#   # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
#   labs(x = "Lag (Months after PY)", size=5)+
#   labs(y = "Cumulative percentage of papers downloaded in January 2025", size=5)+
#   geom_line() + 
#   # facet_wrap(~SO,  ncol=5)+
#   # geom_point()+
#   expand_limits(y = 0)+
#   theme_classic()+
#   # scale_x_continuous( breaks=seq(1,12,by=1))+
#   # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
#   theme(axis.text.y = element_text(size = 8))+
#   theme(axis.text.x =element_text(size = 8))+
#   theme(axis.title.y = element_text(size = 10))+
#   theme(axis.title.x =element_text(size = 10))+
#   # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
#   scale_y_continuous(n.breaks = 10, limits = c(0,100))+
#   # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
#   scale_x_continuous(breaks = seq(0,33,by=3), limits = c(0,33))+
#   theme(legend.position = "none")+
#   geom_hline(yintercept = 100, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 98, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 96, linetype = "dashed", color = "darkgray", size = 0.5)+
#   # geom_hline(yintercept = 94, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 3, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 1, linetype = "dashed", color = "darkgray", size = 0.5)
# 
# lag_plot_SO
# 
# 
# # lag by affil and year ---------------------------------------------------
# 
# # LAG BY AFFIL ID
# 
# counts_per_affil<-lag_data %>% 
#   group_by(DT,affil_id,PY) %>% 
#   tally() %>% 
#   replace_na(list(n=0)) %>% 
#   rename(n_PY=n)
# 
# 
# affil_counts_per_lag<-lag_data %>% 
#   group_by(DT,cat,affil_id,PY,lag) %>% 
#   tally() %>% 
#   rename(n_lag=n) %>% 
#   replace_na(list(n_lag=0)) %>% 
#   left_join(counts_per_affil,by=c("affil_id","PY","DT")) %>% 
#   mutate(perc=n_lag/n_PY*100) %>% 
#   group_by(affil_id,PY,DT) %>% 
#   mutate(perc_uploaded=cumsum(perc))
# 
# # this is to plot by affiliation, need to add
# 
# counts_per_PY_affil<-lag_data %>%
#   group_by(affil_id,DT,PY) %>%
#   tally() %>%
#   replace_na(list(n=0)) %>%
#   rename(n_PY=n)
# 
# PY_counts_per_lag_affil<-lag_data %>%
#   group_by(DT,PY,affil_id,lag) %>%
#   tally() %>%
#   rename(n_lag=n) %>%
#   replace_na(list(n_lag=0)) %>%
#   left_join(counts_per_PY_affil,by=c("DT","PY","affil_id")) %>%
#   mutate(perc=n_lag/n_PY*100) %>%
#   group_by(DT,PY,affil_id) %>%
#   mutate(perc_uploaded=cumsum(perc)) %>%
#   mutate(perc_uploaded=round(perc_uploaded,2)) %>%
#   group_by(DT,PY,lag) %>%
#   summarize(
#     mean=mean(perc_uploaded),
#     sd=sd(perc_uploaded),
#     upper_sd=mean+sd,
#     lower_sd=mean-sd
#   )
# 
# 
# 
# # PLOT
# # plot_data<-affil_counts_per_lag
# plot_data<-PY_counts_per_lag_affil 
# 
# 
# lag_plot2<-plot_data %>%
#   filter(PY!=2025) %>%
#   # filter(PY<2022) %>%
#   mutate(PY=as.factor(PY)) %>%
#   # ggplot(aes(x=lag, y=perc_uploaded,group=PY,color=PY)) +
#   ggplot(aes(x=lag, y=mean,group=PY,color=PY)) +
#   # geom_errorbar(aes(ymin = lower_sd, ymax = upper_sd), width = 0.2)
#   scale_color_viridis(discrete = TRUE,option="A", begin = 0.2, end = 0.9) +
#   # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
#   labs(x = "Lag (Months after PY)", size=5)+
#   labs(y = "Cumulative percentage of papers downloaded in January 2025", size=5)+
#   geom_line() +
#   facet_grid(vars(DT),scales="free", space="free_x")+
#   # facet_wrap(~DT,  ncol=1)+
#   # geom_point()+
#   expand_limits(y = 0)+
#   theme_classic()+
#   # scale_x_continuous( breaks=seq(1,12,by=1))+
#   # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
#   theme(axis.text.y = element_text(size = 8))+
#   theme(axis.text.x =element_text(size = 8))+
#   theme(axis.title.y = element_text(size = 10))+
#   theme(axis.title.x =element_text(size = 10))+
#   # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
#   scale_y_continuous(n.breaks = 10, limits = c(90,101))+
#   # scale_x_continuous(n.breaks = 20, limits = c(0,60))+
#   scale_x_continuous(breaks = seq(0,60,by=3), limits = c(0,60))+
#   geom_hline(yintercept = 98, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 96, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 94, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 12, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.5)
# # geom_label(aes(label = PY))
# # geom_label(data = plot_data %>% filter(perc_uploaded>99.99999), aes(label = as.numeric(PY))
# # position="jitter",
# # nudge_y = 0.8,
# # nudge_x = 0.55,
# # size =3.5,
# # fill=NA,
# # border.color = "white")
# # label.size = unit(0,"mm")
# # gghighlight(min(n) < 50)
# # +gghighlight(PY==2020, line_label_type = c("ggrepel_text"))
# #
# # lag_plot2
# #
# # write_csv(lag_data,"data_clean/lag_test/lag_data.csv")
# # ggsave("data_clean/lag_test/lag_plot.png",
# #        width = 6, height = 8, units = "in",
# #        device='png', dpi=700)
# # 
# # 
# # 
# 




















# 
# 
# 
# 
# lag_extractor <- function(cat){
#   PY<-seq(2020,2025,by=1)
#   results_list <- list()
#   journals_list <- list()
#   for(i in seq_along(PY)) {
#     
#   if(cat=="uni"){
#     data_dir_papers<-paste0("./data_raw/scopus_downloads/uni_20260101/papers/",PY[i])
#     
#     affil_id<-c(
#       60013959,
#       60002746,
#       60029929,
#       60025778,
#       60029445,
#       60003500,
#       60006297,
#       60012708,
#       60032838,
#       60027550,
#       60030612,
#       60023691,
#       60031970,
#       60025111,
#       60009982,
#       60033182,
#       60003711,
#       60028548,
#       60015481,
#       60005247)
#   }
#   if(cat=="fed"){
#     data_dir_papers<-paste0("./data_raw/scopus_downloads/fed_20260101/papers/",PY[i])
#     affil_id<-c(60014232,
#               60006577)
#   }
#   
#   affil_id_string <- paste(affil_id, collapse = "|")
#   affil_id_string2 <- paste(affil_id, collapse = "_|")
#   affil_id_string2 <- paste0(affil_id_string2, "_")
#   
#     csv_files_papers_monthly <- fs::dir_ls(data_dir_papers, regexp = affil_id_string) %>% 
#       as_tibble() %>% 
#       mutate(file = map_chr(str_split(value, "affil_"), -1)) %>% 
#       mutate(year = map_chr(str_split(value, affil_id_string2), -1)) %>% 
#       mutate(year = map_chr(str_split(year, "_papers"), 1)) %>% 
#       mutate(month = map_chr(str_split(year, "_"), -1)) %>% 
#       mutate(year = map_chr(str_split(year, "_"), 1)) %>% 
#       rename(path=value) %>% 
#       mutate(file_id=row_number(),.before=1) %>% 
#       mutate(PY=PY[i],.after=1) %>% 
#       mutate(year=as.numeric(year)) %>% 
#       mutate(month=as.numeric(month))
#     
#     
#     
#     csv_files_papers_lag<-csv_files_papers_monthly %>%
#       mutate(lag=if_else(year<=PY[i],0,NA)) %>% 
#       mutate(lag=if_else(year==PY[i]+1,month,lag)) %>% 
#       mutate(lag=if_else(year==PY[i]+2,12+month,lag)) %>% 
#       mutate(lag=if_else(year==PY[i]+3,24+month,lag)) %>% 
#       mutate(lag=if_else(year==PY[i]+4,36+month,lag)) %>% 
#       mutate(lag=if_else(year==PY[i]+5,48+month,lag)) 
#     
#     
#     
#     # 2. Read and combine files efficiently
#     # combined_data_all <- rbindlist(lapply(csv_files_papers_monthly$path, fread),fill=TRUE)
#     
#     # combined_data_all <- map_dfr(csv_files_papers_monthly$path, 
#     #                              ~fread(.x, colClasses = "character"), 
#     #                              .id = "file_path")
#     
#     combined_data_all <- rbindlist(lapply(setNames(csv_files_papers_monthly$path, csv_files_papers_monthly$path), 
#                                           function(x) fread(x, colClasses = "character")), 
#                                    fill=TRUE, idcol="path")
#     
#     
#     combined_data_all <- combined_data_all %>% 
#       mutate_all(tolower)
#     
#     
#     papers_cat<-c("article",
#                   "book chapter",
#                   "data paper",
#                   "note",
#                   "review")
#     
#     papers_title<-c("editorial comment",
#                     "editorial commentary",
#                     "a quick glance at selected topics in this issue",
#                     "reply by authors",
#                     "conclusion",
#                     "preface",
#                     "a word from olaw and usda",
#                     "introduction",
#                     "editorial comment",
#                     "editorial commentary",
#                     "a quick glance at selected topics in this issue",
#                     "conclusion",
#                     "reply by authors",
#                     "preface",
#                     "a word from olaw and usda",
#                     "author reply",
#                     "a word from olaw",
#                     "comment",
#                     "commentary",
#                     "conclusions",
#                     "a word from usda and olaw",
#                     "overview",
#                     "introduction")
#     #  
#     combined_data_all <- combined_data_all %>%
#       filter(subtypeDescription%in%papers_cat) %>% # KEEP the categories
#       filter(!"dc:title"%in%papers_title) %>% 
#       rename(SO="prism:publicationName")
#     
#     
#     journals_per_file<-combined_data_all %>% 
#       select(path,SO) 
#     
#     # str_match(combined_data_all$"dc:title","editorial comment")
#     # 
#     counts_per_file<-combined_data_all %>% 
#       group_by(path) %>% 
#       tally() %>% 
#       replace_na(list(n=0)) 
#     
#     csv_files_papers_lag<-csv_files_papers_lag %>% 
#       left_join(counts_per_file,by="path") %>% 
#       replace_na(list(n=0)) 
#     
#     # cum_perc_lag<-csv_files_papers_lag %>% 
#     #   group_by(lag) %>% 
#     #   summarize(n=sum(n)) %>% 
#     #   replace_na(list(n=0)) %>% 
#     #   mutate(cumsum=cumsum(n)) %>% 
#     #   mutate(cumperc=cumsum(n)/sum(n)*100) %>% 
#     #   mutate(PY=PY[i],.before=1) %>% 
#     #   mutate(cat=cat,.after=PY) 
#     
#     # results_list[[i]] <- cum_perc_lag
#     results_list[[i]] <- csv_files_papers_lag
#     journals_list[[i]] <- journals_per_file
#   }
#   
#   final_df <- bind_rows(results_list)  
#   final_journals <- bind_rows(journals_list)  
#   return(list(final_df,final_journals))
# 
# }
# 
# 
# 
# 
# 
# 
# 
# 
# 
# cum_perc_lag_fed_all<-lag_extractor("fed") 
# cum_perc_lag_uni_all<-lag_extractor("uni") 
# 
# cum_perc_lag_fed<- cum_perc_lag_fed_all[[1]] %>% 
#   mutate(cat="fed")
# cum_perc_lag_uni<-cum_perc_lag_uni_all[[1]] %>% 
#   mutate(cat="uni")
# 
# lag_data<-bind_rows(cum_perc_lag_fed,cum_perc_lag_uni) %>% 
#    group_by(lag,PY) %>% 
#   summarize(n=sum(n)) %>% 
#   replace_na(list(n=0)) %>% 
#   group_by(PY) %>% 
#   mutate(cumsum=cumsum(n)) %>% 
#   mutate(cumperc=cumsum(n)/sum(n)*100) %>% 
#   mutate(PY=as.factor(PY))
# 
# lag_data 
# # %>% filter(cat=="fed")
# # plot_data<-lag_data %>% filter(PY==2023) %>% filter(cat=="fed")
# 
# 
# 
# lag_plot<-plot_data %>% 
#   filter(PY!=2025) %>% 
#   mutate(PY=as.factor(PY)) %>%
#   ggplot(aes(x=lag, y=cumperc,group=PY,color=PY)) +
#   scale_color_viridis(discrete = TRUE,option="A", begin = 0.2, end = 0.9) +
#   # scale_color_manual(values=c(rep("lightgray",4),"#36648B","#8B0000"))+
#   labs(x = "Lag (Months after PY)", size=5)+
#   labs(y = "Cumulative percentage of papers downloaded in January 2025", size=5)+
#   geom_line() + 
#   # geom_point()+
#   expand_limits(y = 0)+
#   theme_classic()+
#   # scale_x_continuous( breaks=seq(1,12,by=1))+
#   # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
#   theme(axis.text.y = element_text(size = 12))+
#   theme(axis.text.x =element_text(size = 12))+
#   theme(axis.title.y = element_text(size = 14))+
#   theme(axis.title.x =element_text(size = 14))+
#   # scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
#   scale_y_continuous(n.breaks = 10, limits = c(90,100))+
#   scale_x_continuous(n.breaks = 20, limits = c(0,60))+
#   geom_hline(yintercept = 98, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_hline(yintercept = 97, linetype = "dashed", color = "darkgray", size = 0.5)+
#   geom_vline(xintercept = 6, linetype = "dashed", color = "darkgray", size = 0.5)
#   # geom_label(aes(label = PY), 
#   #            # position="jitter",
#   #            nudge_y = 0.8, 
#   #            nudge_x = 0.55, 
#   #            size =3.5,
#   #            fill=NA,
#   #            border.color = "white")
#              # label.size = unit(0,"mm")
#   # gghighlight(min(n) < 50)
#   # +gghighlight(PY==2020, line_label_type = c("ggrepel_text"))
# 
# lag_plot
# 
# write_csv(lag_data,"data_clean/lag_test/lag_data.csv")
# ggsave("data_clean/lag_test/lag_plot.png",
#        width = 6, height = 8, units = "in",
#        device='png', dpi=700)  
# 
# 
# 
# 
# 
# 
# jrnl_lag_fed<- cum_perc_lag_fed_all[[2]] %>% 
#   mutate(cat="fed")
# jrnl_lag_uni<-cum_perc_lag_uni_all[[2]] %>% 
#   mutate(cat="uni")
# 
# jrnl_lag_data<-bind_rows(jrnl_lag_fed,jrnl_lag_uni)
# 
# journal_rank<-jrnl_lag_data %>% 
#   group_by(SO) %>% 
#   tally() %>% 
#   arrange(desc(n)) %>% 
#   mutate(perc=n/sum(n)*100) %>% 
#   mutate(rank=row_number())
# 
# 
# 
# journals_per_file<-
#   jrnl_lag_data %>% 
#   left_join(csv_files_papers_lag) %>% 
#   group_by(lag,SO) %>% 
#   tally() %>% 
#   arrange(desc(lag))
# 
# journals_per_file2<-journals_per_file %>%
#   filter(lag>6) %>% 
#   left_join(journal_rank,by="SO")
# 
# 
# 
# return(list(lag_data,lag_plot))
# }
# 

# 
# lag_so<-papers_all %>% 
#   select(DT,SO,PY,PM,original_source_file,refID,cat) %>% 
#   mutate(original_source_file_tosplit=original_source_file) %>%
#   mutate(DT=factor(DT, ordered = TRUE, 
#                    levels = c("article", "review", "note","book chapter"))) %>% 
#   
#   separate_wider_delim(original_source_file_tosplit, 
#                        "_", 
#                        names = c("affil_id","upload_yr","upload_mo"), 
#                        too_many = "merge",
#                        too_few="align_start") %>% 
#   filter(affil_id!="usgs") %>% 
#   filter(!is.na(upload_mo)) %>% 
#   mutate(upload_yr=as.numeric(upload_yr)) %>% 
#   mutate(upload_mo=as.numeric(upload_mo)) %>% 
#   left_join(time_df) %>% 
#   relocate(counter_pub,.after=PM) %>% 
#   left_join(time_df2) %>% 
#   relocate(counter_lag,.after=upload_mo) %>% 
#   mutate(lag=if_else(upload_yr<=PY,0,NA)) %>% 
#   mutate(lag=if_else(upload_yr==PY+1,upload_mo,lag)) %>% 
#   mutate(lag=if_else(upload_yr==PY+2,12+upload_mo,lag)) %>% 
#   mutate(lag=if_else(upload_yr==PY+3,24+upload_mo,lag)) %>% 
#   mutate(lag=if_else(upload_yr==PY+4,36+upload_mo,lag)) %>% 
#   mutate(lag=if_else(upload_yr==PY+5,48+upload_mo,lag)) %>% 
#   mutate(lag=if_else(upload_yr==PY+6,60+upload_mo,lag)) %>% 
#   mutate(lag2=counter_lag-counter_pub) %>% 
#   relocate(c(original_source_file,
#              affil_id,
#              refID, 
#              PY,
#              PM,
#              upload_yr,
#              upload_mo,
#              lag,
#              lag2
#   ),.before=1) 
# 
# 
# rm(papers_fed,papers_uni)
# 
# summary_counts_so<-lag_data %>% 
#   group_by(PY,SO,lag) %>% 
#   tally() %>% 
#   group_by(PY,SO) %>% 
#   mutate(perc=n/sum(n)*100)
# 
# so_counts<-summary_counts_so %>% group_by(SO) %>% tally() %>% 
#   arrange(desc(n))
# 
# # LAG BY DT & YEAR ALL AFFILS COMBINED
# 
# counts_per_PY<-lag_data %>% 
#   group_by(DT,PY) %>% 
#   tally() %>% 
#   replace_na(list(n=0)) %>% 
#   rename(n_PY=n)
# 
# 
# PY_counts_per_lag<-lag_data %>% 
#   group_by(DT,PY,lag) %>% 
#   tally() %>% 
#   rename(n_lag=n) %>% 
#   replace_na(list(n_lag=0)) %>% 
#   left_join(counts_per_PY,by=c("DT","PY")) %>% 
#   mutate(perc=n_lag/n_PY*100) %>% 
#   group_by(DT,PY) %>% 
#   mutate(perc_uploaded=cumsum(perc)) %>% 
#   mutate(perc_uploaded=round(perc_uploaded,2))
# 
# 
# all_cats_summary<-PY_counts_per_lag %>% select(PY,lag,n_lag) %>% 
#   group_by(PY,lag) %>% 
#   summarize(n_lag=sum(n_lag)) %>%
#   group_by(PY) %>% 
#   mutate(n_PY=sum(n_lag)) %>% 
#   mutate(perc=n_lag/n_PY*100)   %>% 
#   mutate(perc_uploaded=cumsum(perc)) %>% 
#   mutate(perc_uploaded=round(perc_uploaded,2)) %>% 
#   mutate(DT="all article types")
# 
# 
# # PLOT
# # plot_data<-affil_counts_per_lag
# # plot_data<-PY_counts_per_lag
# plot_data<-bind_rows(PY_counts_per_lag,all_cats_summary)
