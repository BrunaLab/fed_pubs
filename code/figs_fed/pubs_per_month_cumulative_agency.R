pubs_per_month_cumulative_agency <- function(df, PY_max,cutoff,agencies_over_thresh) {
max_month<-df |> 
  filter(month==cutoff) |> 
  ungroup() |> 
  select(month_name,PM) |> 
  distinct() 
max_month<-max_month$PM
  # df<-agency_n_decline_first
  # month<-data.frame(month_name=month.abb,PM=seq(1:12)) %>% 
  #   mutate(month_name=as.factor(month_name)) 
  # 
  agencies<-agencies_over_thresh %>% mutate_all(tolower) %>% select(agency_primary)
  # papers_df_info<-papers_dataset %>% 
  #   select(refID,PY,PM,month_id)
  # 
  # agencies<-c("doe",
  #             "hhs",
  #             "va",
  #             "dod",
  #             "usda",
  #             "commerce",
  #             "interior",
  #             "nasa"
  #             # ,
  #             # "smithsonian"
  #             ) %>% 
  #   tibble() %>% 
  #   rename(agency_primary=".")
  # 
  # authors_df_info<- authors_dataset %>% 
  #   select(refID,agency_primary,agency,author_order) %>% 
  #   filter(agency_primary%in%agencies$agency_primary)
  # 
  # unique(authors_df_info$agency_primary)
  # 
  # pubs_mo_info <- left_join(papers_df_info,authors_df_info) %>% 
  #   filter(agency_primary%in%agencies$agency_primary)
  # unique(pubs_mo_info$agency_primary)
  
  # source("code/count_pubs_per_mo_by_agency.R")
  # pubs_mo<-count_pubs_per_mo_by_agency(df)
  # 
  # unique(pubs_mo$agency_primary)
  # pubs_mo<-pubs_mo_info %>% 
  #   filter(!is.na(agency_primary)) %>% 
  #   group_by(month_id,PM, PY,agency_primary) %>%
  #   tally() %>%
  #   mutate(PM=as.numeric(PM),
  #          PY=as.numeric(PY)) %>% 
  #   arrange(PY, PM) %>% 
  #   ungroup() %>% 
  #   # mutate(month=row_number()) %>% 
  #   left_join(month) %>% 
  #   mutate(month_name=reorder(month_name,PM))
  # 
  # unique(pubs_mo$agency_primary)
  
  # agency_n_decline_only
  library(gghighlight)
  
  
  
  # pubs_mo_cum<-pubs_mo %>% 
  #   group_by(PY,agency_primary) %>% 
  #   mutate(cumul_pubs=cumsum(n)) |> 
  #   arrange(agency_primary,desc(month_id))
  # 
  # 
  # final_yr<-pubs_mo_cum %>% 
  #   filter(PY==PY_max) 
    # %>% 
    # filter(PM<=PM_max) 
  
  # 
  # prior_yrs<-pubs_mo_cum %>% 
  #   filter(PY<PY_max)
  # 
  # counter<-pubs_mo_cum %>% 
  #   select(PM,month_name,month_id) %>% 
  #   ungroup() %>% 
  #   select(-PY) %>% 
  #   distinct()
  # 
  # prior_yrs_avg<-
  # prior_yrs %>% 
  #   group_by(agency_primary,PM) %>% 
  #   mutate(n=mean(n)) %>% 
  #   group_by(agency_primary,PM) %>% 
  #   mutate(cumul=cumsum(n)) %>% 
  #   arrange(agency_primary,PM) %>% 
  #   select(PM,agency_primary,month_name,n) %>% 
  #   group_by(agency_primary,PM) %>% 
  #   slice_head(n=1) %>% 
  #   mutate(PY="avg") %>% 
  #   arrange(agency_primary,PM) %>% 
  #   group_by(agency_primary) %>% 
  #   mutate(cumul_pubs=cumsum(n)) 
  #   
  # 
  # final_mos<-pubs_mo %>% 
  #   filter(PY==PY_max) %>% 
  #   group_by(PY,agency_primary) %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>% 
  #   left_join(counter) |> 
  #   arrange(desc(month_id))
  # 
  # 
  
  # 
  # prior_yrs_avg<-pubs_mo_cum %>% 
  #   filter(PY<PY_max) %>% 
  #   group_by(PM,agency_primary) %>% 
  #   summarize(n=mean(n)) %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>% 
  #   mutate(PY="avg") %>% 
  #   left_join(counter) %>% 
  #   arrange(agency_primary,PM,cumul_pubs)
  
  plot_data<-df %>% 
  # plot_data<-bind_rows(final_yr,prior_yrs,final_mos) %>% 
  #   plot_data<-agency_n_decline_only %>% 
      arrange(desc(PY)) %>% 
    filter(!is.na(month)) |> 
    mutate(PY=as.character(PY)) %>% 
    filter(agency_primary%in%agencies$agency_primary) %>% 
    # bind_rows(prior_yrs_avg) %>% 
    mutate(agency_primary=if_else(nchar(agency_primary)<5,str_to_upper(agency_primary),str_to_title(agency_primary))) |> 
    filter(PM<=max_month)
  # unique(plot_data$agency_primary)
  
  # perc_change<-pubs_mo_cum %>% 
  #   filter(PM==PM_max)%>% 
  #   ungroup() %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  # mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2))
  
  
  final_month<-plot_data |> 
    ungroup() |> 
    filter(month==cutoff) |> 
    
    select(month_name) |> 
    droplevels() |> 
    distinct()
  final_month<-as.character(final_month$month_name)
  
  
  
  # nom<-perc_change_avg %>% filter(PY==PY_max) %>% select(cumul_pubs)
  # denom<-perc_change_avg %>% filter(PY=="avg") %>% select(cumul_pubs)  
  # nom<-perc_change_avg %>% filter(PY==PY_max) %>% arrange(agency_primary,PM) %>% rename(n25=n,cumul25=cumul_pubs)
  # denom<-perc_change_avg %>% filter(PY=="avg") %>% arrange(agency_primary,PM) %>% select(-month)
  # 
  # perc_change_avg<-left_join(nom,denom,by=c("agency_primary"))
  # perc_change_avg<-perc_change_avg %>% 
  #   mutate(perc_change=((cumul_pubs.x-cumul_pubs.y)/cumul_pubs.y*100))
  # 
  
  # perc_change_full<-perc_change_last_mos %>% 
  #   filter(PY<PY_max) |> 
  #   ungroup() %>% 
  #   arrange(agency_primary,PY) %>% 
  #   group_by(agency_primary) %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,1)) %>% 
  #   filter(PY<PY_max) |> 
  #   arrange(desc(month_id))
  # 
  # perc_change_full_all<-bind_rows(perc_change_last_mos,perc_change_full) %>% 
  #   arrange(desc(PY))
  # data_cumulative<-pubs_mo_cum %>% left_join(perc_change,by=c("PY","PM","month"))
  library(ggrepel)
  # label<-plot_data %>% group_by(PY) %>% filter(PM==max(PM)) %>% select(PM)
  library(forcats)
  
  # perc_change_last_mos<-perc_change_last_mos %>%
  #     filter(PM==PM_last_yr)
  # #   
  # perc_change_full<-perc_change_full %>% 
  #   filter(PM==PM_max)
  # 
  # perc_change_full<-bind_rows(perc_change_last_mos,perc_change_full) %>% 
  #   arrange(desc(PY))
  
  
  
  #    
  # 
  # perc_change<-perc_change_full %>% 
  # mutate(agency_primary=if_else(nchar(agency_primary)<5,str_to_upper(agency_primary),str_to_title(agency_primary)))
  # perc_change<-perc_change %>% 
  #   mutate(PY=as.character(PY)) %>% 
  #   rename(perc_change=perc_previous) %>% 
  #   filter(PY==PY_max) %>% 
  #   select(perc_change,agency_primary)
  # 
  # 
  
  plot_data<-plot_data %>% 
    # left_join(agency_label) %>% 
    # left_join(perc_change,by="agency_primary") %>% 
    
    mutate(agency_primary=case_when(
      agency_primary == "DOE"~"(A) Dept Energy",
      agency_primary == "HHS"~"(B) Dept Health & Human Services",
      agency_primary == "VA"~"(C) Dept Veterans Affairs",
      agency_primary == "DOD"~"(D) Dept Defense",
      agency_primary == "USDA"~"(E) Dept Agriculture",
      agency_primary == "Interior"~"(F) Dept Interior",
      agency_primary == "Commerce"~"(G) Dept Commerce",
      agency_primary == "NASA"~"(H) NASA",
      agency_primary == "Smithsonian"~"(I) Smithsonian",
      agency_primary == "NSF"~"(J) National Science Foundation",
      # agency_primary == "EPA"~"Environmental Protection Agency",
      # agency_primary == "DOJ"~"Justice",
      # agency_primary == "DOT"~"Transportation",
      # agency_primary == "HUD"~"Housing & Urban Development",
      # agency_primary == "DHS"~"Homeland Security",
      # agency_primary == "Other"~"Other federal units",
      .default = as.character(agency_primary)
    )
    ) 
  
  
  agency_label<-
    plot_data %>% 
    filter(month_name==final_month) %>%
    ungroup() %>% 
    # arrange(agency_primary,PY) %>% 
    # group_by(agency_primary) %>% 
    # mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
    # mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
    # mutate(perc_previous=round(perc_previous,1)) %>% 
    filter(PY==PY_max) %>% 
    mutate(agency_primary_label=paste(agency_primary," (",round(perc_previous,1),"%)", sep="")) %>% 
    select(agency_primary,agency_primary_label)
  
  plot_data <-plot_data %>%
    left_join(agency_label) %>% 
    relocate(agency_primary_label,.after=1)
  
  order<-plot_data %>% 
    # filter(str_detect(PY,"Avg.")) %>% 
    # filter(PM==12) %>% 
    filter(PM==max_month) %>% 
    group_by(agency_primary) |> 
    arrange(desc(cumul_pubs)) %>% 
    slice_head(n=1) |> 
    ungroup() |> 
    mutate(rank=row_number()) %>% 
    mutate(agency_primary = fct_reorder(agency_primary, rank)) %>%
    ungroup() %>% 
    select(agency_primary_label)
  
  # 
  # 
  # order<-plot_data %>%
  #   filter(str_detect(PY,"Avg.")) %>%
  #   filter(PM==12) %>%
  #   arrange(desc(cumul_pubs)) %>%
  #   mutate(rank=row_number()) %>%
  #   mutate(agency_primary = fct_reorder(agency_primary, rank)) %>%
  #   ungroup() %>%
  #   select(agency_primary)
  # 

  avgs<-plot_data %>% 
    filter(is.na(month))
  plot_data<-plot_data %>% 
    anti_join(avgs) %>% 
    filter(month<=cutoff) %>% 
    bind_rows(avgs) %>% 
    arrange(PY,PM)
  # 
  # plot_data %>% 
  #   ungroup() %>% 
  #   select(month_name,PM) %>% 
  #  distinct()
  # 
  plot_data<-
  plot_data %>% 
    ungroup() %>% 
    mutate(month_name = fct_reorder(month_name, PM)) 
  
  pubs_mo_cum_fig<-
    plot_data %>% 
    mutate(label=PY) %>% 
    mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    mutate(label = if_else(PY == "avg", NA, as.character(label))) %>% 
    # mutate(label = if_else(PY == "Avg. (all yrs)", NA, as.character(label))) %>% 
    mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    mutate(label = if_else(PY == "avg", NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2019"|PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"), NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"|PY == "2024"), NA, as.character(label))) %>% 
    mutate(label = if_else((PY == "2025"|PY == "2026"), as.character(label),NA)) %>% 
    ggplot(aes(x=month_name, y=cumul_pubs,group=PY,color=PY,  linetype=PY))+
    labs(x = "Month", size=5)+
    labs(y = "Cumulative No. of Publications", size=5)+
    # geom_line() + 
    geom_point(size=0.5)+
    geom_line() + 
    scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
    # scale_color_manual(values=c(rep("lightgray",5),"#36648B","#8B0000","black"))+
    scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    # expand_limits(y = 0)+
    # expand_limits(x= c(0,PM_max + 1.25))+
    # expand_limits(x= c(0,12 + 1.25))+
    # 
    theme_classic()+
    facet_wrap(~factor(agency_primary_label, c(as.vector(order$agency_primary_label))),
               ncol = 2, 
               scales = "free")+
    # scale_y_continuous(breaks = scales::breaks_pretty(n=8))+
    # scale_y_continuous(expand = c(0, 0),breaks = scales::breaks_pretty(n=5))+ 
    scale_y_continuous(
      limits = c(0, NA), 
      expand = c(0, 0), 
      breaks = scales::breaks_pretty(n = 6)
    )+
    # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(plot_data$cumul_pubs)+max(plot_data$cumul_pubs)*0.1),by=100))+
    scale_x_discrete(expand = expansion(mult = c(0.03, 0.1)))+# 20% padding on left and right sides
    # scale_y_continuous(expand = c(0, 0),breaks = scales::breaks_pretty(n=8))+ 
    theme(panel.spacing = unit(0.5, "cm", data = NULL))+
    # scale_x_continuous( breaks=seq(1,12,by=1))+
    # scale_x_discrete(limits = c("Jan","May"))+
    # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(cumul_pubs %>% select(cumul_pubs))+5000),by=2500))+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.text.x =element_text(size = 10,angle = 45, vjust = 1, hjust= 1))+
    theme(axis.title.y = element_text(size = 12,face = "bold"))+
    theme(axis.title.x =element_text(size = 12,face = "bold"))+ 
    theme(strip.text.x = element_text(face = "bold",hjust = 0,size=10))+ #hjust makes it flush left in strip instead of default center
    theme(strip.background.x = element_rect(fill = "white", color = "white", linetype = "solid", linewidth = 0))+
    theme(
      strip.placement = "outside")+
    theme(legend.position="none") + 
    geom_label(aes(label = label), 
               # position="jitter",
               nudge_y = 0.8, 
               nudge_x = 0.25, 
               size =3.5,
               fill=NA,
               border.color = "white"
               # label.size = unit(0,"mm")
    ) +
               # ,
               # label.size = unit(0,"mm")
    
    theme(plot.background = element_rect(color = 1,
                                         size = 0),
          plot.margin = margin(t = 20,  # Top margin
                               r = 20,  # Right margin
                               b = 20,  # Bottom margin
                               l = 20))  # Left margin
  
  return(pubs_mo_cum_fig)

  }
