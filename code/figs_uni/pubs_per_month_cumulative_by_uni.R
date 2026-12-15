pubs_per_month_cumulative_by_uni <- function(papers_dataset,authors_dataset,PY_max,cutoff) {
  
  library(gghighlight)
  library(ggrepel)
  library(forcats)
  
  
  
  papers_df_info<-papers_dataset %>% 
    select(refID,PY,PM) %>% 
    filter()
  
  
  authors_df_info<- authors_dataset %>% 
    select(refID,uni,author_order) 
  
  
  pubs_mo_info <- papers_df_info %>% inner_join(authors_df_info)
  
  # pubs_mo_info %>% group_by(refID) %>% tally() %>% arrange(desc(n))
  # 
  # unique(pubs_mo_info$uni)
  # 
  
  pubs_mo<-pubs_mo_info %>% 
    filter(!is.na(uni)) %>% 
    group_by(PM, PY,uni) %>%
    tally() %>%
    mutate(PM=as.numeric(PM),
           PY=as.numeric(PY)) %>% 
    ungroup() %>% 
    group_by(uni) %>% 
    arrange(PY, PM) %>% 
    mutate(month_id=row_number()) %>% 
    left_join(month) %>% 
    mutate(month_name=reorder(month_name,PM)) |> 
    filter(uni!="other")
  
  # unique(pubs_mo$uni)
  
  
  
  
  
  pubs_mo_cum<-pubs_mo %>% 
    group_by(PY,uni) %>% 
    mutate(cumul_pubs=cumsum(n)) %>% 
    arrange(desc(PY))
  # 
  # final_yr<-pubs_mo_cum %>% 
  #   filter(PY==PY_max) 
    
    
  # 
  # 
  # prior_yrs<-pubs_mo_cum %>% 
  #   filter(PY<PY_max) 
  # 
  # counter<-pubs_mo_cum %>% 
  #   select(PM,month_name) %>% 
  #   ungroup() %>% 
  #   select(-PY) %>% 
  #   distinct()
  
  prior_yrs_avg<-
    pubs_mo_cum %>% 
    group_by(uni,PM,month_name) %>% 
    mutate(n=mean(n)) %>% 
    # group_by(uni,PM,month_name) %>% 
    mutate(cumul=cumsum(n)) %>% 
    arrange(uni,PM) %>% 
    select(PM,month_id,uni,month_name,n) %>% 
    group_by(uni,PM) %>% 
    slice_head(n=1) %>% 
    mutate(PY="avg") %>% 
    arrange(uni,PM) %>% 
    group_by(uni) %>% 
    mutate(cumul_pubs=cumsum(n)) 
  
  # 
  # prior_yrs_avg<-pubs_mo_cum %>% 
  #   filter(PY<PY_max) %>% 
  #   group_by(PM,uni) %>% 
  #   summarize(n=mean(n)) %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>% 
  #   mutate(PY="avg") %>% 
  #   left_join(counter) %>% 
  #   arrange(uni,PM,cumul_pubs)
  
  # 
  # pubs_mo_final_mo<-final_yr %>% 
  #   # filter(PY==PY_max) %>% 
  #   group_by(uni) %>% 
  #   # filter(PM=PM_last_yr) %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>% 
  #   arrange(uni,PM)
  # 
  # bind_rows(final_yr,prior_yrs) %>% 
  
  perc_change<-pubs_mo_cum |> 
    
    mutate(PY=as.character(PY)) %>% 
    arrange(uni,PY,desc(PM)) %>% 
    group_by(uni,PM) %>% 
    mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
    mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>%
    mutate(perc_previous=round(perc_previous,2)) %>% 
    arrange(uni,PM,desc(PY)) %>% 
    drop_na() |> 
    bind_rows(prior_yrs_avg)
  
  
  # 
  # plot_data<-bind_rows(final_yr,prior_yrs,pubs_mo_final_mo) %>% 
  #   mutate(PY=as.character(PY)) %>% 
  #   arrange(desc(PY))
  # %>% 
  #   mutate(uni=if_else(nchar(uni)<5,str_to_upper(uni),str_to_title(uni)))
  # 
  
  # perc_change<-pubs_mo_cum %>% 
  #   filter(PM==PM_max)%>% 
  #   ungroup() %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  # mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2))
  
  # 
  # perc_change_avg<-final_yr %>% 
  #   mutate(PY=as.character(PY)) %>% 
  #   bind_rows(prior_yrs_avg) %>% 
  #   filter(PM==PM_max) 
  
  # nom<-perc_change_avg %>% filter(PY==PY_max) %>% select(cumul_pubs)
  # denom<-perc_change_avg %>% filter(PY=="avg") %>% select(cumul_pubs)  
  # nom<-perc_change_avg %>% filter(PY==PY_max) %>% arrange(uni,PM) %>% rename(n25=n,cumul25=cumul_pubs)
  # denom<-perc_change_avg %>% filter(PY=="avg") %>% arrange(uni,PM) %>% select(-month)
  # 
  # perc_change_avg<-left_join(nom,denom,by=c("uni"))
  # perc_change_avg<-perc_change_avg %>% 
  #   mutate(perc_change=((cumul_pubs.x-cumul_pubs.y)/cumul_pubs.y*100))
  # # 
  # perc_change<-pubs_mo_cum %>% 
  #   filter(PY<PY_max) %>% 
  #   filter(PM==PM_max)%>% 
  #   ungroup() %>% 
  #   arrange(uni,desc(PY)) %>% 
  #   group_by(uni) %>% 
  #   mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,1))
  
  
  # 
  # perc_change_last_yr<-  pubs_mo_cum %>% 
  #   filter(PY>PY_max-2) %>% 
  #   filter(PM==PM_last_yr)%>% 
  #   ungroup() %>% 
  #   arrange(uni) %>% 
  #   group_by(uni) %>% 
  #   mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2)) %>% 
  #   ungroup() %>% 
  #   filter(PY==PY_max) 
  
  # 
  # perc_change<-bind_rows(perc_change,perc_change_last_yr) %>% 
  #   ungroup() %>% 
  #   arrange(uni,desc(PY))
  # data_cumulative<-pubs_mo_cum %>% left_join(perc_change,by=c("PY","PM","month"))
  # 
  # # label<-plot_data %>% group_by(PY) %>% filter(PM==max(PM)) %>% select(PM)
  # 
  # perc_change<-perc_change %>% 
  #   mutate(PY=as.character(PY)) %>% 
  #   rename(perc_change=perc_previous) %>% 
  #   # filter(PY==PY_max-1) %>% 
  #   select(PY,PM,perc_change,uni)
  
  
    
  
  
  order<-perc_change %>% 
    group_by(uni) %>% 
    mutate(rank=sum(n)) %>% 
    group_by(uni) %>% 
    slice_head(n=1) %>% 
    arrange(desc(rank)) %>% 
    mutate(uni = fct_reorder(uni, rank)) %>%
    ungroup() %>% 
    select(uni) %>% 
    mutate(rank=row_number())
    
  letters<-tibble(rank=seq(1:12),
                      letters=LETTERS[1:12],
                  PY=PY_max)
  
  
  order<-full_join(order,letters) %>% 
    mutate_all(as.character) %>% 
    select(-PY)
  
  
  plot_data<-perc_change %>% 
    left_join(order) %>% 
    rename(perc_change=perc_previous) |> 
    filter(PY!="avg")
  
  perc_change<-plot_data %>% 
    filter(PY>PY_max-2) %>% 
    group_by(PY) %>% 
    filter(PM==max(PM))
  
  
  
  plot_data_labeller<-plot_data %>%
    filter(month_id==cutoff) %>% 
    # mutate(uni=if_else(nchar(uni)<5,str_to_upper(uni),str_to_title(uni))) %>% 
    # mutate(uni=case_when(
    #   uni == "Unc_ch"~"UNC Chapel Hill",
    #   uni == "Ohio_state"~"Ohio State",
    #   uni == "PENN"~"Penn",
    #   uni == "MINN"~"Minnesota",
    #   .default = as.character(uni)
    #   )
    # ) %>% 
    mutate(labeller=case_when(
      !is.na(perc_change) & uni == "harvard"~paste0("(",letters,") ","Harvard Univ"),
      !is.na(perc_change) & uni == "michigan"~paste0("(",letters,") ","Univ of Michigan"),  
      # uni == "michigan"~paste0("(B) Univ of Michigan, Ann Arbor"),  
      !is.na(perc_change) & uni == "penn"~paste0("(",letters,") ","Univ of Pennsylvania"),
      !is.na(perc_change) & uni == "stanford"~paste0("(",letters,") ","Stanford Univ"),
      !is.na(perc_change) & uni == "ucla"~paste0("(",letters,") ","UC Los Angeles"),
      !is.na(perc_change) & uni == "washington"~paste0("(",letters,") ","Univ of Washington"),
      !is.na(perc_change) & uni == "florida"~paste0("(",letters,") ","Univ of Florida"),
      !is.na(perc_change) & uni == "ohio_state"~paste0("(",letters,") ","The Ohio State Univ"),
      !is.na(perc_change) & # uni == "minn"~paste0("(I) Univ of Minnesota, Twin Cities",
      !is.na(perc_change) & uni == "minn"~paste0("(",letters,") ","Univ of Minnesota"),
      !is.na(perc_change) & uni == "ucsd"~paste0("(",letters,") ","UC San Diego"),
      !is.na(perc_change) & uni == "unc_ch"~paste0("(",letters,") ","UNC Chapel Hill"),
      !is.na(perc_change) & uni == "ucsf"~paste0("(",letters,") ","UC San Francisco"),
      !is.na(perc_change) & uni == "mass_general"~paste0("(",letters,") ","Massachusetts General Hospital"),
      .default = NA_character_
    )) %>% 
    mutate(labeller=if_else(!is.na(perc_change), paste(labeller," (",perc_change,"%)", sep=""),labeller))
  
  plot_data<-plot_data %>%
    left_join(plot_data_labeller)
    # mutate(labeller=if_else(str_detect(labeller,"(NA)"),NA,labeller))
  
  unique(plot_data$labeller)
    
  
  
  
  
  # plot_data<-
  #   plot_data %>%
  #   filter(!(PY==PY_max & PM>PM_last_yr))
  # 
  
  
  
  plot_data<-plot_data %>% 
    ungroup() %>% 
    # group_by(PY) |> 
    # mutate(label=if_else(PM==max(PM),PY,NA)) |> 
    # ungroup()
    # 
    # mutate(label=if_else(PY=="2025"|PY=="2026"|PY=="avg",PY,NA)) %>% 
     mutate(label=if_else(PY=="2025",PY,NA)) %>% 

    mutate(label=if_else(PY=="2026" & plot_data$month_id==cutoff,plot_data$PY,label)) |> 
    group_by(PY) |>
    mutate(label=if_else(PM==max(PM),label,NA))
  # mutate(label=if_else(PY=="2025" & plot_data$month_id==max(PM),plot_data$PY,label))
    
  
  # unique(plot_data$label)
  
  
  strip_labels<-plot_data %>% 
    select(uni,labeller) %>% 
    drop_na() %>% 
    ungroup() 
  
  # strip_labels <- setNames(as.character(strip_labels$labeller),(strip_labels$uni))
  
  plot_data<-plot_data %>% 
    group_by(uni) %>% 
    fill(labeller,.direction="updown") 
  
  
  pubs_mo_cum_fig<-
    plot_data %>% 
    # mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    # mutate(label = if_else(PY == "avg", NA, as.character(label))) %>% 
    # mutate(label = if_else(PY == "Avg. (all yrs)", NA, as.character(label))) %>% 
    # filter(PM<PM_max+1) %>% 
    # mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    # mutate(label = if_else(PY == "avg", NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2019"|PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"), NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2024"|PY == "2025"|PY == "2026"), as.character(label),NA)) %>% 
    # mutate(label = if_else((PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"), NA, as.character(label))) %>% 
    ggplot(aes(x=month_name, y=cumul_pubs,group=PY,color=PY,  linetype=PY))+
    labs(x = "Month", size=5)+
    labs(y = "No. of Publications", size=5)+
    # geom_line() + 
    # scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    # geom_line(linewidth = if_else(plot_data$PY == "Avg. (all yrs)",1.5,0.75)) + 
    geom_point(size=1.0)+
    # scale_color_manual(values=c(rep("lightgray",6),"#8B0000","black"))+
    scale_color_manual(values=c(rep("lightgray",4), rep("#A23232",1),rep("#610000",1)))+
    # scale_color_manual(values=c(rep("lightgray",5),"#36648B","#8B0000","black"))+
    geom_line(aes(linetype = PY == "2026")) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    
    
    # expand_limits(y = 0)+
    expand_limits(x= c(0,PM_max + 1.25))+
    theme_classic()+
    # facet_wrap(~factor(uni, c(as.vector(order$uni))),ncol = 4, scales = "free",labeller = label_wrap_gen(width=30))+ # label_wrap_gen cnmtrols length of facet strip text
    facet_wrap(~factor(labeller),
                      # labeller=labeller(strip_labels),
                       ncol = 4, 
                       scales = "free"
                       )+ # label_wrap_gen cnmtrols length of facet strip text
    scale_y_continuous(breaks = scales::breaks_pretty(n=8))+
    theme(panel.spacing = unit(0.5, "cm", data = NULL))+
    # scale_x_continuous( breaks=seq(1,12,by=1))+
    # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo_cumulative %>% select(cumul_pubs))+5000),by=2500))+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.text.x = element_text(size = 10,angle = -45, vjust = 0.25, hjust=.25))+
    theme(axis.title.y = element_text(size = 16,face = "bold"))+
    theme(axis.title.x =element_text(size = 16,face = "bold"))+
    theme(strip.text.x = element_text(face = "bold",hjust = 0,size=10))+ #hjust makes it flush left in strip instead of default center
    theme(strip.background.x = element_rect(fill = "white", color = "white", linetype = "solid", linewidth = 0))+
    theme(
      strip.placement = "outside")+
    theme(legend.position="none") + 
    geom_label(aes(label = label), 
               # position="jitter",
               nudge_y = 0.8, 
               nudge_x = 0.7, 
               size =2.5,
               border.color = "white",
               fill=NA
               # ,
               # label.size = unit(0,"mm")
    )
  
  # +
  #   theme(plot.background = element_rect(color = 1,
  #                                        size = 0),
  #         plot.margin = margin(t = 20,  # Top margin
  #                              r = 20,  # Right margin
  #                              b = 20,  # Bottom margin
  #                              l = 20))  # Left margin
  # 
  
  
  return(list(perc_change,pubs_mo_cum_fig))
}