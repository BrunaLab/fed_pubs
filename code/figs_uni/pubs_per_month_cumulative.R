pubs_per_month_cumulative <- function(pubs_mo, PY_max,cutoff) {
  
  
  library(ggrepel)
  library(gghighlight)
  
  pubs_mo_cum<-pubs_mo %>% 
    arrange(month_id,PY,PM) %>% 
    group_by(PY) %>% 
    mutate(cumul_pubs=cumsum(n)) 
  # 
  # prior_yrs<-pubs_mo_cum%>% 
  #   filter(PY<PY_max) 
  #   
  
  
  # final_yr<-pubs_mo_cum %>% 
  #   filter(PY==PY_max)
  # 
  
  # 
  # 
  # final_yr<-pubs_mo_cum %>% 
  #   filter(PY>=PY_max-1) |> 
  #   group_by(PM) %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>%
  #   mutate(perc_previous=round(perc_previous,2)) %>% 
  #   drop_na() |> 
  #   arrange(PM,desc(PY)) 
  # 
  # prior_yrs<-pubs_mo_cum %>% 
  #   filter(PY<PY_max) %>% 
  #   arrange(desc(PY))
  # 
  # 
  # 
  # counter<-pubs_mo_cum %>%
  #   select(PM,month_name) %>%
  #   ungroup() %>%
  #   select(-PY) %>%
  #   distinct()
  
  prior_yrs_avg<-pubs_mo_cum %>% 
    filter(PY<PY_max) |> 
    group_by(PM,month_name) %>% 
    summarize(n=mean(n)) %>% 
    ungroup() |> 
    mutate(cumul_pubs=cumsum(n)) %>% 
    mutate(PY="Avg. (all yrs)") 
  # %>% 
  #   left_join(counter)
  
  
  perc_change<- pubs_mo_cum |> 
    mutate(PY=as.character(PY)) %>% 
    arrange(desc(PM),PY) %>% 
    group_by(PM) %>% 
      mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
    mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>%
      mutate(perc_previous=round(perc_previous,2)) %>% 
    arrange(desc(PY),PM) %>% 
    drop_na() |> 
    bind_rows(prior_yrs_avg)
  
  
  
  # perc_change<-pubs_mo_cum %>% 
  #   filter(PM==PM_max)%>% 
  #   ungroup() %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  # mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2))
  
  # 
  # perc_change_avg<-prior_yrs %>% 
  #   mutate(PY=as.character(PY)) %>% 
  #   # bind_rows(prior_yrs_avg) %>% 
  #   filter(PM==max(PM)) %>% 
  #   ungroup() %>% 
  #   mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2)) %>% 
  #   # filter(PY==PY_max-1) %>% 
  #   rename(perc_mean=perc_previous)
  
  # nom<-perc_change_avg %>% filter(PY==PY_max) %>% select(cumul_pubs)
  # denom<-perc_change_avg %>% filter(PY=="Avg. (all yrs") %>% select(cumul_pubs)  
  # 
  # perc_change_avg<-((round(nom$cumul_pubs/denom$cumul_pubs,3)*100)-100)
  # 
  
  # 
  # perc_change<-pubs_mo_cum %>% 
  #   filter(PY<PY_max)%>% 
  #   ungroup() %>% 
  #   mutate(change_n = (cumul_pubs - lag(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lag(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2))
  # 
  # cutoff_month<-pubs_mo |> filter(month_id==cutoff) |> select(month_name)
  # cutoff_month<-as.character(cutoff_month$month_name)
  # perc_change_last_yr<-  pubs_mo %>% 
  #   arrange(desc(PY)) %>% 
  #   group_by(PY) %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>% 
  #   ungroup() %>% 
  #   group_by(PM) %>% 
  #   mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
  #   mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>% 
  #   mutate(perc_previous=round(perc_previous,2)) %>% 
  #   ungroup()  |> 
  #   filter(month_name==cutoff_month) |> 
  #   filter(PY==PY_max)
  # 
  # perc_change<-rbind(perc_change,perc_change_last_yr) %>% 
  #   arrange(desc(PY))
  # 
  # data_cumulative<-pubs_mo_cum %>% left_join(perc_change,by=c("PY","PM","month"))
  
  # label<-plot_data %>% group_by(PY) %>% filter(PM==max(PM)) %>% select(PM)
  plot_data<-
  perc_change %>%
    ungroup() %>% 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM), PY,NA)) |> 
    ungroup()
    
  
  
  pubs_mo_cum_fig<-
    plot_data %>% 
    arrange(PY) |> 
    # filter(PM<=PM_max) %>% 
    # mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    # mutate(label = if_else(PY == "Avg. (all yrs)", NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"), NA, as.character(label))) %>% 
    # mutate(label = if_else((PY == "2019"|PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"), NA, as.character(label))) %>% 
    mutate(label = if_else((PY == "2024"|PY == "2025"|PY == "2026"), as.character(label),NA)) %>% 
    ggplot(aes(x=month_name, y=cumul_pubs,group=PY,color=PY,  linetype=PY))+
    labs(x = "Month", size=5)+
    labs(y = "No. of Publications", size=5)+
    # geom_line(linewidth = if_else(plot_data$PY == "Avg. (all yrs)",0.75,0.75)) + 
    geom_line(aes(linetype = PY == "2026")) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    geom_point(size=1.0)+
    # scale_color_manual(values=c(rep("darkgray",6),"#8B0000","black"))+
    # scale_color_manual(values=c(rep("darkgray",5),"#8B0000","black"))+
    scale_color_manual(values=c(rep("lightgray",5), rep("#A23232",1),rep("#610000",1)))+
    # scale_color_manual(values=c(rep("lightgray",5),"#36648B","#8B0000","black"))+
    # scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    # expand_limits(y = 0)+
    # expand_limits(x= c(0,length(levels(plot_data$month_name)) + 1.25))+
    expand_limits(x= c(1,length(levels(plot_data %>% filter(month_id<=cutoff) %>% select(month_name))) + 13))+
    theme_classic()+
    # scale_x_continuous( breaks=seq(1,12,by=1))+
    # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo_cum %>% filter(PM<=PM_max) %>% select(cumul_pubs))+2000),by=2500))+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.text.x =element_text(size = 10))+
    theme(axis.title.y = element_text(size = 16))+
    theme(axis.title.x =element_text(size = 16))+
    theme(legend.position="none")+
    annotate(geom="text", 
             x=as.numeric((plot_data %>% filter(month_id==cutoff) %>% select(PM)))+0.55,
             y=max(plot_data %>% filter(PY==PY_max) %>% select(cumul_pubs))-4000,
             # label=paste("(", round(perc_change$perc_previous[PM_max+1]),"% from ",PY_max-1,")",sep=""),
             # label=paste(round(perc_change$perc_previous[PM_last_yr]),"% from ",PY_max-1,sep=""),
             label=paste(round(plot_data %>% filter(month_id==cutoff) %>% select(perc_previous)),"%",sep=""),
             color="black",
             size=6)+
    # annotate(geom="text", 
    #          x=PM_max+0.575,
    #          y=(max(plot_data %>% filter(PY==PY_max-1&PM==PM_max) %>% select(cumul_pubs))+4000),
    #          # label=paste("(", round(perc_change$perc_previous[PM_max+1]),"% from ",PY_max-1,")",sep=""),
    #          # label=paste(round(perc_change$perc_previous[PM_max+1]),"% from ",PY_max-1,sep=""),
    #          label=paste(round(as.numeric(plot_data %>% filter(PY==PY_max-1&PM==PM_max) %>% select(perc_previous))),"%",sep=""),
    #          # label=(round(perc_change %>% filter(PY==2025 & PM==6) %>% select(perc_previous))),
    #          color="black",
    #          size=7)+
    # annotate(geom="text", 
    #          # x=PM_max+0.32,
    #          x=PM_max+1.2,
    #          y=(max(perc_change %>% filter(PY==2025) %>% select(cumul_pubs))+3000),
    #          # y=(max(perc_change %>% filter(PY==2025) %>% select(cumul_pubs))-2000),
    #          # label=paste("(", round(perc_change$perc_previous[PM_max+1]),"% from ",PY_max-1,")",sep=""),
    #          # label=paste(round(perc_change$perc_previous[PM_max+1]),"% from ",PY_max-1,sep=""),
    #          label="} ",
    #          # label=(round(perc_change %>% filter(PY==2025 & PM==6) %>% select(perc_previous))),
    #          color="black",
    #          size=10)+
    # annotate(geom="text", x=PM_max+0.5,
    #          y=(max(perc_change %>% filter(PY==2025) %>% select(cumul_pubs))-2500),
    #          label=paste("(", round(perc_change_avg$perc_mean),"% from 2019-2024 avg.)",sep=""),
    #          # label=(round(perc_change %>% filter(PY==2025 & PM==6) %>% select(perc_previous))),
    #          color="black",
    #          size=5)+
    # scale_y_continuous(expand = c(0, 0), n.breaks = 24, limits = c(0, max(pubs_mo_cum %>% filter(PM<=PM_max) %>% select(cumul_pubs))+1500))+
    # scale_y_continuous(expand = c(0, 0), n.breaks = 24, limits = c(0, max(pubs_mo_cum %>% select(cumul_pubs))+1500))+
    scale_y_continuous(n.breaks=10,
                       limits = c(round(min(pubs_mo_cum %>% select(cumul_pubs))-1000,digits=-4), round(max(pubs_mo_cum %>% select(cumul_pubs))+1000,digits=-4)), 
                       # breaks = seq(round(min(pubs_mo_cum %>% select(cumul_pubs))-1000,digits=-4, round(max(pubs_mo_cum %>% select(cumul_pubs))+1000,digits=-4)), by = 5000)
                       )+
    # scale_y_continuous(expand = c(0, 0), 
    #                    limits = c(0, round(max(pubs_mo_cum %>% select(cumul_pubs))+1500,digits=-4)), 
    #                    breaks = seq(0, round(max(pubs_mo_cum %>% select(cumul_pubs))+1500,digits=-4), by = 5000)
    # )+
    # geom_segment(aes(xend=PM_max+.05, 
    #                  yend = (max(perc_change %>% filter(PY==2025) %>% select(cumul_pubs))),
    #                  x = PM_max+.05, 
    #                  y = (max(perc_change %>% filter(PY==2024) %>% select(cumul_pubs)))),
    #                  linetype="dotted",
    #              colour = "darkgray",
    #              arrow = arrow(angle = 20, length = unit(0.1, "inches"),
    #                                  ends = "last", type = "closed")
    #              )+
    geom_label(aes(label = label), 
               # position ="jitter",
               nudge_y = 1.3, 
               nudge_x = .55, 
               size = 3,
               fill=NA,
               border.color = "white"
               # label.size = unit(0,"mm")
    )  
  # +
  #   theme(plot.background = element_rect(color = 1,
  #                                        size = 0),
  #         plot.margin = margin(t = 20,  # Top margin
  #                              r = 25,  # Right margin
  #                              b = 20,  # Bottom margin
  #                              l = 20)  # Left margin
  # )
  # 
   
  return(list(plot_data,perc_change,pubs_mo_cum_fig))
}