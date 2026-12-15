pubs_per_month_cumulative_multipanel <- function(dataset_1,dataset_2,dataset_3,PY_max,cutoff) {
  # 
  # dataset_1<-papers_dataset
  # dataset_2<-papers_with_only_feds
  # dataset_3<-papers_df_fed_anywhere
  # df<-papers_dataset
  # df<-papers_with_only_feds
  # df<-papers_df_fed_anywhere
  library(tidyverse)
  library(gghighlight)
  library(ggrepel)
  # library(gridExtra)
  library(patchwork)


    source("code/count_pubs_per_mo.R")

  
  # 84 = 12 2026
  # 83 = 11 2026
  # 82 = 10 2026
  # 81 = 9 2026
  # 80 = 8 2026
  # 79 = 7 2026
  # 78 = 6 2026
  # 77 = 5 2026
  
  plot_data_1<-count_pubs_per_mo(dataset_1) %>% # first author feds
    filter(!is.na(month)) |> 
    ungroup() |> 
    select(PY,PM,n,month,month_name,cumul_pubs,perc_previous) |> 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM),PY,NA)) |> 
    ungroup()
  plot_data_2<-count_pubs_per_mo(dataset_2) %>%  # only feds
    filter(!is.na(month)) |> 
    ungroup() |> 
    select(PY,PM,n,month,month_name,cumul_pubs,perc_previous) |> 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM),PY,NA)) |> 
    ungroup()
  plot_data_3<-count_pubs_per_mo(dataset_3) %>% 
    filter(!is.na(month)) |> 
    ungroup() |> 
    select(PY,PM,n,month,month_name,cumul_pubs,perc_previous) |> 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM),PY,NA)) |> 
    ungroup()# feds anywhere
  

  # this will help place the percent loss in most recent year

  PM_last_yr<-plot_data_1 |>
    filter(month==cutoff) |>
    select(PM)
  PM_last_yr<-as.numeric(PM_last_yr$PM)
  
  
  
  
  
  lag_data<-read_csv("data_clean/lag_test/summary_lag_data.csv")
  
  
  
  error_bar<-lag_data |> 
    filter(search_month==PM_last_yr) |> 
    filter(DT=="all categories") |> 
    summarize(bar_val=mean(perc_missing))
  
#     
#     
#   
# # BIND THEM UP ------------------------------------------------------------
# 
  
  all_fig<- plot_data_2 %>% 
    ggplot(aes(x=month_name, 
               y=cumul_pubs,
               group=PY,
               color=PY,
               linetype=PY,
               label=label))+
    labs(x = "Month", size=7)+
    labs(y = "No. of Publications", size=7)+
    # geom_line(linewidth = 1) + 
    geom_line(linewidth = if_else(plot_data_2$PY == "Avg. (2020-2025)",0.75,0.75)) + 
    geom_point(size=1.0)+
    geom_text_repel(
      nudge_x =if_else(plot_data_2$label=="2026"|plot_data_2$label=="2025",0.35,1.1),  
      nudge_y =if_else(plot_data_2$label=="2026"|plot_data_2$label=="2025",-0.2,0),  
      # nudge_x =0.35,  
      # force             = 0.5,
      direction         = "y",
      # segment.size      = 0.2,
      # segment.curvature = -0.6,
      # segment.angle     = 45,
      # segment.ncp       = 2,
      # segment.square    = FALSE,
      # segment.inflect   = TRUE
      hjust = "right",
      size = 3,
      segment.linetype = if_else(plot_data_2$PY=="2026"|plot_data_2$PY=="2025",
                                 0,
                                 2)
    ) +
    # scale_linetype_manual(values = c(rep("solid", 5),"solid", "solid", "longdash"))+
    scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
    scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    expand_limits(x= c(1,length(levels(plot_data_2 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
    theme_classic()+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.title.y = element_blank())+
    theme(axis.title.x =element_text(size = 10))+
    theme(axis.text.x =element_text(size = 10))+
    theme(legend.position="none")+
    scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_2 %>% select(cumul_pubs))*1.1))+
    annotate(geom="text",
             # x=PM_max+0.32,
             # x= PM_max+2.3,
             # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
             # x=PM_last_yr+0.6,
             x=PM_last_yr,
             y=(max(plot_data_2 %>% filter(PY==PY_max) %>% select(cumul_pubs))*.5), # for pubs with only feds
             label=paste(round(plot_data_2 %>% filter(PY==PY_max&PM==PM_last_yr) %>% select(perc_previous)),"%",sep=""),
             color="black",
             size=3)+
    geom_segment(aes(x = PM_last_yr-1, 
                     y = as.numeric(plot_data_2 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr-1) |> select(cumul_pubs)), 
                     xend = PM_last_yr, 
                     yend =  as.numeric(plot_data_2 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100)))
    ),colour = "darkred",
    linejoin = "round",
    lineend = "butt",
    inherit.aes = FALSE
    )+
    geom_point(aes(x = PM_last_yr, y = as.numeric(plot_data_2 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100)))), size = 1, color = "darkred") +
    ggtitle('(A) All authors federally affiliated')+
    theme(plot.title=element_text(face='bold',size=10))+
    scale_x_discrete(
      expand = expansion(mult = c(0.06,0.15))
    )
  
  
  
  first_fig <- plot_data_1 %>% 
    ggplot(aes(x=month_name, 
               y=cumul_pubs,
               group=PY,
               color=PY,
               linetype=PY,
               label=label))+
    labs(x = "Month", size=7)+
    labs(y = "No. of Publications", size=7)+
    geom_line(linewidth = if_else(plot_data_1$PY == "Avg. (2020-2025)",0.75,0.75)) + 
    geom_point(size=1.0)+
    geom_text_repel(
      nudge_x =if_else(plot_data_1$label=="2026"|plot_data_1$label=="2025",0.0,1.1),  
      nudge_y =if_else(plot_data_1$label=="2026"|plot_data_1$label=="2025",-0.2,0),  
      # nudge_x =0.35,  
      # force             = 0.5,
      direction         = "y",
      # segment.size      = 0.2,
      # segment.curvature = -0.6,
      # segment.angle     = 45,
      # segment.ncp       = 2,
      # segment.square    = FALSE,
      # segment.inflect   = TRUE
      hjust = "right",
      size = 3,
      segment.linetype = if_else(plot_data_1$PY=="2026"|plot_data_1$PY=="2025",
                                 0,
                                 2)
    ) +
    
    scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
    scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    expand_limits(x= c(1,length(levels(plot_data_1 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
    theme_classic()+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.title.y = element_blank())+
    theme(axis.title.x =element_text(size = 10))+
    theme(axis.text.x =element_text(size = 10))+
    theme(legend.position="none")+
    scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_1 %>% select(cumul_pubs))*1.1))+
    annotate(geom="text",
             # x=PM_max+0.32,
             # x= PM_max+2.3,
             # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
             # x=PM_last_yr+0.6,
             x=PM_last_yr,
             y=(max(plot_data_1 %>% filter(PY==PY_max) %>% select(cumul_pubs))*.6), # for pubs with only feds
             label=paste(round(plot_data_1 %>% filter(PY==PY_max&PM==PM_last_yr) %>% select(perc_previous)),"%",sep=""),
             color="black",
             size=3)+
    geom_segment(aes(x = PM_last_yr-1, 
                     y = as.numeric(plot_data_1 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr-1) |> select(cumul_pubs)), 
                     xend = PM_last_yr, 
                     yend =  as.numeric(plot_data_1 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100))
                     )),
                 colour = "darkred",
    linejoin = "round",
    lineend = "butt",
    inherit.aes = FALSE
    )+
    geom_point(aes(x = PM_last_yr, y = as.numeric(plot_data_1 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100)))), size = 1, color = "darkred") +
    ggtitle('(B) First author federally affiliated' )+
    theme(plot.title=element_text(face='bold',size=10))+
    scale_x_discrete(
      expand = expansion(mult = c(0.06,0.15))
    )
  
  
  any_fig<- plot_data_3 %>% 
    ggplot(aes(x=month_name, 
               y=cumul_pubs,
               group=PY,
               color=PY,
               linetype=PY,
               label=label))+
    labs(x = "Month", size=7)+
    labs(y = "No. of Publications", size=7)+
    # geom_line(linewidth = 1) + 
    geom_line(linewidth = if_else(plot_data_3$PY == "Avg. (2020-2025)",0.75,0.75)) + 
    geom_point(size=1.0)+
    geom_text_repel(
      nudge_x =if_else(plot_data_3$label=="2026"|plot_data_3$label=="2025",0.35,1.1),  
      nudge_y =if_else(plot_data_3$label=="2026"|plot_data_3$label=="2025",-0.2,0),  
      # nudge_x =0.35,  
      # force             = 0.5,
      direction         = "y",
      # segment.size      = 0.2,
      # segment.curvature = -0.6,
      # segment.angle     = 45,
      # segment.ncp       = 2,
      # segment.square    = FALSE,
      # segment.inflect   = TRUE
      hjust = "right",
      size = 3,
      segment.linetype = if_else(plot_data_3$PY=="2026"|plot_data_3$PY=="2025",
                                 0,
                                 2)
    ) +
    
    scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
    scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
    
    expand_limits(x= c(1,length(levels(plot_data_3 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
    theme_classic()+
    theme(axis.text.y = element_text(size = 10))+
    theme(axis.title.y = element_blank())+
    
    theme(axis.title.x =element_text(size = 10))+
    theme(axis.text.x =element_text(size = 10))+
    theme(legend.position="none")+
    
    scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_3 %>% select(cumul_pubs))*1.1))+
    geom_segment(aes(x = PM_last_yr-1, 
                     y = as.numeric(plot_data_3 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr-1) |> select(cumul_pubs)), 
                     xend = PM_last_yr, 
                     yend =  as.numeric(plot_data_3 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100))
                                        
    )
    ),colour = "darkred",
    linejoin = "round",
    lineend = "butt",
    inherit.aes = FALSE
    )+
    geom_point(aes(x = PM_last_yr, y = as.numeric(plot_data_3 %>% filter(PY==PY_max)%>% filter(PM==PM_last_yr) |> select(cumul_pubs) *(1+(error_bar/100)))), size = 1, color = "darkred") +
    annotate(geom="text",
             # x=PM_max+0.32,
             # x= PM_max+2.3,
             # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
             # x=PM_last_yr+0.6,
             x=PM_last_yr,
             y=(max(plot_data_3 %>% filter(PY==PY_max) %>% select(cumul_pubs))*.6), # for pubs with only feds
             label=paste(round(plot_data_3 %>% filter(PY==PY_max&PM==PM_last_yr) %>% select(perc_previous)),"%",sep=""),
             color="black",
             size=3)+
   
    ggtitle('(C) Any author federally affiliated' )+
    theme(plot.title=element_text(face='bold',size=10))+
    scale_x_discrete(
      expand = expansion(mult = c(0.06,0.15))
    )
  
  
  
  # BIND THEM UP ------------------------------------------------------------
  
  # pubs_mo_cum_fig<-grid.arrange(p1, p2, ncol = 1)
  
  # pubs_mo_cum_fig<- all_fig/first_fig/any_fig
  pubs_mo_cum_fig<- all_fig/first_fig
  # pubs_mo_cum_fig<- p2/p1
  # pubs_mo_cum_fig<- p2+p1+p3
  # pubs_mo_cum_fig<- p2+p1
  # +
  #   plot_annotation(tag_levels = 'A')
  
  # RETURN FROM FUNCTION ----------------------------------------------------

  
  
  
  return(list(plot_data_1,plot_data_2,plot_data_3,pubs_mo_cum_fig,all_fig,first_fig,any_fig))
  
  
  
  
  
  
  
}


