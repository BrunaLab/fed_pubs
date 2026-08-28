pubs_per_month_cumulative_multipanel <- function(dataset_1,dataset_2,dataset_3,PY_max) {
  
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
  # 
  # 
  # count_cumul_pubs_per_month <- function(df) {

    source("code/count_pubs_per_mo.R")
    # plot_data<-count_pubs_per_mo(df)
  #   %>% 
  #     mutate(PY=as.character(PY))
  # 
  # 
  # prior_yrs_avg<-perc_change %>%
  #   filter(PY<PY_max) %>% 
  #   group_by(PM,month_name) %>%
  #   summarize(n=mean(n)) %>%
  #   ungroup() %>% 
  #   mutate(cumul_pubs=cumsum(n)) %>%
  #   mutate(PY="Avg. (2020-2025)") %>% 
  #   ungroup()
  # 
  # plot_data<-bind_rows(perc_change,prior_yrs_avg) %>%
  #   arrange(desc(PY)) 

  # 
  # final_yr<-pubs_mo_cum %>%
  #   filter(PY==PY_max)  # make final year for average 2025
  # 
  # 
  # 
  # 
  # final_month<-pubs_mo_cum |> 
  #   filter(month==cutoff) |> 
  #   ungroup() |> 
  #   select(month_name) |> 
  #   droplevels()
  # final_month<-as.character(final_month$month_name)
  # 
  # perc_change_final_mo<-perc_change %>% 
  #   filter(month_name==final_month) %>% 
  #   filter(PY==PY_max)
  # 
  # return(list(plot_data,perc_change,pubs_mo_cum))
  # 
  # }
  # 
  # dataset_1_cumulative<-count_cumul_pubs_per_month(dataset_1)
  # dataset_2_cumulative<-count_cumul_pubs_per_month(dataset_2)
  # dataset_3_cumulative<-count_cumul_pubs_per_month(dataset_3)
  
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
  # plot_data_1<-as.data.frame(dataset_1_cumulative[[1]])
  # plot_data_1<-as.data.frame(dataset_1_cumulative[[2]])
  # plot_data_1<-as.data.frame(dataset_1_cumulative[[3]])
  # 
  # plot_data_2<-as.data.frame(dataset_2_cumulative[[1]])
  # plot_data_2<-as.data.frame(dataset_2_cumulative[[2]])
  # plot_data_2<-as.data.frame(dataset_2_cumulative[[3]])
  # 
  # plot_data_3<-as.data.frame(dataset_3_cumulative[[1]])
  # plot_data_3<-as.data.frame(dataset_3_cumulative[[2]])
  # plot_data_3<-as.data.frame(dataset_3_cumulative[[3]])
  # 
  # 
  

  # this will help place the percent loss in most recent year

  PM_last_yr<-plot_data_1 |>
    filter(month==cutoff) |>
    select(PM)
  PM_last_yr<-as.numeric(PM_last_yr$PM)
  
#   # PUBS WITH AT LEAST 1 FED AUTHOR (ANY POSITION)
#   p3<- plot_data_3 %>% 
#     # group_by(PY) %>% 
#     # filter(month<=cutoff) %>% 
#     # mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
#     # mutate(label = if_else(PY == "Avg. (2020-2025)", NA, as.character(label))) %>% 
#     # mutate(label = if_else((PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"|PY == "2024"), NA, as.character(label))) %>% 
#     ggplot(aes(x=month_name, 
#                y=cumul_pubs,
#                group=PY,
#                color=PY,
#                linetype=PY,
#                label=label))+
#     labs(x = "Month", size=7)+
#     labs(y = "No. of Publications", size=7)+
#     # geom_line(linewidth = 1) + 
#     geom_line(linewidth = if_else(plot_data_3$PY == "Avg. (2020-2025)",0.75,0.75)) + 
#     geom_point(size=1.0)+
#     geom_text_repel(
#       # nudge_x =if_else(fig_data$label=="2026"|fig_data$label=="2025",0.55,1.14),  
#       nudge_x =0.35,  
#       # force             = 0.5,
#       direction         = "y",
#       # segment.size      = 0.2,
#       # segment.curvature = -0.6,
#       # segment.angle     = 45,
#       # segment.ncp       = 2,
#       # segment.square    = FALSE,
#       # segment.inflect   = TRUE
#       hjust = "right",
#       size = 3,
#       segment.linetype = if_else(fig_data$PY=="2026"|fig_data$PY=="2025",
#                                   0,
#                                   2)
#       ) +
#     # scale_color_manual(values=c(rep("darkgray",5),"#36648B", "#8B0000","#36648B"))+
#     # scale_linetype_manual(values = c(rep("solid", 5),"solid", "solid", "longdash"))+
#     scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
#     scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
#     # expand_limits(y = 0)+
#     # expand_limits(x= c(0,length(levels(plot_data_1$month_name)) + 1.25))+
#     expand_limits(x= c(1,length(levels(plot_data_3 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
#     theme_classic()+
#     # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(plot_data_1 %>% filter(month<=cutoff) %>% select(cumul_pubs))+2000),by=2500))+
#     theme(axis.text.y = element_text(size = 10))+
#     theme(axis.title.y = element_blank())+
#     # theme(axis.title.y = element_text(size = 16))+
#     theme(axis.title.x =element_text(size = 10))+
#     theme(axis.text.x =element_text(size = 10))+
#     # theme(axis.title.x = element_blank())+
#     # theme(axis.text.x = element_blank())+
#     theme(legend.position="none")+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          # x= PM_max+2.3,
#     #          # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#     #          x=PM_max-0.2,
#     #          y=(max(plot_data_3 %>% filter(PY==2025) %>% select(cumul_pubs))-5000), # for pubs with only feds
#     #          label=paste(round(plot_data_3 %>% filter(PY==PY_max-2) %>% select(perc_previous)),"%",sep=""),
#     #          color="black",
#     #          size=7)+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          # x= PM_max+2.3,
#     #          # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#     #          x=PM_max-0.2,
#     #          y=(max(plot_data_3 %>% filter(PY==2026) %>% select(cumul_pubs))-2000), # for pubs with only feds
#     #          label=paste(round(plot_data_3 %>% filter(PY==PY_max-2) %>% select(perc_previous)),"%",sep=""),
#     #          color="black",
#     #          size=7)+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          x=PM_max+1.2,
#     #          y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # fed 1st authors 
#     #          label="} ",
#     #          color="black",
#     #          size=10)+
#     # scale_y_continuous(expand = c(0, 0), n.breaks = 24, limits = c(0, max(plot_data_1 %>% select(cumul_pubs))+1500))+
#     # scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_3 %>% select(cumul_pubs))+1500))+
#     scale_y_continuous(n.breaks = 20, limits = c(min(plot_data_3 %>% select(cumul_pubs))-10000, max(plot_data_3 %>% select(cumul_pubs))+1000))+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          # x= PM_max+2.3,
#     #          # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#     #          x=PM_max-0.2,
#     #          y=(max(plot_data_3 %>% filter(PY==PY_max-1) %>% select(cumul_pubs))-4500), # for pubs with only feds
#     #          label=paste(round(plot_data_1 %>% filter(PY==PY_max-2) %>% select(perc_previous)),"%",sep=""),
#     #          color="black",
#     #          size=7)+
#     annotate(geom="text",
#              # x=PM_max+0.32,
#              # x= PM_max+2.3,
#              # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#              # x=PM_last_yr+0.6,
#              x=PM_last_yr+0.27,
#              y=(max(plot_data_3 %>% filter(PY==PY_max) %>% select(cumul_pubs))*.6), # for pubs with only feds
#              label=paste(round(plot_data_3 %>% filter(PY==PY_max&PM==PM_last_yr) %>% select(perc_previous)),"%",sep=""),
#              color="black",
#              size=3)+
#     # geom_label(aes(label = label), 
#     #            # position ="jitter",
#     #            nudge_y = 1.3, 
#     #            nudge_x = .55, 
#     #            size = 3,
#     #            fill=NA,
#     #            border.color = "white"
#     #            # label.size = unit(0,"mm")
#     # ) +
#     ggtitle('(C) Any author federally affiliated' )+
#     theme(plot.title=element_text(face='bold',size=10))+
#     scale_x_discrete(
#       expand = expansion(mult = c(0.06,0.15))
#     )
#   
#   
#   
# # FED FIRST AUTHOR (CO-AUTHORS FED AND NON-FED) ---------------------------
# 
#     p1<-plot_data_1 %>% 
#     # filter(month<=cutoff) %>% 
#     group_by(PY) %>% 
#     mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
#     mutate(label = if_else(PY == "Avg. (2020-2025)", NA, as.character(label))) %>% 
#     mutate(label = if_else((PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"|PY == "2024"), NA, as.character(label))) %>% 
#     ggplot(aes(x=PM, 
#                y=cumul_pubs,
#                group=PY,
#                color=PY,
#                linetype=PY))+
#     labs(x = "Month", size=7)+
#     labs(y = "No. of Publications", size=7)+
#     # geom_line(linewidth = 1) + 
#     geom_line(linewidth = if_else(plot_data_1$PY == "Avg. (2020-2025)",0.75,0.75)) + 
#     geom_point(size=1.0)+
#     # scale_color_manual(values=c(rep("darkgray",5),"#36648B", "#8B0000","#36648B"))+
#     # scale_linetype_manual(values = c(rep("solid", 5),"solid", "solid", "longdash"))+
#     scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
#     # scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
#     # expand_limits(y = 0)+
#     # expand_limits(x= c(0,length(levels(plot_data_1$month_name)) + 1.25))+
#     expand_limits(x= c(1,length(levels(plot_data_1 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
#     theme_classic()+
#     # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(plot_data_1 %>% filter(month<=cutoff) %>% select(cumul_pubs))+2000),by=2500))+
#     theme(axis.text.y = element_text(size = 10))+
#     # theme(axis.text.x = element_text(size = 10))+
#     # theme(axis.title.y = element_text(size = 16,vjust = 1.5))+
#     theme(axis.title.y = element_blank())+
#     # theme(axis.title.x =element_text(size = 16))+
#     # theme(axis.title.x = element_blank())+
#     # theme(axis.text.x = element_blank())+
#     theme(legend.position="none")+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          # x= PM_max+2.3,
#     #          # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#     #          x=PM_max-0.2,
#     #          y=(max(plot_data_1 %>% filter(PY==PY_max-1) %>% select(cumul_pubs))-4000), # for pubs with only feds
#     #          label=paste(round(plot_data_1 %>% filter(PY==PY_max-1) %>% select(perc_previous)),"%",sep=""),
#     #          color="black",
#     #          size=7)+
#     annotate(geom="text",
#              # x=PM_max+0.32,
#              # x= PM_max+2.3,
#              # y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # 1st authors
#              x=PM_last_yr+1,
#              y=(max(plot_data_1 %>% filter(PY==PY_max) %>% select(cumul_pubs))*0.8), # for pubs with only feds
#              label=paste(round(plot_data_1 %>% filter(PY==PY_max&PM==PM_last_yr) %>%  select(perc_previous)),"%",sep=""),
#              color="black",
#              size=7)+
#     # annotate(geom="text", 
#     #          # x=PM_max+0.32,
#     #          x=PM_max+1.2,
#     #          y=(max(plot_data_1 %>% filter(PY==2025) %>% select(cumul_pubs))+2400), # fed 1st authors 
#     #          label="} ",
#     #          color="black",
#     #          size=10)+
#     # scale_y_continuous(expand = c(0, 0), n.breaks = 24, limits = c(0, max(plot_data_1 %>% select(cumul_pubs))+1500))+
#     # scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_1 %>% select(cumul_pubs))+1000))+
#     scale_y_continuous(n.breaks = 10, limits = c(min(plot_data_1 %>% select(cumul_pubs))-6000, max(plot_data_1 %>% select(cumul_pubs))+1000))+
#     geom_label(aes(label = label), 
#                # position ="jitter",
#                nudge_y = 1.3, 
#                nudge_x = .55, 
#                size = 3,
#                fill=NA,
#                border.color = "white"
#                # label.size = unit(0,"mm")
#                ) +
#     ggtitle('(B) First author federally affiliated' )+
#     theme(plot.title=element_text(face='bold',size=10))
#   
#   # +
#   #   theme(plot.background = element_rect(color = 1,
#   #                                        size = 0),
#   #         plot.margin = margin(t = 20,  # Top margin
#   #                        r = 25,  # Right margin
#   #                        b = 20,  # Bottom margin
#   #                        l = 20)  # Left margin
#   #         )
#   #   
# 
# # PUBS WITH ONLY FED AUTHORS ----------------------------------------------
# 
#     
#     
#     p2<-
#       plot_data_2 %>% 
#     group_by(PY) %>% 
#       # filter(month<=cutoff) %>% 
#       mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
#       mutate(label = if_else(PY == "Avg. (2020-2025)", NA, as.character(label))) %>% 
#       mutate(label = if_else((PY == "2019"|PY == "2020"|PY == "2021"|PY == "2022"|PY == "2023"|PY == "2024"), NA, as.character(label))) %>%
#       ggplot(aes(x=month_name, 
#                  y=cumul_pubs,
#                  group=PY,
#                  color=PY,
#                  linetype=PY))+
#       labs(x = "Month", size=3)+
#       labs(y = "No. of Publications", size=7)+
#     geom_line(linewidth = if_else(plot_data_2$PY == "Avg. (2020-2025)",0.75,0.75)) + 
#     geom_point(size=1.0)+
#     # scale_color_manual(values=c(rep("lightgray",5),"#36648B", "#8B0000","#36648B"))+
#     # scale_linetype_manual(values = c(rep("solid", 5),"solid", "solid", "longdash"))+
#     # scale_color_manual(values=c(rep("lightgray",6),"#8B0000","black"))+
#     scale_color_manual(values=c(rep("lightgray",5),rep("#8B0000",2),"black"))+
#     scale_linetype_manual(values = c(rep("solid", 6), "solid", "longdash"))+
#       # expand_limits(y = 0)+
#       # expand_limits(x= c(0,length(levels(plot_data_2$month_name)) + 1.25))+
#       expand_limits(x= c(1,length(levels(plot_data_2 %>% filter(month<=cutoff) %>% select(month_name))) + 13))+
#       theme_classic()+
#       # scale_x_continuous( breaks=seq(1,12,by=1))+
#       # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(plot_data_2 %>% filter(month<=cutoff) %>% select(cumul_pubs))+2000),by=2500))+
#       # theme(axis.title.x =element_text(size = 16))+
#       # theme(axis.text.x =element_text(size = 10))+
#     theme(axis.text.y = element_text(size = 10))+  
#     # theme(axis.title.y = element_blank())+
#     theme(axis.title.y = element_text(size = 16,vjust = 1.5))+
#       
#       theme(legend.position="none")+
#       # annotate(geom="text", 
#       #          # x=PM_max+0.32,
#       #          # x=PM_max+2.2,
#       #          x=PM_max-0.2,
#       #          y=(max(plot_data_2 %>% filter(PY==PY_max-1) %>% select(cumul_pubs))-1000), # for pubs with only feds
#       #          label=paste(round(plot_data_2 %>% filter(PY==PY_max-1) %>% select(perc_previous)),"%",sep=""),
#       #          color="black",
#       #          size=7)+
#     annotate(geom="text", 
#              # x=PM_max+0.32,
#              # x=PM_max+2.2,
#              x=PM_last_yr+1,
#              y=(max(plot_data_2 %>% filter(PY==PY_max) %>% select(cumul_pubs))*.8), # for pubs with only feds
#              label=paste(round(plot_data_2 %>% filter(PY==PY_max&PM==PM_last_yr) %>% select(perc_previous)),"%",sep=""),
#              color="black",
#              size=7)+
#       # annotate(geom="text", 
#       #          # x=PM_max+0.32,
#       #          x=PM_max+1.2,
#       #          y=(max(plot_data_2 %>% filter(PY==2025) %>% select(cumul_pubs))+1300), # pubs with only feds
#       #          label="} ",
#       #          color="black",
#       #          size=10)+
#       # scale_y_continuous(expand = c(0, 0), n.breaks = 24, limits = c(0, max(plot_data_2 %>% select(cumul_pubs))+1500))+
#       # scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_2 %>% select(cumul_pubs))+1500))+
#     scale_y_continuous(n.breaks = 10, limits = c(0, max(plot_data_2 %>% select(cumul_pubs))+1000))+
#     # scale_y_continuous(n.breaks = 10, limits = c(min(plot_data_2 %>% select(cumul_pubs))-1000, max(plot_data_2 %>% select(cumul_pubs))+1000))+
#       geom_label(aes(label = label), 
#                  # position ="jitter",
#                  nudge_y = 1.3, 
#                  nudge_x = .55, 
#                  size = 3,
#                  fill=NA,
#                  border.color = "white"
#                  # label.size = unit(0,"mm")
#       ) +
#     ggtitle('(A) All authors federally affiliated')+
#     
#     theme(plot.title=element_text(face='bold',size=10))
#   # +
#   #     theme(plot.background = element_rect(color = 1,
#   #                                          size = 0),
#   #           plot.margin = margin(t = 20,  # Top margin
#   #                                r = 25,  # Right margin
#   #                                b = 20,  # Bottom margin
#   #                                l = 20)  # Left margin
#   #     )
#     
#     
#   
# # BIND THEM UP ------------------------------------------------------------
# 
#     # pubs_mo_cum_fig<-grid.arrange(p1, p2, ncol = 1)
#   
#   # pubs_mo_cum_fig<- p2/p1/p3
#   pubs_mo_cum_fig<- p2/p1
#   # pubs_mo_cum_fig<- p2+p1+p3
#   # pubs_mo_cum_fig<- p2+p1
#   # +
#   #   plot_annotation(tag_levels = 'A')

  
  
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


