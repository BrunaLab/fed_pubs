pubs_per_month <- function(pubs_mo, PY_max) {
  
  
  fig_data<-pubs_mo |> 
    filter(!is.na(month)) |> 
    ungroup() |> 
    select(PY,PM,n,month,month_name) |> 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM),PY,NA))
  
  library(gghighlight)
  library(ggrepel)
  
  
  library(gghighlight)
  pubs_mo_fig<-fig_data %>% 
    filter(PY<PY_max+1) %>%
    mutate(label = if_else(PM == max(PM), as.character(PY), NA_character_)) %>% 
    mutate(label = if_else(PY == "avg", NA, as.character(label))) %>% 
    mutate(PY=as.factor(PY)) %>%
    ggplot(aes(x=month_name, y=n,group=PY,color=PY,label=label)) +
    geom_text_repel(
      nudge_x =if_else(fig_data$label=="2026"|fig_data$label=="2025",0.35,0.35),  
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
      segment.linetype = if_else(fig_data$label=="2026"|fig_data$label=="2025",0,2)) + #,arrow = arrow(length = unit(0.015, "npc"
    # ggplot(aes(x=month_name, y=n,group=PY,color=PY)) +
    # scale_color_manual(values=c(rep("lightgray",5),"#36648B","#8B0000"))+
    scale_color_manual(values=c(rep("lightgray",5), rep("#A23232",1),rep("#610000",1)))+
    labs(x = "Month", size=5)+
    labs(y = "No. of Publications", size=5)+
    geom_line(aes(linetype = PY == "2026")) +
    scale_linetype_manual(values = c(`FALSE` = "solid", `TRUE` = "dashed"), guide = "none") +
    # scale_linetype_manual(values=c(0,1,1,1,1,1,2)) + 
    geom_point()+
    expand_limits(y = 0)+
    theme_classic()+
    # scale_x_continuous( breaks=seq(1,12,by=1))+
    scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
    theme(axis.text.y = element_text(size = 12))+
    theme(axis.text.x =element_text(size = 12))+
    theme(axis.title.y = element_text(size = 14))+
    theme(axis.title.x =element_text(size = 14))+
    theme(legend.position="none")+
    scale_x_discrete(labels=c(month))+
    scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))
    # scale_x_discrete(
    #   labels=c(month),
    #   expand = expansion(mult = c(0.06,0.15))
    # )
  # +
    # gghighlight(min(n) < 50)
    # gghighlight(PY == "2024" | PY=="2025"| PY=="2026",
    #             unhighlighted_params = list(colour = NULL)) 
    # geom_label(aes(label = label, nudge_x = 0.25, size = 3))
  # +
  #   
  #   # gghighlight(min(n) < 50)
  #   
  # 
  return(pubs_mo_fig)
}