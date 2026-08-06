pubs_per_month <- function(pubs_mo) {
  
  fig_data<-pubs_mo |> 
    filter(!is.na(month)) |> 
    ungroup() |> 
    select(PY,PM,n,month,month_name) |> 
    group_by(PY) |> 
    mutate(label=if_else(PM==max(PM),PY,NA))
  
  library(gghighlight)
  library(ggrepel)
  pubs_mo_fig<- fig_data |>  
    
    filter(!is.na(month)) |> 
    # filter(PY<PY_max+1) %>% 
    mutate(PY=as.factor(PY)) %>%
    ggplot(aes(x=month_name, y=n,group=PY,color=PY,label=label)) +
    geom_line() + 
    geom_text_repel(
      nudge_x =if_else(fig_data$label=="2026"|fig_data$label=="2025",0.55,1.14),  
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
    labs(x = "Month", size=5)+
    labs(y = "No. of Publications Indexed")+
    scale_color_manual(values=c(rep("lightgray",5),"#8B0000","#8B0000"))+
    # geom_point(aes(shape=PY))+
    geom_point()+
    expand_limits(y = 0)+
    theme_classic()+
    # scale_x_continuous( breaks=seq(1,12,by=1))+
    # scale_y_continuous(expand = c(0, 0), breaks=seq(0,(max(pubs_mo %>% select(n))+5000),by=2500))+
    theme(axis.text.y = element_text(size = 12))+
    theme(axis.text.x =element_text(size = 12))+
    theme(axis.title.y = element_text(size = 14))+
    theme(axis.title.x =element_text(size = 14))+
    theme(legend.position="none")+
    scale_y_continuous(expand = c(0, 0), n.breaks = 20, limits = c(0, max(pubs_mo %>% select(n))+500))+
    scale_x_discrete(
      expand = expansion(mult = c(0.06,0.15))
    )
  # +
    # geom_label(aes(label = label), 
    #            position ="jitter",
    #            # nudge_y = 1.3,
    #            # nudge_x = 2.9,
    #            size = 3,
    #            fill=NA,
    #            border.color = "white")
  # ,
  #              label.size = unit(0,"mm")
    
  pubs_mo_fig
  # +
  #   gghighlight(PY == "2024" | PY=="2025"| PY=="2026", unhighlighted_params = list(colour = "lightgray"))
  
  return(pubs_mo_fig)
}
