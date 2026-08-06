focal_n_decline_bar_facets <- function(focal_n_decline_first, PY_max) {
  
  library(tidyverse)
  library(patchwork)
  
  
  
  
    fig_data<-focal_n_decline_first %>% 
    # filter(PY>2019) %>% 
      filter(PY>2020) %>% 
      mutate(PY=as.factor(PY)) %>% 
      mutate(agency=str_to_upper(agency)) 
    # %>% 
      # mutate(agency=case_when(
      #   agency == "NIH"~"(A) NIH",
      #   agency == "NOAA"~"(B) Dept Health & Human Services",
      #   agency == "VA"~"(C) Dept Veterans Affairs",
      #   agency == "DOD"~"(D) Dept Defense",
      #   agency == "USDA"~"(E) Dept Agriculture",
      #   agency == "Commerce"~"(F) Dept Commerce",
      #   agency == "Interior"~"(G) Dept Interior",
      #   agency == "NASA"~"(H) NASA",
      #   # agency == "Smithsonian"~"(I) Smithsonian",
      #   agency == "NSF"~"National Science Foundation",
      #   agency == "EPA"~"Environmental Protection Agency",
      #   agency == "DOJ"~"Justice",
      #   agency == "DOT"~"Transportation",
      #   agency == "HUD"~"Housing & Urban Development",
      #   agency == "DHS"~"Homeland Security",
      #   agency == "Other"~"Other federal units",
      #   .default = as.character(agency)
      # )
      # )
      # 
    
  
    

    
    
    order<-fig_data %>% group_by(agency) %>% 
      mutate(rank=sum(n)) %>% 
      slice_head(n=1) %>% 
      arrange(desc(rank)) %>% 
      mutate(agency = fct_reorder(agency, rank)) %>%
      select(agency)
    
  
  # only_feds

  feds_fig<- fig_data %>%
        ggplot(aes(x=PY, 
               y=perc_previous,
               # group=PY,
               color=PY,
               fill=PY))+
    
    labs(x = "Year", size=7)+
    labs(y = "Percent change in productivity", size=5)+
    geom_bar(stat="identity", color="black")+
    scale_fill_manual(values=c(rep("#36648B",4),rep("#8B0000",2)))+
    # scale_fill_manual(values=c("#8B0000",rep("#36648B",4),"#8B0000"))+
    geom_text(aes(label=n), position=position_dodge(width=0.9), color="black", size = 3)+
    
    facet_wrap(~factor(agency, c(as.vector(order$agency))),
               ncol = 2, 
               scales = "fixed",
               axes="all")+
    scale_y_continuous(breaks = scales::breaks_pretty(n=8))+
    # scale_y_continuous(expand = c(0, 0),breaks = scales::breaks_pretty(n=8))+ 
    theme(panel.spacing = unit(0.5, "cm", data = NULL))+
    
    theme_classic()+
    geom_hline(yintercept = 0)+
    theme(axis.text.y = element_text(size = 8))+
    theme(axis.title.y = element_text(size = 16))+
    # theme(axis.title.y = element_blank())+
    theme(axis.title.x =element_text(size = 16))+
    theme(axis.text.x =element_text(size = 8,angle = 45, vjust = 1, hjust=1))+
    # theme(axis.title.x = element_blank())+
    # theme(axis.text.x = element_blank())+
    theme(strip.text.x = element_text(face = "bold",hjust = 0,size=6))+ #hjust makes it flush left in strip instead of default center
    theme(strip.background.x = element_rect(fill = "white", color = "white", linetype = "solid", linewidth = 0))+
    theme(
      strip.placement = "outside")+
    theme(legend.position="none")+
    scale_y_continuous(n.breaks = 15, limits = c(min(fig_data$perc_previous)-1.5, max(fig_data$perc_previous)+1.5))+
    # ggtitle('(A) Federally affiliated first author' )+
    theme(plot.title=element_text(face='bold'))
  
    
    
  return(feds_fig)
  
}
