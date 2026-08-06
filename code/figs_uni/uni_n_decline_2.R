uni_n_decline_2 <- function(uni_n_decline) {
  
  filter_mo<- uni_n_decline |> ungroup() |> filter(PY==max(PY)) |> filter(PM==max(PM)) |> select(PM) |> distinct() 
  
  
  uni_n_decline_2_fig<- uni_n_decline %>%
    # filter(uni!="other") %>% 
    # filter(PY<PY_max %>% 
    filter(PM<=as.numeric(filter_mo)) |> 
    ungroup() |> 
    group_by(PY) %>% 
      mutate(yr_total=sum(n)) %>% 
      mutate(uni = fct_reorder(uni, desc(n))) %>%
      mutate(PY=as.factor(PY)) %>% 
      drop_na() %>%
      # filter(author_position=="any") %>%
      # filter(PY == "2023"|PY == "2024"| PY == "2025") %>%
      ggplot(aes(x = PY, y = perc_previous, fill = PY)) +
      geom_bar(stat = "identity", position = "dodge") +
      scale_y_continuous(limits=c(-55,30),breaks = seq(-55,30,by=5))+
      labs(x = "Year", size=5)+
      labs(y = "Percent Change in Productivity from Previous Year", size=5)+
      # scale_fill_manual("legend",  values = c("#8B0000","#36648B","#36648B","#36648B","#36648B","#8B0000"))+
    scale_fill_manual("legend",  values = c("#36648B","#36648B","#36648B","#36648B","#8B0000","#8B0000"))+
      # scale_fill_manual("legend",  values = c("#36648B","#36648B","#8B0000"))+
      theme_classic() +
      theme(legend.position="none")+
      theme(axis.text.y = element_text(size = 12))+
      theme(axis.text.x =element_text(size = 12))+
      theme(axis.title.y = element_text(size = 14))+
      theme(axis.title.x =element_text(size = 14))+
      geom_hline(yintercept = 0) +
      facet_wrap(vars(uni),ncol = 3)+
      theme(strip.text = element_text(
        size = 10, color = "black"))
    # +
    #   gghighlight(PY==2025)
    
  return(uni_n_decline_2_fig)
  
}
