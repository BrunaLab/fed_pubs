count_pubs_per_mo <- function(df) {
  
  month<-data.frame(month_name=month.abb,PM=seq(1:12)) %>% 
    mutate(month_name=as.factor(month_name)) 
  
  # 
  # source("code/count_pubs_per_mo.R")
  # # message("error check 3")
  
  pubs_mo<-df %>%
    group_by(PY,PM) %>%
    tally() %>%
    mutate(PM=as.numeric(PM),
           PY=as.numeric(PY)) %>% 
    arrange(PY, PM) %>% 
    ungroup() %>% 
    mutate(month=row_number()) %>% 
    left_join(month) %>% 
    mutate(month_name=reorder(month_name,PM)) %>% 
    group_by(PY,PM) %>% 
    # filter(PY!=PY_max| PM<=PM_max) %>% 
    # filter(PY!=PY_max) %>% 
    arrange(desc(PY),PM) %>%
    group_by(PY) %>%
    mutate(cumul_pubs=cumsum(n)) %>% 
    arrange(desc(PY))
  
  
  pubs_mo<-pubs_mo %>%
    # filter(PM==PM_max)%>%
    arrange(PM,desc(PY)) %>% 
    ungroup() %>% 
    group_by(PM) %>% 
    mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
    mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>%
    mutate(perc_previous=round(perc_previous,2))
  
  
  pubs_mo<-pubs_mo %>%
    mutate(PY=as.character(PY))
  
  
  prior_yrs_avg<-pubs_mo %>%
    filter(PY<PY_max) %>% 
    group_by(PM,month_name) %>%
    summarize(n=mean(n)) %>%
    ungroup() %>% 
    mutate(cumul_pubs=cumsum(n)) %>%
    mutate(PY="Avg. (2020-2025)") %>% 
    ungroup()
  
  pubs_mo<-bind_rows(pubs_mo,prior_yrs_avg) %>%
    arrange(desc(PY)) |> 
    ungroup() 
  
    return(pubs_mo)
  }