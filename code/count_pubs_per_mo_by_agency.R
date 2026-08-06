count_pubs_per_mo_by_agency <- function(df) {
  
  month<-data.frame(month_name=month.abb,PM=seq(1:12)) %>% 
    mutate(month_name=as.factor(month_name)) 
  
  # 
  # source("code/count_pubs_per_mo.R")
  # # message("error check 3")
  
  
  PY <- seq(2020, 2026)
  agency_primary<-df %>% 
    select(agency_primary) %>% 
    distinct()
  
  
  month<-data.frame(month_name=month.abb,PM=seq(1:12)) %>% 
    mutate(month_name=as.factor(month_name)) 
  month <- expand_grid(month, PY,agency_primary) 
  
  pubs_mo_agency <-
    df %>%
    # filter(agency_primary %in% tolower(agency_subset)) %>%
    group_by(agency_primary,PM,PY) %>% 
    # filter(month_id<cutoff) %>% 
    # group_by(agency_primary, PY) %>%
    tally() %>% 
    ungroup() %>% 
    full_join(month,by=c("PY","PM","agency_primary")) %>% 
    replace_na(list(n = 0)) %>% 
    arrange(PY,PM) %>% 
    group_by(agency_primary) %>% 
    mutate(month=row_number()) %>% 
    ungroup() %>% 
    arrange(agency_primary,PY,PM) %>% 
    group_by(agency_primary,PY) %>% 
    mutate(cumul_pubs=cumsum(n)) %>% 
    ungroup() %>% 
    arrange(agency_primary,PM,desc(PY))  %>%
    group_by(agency_primary,PM) %>% 
    mutate(change_n = (cumul_pubs - lead(cumul_pubs))) %>%
    mutate(perc_previous = ((change_n) / lead(cumul_pubs)) * 100) %>%
    arrange(agency_primary,desc(PY),desc(PM)) 
  
  pubs_mo_agency<-pubs_mo_agency %>%
    mutate(PY=as.character(PY))
  
 
  prior_yrs_avg<-pubs_mo_agency %>%
    filter(PY<PY_max) %>%
    group_by(agency_primary,PM,month_name) %>%
    summarize(n=mean(n)) %>%
    ungroup() %>%
    group_by(agency_primary) %>% 
    mutate(cumul_pubs=cumsum(n)) %>%
    mutate(PY="Avg. (2020-2025)") %>%
    ungroup()
  # 
  pubs_mo_agency<-bind_rows(pubs_mo_agency,prior_yrs_avg) %>%
    arrange(agency_primary,desc(PY),desc(PM))
  # 
    return(pubs_mo_agency)
  }