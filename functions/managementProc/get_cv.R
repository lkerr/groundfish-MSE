#function to get CV for P* 
# Can use user-input, projected or terminal CV around  SSB
# default: mproc setting if this is a number, otherwise use the projected cv, only use terminal cv if specified in mproc


get_cv <- function(setting, mod, mod.proj, inflate = FALSE, ny){
  
  ##### User-specified value, if the mproc setting is a number
  num <- is.numeric(setting)
  term <- "terminal" %in% tolower(setting)
  
  if(num){cv <- setting} else{
    
    ##### Estimated CV from a wham model
    m <- if(term){mod} else{mod.proj}  # which wham model, based on mproc setting
    m_est <- as.list(m$sdrep, what = "Est", report = TRUE)
    m_sd <- as.list(m$sdrep, what = "Std", report = TRUE)
    m_ssb <- calc.uncertainty(log.est = m_est$log_SSB_all, log.se = m_sd$log_SSB_all) %>%
      mutate(year = m$years_full, .before = everything())
    
    cv <- m_ssb %>% pull(CV) %>% tail(1) # last cv around ssb, will be terminal or projected depending on model
  }
  
  if(inflate & (num|term)){cv <- cv * (1.09^ny)}
  
  return(cv)
}
