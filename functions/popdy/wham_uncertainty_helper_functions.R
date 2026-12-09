

##################################### Helper functions 
calcsd<- function(CV){sqrt(log(CV*CV+1))}

# from PDB-COLLABORATIONS
calc.uncertainty <- function(log.est = NULL,
                             log.se = NULL){
  result <- cbind(log.est, log.se) %>% as.data.frame() %>%
    mutate( est = exp(log.est),
            se = exp(log.se),
            CV = sqrt(exp(log.se*log.se)-1),
            lo_95 = exp(log.est - qnorm(0.975)*log.se), # 95% CI
            hi_95 = exp(log.est + qnorm(0.975)*log.se),
            lo_90 = exp(log.est - qnorm(0.95)*log.se), # 90% CI, needed for Mohn's rho adjustment
            hi_90 = exp(log.est + qnorm(0.95)*log.se)) 
  
  # %>%select(est, se, CV, lo_90, hi_90, lo_95, hi_95)
  
  return(result)
}
