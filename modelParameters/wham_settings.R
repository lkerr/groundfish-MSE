#' @title Define WHAM model settings
#' 
#' @description The following script loads any specific wham settings for each stock. List names must match available stocks (check modelParameters/stockParameters for most up to date list), but stock order does not matter.
#' The following would run a wham model for stockName with all wham default settings used:
#' wham_settings$stockName = list(model_name = "modelName") 

# Set up storage object for list
wham_settings <- NULL

# GB cod example
wham_settings$codGB <- list(model_name = "codGB")

# GOM cod example using all default WHAM settings
wham_settings$codGOM <- list(model_name = "codGOM")


if(nfleet ==2){
  
  wham_settings$codWGOM <- list(model_name = "codWGOM",
                                
                                selectivity = list(model=c("age-specific","age-specific", "age-specific"), # selectivity for catch C, catch r, index
                                                   initial_pars=list(stock$codWGOM$selC,
                                                                     stock$codWGOM$selR,
                                                                     stock$codWGOM$selI),
                                                   fix_pars=list(which(stock$codWGOM$selC == 1),
                                                                 which(stock$codWGOM$selR == 1),
                                                                 #which(stock$codWGOM$selI == 1)
                                                                 c(1:9)
                                                   )),
                                recruit_model = 2,
                                
                                age_comp = "multinomial",
                                NAA_re = list(sigma = "rec+1", cor = "ar1_y", decouple_recruitment = FALSE),
                                
                                basic_info = list(bias_correct_BRPs = FALSE,
                                                  bias_correct_process = FALSE,
                                                  bias_correct_observation = FALSE,
                                                  fracyr_SSB = 0, 
                                                  fracyr_indices = 0.5)
  )
  
  
  
  wham_settings$blackseabassN <- list(model_name = "blackseabassN",
                                      
                                      selectivity = list(model=c("age-specific","age-specific", "age-specific"), # selectivity for catch C, catch r, index
                                                         initial_pars=list(stock$blackseabassN$selC,
                                                                           stock$blackseabassN$selR,
                                                                           stock$blackseabassN$selI),
                                                         fix_pars=list(which(stock$blackseabassN$selC == 1),
                                                                       which(stock$blackseabassN$selR == 1),
                                                                       c(1:8)
                                                         )),
                                      recruit_model = 2,
                                      
                                      age_comp = c("multinomial", "multinomial"),
                                      NAA_re = list(sigma = "rec+1", cor = "2dar1", decouple_recruitment = FALSE),
                                      
                                      basic_info = list(bias_correct_BRPs = FALSE,
                                                        bias_correct_process = FALSE,
                                                        bias_correct_observation = FALSE,
                                                        fracyr_SSB = 0, 
                                                        fracyr_indices = 0.5)
  )
  
  
  
  wham_settings$blackseabassS <- list(model_name = "blackseabassS",
                                      
                                      selectivity = list(model=c("age-specific","age-specific", "age-specific"), # selectivity for catch C, catch r, index
                                                         initial_pars=list(stock$blackseabassS$selC,
                                                                           stock$blackseabassS$selR,
                                                                           stock$blackseabassS$selI),
                                                         fix_pars=list(which(stock$blackseabassS$selC == 1),
                                                                       which(stock$blackseabassS$selR == 1),
                                                                       c(1:8)
                                                         )),
                                      recruit_model = 2,
                                      
                                      age_comp = "multinomial",
                                      NAA_re = list(sigma = "rec+1", cor = "2dar1", decouple_recruitment = FALSE),
                                      
                                      basic_info = list(bias_correct_BRPs = FALSE,
                                                        bias_correct_process = FALSE,
                                                        bias_correct_observation = FALSE,
                                                        fracyr_SSB = 0, 
                                                        fracyr_indices = 0.5))
                                      
  
  
  wham_settings$blackseabass <- list(model_name = "blackseabassN_S",
                                     # sel is com, rec, com, rec, index, index
                                     selectivity = list(model=c("age-specific","age-specific", "age-specific", 
                                                                "age-specific","age-specific", "age-specific"), 
                                                        initial_pars=list(stock$blackseabassN$selC,
                                                                          stock$blackseabassN$selR,
                                                                          stock$blackseabassS$selC,
                                                                          stock$blackseabassS$selR,
                                                                          
                                                                          stock$blackseabassN$selI,
                                                                          stock$blackseabassS$selI
                                                        ),
                                                        fix_pars=list(c(1:8), #which(stock$blackseabassN$selC == 1),
                                                                      c(1:8), #which(stock$blackseabassN$selR == 1),
                                                                      
                                                                      c(1:8), #which(stock$blackseabassS$selC == 1),
                                                                      c(1:8), #which(stock$blackseabassS$selR == 1),
                                                                      
                                                                      c(1:8),
                                                                      c(1:8)
                                                        )),
                                     recruit_model = 2,
                                     
                                     #age_comp = c("multinomial", "multinomial"),
                                     NAA_re = list(sigma = "rec+1", cor = "2dar1", decouple_recruitment = FALSE,
                                                   N1_model = rep("equilibrium", 2)),
                                     
                                     basic_info = list(bias_correct_BRPs = FALSE,
                                                       bias_correct_process = FALSE,
                                                       bias_correct_observation = FALSE,
                                                       fracyr_SSB = 0, 
                                                       fracyr_indices = 0.5,
                                                       n_stocks = 2L,
                                                       n_regions = 2L, 
                                                       region_names = c("North_r", "South_r"),
                                                       stock_names = c("North_s", "South_s"),
                                                       n_seasons = 1L,
                                                       spawn_regions = 1:2,
                                                       spawn_seasons= c(1,1) ))
}else{
  
  wham_settings$codWGOM <- list(model_name = "codWGOM",
                                
                                selectivity = list(model=c("age-specific","age-specific"), # selectivity for catch, index
                                                   initial_pars=list(stock$codWGOM$selC,
                                                                     stock$codWGOM$selI),
                                                   fix_pars=list(which(stock$codWGOM$selC==1),
                                                                 which(stock$codWGOM$selI ==1)
                                                   )),
                                
                                recruit_model = 2,
                                
                                NAA_re = list(sigma = "rec+1", cor = "2dar1"),
                                
                                basic_info = list(fracyr_SSB = 0, fracyr_indices = 0.5)
                                
  )
}


# haddockGB
# # Setting for the SDM-q linked model
# wham_settings$haddockGB <- list(model_name = "haddockGB_model",
#                                 ecov = list(label = "COG",
#                                             proces_model = "rw",
#                                             mean = matrix(SDManom$metricMean, ncol = 1),
#                                             logsigma = log(SDManom$SE),
#                                             year = matrix(SDManom$Year, ncol = 1),
#                                             lag = 0,
#                                             use_obs = matrix(1, ncol = 1, nrow = nrow(SDManom)),
#                                             where = "q",
#                                             indices = 1,
#                                             how = 1)) # Environmental covariate on spring survey catchability

# Model with no effect
wham_settings$haddockGB <- list(model_name = "haddockGB_model")

# pollock
wham_settings$pollock <- list(model_name = "pollock")

# yellowtailflounderGB
wham_settings$yellowtailflounderGB <- list(model_name = "YTflounderGB")
