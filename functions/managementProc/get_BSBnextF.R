# The application of harvest control rules
#
# parmgt: a 1-row data frame of management parameters. The operational
#         component of parmgt for this function is the (1-row) column
#         "HCR". Options are:
#  
#  **constF**: The harvest control rule is simply a flat line, in other words no matter what in each year 
#F will be determined by the F reference point.
#
#  **simplethresh**: A simple threshold model. If the estimated SSB is larger than the SSB reference point
#then the advice will be fishing at the F reference point. If the estimated SSB is smaller than the SSB 
#reference point F will be 0.
#
#  **slide**: A sliding control rule.  Similer to simplethresh, except when the estimated SSB is lower 
#than the SSB reference point fishing is reduced though not all the way to zero. Instead, a line is drawn
#between [SSBRefPoint, FRefPoint] and [0, 0] and the advice is the value for F on that line at the 
#corresponding estimate of SSB.
#
#  **pstar**: The P* method. The aim of this HCR option is to avoid overfishing by accounting for 
#scientific uncertainty with a probabilistic approach. In this scenario, the P* approach (Prager & 
#Shertzer, 2010) is used to derive target catch. The P* method derives target catch as a low percentile of
#projected catch at the OFL, to allow for scientific uncertainty. The distribution of the catch at the OFL
#was assumed to follow a lognormal distribution with a CV of 1 (Wiedenmann et al., 2016). The target catch
#will correspond to a probability of overfishing no higher than 50% (P* <0.5) in accordance with the 
#National Standard 1 guidelines.
#
#  **step**: Step in fishing mortality. If the SSB decreased below the biomass threshold, this HCR uses a
#target F of 70% FMSY that has recently been applied to New England groundfish as a default Frebuild. If 
#the SSB never decreased below the biomass threshold or increased to over SSBMSY after dropping below the 
#biomass threshold, this HCR uses a target F at the F threshold. This alternative directly emulates an HCR
#used for some New England groundfish. 
#                        
# parpop: named ist of population parameters (vectors) needed for the 
#         simulation including selectivity (sel), weight-at-age (waa),
#         recruitment (R), maturity (mat) and natural mortality (M).
#         Natural mortality can be a vector or a scalar. Vectors have
#         one value per age class.
#         
# Rlast: a vector of length 2 representing the Fmsy and Bmsy reference points
#        that were used in the previous year of the simulation. The reason
#        for this is so you can evaluate management procedures that only
#        update reference points once every N number of years.
#        
# evalRP: True/False variable indicating whether reference points should
#         be evaluated at all -- if not then just use RPlast. 

get_BSBnextF <- function(parmgt, parpop, parenv, RPlast, evalRP, stockEnv){
  # A general application of national standard 1 reference points. There
  # are different ways to grab the F reference point and the B reference
  # point and those will be implemented in get_FBRP

  if(parmgt$ASSESSCLASS == 'CAA' || parmgt$ASSESSCLASS == 'ASAP' || parmgt$ASSESSCLASS == 'WHAM'){
    
    parpopF<-parpop
    
    if(stockEnv$stock1$pcom == stockEnv$stock2$pcom){
    pcom <- stockEnv$stock1$pcom
    prec <- 1 - pcom
    }else{stop("percent com/rec difers by stock, must be =")}
    
    
    parpopF$switch<-FALSE

########################################### Reference points and stock status  
  
    # Estimated F reference point. 
    Fref <- list(RPvalue = stockEnv$res[[1]]$FMSY)
    
    #Determine True F reference point
    parmgtT<-parmgt
    parpopT<-parpop
    
    parpopT$switch<-TRUE
    
    #Use OM values
    parpopT$J1N_1 <- stockEnv$stock1$J1N[1:(y-1),]
    parpopT$J1N_2 <- stockEnv$stock2$J1N[1:(y-1),]
    
    parpopT$selR_1 <- stockEnv$stock1$selR
    parpopT$selC_1 <- stockEnv$stock1$selC
    
    parpopT$selR_2 <- stockEnv$stock2$selR
    parpopT$selC_2 <- stockEnv$stock2$selC
    
    # if two fleets get the current proportion of com fishing
    styear <- fmyearIdx - stockEnv$stock1$ncaayear # same for both stocks
    # use full F and get four percentges
    F_full_pop_temp <- sum(stockEnv$stock1$F_full[styear:(y-1)] + stockEnv$stock2$F_full[styear:(y-1)])
    parpopT$pcom1.temp <- sum(stockEnv$stock1$comF_full[styear:(y-1)])/ F_full_pop_temp
    parpopT$pcom2.temp <- sum(stockEnv$stock2$comF_full[styear:(y-1)])/ F_full_pop_temp
    parpopT$prec1.temp <- sum(stockEnv$stock1$recF_full[styear:(y-1)])/ F_full_pop_temp
    parpopT$prec2.temp <- sum(stockEnv$stock2$recF_full[styear:(y-1)])/ F_full_pop_temp
    
    parpopT$pstock1 <- sum(stockEnv$stock1$J1N[styear:(y-1)]) / (sum(stockEnv$stock1$J1N[styear:(y-1)]) + sum(stockEnv$stock2$J1N[styear:(y-1)]))
    parpopT$pstock2 <- (1- parpopT$pstock1)
    
    parpopT$R_1<-stockEnv$stock1$R[1:(y-1)]
    parpopT$R_2<-stockEnv$stock2$R[1:(y-1)]
    
    stockEnvT<-stockEnv
    stockEnvT$R_mis<-FALSE

    FrefT <- get_FBRP(parmgt = parmgtT, parpop = parpopT, #calculate the true Fmsy
                     parenv = parenv, Rfun_lst = Rfun_BmsySim, 
                     stockEnv = stockEnvT)

    # if using forecast start the BMSY initial population at the equilibrium
    # FMSY level (before any temperature projections). This is consistent
    # with how the Fmsy is calculated.
    parpopUpdate <- parpopF
    parpopUpdateT <- parpopT
    if(parmgt$RFUN_NM == 'forecast'){
      parpopUpdate$J1N <- Fref$equiJ1N_MSY
    }
    
    #Estimate biomass reference point. If using WHAM assessment, use internal estimate 
    stockEnvT$R_mis<-TRUE
    Bref <- list(RPvalue = stockEnv$res[[1]]$SSBMSY_pop) # pop is the same for both BSB stocks

    
    #Determine true biomass reference point
    stockEnvT<-stockEnv
    stockEnvT$R_mis<-FALSE

    BrefT <- get_BBRP(parmgt = parmgtT, parpop = parpopUpdateT, #Also calculate the true Bmsy
                     parenv = parenv, Rfun_lst = Rfun_BmsySim,
                     FBRP = FrefT[['RPvalue']], stockEnv = stockEnvT)
    
    #Save reference points if it is the correct year to do so or else use previous reference ponits in catch advice
    if(evalRP){
      FrefRPvalue <- Fref[['RPvalue']]
      BrefRPvalue <- Bref[['RPvalue']]
      FrefTRPvalue <- FrefT[['RPvalue']]
      BrefTRPvalue <- BrefT[['RPvalue']]
    }else{
      FrefRPvalue <- RPlast[1]
      BrefRPvalue <- RPlast[2]
      FrefTRPvalue <- FrefT[['RPvalue']]
      BrefTRPvalue <- BrefT[['RPvalue']]
    }

    #Determine overfished threshold and target fishing mortality
    BThresh <- BrefScalar * BrefRPvalue
    FThresh <- FrefScalar * FrefRPvalue
    
    # Determine whether the population is perceived to be overfished and whether 
    # overfishing is perceived to be occurring

    overfished <- ifelse(tail(parpop$SSBhat,1) < BThresh, 1, 0)
    
    overfishing <- ifelse(tail(parpop$Fhat,1) > FrefRPvalue, 1, 0) #MDM


    
    
    browser()
    
    
    
#### PICK UP HERE    
    
    
################################ Harvest Control Rules
    #Ramp HCR
    if(tolower(parmgt$HCR) == 'slide'){
      F <- get_slideHCR(parpop, Fmsy=FThresh, Bmsy=BThresh)['Fadvice']
    }

    #Threshold HCR
    else if(tolower(parmgt$HCR) == 'simplethresh'){
      # added small value to F because F = 0 causes some estimation errors
      F <- ifelse(tail(parpop$SSBhat, 1) < BThresh, 0, FThresh)+1e-4
    }
    
    #Constant fishing mortality HCR
    else if(tolower(parmgt$HCR) == 'constf'){
      F <- FThresh
    }
    
    #Step in fishing mortality HCR
    else if(tolower(parmgt$HCR) == 'step'){
      if (y==fmyearIdx & overfished== 1){
        F<-FrefRPvalue*0.6
        FTrue <- FrefTRPvalue*0.6}
      else if (y==fmyearIdx & overfished== 0){
        F<-FThresh
        FTrue <- FrefScalar * FrefTRPvalue}
      else if (y>fmyearIdx & overfished== 1){
        F<-FrefRPvalue*0.6
        FTrue <- FrefTRPvalue*0.6}
      else if (y>fmyearIdx & overfished== 0){
        if(any(stockEnv$OFdStatus==1,na.rm=T)& tail(parpop$SSBhat,1)<BrefRPvalue){
          F<-FrefRPvalue*0.6
          FTrue <- FrefTRPvalue*0.6}
        else{
          F<-FThresh
          FTrue <- FrefScalar * FrefTRPvalue
        }}
    }
    
    ##### Risk Policy
    if(stockEnv$stockName %in% c("codWGOM", "haddockGOM")){
    rp <- get_RiskPolicy(stockEnv = stockEnv) 
    }else{
      rp <- as_tibble(NULL)
    }
    
    # Risk Policy integrated dynamic buffer
    if(tolower(parmgt$HCR) == 'rp_dynamic'){
      F <- stockEnv$res$FMSY * (rp %>% pull(prop_dynamic))
    }
    
    # Risk Policy integrated tiered approach
    if(tolower(parmgt$HCR) == 'rp_tiered'){
      F <- stockEnv$res$FMSY * (rp %>% pull(prop_tiered))
    }
    
    #Use Fmsy for F in projections for P* HCR
    if(tolower(parmgt$HCR) == 'pstar'){
      F<-FrefRPvalue
      FTrue <- FrefTRPvalue
      }
    
 F_Target <- F
 
 
 
 
 
 
 
 
 
 
    
######################################### Projections

 if(tolower(parmgt$projections) == 'true'){
   if ((y-fmyearIdx) %% as.numeric(tolower(parmgt$AssessFreq)) == 0){ # if it is an assessment year
     
     # if using a wham model run projections from that
     if(parmgt$ASSESSCLASS == 'WHAM'){
       
       padding <- parmgt$AssessFreq
       
       if(mproc[m,'Lag'] == 'TRUE'){
         # when there is a lag in the wham assessment
         # for two fleet this will still work because F.report is the combined Rec + com when nfleet == 2
         f_proj <- c(tail(stockEnv$res$F.report,1),rep(F, padding)) # projected F: 1yr at last F, 2 yrs at target F
         fmsy_proj<- c(tail(stockEnv$res$F.report,1),rep(stockEnv$res$FMSY,padding))
         catch_indices <- c(2:(padding+1))} 
       else{ # yrs 2 and 3 are catch advice, yr1 is the bridge
         # when there is not a lag in the wham assessment
         f_proj <- rep(F,padding+1) # projected F: 3 yrs at target F, there is no bridge
         fmsy_proj <- rep(stockEnv$res$FMSY, padding+1)
         catch_indices <- c(1:padding)} # yrs 1 and 2 are catch advice, yr3 is not used
       
       # project from the wham model and extract the appropriate years of predicted catch
       pwham <-  project_wham(stockEnv$whamEst, proj.opts = list(n.yrs = padding+1, proj.F = f_proj, proj_NAA_opt = 2, proj_R_opt = 3))
       #poflwham <- project_wham(stockEnv$whamEst, proj.opts = list(proj.F = fmsy_proj, proj_NAA_opt = 2, proj_R_opt = 3))
       
       if(nfleet == 2){# !!! WHAM projections will need to be updated for 2 stocks
         pwham_fullcatch <- pwham$rep$pred_catch[,1]+pwham$rep$pred_catch[,2]
         catchproj <- tail(pwham_fullcatch,padding+1)[catch_indices]
         
         #pofl_fullcatch <- poflwham$rep$pred_catch[,1]+poflwham$rep$pred_catch[,2]
         #oflproj <- tail(pofl_fullcatch,3)[catch_indices]
         
       }else{
         catchproj <- tail(pwham$rep$pred_catch,padding+1)[catch_indices]
         #oflproj <- tail(poflwham$rep$pred_catch,3)[catch_indices]
       }
       
     }else{ # projections if it is not a WHAM model:
       if(parmgt$AssessFreq != 2){stop('Developed for Assessment frequnecy 2 only')}   
       # if not using a wham model
       parmgtproj<-parmgt
       parmgtproj$RFUN_NM<-"forecast"
       catchproj<-matrix(ncol=2,nrow=100)
       parpopproj<-parpop
       parpopproj$SSBhat<-stockEnv$res$SSB
       parpopproj$R<-stockEnv$res$N.age[,1]
       parpopproj$J1N<-tail(stockEnv$res$N.age,1)
       parpopproj$catch<-stockEnv$res$catch.obs
       
       #Use Fmsy for F in projections for P* HCR
       if(tolower(parmgt$HCR) == 'pstar'){F<-FrefRPvalue}
       
       #If weight-at-age is misspecified, make it misspecified in projections
       if(stockEnv$waa_mis=='TRUE'){
         parpopproj$waa<-stock[[1]]$waa[1,]
       }
       
       #Projections differ if there is a lag or no lag in information to the assessment
       for (i in 1:100){
         if(mproc[m,'Lag'] == 'TRUE'){
           catchproj[i,]<-get_proj(type = 'current',
                                   parmgt = parmgtproj, 
                                   parpop = parpopproj, 
                                   parenv = parenv, 
                                   Rfun = Rfun_BmsySim$forecast,
                                   F_val = F,
                                   ny = 200,
                                   stReportYr = 2,
                                   stockEnv = stockEnv)$sumCW
         }
         else if(mproc[m,'Lag'] == 'FALSE'){
           catchproj[i,]<-get_projnolag(type = 'current',
                                        parmgt = parmgtproj, 
                                        parpop = parpopproj, 
                                        parenv = parenv, 
                                        Rfun = Rfun_BmsySim$forecast,
                                        F_val = F,
                                        ny = 200,
                                        stReportYr = 2,
                                        stockEnv = stockEnv)$sumCW
         }
       }
       
       #Get catch advice 
       catchproj<-c(median(catchproj[,1]),median(catchproj[,2]))
       
       
       
     } # end of if wham else statement. all approaches should now have projected catch
     
     
     
     
     #Determine catch advice for P* HCR
     if(tolower(parmgt$HCR) == 'pstar'){
       P<-calc_pstar(tail(parpop$SSBhat,1)/BrefRPvalue)
       CV<- parmgt$PSTAR_CV
       catchproj<-calc_ABC(catchproj,P,CV)
      

       # for pstar you need to re-run projections so that the out years 
       # use the catch or F applied in the loop ,rather than assumed fishing at FMSY
       # update f_proj

       if(mproc[m,'Lag'] == 'TRUE'){
        
         proj_F_opt <- c( rep(4, length(f_proj)))
         catchproj_temp <- rep(NA, padding)
         catch_indices <- c(2:(padding+1))
         proj <- f_proj
         
         for(p in 2:length(proj-1)){
           
           #proj <- c(tail(stockEnv$res$F.report,1), catchproj)
           
           proj[p] <- catchproj[p-1]
           proj_F_opt[p] <- 5
          
           mod.proj <- project_wham(stockEnv$whamEst, 
                                    proj.opts = list(n.yrs = padding+1, proj_F_opt =  proj_F_opt,
                                                     proj_Fcatch =  proj, 
                                                     proj_NAA_opt = 2, 
                                                     proj_R_opt = 3
                                                     ))
           
           
           pwham_fullcatch <- mod.proj$rep$pred_catch[,1]+mod.proj$rep$pred_catch[,2]
           nextOFL <- tail(pwham_fullcatch,padding)[p]
           nextABC <- calc_ABC(nextOFL,P,CV)
          catchproj[p] <- nextABC

           }
         
         
         
         # add catch proj into the f_proj
         
         
         
         
         
       }else{ # add for if no lag
         
         
       }
       
       
       
       
       
     }
     
     
     
     
     
     
     
     
     
     
     ################################# Constraints on projected catch        
     
     #If the minimum catch constraint is on, make sure catch advice is not below that constraint
     if(tolower(parmgt$mincatch) == 'true'){
       
       if(parmgt$AssessFreq != 2){stop('Min catch developed for Assessment frequnecy 2 only')}  
       
       if (stockEnv$stockName %in% c('codGOM', "codWGOM")){
         bycatch<-read.csv(paste('./data/data_raw/AssessmentHistory/codGOM_Discard.csv',sep=''))
         mincatch<-min(tail(bycatch$Discards),10)
       }
       if (stockEnv$stockName=='haddockGB'){
         bycatch<-read.csv(paste(getwd(),'/data/data_raw/AssessmentHistory/haddockGB_Discard.csv',sep=""))
         mincatch<-min(tail(bycatch$Discard),10)
       }
       if (catchproj[1]>mincatch & catchproj[2]>mincatch){mincatchcon<-0}
       if (catchproj[1]<mincatch){
         catchproj[1]<-mincatch
         mincatchcon<-1
       }
       if (catchproj[2]<mincatch){
         catchproj[2]<-mincatch
         mincatchcon<-1
       }
     }
     
     #If catch variation constraint is on, make sure catch advice does not vary more than 20% from year to year
     if(tolower(mproc$varlimit) == 'true'){
       if(((catchproj[1]-(stockEnv$sumCW[y-1]*stockEnv$ob_sumCW))/catchproj[1])*100<(-20)){
         catchproj[1]<-(stockEnv$sumCW[y-1]*stockEnv$ob_sumCW)-((stockEnv$sumCW[y-1]*stockEnv$ob_sumCW)*.2)}
       if(((catchproj[1]-(stockEnv$sumCW[y-1]*stockEnv$ob_sumCW))/catchproj[1])*100>20){
         catchproj[1]<- (stockEnv$sumCW[y-1]*stockEnv$ob_sumCW)+((stockEnv$sumCW[y-1]*stockEnv$ob_sumCW)*.2)}
       if(((catchproj[2]-catchproj[1])/catchproj[2])*100<(-20)){
         catchproj[2]<- catchproj[1]-(catchproj[1]*.2)}
       if(((catchproj[2]-catchproj[1])/catchproj[2])*100>20){
         catchproj[2]<- catchproj[1]+(catchproj[1]*.2)}
     }
     
     # Confirm expected catch is not higher than projected OFL
     # for wham models we have a projected OFL already
     
     
     
     if(parmgt$ASSESSCLASS == 'WHAM'){
       #ind <- which(catchproj>oflproj) # identify which year's catch are higher than the ofl
       #catchproj[ind]<- oflproj[ind] # replace them with that year's ofl
     }else{
       # for non-wham assessments would need to run an ofl projection
       #Estimate F to make sure catch advice is not over the perceived OFL
       Fest<-get_estF(catchproj=catchproj[1],parmgtproj=parmgtproj,parpopproj=parpopproj,parenv=parenv,Rfun=Rfun,stockEnv=stockEnv)
       
       #If catch advice is over the perceived OFL, catch advice becomes the catch at the perceived OFL
       if (Fest>FrefRPvalue){
         catchproj<-matrix(ncol=2,nrow=100)
         for (i in 1:100){
           catchproj[i,]<-get_proj(type = 'current',
                                   parmgt = parmgtproj, 
                                   parpop = parpopproj, 
                                   parenv = parenv, 
                                   Rfun = Rfun_BmsySim$forecast,
                                   F_val = FrefRPvalue,
                                   ny = 200,
                                   stReportYr = 2,
                                   stockEnv = stockEnv)$sumCW}
         catchproj<-c(median(catchproj[,1]),median(catchproj[,1]))
         if(tolower(mproc$varlimit) == 'true'){
           if(((catchproj[2]-catchproj[1])/catchproj[2])*100>20){
             catchproj[2]<- catchproj[1]+(catchproj[1]*.2)}
         }
       }
     }
     
     
     
     
     
     
     
     
     
     
     
     
     
     
     
     
     ######################################## Caclculate OM F values
     
     #Get F for the OM based on catch advice
     if(nfleet == 2){
       
       # slx is from the assessment, sel is input
       
       scom <- stockEnv$selC * pcom
       srec <- stockEnv$selR * (1-pcom)
       sel.z <- scom + srec
       
       #browser()         
       F <- get_F(x = catchproj[1],
                  Nv = stockEnv$J1N[y,], 
                  slxCv = sel.z, 
                  M = stockEnv$natM[y], 
                  waav = stockEnv$waa[y,])
       CatchProjEM <- catchproj[1]
       #browser()  
     }else{
       F <- get_F(x = catchproj[1],
                  Nv = stockEnv$J1N[y,], 
                  slxCv = stockEnv$selC, 
                  M = stockEnv$natM[y], 
                  waav = stockEnv$waa[y,])
       CatchProjEM <- catchproj[1]
     }
   }# this closes the if statement starting  - "if ((y-fmyearIdx) %% as.numeric(tolower(parmgt$AssessFreq)) == 0)"
   
   
   
   
   #If it is on an 'off' year (assessment does not occur) use catch advice from the previous projections
   else{
     
     if(nfleet == 2){
       
       scom <- stockEnv$selC * pcom
       srec <- stockEnv$selR * (1-pcom)
       sel.z <- scom + srec
       
       catchprog_pad <- (y-fmyearIdx) %% as.numeric(tolower(parmgt$AssessFreq)) 
       catchproj <- stockEnv$catchproj # need to resave catch proj for the out function to work (overwrites same values)
       
       
       F <- get_F(x = catchproj[catchprog_pad + 1],
                  Nv = stockEnv$J1N[y,], 
                  slxCv = sel.z, 
                  M = stockEnv$natM[y], 
                  waav = stockEnv$waa[y,])
       CatchProjEM <- catchproj[catchprog_pad + 1]
         
     }else{ # if not two fleets
       catchprog_pad <- y-fmyearIdx %% as.numeric(tolower(parmgt$AssessFreq)) 
       catchproj <- stockEnv$catchproj # need to resave catch proj for the out function to work (overwrites same values)
       F <- get_F(x = catchproj[catchprog_pad+1],
                  Nv = stockEnv$J1N[y,], 
                  slxCv = stockEnv$selC, 
                  M = stockEnv$natM[y], 
                  waav = stockEnv$waa[y,])
       CatchProjEM <- stockEnv$catchproj[catchprog_pad + 1]
     }
     }
   }

########################################### No projections advice
    #No projections (no projected catch advice)
    if(tolower(parmgt$projections) == 'false'){catchproj<-NA}
  
    if (F>2){F<-2}#Not letting actual F go over 2
 

 if(nfleet  == 2){
   
   comF <- F * pcom
   recF <- F * (1-pcom)
   out <- list(F = F, comF = comF, recF = recF,F_Target = F_Target,
               RPs = c(FrefRPvalue, BrefRPvalue,FrefTRPvalue, BrefTRPvalue), 
               ThresholdRPs = c(FThresh, BThresh), OFdStatus = overfished,
               OFgStatus = overfishing, catchproj=catchproj,
               comcatchproj = catchproj * pcom, reccatchproj = catchproj *(1-pcom),
               CatchProjEM = CatchProjEM, FTrue = FTrue,
               RiskPolicy = rp %>% mutate(hcr = tolower(parmgt$HCR),
                                          .before = everything()) %>%
                 mutate(F_Target = F_Target, F_MSY = stockEnv$res$FMSY,
                        ABC_y1 = catchproj[1], ABC_y2 = catchproj[2])
   ) #AEW
 }else{
   out <- list(F = F, RPs = c(FrefRPvalue, BrefRPvalue,FrefTRPvalue, BrefTRPvalue), 
               ThresholdRPs = c(FThresh, BThresh), OFdStatus = overfished,
               OFgStatus = overfishing, catchproj=catchproj, CatchProjEM = CatchProjEM,
               RiskPolicy = rp %>% mutate(hcr = tolower(parmgt$HCR),
                                          .before = everything()) %>%
                 mutate(F_Target = F_Target, F_MSY = stockEnv$res$FMSY)#,
                        #ABC_y1 = catchproj[1], ABC_y2 = catchproj[2])
   ) #AEW
 }

    
  #Plan B Approach
  }else if(parmgt$ASSESSCLASS == 'PLANB'){ ##has not been updated w/ 2fleets
    
    # Find the recommended level for catch in weight
    CWrec <- tail(parpop$obs_sumCW, 1) * parpop$mult
    
    #### NEXT MIGRATE THE WEIGHT TO A FISHING MORTALITY
    #### you know what the selectivity is going to be 
    #### (use the real one here) and you know what the weight is
    #### going to be (use the real one) so drive the F as hard as
    #### required in each of the age classes until you land on
    #### the desired catch biomass.
    
    # Calculate what the corresponding true F is that matches with
    # the actual biomass-at-age in the current year
    
    trueF <- get_F(x = CWrec,
                  Nv = parpop$Ntrue_y, 
                  slxCv = parpop$slxCtrue_y, 
                  M = parpop$Mtrue_y, 
                  waav = parpop$waatrue_y)
    
  
    out <- list(F = trueF, RPs = c(NA, NA), OFdStatus=NA,
                OFgStatus = NA)
    
  }else{
    
    stop('Assessment class not recognized')
    
  }
  
}




