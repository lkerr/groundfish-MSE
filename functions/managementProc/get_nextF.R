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

get_nextF <- function(parmgt, parpop, parenv, RPlast, evalRP, stockEnv){
  # A general application of national standard 1 reference points. There
  # are different ways to grab the F reference point and the B reference
  # point and those will be implemented in get_FBRP

  if(parmgt$ASSESSCLASS == 'CAA' || parmgt$ASSESSCLASS == 'ASAP' || parmgt$ASSESSCLASS == 'WHAM'){
    
    parpopF<-parpop
    
    if(nfleet == 2){
    pcom <- stockEnv$pcom
    prec <- 1 - pcom
    }
    
    # for GOM cod, Mramp model uses M = 0.2 for status determination
    if (stockEnv$stockName=='codGOM' & stockEnv$M_typ == 'ramp'){
    parpopF$M<-rep(stockEnv$M, stock[[i]]$nage)
    }
    
    parpopF$switch<-FALSE

########################################### Reference points and stock status  
  
    # Estimate F reference point. If using WHAM assessment, use internal estimate
    Fref <-   if(parmgt$ASSESSCLASS == 'WHAM'){
      list(RPvalue = stockEnv$res$FMSY)}else{
      get_FBRP(parmgt = parmgt, parpop = parpopF, 
                     parenv = parenv, Rfun_lst = Rfun_BmsySim, 
                     stockEnv = stockEnv)}
    
    #Determine True F reference point
    parmgtT<-parmgt
    parpopT<-parpop
    
    # for GOM cod, Mramp model uses M = 0.2 for status determination
    if (stockEnv$stockName=='codGOM' & stockEnv$M_typ == 'ramp'){
    parpopT$M<-rep(stockEnv$M, stock[[i]]$nage)
    }
    
    parpopT$switch<-TRUE
    
    #Use OM values
    parpopT$J1N<-stockEnv$J1N[1:(y-1),]
    
    if(nfleet == 2){
      parpopT$selR<-stockEnv$selR
      parpopT$selC<-stockEnv$selC
      
      # if two fleets get the current proportion of com fishing
        styear <- fmyearIdx - stockEnv$ncaayear
        pcom.temp <- (sum(stockEnv$comF_full[styear:(y-1)])/sum(stockEnv$F_full[styear:(y-1)]))
        parpopT$pcom.temp <- pcom.temp
      
    }else{parpopT$sel<-stockEnv$selC}
    
    parpopT$R<-stockEnv$R[1:(y-1)]
    stockEnvT<-stockEnv
    stockEnvT$R_mis<-FALSE
    
    FrefT <- get_FBRP(parmgt = parmgtT, parpop = parpopT, #Also calculate the true Fmsy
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
    Bref <- if(parmgt$ASSESSCLASS == 'WHAM'){
      list(RPvalue = stockEnv$res$SSBMSY)
    }else{get_BBRP(parmgt = parmgt, parpop = parpopUpdate, 
                     parenv = parenv, Rfun_lst = Rfun_BmsySim,
                     FBRP = Fref[['RPvalue']], stockEnv = stockEnv)}
    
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
       
       offset <- ifelse(mproc[m,'Lag'] == 'TRUE', 1, 0)
       
       abc_proj <- ofl_proj <- rep(NA, padding)
       
       nyr_proj <- padding + offset
       fmsy_proj <- stockEnv$res$FMSY
       
       proj_F_opt <- rep(NA, nyr_proj)
       proj <- rep(NA, nyr_proj)
       
       if(mproc[m,'Lag'] == 'TRUE'){

         # for two fleet this will still work because F.report is the combined Rec + com when nfleet == 2
         proj[1] <- stockEnv$obs_sumCW[y-1] # bridge catch = observed catch in the previous year
         
         proj_F_opt[1] <- 5 # user-specified catch
       }
       
       start_at <- match(NA, proj_F_opt) # find the first NA
         
       ##### Run iterative projections that start at Fmsy proxy to get the OFL, and then revise down to ABC so out years are accurate
       for(p in start_at: nyr_proj){
         
         proj_F_opt[p] <- 3 # use estimated F at % SPR (Fmsy proxy) unless final year
         
         # Set projection options to get ofl in year p
         proj.opts_p <- list(n.yrs = p,
                             proj_F_opt = proj_F_opt[1:p],
                             proj_Fcatch = proj[1:p],
                             proj_R_opt = 3,     # Specify recruitment deviations at 5-year mean
                             proj_NAA_opt = 2      # Specify NAA deviations at 5-year mean
         )
         
         # Project at Fmsy to get the OFL (preceding years are at bridge or ABC)
         mod.ofl <- project_wham(stockEnv$whamEst, proj.opts = proj.opts_p)
         
         # Extract the projected catch as the OFL
         ofl_p <- mod.ofl$rep$pred_catch %>% rowSums %>% tail(1)
         
         ### get ABC
         if(tolower(parmgt$HCR) == 'pstar'){
           P<-calc_pstar(tail(parpop$SSBhat,1)/BrefRPvalue)
           CV<-parmgt$PSTAR_CV     # do this here so that we can inflate based on year since assessment or use wham estimated CV
           
           abc_p<-calc_ABC(ofl_p,P,CV)
         } else{
           
           ## if not using P*, then run a new projection at target F
           # Revise projection options
           proj.opts_pABC <- proj.opts_p
           proj.opts_pABC$proj_F_opt[p] <- 4     # user-specified F
           proj.opts_pABC$proj_Fcatch[p] <- F_Target     # Target F from Control Rule
           
           # project using target F in current year
           mod.abc <- project_wham(stockEnv$whamEst, proj.opts = proj.opts_pABC)
           
           # Extract projected catch as ABC
           abc_p <- mod.abc$rep$pred_catch %>% rowSums %>% tail(1)
         } # end of ABC calculation
         
         
         
         # revise projection specifications so subsequent projection use this years ABC
         proj[p] <- abc_p     # calculated ABC for the current year
         proj_F_opt[p] <- 5   # user-specified catch
         
         # If final year, run one more wham projection to get the estimated F values at these ABCs
         if(p == nyr_proj){
           proj.opts_p$proj_Fcatch <- proj
           proj.opts_p$proj_F_opt <- proj_F_opt  
           mod.abc <- project_wham(stockEnv$whamEst, proj.opts = proj.opts_p)
           f_proj <- exp(mod.abc$rep$log_F_tot) %>% tail(padding)}
         
         # Save OFL and ABC.
         ofl_proj[p-offset] <- ofl_p
         abc_proj[p-offset] <- abc_p
         
       } # End of iterative wham projections
       
       
       catchproj <- abc_proj # set catchproj, which is used in subsequent code
       
       
       
     }
     
     if(!parmgt$ASSESSCLASS == 'WHAM'){ # projections if it is not a WHAM model:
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
       
       f_proj <- stockEnv$F_projected[y]
       abc_proj <- stockEnv$ABC[y]
       ofl_proj <- stockEnv$OFL[y]
       
       F <- get_F(x = catchproj[catchprog_pad + 1],
                  Nv = stockEnv$J1N[y,], 
                  slxCv = sel.z, 
                  M = stockEnv$natM[y], 
                  waav = stockEnv$waa[y,])
       CatchProjEM <- catchproj[catchprog_pad + 1]
         
     }else{ # if not two fleets
       catchprog_pad <- y-fmyearIdx %% as.numeric(tolower(parmgt$AssessFreq)) 
       catchproj <- stockEnv$catchproj # need to resave catch proj for the out function to work (overwrites same values)
       
       f_proj <- stockEnv$F_projected[y]
       abc_proj <- stockEnv$ABC[y]
       ofl_proj <- stockEnv$OFL[y]
       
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
               f_proj = f_proj, abc_proj = abc_proj, ofl_proj = ofl_proj,
               RiskPolicy = rp %>% mutate(hcr = tolower(parmgt$HCR),
                                          .before = everything()) %>%
                 mutate(F_Target = F_Target, F_MSY = stockEnv$res$FMSY,
                        ABC_y1 = catchproj[1], ABC_y2 = catchproj[2])
   ) #AEW
 }else{
   out <- list(F = F, RPs = c(FrefRPvalue, BrefRPvalue,FrefTRPvalue, BrefTRPvalue), 
               ThresholdRPs = c(FThresh, BThresh), OFdStatus = overfished,
               OFgStatus = overfishing, catchproj=catchproj, CatchProjEM = CatchProjEM,
               f_proj = f_proj, abc_proj = abc_proj, ofl_proj = ofl_proj,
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




