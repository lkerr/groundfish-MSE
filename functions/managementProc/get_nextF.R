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
    parpopT$sel<-stockEnv$selC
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
    rp <- get_RiskPolicy(stockEnv = stockEnv) 
    
    # Risk Policy integrated dynamic buffer
    if(tolower(parmgt$HCR) == 'rp_dynamic'){
      F <- stockEnv$res$FMSY * (rp %>% pull(prop_dynamic))
      FTrue <- FrefTRPvalue * (rp %>% pull(prop_dynamic))
    }
    
    # Risk Policy integrated tiered approach
    if(tolower(parmgt$HCR) == 'rp_tiered'){
      F <- stockEnv$res$FMSY * (rp %>% pull(prop_tiered))
      FTrue <- FrefTRPvalue * (rp %>% pull(prop_tiered))
    }
    
    
    #Use Fmsy for F in projections for P* HCR
    if(tolower(parmgt$HCR) == 'pstar'){
     F<-FrefRPvalue
     FTrue <- FrefTRPvalue
    }
    
    
 F_Target <- F
    
######################################### Projections

    if(tolower(parmgt$projections) == 'true'){
      if ((y-fmyearIdx) %% as.numeric(tolower(parmgt$AssessFreq)) == 0){
        
        # if using a wham model run projections from that
        ###################### Iterative projections (out year OFL and ABC depends on catching ABC in previous years)
        ###################### Bridge = observed catch, if there is a data lag
        
        
        if(parmgt$ASSESSCLASS == 'WHAM'){
          
          padding <- parmgt$AssessFreq
          offset <- ifelse(mproc[m,'Lag'] == 'TRUE', 1, 0)
          
          abc_proj <- ofl_proj <- pstar_applied <- cv_applied <- rep(NA, padding)
          
          nyr_proj <- padding + offset
          fmsy_proj <- stockEnv$res$FMSY
          em_terminal_cv <- stockEnv$res$terminalCV
          
          
          proj_F_opt <- rep(NA, nyr_proj)
          proj <- rep(NA, nyr_proj)
          
          if(mproc[m,'Lag'] == 'TRUE'){
            proj[1] <- stockEnv$obs_sumCW[y-1]     # bridge catch = observed catch in the previous year
            proj_F_opt[1] <- 5     # user-specified catch
            
            ## Below is code to use the true OM F for bridge assumption
            # proj[1] <- stockEnv$F_full[y-1]     # bridge F = true OM F in the previous year
            # proj_F_opt[1] <- 4     # user-specified F
          }
          
          start_at <- match(NA, proj_F_opt) # find the first NA
           

          ##### Run iterative projections that start at Fmsy proxy to get the OFL, and then revise down to ABC so out years are accurate
          for(p in start_at: nyr_proj){

            proj_F_opt[p] <- 3 # use estimated F at % SPR (Fmsy proxy) unless final year
            
            # Set projection options to get ofl in year p
            proj.opts_p <- list(n.yrs = p,
                                proj_F_opt = proj_F_opt[1:p],
                                proj_Fcatch = proj[1:p],
                                # proj_R_opt = 3,     # Specify recruitment deviations at 5-year mean
                                proj_NAA_opt = 2      # Specify NAA deviations at 5-year mean
                                )
            
            # Project at Fmsy to get the OFL (preceding years are at bridge or ABC)
            mod.ofl <- project_wham(stockEnv$whamEst, proj.opts = proj.opts_p)
            
            # Extract the projected catch as the OFL
            ofl_p <- mod.ofl$rep$pred_catch %>% rowSums %>% tail(1)
            
            ### get ABC
            if(tolower(parmgt$HCR) == 'pstar'){
              P_p <- calc_pstar(relB = tail(parpop$SSBhat,1)/BThresh, parmgt = parmgt, rp = rp)
              CV_p <- get_cv(setting = parmgt$PSTAR_CV, mod = stockEnv$whamEst, mod.proj = mod.ofl,
                             inflate = parmgt$INFLATE_CV, ny = p-offset)
              
              abc_p<-calc_ABC(ofl_p,P_p,CV_p)
              
              pstar_applied[p-offset] <- P_p
              cv_applied[p-offset] <- CV_p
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

            
            m_est <- as.list(mod.abc$sdrep, what = "Est", report = TRUE)
            m_sd <- as.list(mod.abc$sdrep, what = "Std", report = TRUE)
            m_f <- calc.uncertainty(log.est = m_est$log_F_tot, log.se = m_sd$log_F_tot) %>%
              mutate(year = mod.abc$years_full, .before = everything())
            
            f_proj <- m_f %>% pull(est) %>% tail(padding)
            f_proj_cv <- m_f %>% pull(CV) %>% tail(padding)
            }
              
            # Save OFL, ABC
            ofl_proj[p-offset] <- ofl_p
            abc_proj[p-offset] <- abc_p


          } # End of iterative wham projections
          
          
          catchproj <- abc_proj # set catchproj, which is used in subsequent code
          fratio_applied_EM <- f_proj/fmsy_proj
          

          risk_policy_z <- rep(rp %>% pull(z), length(f_proj))
          risk_policy_rec_prob <- rep(rp %>% pull(rec_prob), length(f_proj))
          

  ###################### Old wham projection code
            
#            f_proj <- c(tail(stockEnv$res$F.report,1), rep(F, padding)) # projected F: 1yr at last F, remaining at target F
#            fmsy_proj<- c(tail(stockEnv$res$F.report,1),rep(stockEnv$res$FMSY, padding))
#            catch_indices <- c(2:padding+1)} else{ # yrs 2 and 3 are catch advice, yr1 is the bridge
              # when there is not a lag in the wham assessment
#              f_proj <- rep(F,padding+1) # projected F: 3 yrs at target F, there is no bridge
#              fmsy_proj <- rep(stockEnv$res$FMSY, padding+1)
#              catch_indices <- c(1:padding)} # yrs 1 and 2 are catch advice, yr3 is not used
          
          # project from the wham model and extract the appropriate years of predicted catch
#          pwham <-  project_wham(stockEnv$whamEst, proj.opts = list(n.yrs = padding+1, proj.F = f_proj, proj_NAA_opt = 2))
#          catchproj <- tail(pwham$rep$pred_catch,padding+1)[catch_indices]
#          poflwham <- project_wham(stockEnv$whamEst, proj.opts = list(n.yrs = padding+1, proj.F = fmsy_proj, proj_NAA_opt = 2))
#          oflproj <- tail(poflwham$rep$pred_catch,padding+1)[catch_indices]
#        }else{ 
          
################################ End of WHAM projections 
          
      # if not using a wham model
          if(!parmgt$ASSESSCLASS == 'WHAM'){
      parmgtproj<-parmgt
      parmgtproj$RFUN_NM<-"forecast"
      catchproj<-matrix(ncol=2,nrow=100)
      parpopproj<-parpop
      parpopproj$SSBhat<-stockEnv$res$SSB
      parpopproj$R<-stockEnv$res$N.age[,1]
      parpopproj$J1N<-tail(stockEnv$res$N.age,1)
      parpopproj$catch<-stockEnv$res$catch.obs
      

      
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
      
      if(tolower(parmgt$HCR) == 'pstar'){ofl_proj <- catchproj} # set projected OFL

      
      
      } # end of of non-wham projections
          
################################ all approaches should have projected catch

        
# browser()

        
################################# Constraints on projected catch        

      #If the minimum catch constraint is on, make sure catch advice is not below that constraint
      if(tolower(parmgt$mincatch) == 'true'){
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
          ind <- which(catchproj>ofl_proj) # identify which year's catch are higher than the ofl
          catchproj[ind]<- ofl_proj[ind] # replace them with that year's ofl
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
      F <- get_F(x = catchproj[1],
                   Nv = stockEnv$J1N[y,], 
                   slxCv = stockEnv$slxC[y,], 
                   M = stockEnv$natM[y], 
                   waav = stockEnv$waa[y,])
      
      CatchProjEM <- catchproj[1]
      
      
      }}
      
      #If it is on an 'off' year (assessment does not occur) use catch advice from the previous projections second year
      else{

      catchprog_pad <- (y-fmyearIdx) %% as.numeric(tolower(parmgt$AssessFreq)) 
      catchproj <- stockEnv$catchproj # need to resave catch proj for the out function to work (overwrites same values)
        
      # Reload some things that get are generated during the projection code, but re-saved evertime this function is run for BRPs
      f_proj <- stockEnv$F_projected[y]
      f_proj_cv <- stockEnv$F_projected_cv[y]
      abc_proj <- stockEnv$ABC[y]
      ofl_proj <- stockEnv$OFL[y]
      pstar_applied <- stockEnv$pstar_applied[y]
      cv_applied <- stockEnv$cv_applied[y]
      fratio_applied_EM <- stockEnv$fratio_applied_EM[y]
      risk_policy_z <- stockEnv$risk_policy_z[y]
      risk_policy_rec_prob <- stockEnv$risk_policy_rec_prob[y]

      # need these objects for the out object, but they aren't used in off-assessment years so fill with NA
      #f_proj <- abc_proj <- ofl_proj <- NA
      
      F <- get_F(x = stockEnv$catchproj[catchprog_pad+1],
                 Nv = stockEnv$J1N[y,], 
                 slxCv = stockEnv$slxC[y,], 
                 M = stockEnv$natM[y], 
                 waav = stockEnv$waa[y,])

      CatchProjEM <- catchproj[catchprog_pad + 1]
      
      }
    }

########################################### No projections advice
    #No projections (no projected catch advice)
    if(tolower(parmgt$projections) == 'false'){catchproj<-NA}
  
    if (F>2){F<-2}#Not letting actual F go over 2

    out <- list(F = F, RPs = c(FrefRPvalue, BrefRPvalue,FrefTRPvalue, BrefTRPvalue), 
                ThresholdRPs = c(FThresh, BThresh), OFdStatus = overfished,
                OFgStatus = overfishing, catchproj=catchproj, 
                f_proj = f_proj, f_proj_cv = f_proj_cv, abc_proj = abc_proj, ofl_proj = ofl_proj,
                pstar_applied = pstar_applied, cv_applied = cv_applied, 
                fratio_applied_EM = fratio_applied_EM, CatchProjEM = CatchProjEM, FTrue=FTrue,
                risk_policy_z = risk_policy_z, risk_policy_rec_prob = risk_policy_rec_prob,
                RiskPolicy = rp %>% mutate(hcr = tolower(parmgt$HCR),
                                           .before = everything()) %>%
                  mutate(F_Target = F_Target, F_MSY = stockEnv$res$FMSY,
                         ABC_y1 = catchproj[1], ABC_y2 = catchproj[2])
                ) #AEW


    
  #Plan B Approach
  }else if(parmgt$ASSESSCLASS == 'PLANB'){
    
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




