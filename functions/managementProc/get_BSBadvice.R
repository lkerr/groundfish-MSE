get_BSBadvice <- function(stock1, stock2){
  # prepare data for assessment
  tempStock1 <- get_tmbSetup(stock = stock1)
  tempStock2 <- get_tmbSetup(stock = stock2)
  #### Run assessment model#### 

  #tempStock <- get_tmbSetup(stock = stock1)

  # Run WHAM assessment
  if(mproc[m,'ASSESSCLASS'] == 'WHAM'){
    if ((y-fmyearIdx) %% mproc[m,'AssessFreq'] == 0){
      
      tempStock <- get_BSBWHAM(stock1 = tempStock1, stock2 = tempStock2, Tanom = Tanom)
        
    }
    # else{
      # get_WHAM(stock = tempStock)}    ##### !!! this if else combination seems to run get_WHAM in all situations but only saves it sometimes...
  }else{
    stop("bsb two stock integration works with WHAM only")
  }
  

  
  
# Was the assessment successful?
  tempStock <- within(tempStock, {
    stock1$conv_rate[y] <- ifelse((mproc[m,'ASSESSCLASS'] == 'CAA' &&
                      class(opt) != 'try-error') ||
                     (mproc[m,'ASSESSCLASS'] == 'PLANB' &&
                        class(planBest) != 'try-error') ||
                     (mproc[m, 'ASSESSCLASS'] == 'ASAP' &&
                        asapEst == 0) ||
                       (mproc[m, 'ASSESSCLASS']=='WHAM' &&
                          whamConverge ==TRUE), 1, 0)
    
    stock2$conv_rate[y] <- ifelse((mproc[m,'ASSESSCLASS'] == 'CAA' &&
                                     class(opt) != 'try-error') ||
                                    (mproc[m,'ASSESSCLASS'] == 'PLANB' &&
                                       class(planBest) != 'try-error') ||
                                    (mproc[m, 'ASSESSCLASS'] == 'ASAP' &&
                                       asapEst == 0) ||
                                    (mproc[m, 'ASSESSCLASS']=='WHAM' &&
                                       whamConverge ==TRUE), 1, 0)
  })

  # Retrieve the estimated SSB (necessary for advice) &
  # Vary the parpop depending on the type of assessment model.

 #browser()   
  # making one parpop object that has some pop level and stock level info
  # parpop is used in get_nextF for reference points 
  # need to have SSB MSY reference points that are stock specific and joint
  # and one F reference point that is joint
 
  if(mproc[m,'ASSESSCLASS'] == 'WHAM' & nfleet == 2){
    tempStock <- within(tempStock, {

      parpop <- list(waa_1 = tail(res[[1]]$waa.fleet, 1), 
                     waa_2 = tail(res[[2]]$waa.fleet, 1),
                     selC_1 = tail(res[[1]]$selC.fleet, 1),
                     selR_1 = tail(res[[1]]$selR.fleet, 1),
                     selC_2 = tail(res[[2]]$selC.fleet, 1),
                     selR_2 = tail(res[[2]]$selR.fleet, 1), 
                     M = tail(res[[1]]$M, 1), # M is the same for both stocks
                     mat_1 = res[[1]]$maturity,
                     mat_2 = res[[2]]$maturity,
                     R_1 = res[[1]]$R,
                     R_2 = res[[2]]$R,
                     SSBhat_1 = res[[1]]$SSB,
                     SSBhat_2 = res[[2]]$SSB,
                     SSBhat = res[[1]]$SSB + res[[2]]$SSB,
                     J1N_1 = tail(res[[1]]$J1N,1),
                     J1N_2 = tail(res[[2]]$J1N,1),
                     J1N = tail(res[[1]]$J1N,1) + tail(res[[2]]$J1N,1),
                     Rpar_1 = stock1$Rpar,
                     Rpar_mis_1= stock1$Rpar_mis,
                     Rpar_2 = stock2$Rpar,
                     Rpar_mis_2= stock2$Rpar_mis,
                     
                     Fhat = tail(res[[1]]$F.report, 1), # full F (same between stock objects)
                     comFhat_1 = tail(res[[1]]$comF.report, 1),
                     recFhat_1 = tail(res[[1]]$recF.report, 1),
                     comFhat_2 = tail(res[[2]]$comF.report, 1),
                     recFhat_2 = tail(res[[2]]$recF.report, 1)
                     )
    })
  }
#browser()
# Calculate Mohn's Rho values
# i think i can turn this off  
#  if(y > fmyearIdx){ ### should this be y >= fyearIdx? as written this doesn't run for the first assessment year
#     
#    if(!mproc[m,'ASSESSCLASS'] == 'WHAM'){
#    tempStock <- get_MohnsRho(stock = tempStock)
#      cat('Rho calculated.')
#      
#      #Rho-adjustment if that option is turned on
#      
#      tempStock<-within(tempStock,{
#      if(mproc[m,'rhoadjust'] == 'TRUE' & Mohns_Rho_SSB[y]>0.15){
#          parpop$SSBhat[length(parpop$SSBhat)]<-parpop$SSBhat[length(parpop$SSBhat)]/(Mohns_Rho_SSB[y]+1)}
#      })
#
#      #Calculate relative Error
#      tempStock <- get_relError(stock = tempStock)}
#    
#    
#  }

    
    
    
    # Environmental parameters
    parenv <- list(tempY = temp,
                   Tanom = Tanom,
                   yrs = yrs, # management years
                   yrs_temp = yrs_temp, # temperature years
                   y = y-1)

    #### Get ref points & assign F & get catch advice ####

    if( y == fmyearIdx ||
        mproc[m,'ASSESSCLASS'] == 'PLANB' ||
        (y > fmyearIdx &
          (y-fmyearIdx) %% mproc[m,'AssessFreq'] == 0 ) ){

      gnF <- get_BSBnextF(parmgt = mproc[m,], parpop = tempStock$parpop,
                       parenv = parenv,
                       RPlast = NULL, evalRP = TRUE,
                       stock = tempStock)

      tempStock$RPmat[y,] <- gnF$RPs
      tempStock$catchproj <- gnF$catchproj
      tempStock$CatchProjEM[y] <- gnF$CatchProjEM
      tempStock$FTrueTarget[y] <- gnF$FTrue
      #tempStock$wham_storage$catchproj[[r]][[y]] <- gnF$catchproj
      
      tempStock$hcr[[r]][[y]] <- gnF$RiskPolicy %>% 
        mutate(rep = r, year_i = y, .before=everything())

    }else{
      # Otherwise use old reference points to calculate stock status
      
        gnF <- get_nextF(parmgt = mproc[m,], parpop = tempStock$parpop,
                         parenv = parenv,
                         RPlast = tempStock$RPmat[y-1,], evalRP = FALSE,
                         stock = tempStock)
        tempStock$RPmat[y,] <- tempStock$RPmat[y-1,]
        tempStock$CatchProjEM[y] <- gnF$CatchProjEM
        tempStock$FTrueTarget[y] <- gnF$FTrue
    }
    
    # Report overfished status (based on previous year's data)
    tempStock <- within(tempStock, {
      OFdStatus[y-1] <- gnF$OFdStatus

    # Report overfishing status
      OFgStatus[y-1] <- gnF$OFgStatus

    # Report maximum gradient component for CAA model
      mxGradCAA[y-1] <- ifelse(mproc[m,'ASSESSCLASS'] == 'CAA',
                               yes = rep$maxGrad,
                               no = NA)

    # Tabulate advice (plus small constant)
      
      adviceF <- gnF$F + 1e-5
      advicecomF <- gnF$comF + 1e-5
      advicerecF <- gnF$recF + 1e-5

      adviceF_TRUE <- gnF$FTrue + 1e-5
      advicecomF_TRUE <- (gnF$FTrue * pcom) + 1e-5
      advicerecF_TRUE <- (gnF$FTrue * (1-pcom)) + 1e-5
      
      # Calculate expected J1N using parameters from last year's assessment
      # model (i.e., this is Dec 31 of the previous year). Recruitment is
      # just recruitment from the previous year. This could be important
      # depending on what the selectivity pattern is, but if age-1s are
      # not very selected it won't matter much.
      
      if(mproc$ASSESSCLASS[m] != 'PLANB'){ 
        J1Ny <- get_J1Ny(J1Ny0 = tail(parpop$J1N, 1),
                         Zy0 = parpop$Fhat * parpop$sel + parpop$M,
                         Ry1 = tail(parpop$R, 1)) # last years R
      }
      
      if(nfleet == 2){
        quota <- get_2fcatch(comF_full = advicecomF, recF_full = advicerecF, 
                             M = natM[y], N = J1N[y,], 
                             selC = slxC[y,], selR = slxR[y,], type = "both")
        
        # use true target F to calculate what the projected catch would be if the assessment was correct
        # because pstar projects at Fmsy, need a different method for pstar HCR
        if(tolower(mproc[m,]$HCR) == 'pstar'){
          # first get catch at FMSY 
          CatchProjOM_temp <- get_2fcatch(comF_full = advicecomF_TRUE, recF_full = advicerecF_TRUE, 
                      M = natM[y], N = J1N[y,], 
                      selC = slxC[y,], selR = slxR[y,], type = "both")
          CatchProjOM_temp <- sum(CatchProjOM_temp %*% waa[y,]) 
          # apply pstar 
          
          P <- calc_pstar(SSB[y]/RPmat[y,4])
          CV <- mproc[m,]$PSTAR_CV
          CatchProjOM[y] <- calc_ABC(CatchProjOM_temp,P,CV)
          
          
          
        }else{
          CatchProjOM_temp <- get_2fcatch(comF_full = advicecomF_TRUE, recF_full = advicerecF_TRUE, 
                                          M = natM[y], N = J1N[y,], 
                                          selC = slxC[y,], selR = slxR[y,], type = "both")
          CatchProjOM[y] <- sum(CatchProjOM_temp %*% waa[y,])
          
        }
        
      }else{
        quota <- get_catch(F_full = adviceF, M = natM[y], N = J1N[y,], selC = slxC[y,])
        
      }

      quota <- quota %*% waa[y,]
      F_fullAdvice[y] <- adviceF
      comF_fullAdvice[y] <- advicecomF
      recF_fullAdvice[y] <- advicerecF
      
      if(nfleet == 2){

        comACL[y] <- quota * pcom
        recACL[y] <- quota * (1-pcom)
        ACL[y] <- quota
        
      }else{ACL[y] <- quota}

    })

  return(tempStock)

}
