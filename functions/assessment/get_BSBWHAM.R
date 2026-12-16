get_BSBWHAM <- function(stock1, stock2, Tanom,...){
  
  library.dynam(package = 'wham')
  

  # Determine if using single- or multi-wham, which have different data structures 
  whamversion <- if(unlist(packageVersion("wham"))[1]>1){"multi"}else{"single"}
  
  # Read in saved ASAP .Dat file with wham function based on operating system
  if (Sys.info()['sysname'] == "Windows") {
    
    if(nfleet ==2){
      wham_dat_file<-read_asap3_dat(c(paste('assessment/ASAP/', stock1$stockName,"_2Fleet" ,".dat", sep = ''),
                                      paste('assessment/ASAP/', stock2$stockName,"_2Fleet" ,".dat", sep = '')))

    }else{
      stop("two stock implementation of BSB only works with two fleets")
    }
    
    #### !!!!! 2 fleet not updated for Linux of mac machines !!!!
    
    } else if (Sys.info()['sysname'] == "Linux") {
    
      wham_dat_file <- read_asap3_dat(paste(rundir, '/ASAP3.dat', sep = ''))
  
      } else { # Other operating systems (e.g. mac)
    
        wham_dat_file <- read_asap3_dat('assessment/ASAP/ASAP3.dat')
  }
  

  ###### Urgent questions to finish this piece ??? !!!
  # What pieces of ASAP3.rdat are used elsewhere in MSE framework? - need to make sure we save same info from WHAM & connect those pieces
  # Need to figure out how to add additional arguments to change WHAM setup - also test this
  # Figure out what info we are returning if not the full whamEst object (fit in get_advice) and then update parpop lines for WHAM in get_advice
  # Look at catchability tie-in
  
  # Update asapEst and res objects for WHAM? Need something to fill this role and either store the same type of information here and have get_WHAM return the same type of information as get_ASAP
  # or update stock to have wham-specific storage (ASAP code copied here but needs updating)

  stock<- list(stock1=stock1, stock2=stock2)  

  out <- within(stock, {
    #### WHAM settings ####
   
    # Pull wham settings for this stock (loaded in runSetup from wham_settings.R)
    stock_wham_settings <- flatten(wham_settings["blackseabass"])
    
    #using stock 1 but they are the same
    if(stock1$ncaayear == stock2$ncaayear){
     ncaayear <- stock1$ncaayear 
    }else{stop("ncaayear differs between bsb stocks")}
    
    
    firstYR <- fmyear - ncaayear-1 # First year of assessment
    currentYR <- (fmyear+y-fmyearIdx-1) # Last year of current assessment 
    
    # If ecov specified for the given stock, use only the data through the currentYR of the assessment
    
    # Prepare wham input (no ecov need to be trimmed to current assessment length)
    wham_dat_file[[1]]$dat$year1 <- fmyearIdx - ncaayear
    wham_dat_file[[2]]$dat$year1 <- fmyearIdx - ncaayear
    
    styear <- fmyearIdx - ncaayear
    
    if(stock1$nage == stock2$nage){
      nage <- stock1$nage 
    }else{stop("nage differs between bsb stocks")}
    
    wham_dat_file[[1]]$dat$n_ages <- nage
    wham_dat_file[[2]]$dat$n_ages <- nage
    #Change start years below to use moving window
    #dat_file$dat$year1 <- y - ncaayear
    #styear <- y - ncaayear
    
    #end year
    if(mproc[m,'Lag'] == 'TRUE'){
      endyear <- y-2
    }
    else if(mproc[m,'Lag'] == 'FALSE'){
      endyear <- y-1
    }
    
    #number of years in assessment
    N_rows <- length(styear:endyear)
    wham_dat_file[[1]]$dat$n_years <- N_rows
    wham_dat_file[[2]]$dat$n_years <- N_rows
    
    #natural mortality
    wham_dat_file[[1]]$dat$M <- matrix(get_dwindow(stock1$natM, styear, endyear), nrow = N_rows, ncol = nage)
    wham_dat_file[[2]]$dat$M <- matrix(get_dwindow(stock2$natM, styear, endyear), nrow = N_rows, ncol = nage)
    
    #maturity-at-age
    wham_dat_file[[1]]$dat$maturity <- matrix(get_dwindow(stock1$mat, styear, endyear), nrow = N_rows)
    wham_dat_file[[2]]$dat$maturity <- matrix(get_dwindow(stock2$mat, styear, endyear), nrow = N_rows)
    
    #WAA matrix
    wham_dat_file[[1]]$dat$WAA_mats[[1]] <- matrix(get_dwindow(stock1$waa, styear, endyear), nrow = N_rows)
    wham_dat_file[[2]]$dat$WAA_mats[[1]] <- matrix(get_dwindow(stock2$waa, styear, endyear), nrow = N_rows)
    
    
    
    wham_dat_file[[1]]$dat$WAA_mats[[2]] <- matrix(get_dwindow(stock1$waa, styear, endyear), nrow = N_rows)
    wham_dat_file[[2]]$dat$WAA_mats[[2]] <- matrix(get_dwindow(stock2$waa, styear, endyear), nrow = N_rows)
    
    
    #selectivity block (single block setup)
    wham_dat_file[[1]]$dat$sel_block_assign[[1]] <- rep(1, N_rows)
    wham_dat_file[[2]]$dat$sel_block_assign[[1]] <- rep(1, N_rows)
    
    #selectivity block for 2 fleets, the dat ile should already have two blocks if nfleet = 2 (see lines 12-13)
    
    wham_dat_file[[1]]$dat$sel_block_assign[[2]] <- rep(2, N_rows)
    wham_dat_file[[2]]$dat$sel_block_assign[[2]] <- rep(2, N_rows)
    
    
    #selectivity
    wham_dat_file[[1]]$dat$fleet_sel_end_age<-nage
    wham_dat_file[[2]]$dat$fleet_sel_end_age<-nage
    
    #catch-at-age proportions and sum catch weight
    ### com = blcok 1, rec = block 2
      wham_dat_file[[1]]$dat$CAA_mats[[1]] <- cbind(get_dwindow(stock1$obs_paacomCN, styear, endyear), get_dwindow(stock1$obs_sumcomCW, styear, endyear))
      wham_dat_file[[1]]$dat$CAA_mats[[2]] <- cbind(get_dwindow(stock1$obs_paarecCN, styear, endyear), get_dwindow(stock1$obs_sumrecCW, styear, endyear))
      
      wham_dat_file[[2]]$dat$CAA_mats[[1]] <- cbind(get_dwindow(stock2$obs_paacomCN, styear, endyear), get_dwindow(stock2$obs_sumcomCW, styear, endyear))
      wham_dat_file[[2]]$dat$CAA_mats[[2]] <- cbind(get_dwindow(stock2$obs_paarecCN, styear, endyear), get_dwindow(stock2$obs_sumrecCW, styear, endyear))
      

    # discards - need additional rows even if not using
      wham_dat_file[[1]]$dat$DAA_mats[[1]] <- matrix(0, nrow = N_rows, ncol = nage + 1)
      wham_dat_file[[1]]$dat$DAA_mats[[2]] <- matrix(0, nrow = N_rows, ncol = nage + 1)
      
      wham_dat_file[[2]]$dat$DAA_mats[[1]] <- matrix(0, nrow = N_rows, ncol = nage + 1)
      wham_dat_file[[2]]$dat$DAA_mats[[2]] <- matrix(0, nrow = N_rows, ncol = nage + 1)
      
    # release - also need additional rows if not using
    wham_dat_file[[1]]$dat$prop_rel_mats[[1]] <- matrix(0, nrow = N_rows, ncol = nage)
    wham_dat_file[[1]]$dat$prop_rel_mats[[2]] <- matrix(0, nrow = N_rows, ncol = nage)
    
    wham_dat_file[[2]]$dat$prop_rel_mats[[1]] <- matrix(0, nrow = N_rows, ncol = nage)
    wham_dat_file[[2]]$dat$prop_rel_mats[[2]] <- matrix(0, nrow = N_rows, ncol = nage)
    
    # index
    wham_dat_file[[1]]$dat$index_sel_end_age<-nage
    wham_dat_file[[2]]$dat$index_sel_end_age<-nage
    
    wham_dat_file[[1]]$dat$IAA_mats[[1]] <- cbind(seq(styear,endyear), get_dwindow(stock1$obs_sumIN, styear, endyear), rep(stock1$oe_sumIN, N_rows), get_dwindow(stock1$obs_paaIN, styear, endyear), rep(stock1$oe_paaIN, N_rows)) #year, value, CV, by-age, sample size
    wham_dat_file[[2]]$dat$IAA_mats[[1]] <- cbind(seq(styear,endyear), get_dwindow(stock2$obs_sumIN, styear, endyear), rep(stock2$oe_sumIN, N_rows), get_dwindow(stock2$obs_paaIN, styear, endyear), rep(stock2$oe_paaIN, N_rows)) #year, value, CV, by-age, sample size
    
    # testing
    #wham_dat_file[[1]]$dat$IAA_mats[[1]] <- cbind(seq(styear,endyear), get_dwindow(obs_sumIN, styear, endyear), rep(oe_sumIN, N_rows), get_dwindow(obs_paaIN, styear, endyear), rep(80, N_rows)) #year, value, CV, by-age, sample size
    
    # Recruitment CV
    wham_dat_file[[1]]$dat$recruit_cv <- rep(stock1$pe_RSA, N_rows)
    wham_dat_file[[2]]$dat$recruit_cv <- rep(stock2$pe_RSA, N_rows)
    
    #catch CV and catch effective sample size
    # !!!!! needs to be updated with rec CVS
    if(mproc[m,'CatchOEMis'] == 'TRUE'){
      ### !! need to be careful here with rec vs com oe when this is turned on !!

      wham_dat_file[[1]]$dat$catch_cv   <- matrix(c(rep(stock1$oe_sumcomCW_EM, N_rows), rep(stock1$oe_sumrecCW_EM, N_rows)), nrow = N_rows, nfleet)
      wham_dat_file[[1]]$dat$catch_Neff <- matrix(c(rep(stock1$oe_paacomCN_EM, N_rows), rep(stock1$oe_paarecCN_EM, N_rows)), nrow = N_rows, nfleet)
        
      wham_dat_file[[2]]$dat$catch_cv   <- matrix(c(rep(stock2$oe_sumcomCW_EM, N_rows), rep(stock2$oe_sumrecCW_EM, N_rows)), nrow = N_rows, nfleet)
      wham_dat_file[[2]]$dat$catch_Neff <- matrix(c(rep(stock2$oe_paacomCN_EM, N_rows), rep(stock2$oe_paarecCN_EM, N_rows)), nrow = N_rows, nfleet)
      
    }else if(mproc[m,'CatchOEMis'] == 'FALSE'){
        wham_dat_file[[1]]$dat$catch_cv   <- matrix(c(rep(stock1$oe_sumcomCW, N_rows), rep(stock1$oe_sumrecCW, N_rows)), nrow = N_rows, nfleet)
        wham_dat_file[[1]]$dat$catch_Neff <- matrix(c(rep(stock1$oe_paacomCN, N_rows), rep(stock1$oe_paarecCN, N_rows)), nrow = N_rows, nfleet)
        
        wham_dat_file[[2]]$dat$catch_cv   <- matrix(c(rep(stock2$oe_sumcomCW, N_rows), rep(stock2$oe_sumrecCW, N_rows)), nrow = N_rows, nfleet)
        wham_dat_file[[2]]$dat$catch_Neff <- matrix(c(rep(stock2$oe_paacomCN, N_rows), rep(stock2$oe_paarecCN, N_rows)), nrow = N_rows, nfleet)
    }
    
    #discard CV - need additional years even if not using
    wham_dat_file[[1]]$dat$discard_cv <- matrix(0, nrow = N_rows, nfleet)
    wham_dat_file[[2]]$dat$discard_cv <- matrix(0, nrow = N_rows, nfleet)
    
    #discard ESS (even if not using)
    wham_dat_file[[1]]$dat$discard_Neff <- matrix(0, nrow = N_rows, nfleet)
    wham_dat_file[[2]]$dat$discard_Neff <- matrix(0, nrow = N_rows, nfleet)
    
    
    
    # pull true starting numbers-at-age from OM
    
    wham_dat_file[[1]]$dat$N1_ini <- stock1$J1N[styear,]
    wham_dat_file[[2]]$dat$N1_ini <- stock2$J1N[styear,]
    
    wham_dat_file[[1]]$dat$q_ini <- stock1$qI      
    wham_dat_file[[2]]$dat$q_ini <- stock2$qI 
    
      
    wham_dat_file[[1]]$dat$F1_ini[1] <- exp(stock1$comF_full[styear]) 
    wham_dat_file[[1]]$dat$F1_ini[2] <- exp(stock1$recF_full[styear]) 
    
    wham_dat_file[[2]]$dat$F1_ini[1] <- exp(stock2$comF_full[styear]) 
    wham_dat_file[[2]]$dat$F1_ini[2] <- exp(stock2$recF_full[styear]) 
    
    # wham_dat_file[[1]]$dat$steepness_ini<-h
    
    
    if(mproc[m,'Lag'] == 'TRUE'){
      wham_dat_file[[1]]$dat$nfinalyear <- y-1
      wham_dat_file[[2]]$dat$nfinalyear <- y-1
    }
    else if(mproc[m,'Lag'] == 'FALSE'){
      wham_dat_file[[1]]$dat$nfinalyear <- y
      wham_dat_file[[2]]$dat$nfinalyear <- y
    }
    
    wham_dat_file[[1]]$dat$proj_ini <- c((y), -1, 3, -99, 1)
    wham_dat_file[[2]]$dat$proj_ini <- c((y), -1, 3, -99, 1)
    # 
    wham_dat_file[[1]]$dat$R_avg_start <- styear
    wham_dat_file[[1]]$dat$R_avg_end <- endyear
    
    wham_dat_file[[2]]$dat$R_avg_start <- styear
    wham_dat_file[[2]]$dat$R_avg_end <- endyear
    
    if(mproc[m,'ECOV'] == TRUE){
      stop("ecov not developed for two stock bsb")
      updates <- get_WHAMecov(stock_wham_settings)
      
      ecov <- updates$ecov
      
      ecov$mean <- as.matrix(get_dwindow(Tanom, styear, endyear))
      ecov$use_obs = matrix(1, ncol=1, nrow=length(ecov$mean)) # use all obs (=1)
      ecov$year <- styear:endyear
      #!ecov$lag <- stock_wham_settings$ecov$lag
      #!ecov$where <- stock_wham_settings$ecov$where
      stock_wham_settings$ecov <- ecov
      
      stock_wham_settings$recruit_model <- updates$recruit_model
      stock_wham_settings$NAA_re <- updates$NAA_re
      
    } 
    
    
    if(wham_dat_file[[1]]$dat$n_years == wham_dat_file[[2]]$dat$n_years){
      r_years <- wham_dat_file[[1]]$dat$n_years
    }else{stop("R years not equal")}

    if(mproc[m,'RFUN_NM'] == "hindcastMean"){
      stock_wham_settings$basic_info <- c(stock_wham_settings$basic_info, 
                            list(XSPR_R_avg_yrs = tail(1:r_years, mproc[m,'BREF_PAR0'])))
      
    }
    
    if(mproc[m,'RFUN_NM'] == "hindcastMeanAllyrs"){
      stock_wham_settings$basic_info <- c(stock_wham_settings$basic_info, 
                            list(XSPR_R_avg_yrs = 1:r_years))
      
    }
    
    # calls wham paramaterization set in wham_settings.R  
    input <- do.call(prepare_wham_input, c(list(asap3 = wham_dat_file), stock_wham_settings)) 
    
    
    # for the BRPs in the OM, when RFUN_NM == hindcastMean, the length of the R time series is set by BREF_PAR0
    # to have equal BRP estimation techniques:
    # otherwise, e.g., if RFUN_NM == hindcastMeanAllyrs, WHAM default is used, which is all years of R
    

    
    #### retaining fixed NAA to start, come back to this!!!!! 

      # Fix starting NAA at initial values (OM values)
  
      #input$map$log_N1 <- as.factor(matrix(data=rep(NA,16),nrow=1,ncol=8))
      
    
    
    
    
    # Fit wham model
    whamEst <- fit_wham(input, do.osa=F, MakeADFun.silent = TRUE, do.retro = TRUE,
                        n.peels = 3, do.check=TRUE)


    # Setting do.osa = TRUE results in "Error in getUserDLL() Multiple TMB models loaded" which is likely an issue with what model TMB is used by make_osa_residuals() - make_osa_resiudals() probably calls TMB::MakeADFun without specifying DLL = "wham"
    
    
    # Check if bad parameters were flagges
    badpar <- "badpar" %in% names(whamEst)
    
    # Convergence check for wham
    check <- check_convergence(whamEst, ret=TRUE) # May want to suppress printing to screen using sink()
    whamConverge <- ifelse((check$na_sdrep == FALSE & check$is_sdrep == TRUE & check$convergence == 0), TRUE, FALSE) # If no NAs in sdrep, hessian invertible and model thinks it is converged (small gradient) then model converged
    
    # set flags for file name
    con_flag <- ifelse(whamConverge, "Converged", "Failed")
    bad_flag <- ifelse(badpar, "BadPars", "NoBadPars")
    
    #save results from wham
    #saveRDS(whamEst, file = paste(ResultDirectory, "/WHAM_", stockName,'_', r, '_', y, "_", con_flag, "_", bad_flag, '.rdat', sep = '')) #??? probably don't want to save this, save a subset of results 
    print(c(r, y))
    
    #if(y == fmyearIdx){plot_wham_output(whamEst, dir.main = paste(getwd(),ResultDirectory, sep = "/"))}
    
    # Calculate Mohn's rho values
    MohnsRho<-NA
    MohnsRho <- try(mohns_rho(whamEst))
 
    # !!!! add rec catch output
    
    # Store WHAM results in final MSE output (indexed by stock i, rep r, and year y)
    stock1$wham_storage$SSB[[r]][[y]] <- whamEst$rep$SSB[,1]
    stock2$wham_storage$SSB[[r]][[y]] <- whamEst$rep$SSB[,2] 
    
    stock1$wham_storage$F_pop[[r]][[y]] <- exp(whamEst$rep$log_F_tot) # this is total F so its the same for each stock
    stock2$wham_storage$F_pop[[r]][[y]] <- exp(whamEst$rep$log_F_tot) # this is total F so its the same for each stock
    
    stock1$wham_storage$F[[r]][[y]] <-  apply(exp(whamEst$rep$log_FAA_by_region[1,,]),1,max)
    stock2$wham_storage$F[[r]][[y]] <-  apply(exp(whamEst$rep$log_FAA_by_region[2,,]),1,max)
    
    stock1$wham_storage$FAA[[r]][[y]] <- exp(whamEst$rep$log_FAA_by_region[1,,])
    stock2$wham_storage$FAA[[r]][[y]] <- exp(whamEst$rep$log_FAA_by_region[2,,])
    
    #whamEst$rep$pred_catch[catch1, rec1, catch2, rec2]
    stock1$wham_storage$Catch[[r]][[y]] <- rowSums(whamEst$rep$pred_catch[,1:2]) 
    stock2$wham_storage$Catch[[r]][[y]] <- rowSums(whamEst$rep$pred_catch[,3:4]) 
    
    stock1$wham_storage$FMSY[[r]][[y]] <- exp(whamEst$rep$log_FXSPR_static) # there is only one F RP for multi
    stock2$wham_storage$FMSY[[r]][[y]] <- exp(whamEst$rep$log_FXSPR_static)
    
    stock1$wham_storage$SSBMSY[[r]][[y]] <- exp(whamEst$rep$log_SSB_FXSPR_static)[1] # three in joint SSBMSY 
    stock2$wham_storage$SSBMSY[[r]][[y]] <- exp(whamEst$rep$log_SSB_FXSPR_static)[2]
    
    stock1$wham_storage$SSBMSY_pop[[r]][[y]] <- exp(whamEst$rep$log_SSB_FXSPR_static)[3] 
    stock2$wham_storage$SSBMSY_pop[[r]][[y]] <- exp(whamEst$rep$log_SSB_FXSPR_static)[3]
    
    #wham_storage$MSY[[r]][[y]] <- exp(whamEst$rep$log_Y_FXSPR_static)[1]

    stock1$wham_storage$checkConvergence[[r]][[y]] <- whamConverge
    stock2$wham_storage$checkConvergence[[r]][[y]] <- whamConverge
    
    stock1$wham_storage$MohnsRho_SSB[[r]][[y]] <- MohnsRho$SSB[1]
    stock2$wham_storage$MohnsRho_SSB[[r]][[y]] <- MohnsRho$SSB[2]
    
    stock1$wham_storage$MohnsRho_F[[r]][[y]] <- MohnsRho$Fbar[1]
    stock2$wham_storage$MohnsRho_F[[r]][[y]] <- MohnsRho$Fbar[2]
    
    stock1$wham_storage$MohnsRho_N[[r]][[y]] <- MohnsRho$naa[1,1,]
    stock2$wham_storage$MohnsRho_N[[r]][[y]] <- MohnsRho$naa[2,2,]
    
    stock1$wham_storage$pars_q[[r]][[y]] <- tail(whamEst$rep$q[,1], n=1) # Save only final q estimate, may revise in future but only a single value can be retained or get_fillRepArrays throws an error!!!
    stock2$wham_storage$pars_q[[r]][[y]] <- tail(whamEst$rep$q[,2], n=1)
    
    stock1$wham_storage$comF[[r]][[y]] <- apply(whamEst$rep$FAA[1,,], 1, max) #FAA is 4 fleet x years x 8 ages
    stock1$wham_storage$recF[[r]][[y]] <- apply(whamEst$rep$FAA[2,,], 1, max)
    
    stock2$wham_storage$comF[[r]][[y]] <- apply(whamEst$rep$FAA[3,,], 1, max) #FAA is 4 fleet x years x 8 ages
    stock2$wham_storage$recF[[r]][[y]] <- apply(whamEst$rep$FAA[4,,], 1, max)
    
    stock1$wham_storage$comCatch[[r]][[y]] = whamEst$rep$pred_catch[,1]
    stock1$wham_storage$recCatch[[r]][[y]] = whamEst$rep$pred_catch[,2]
    
    stock2$wham_storage$comCatch[[r]][[y]] = whamEst$rep$pred_catch[,3]
    stock2$wham_storage$recCatch[[r]][[y]] = whamEst$rep$pred_catch[,4]
    
    stock1$wham_storage$Catch_pop[[r]][[y]] <- rowSums(whamEst$rep$pred_catch)
    stock2$wham_storage$Catch_pop[[r]][[y]] <- rowSums(whamEst$rep$pred_catch)
      
    stock1$wham_storage$comSelAA[[r]][[y]] <- whamEst$rep$selAA[[1]]
    stock1$wham_storage$recSelAA[[r]][[y]] <- whamEst$rep$selAA[[2]]
    stock1$wham_storage$IndSelAA[[r]][[y]] <- whamEst$rep$selAA[[5]]
    
    stock2$wham_storage$comSelAA[[r]][[y]] <- whamEst$rep$selAA[[3]]
    stock2$wham_storage$recSelAA[[r]][[y]] <- whamEst$rep$selAA[[4]]
    stock2$wham_storage$IndSelAA[[r]][[y]] <- whamEst$rep$selAA[[6]]
    
    # there are four sets of NAA devs because also stock 1 in region 2, these are 0's if no movement 
    stock1$wham_storage$NAAdevs[[r]][[y]] <- whamEst$rep$NAA_devs[1,1,,]
    stock2$wham_storage$NAAdevs[[r]][[y]] <- whamEst$rep$NAA_devs[2,2,,]


    stock1$wham_storage$R[[r]][[y]] <- whamEst$rep$NAA[1,1,,1]
    stock2$wham_storage$R[[r]][[y]] <- whamEst$rep$NAA[2,2,,1]
      #wham_storage$CAA[[r]][[y]] <- whamEst$rep$pred_CAA[1,,]
      
      ####################### Need to figure out ECOV stuff for multi-wham
      
      # save results
        res = list()
        for(n in 1:length(stock)){
          
        if (n == 1) {
            com_idx <- n
            rec_idx <- n + 1
            ind_idx <- n + 4
          } else if (n == 2){
            com_idx <- n + 1
            rec_idx <- n + 2
            ind_idx <- n + 4
          }
          
        res[[n]] <- list(
          FMSY = exp(whamEst$rep$log_FXSPR_static),
          SSBMSY = exp(whamEst$rep$log_SSB_FXSPR_static)[n],
          SSBMSY_pop = exp(whamEst$rep$log_SSB_FXSPR_static)[3],
          waa.fleet= matrix(whamEst$input$data$waa[n+1,1,], nrow = 1), #rows 1 & 2 are N and 3 and 4 are S so +1 works for both regions
          
          selC.fleet= whamEst$rep$selAA[[com_idx]],
          selR.fleet= whamEst$rep$selAA[[rec_idx]],
          sel.Index = whamEst$rep$selAA[[ind_idx]],
          
          NAA.devs = whamEst$rep$NAA_devs[n,n,,],
          M=tail(whamEst$rep$MAA[n,n,,1],1),  # assumes M is constant across ages and saves the most recent value
          maturity=tail(whamEst$input$data$mature[n,,],1), # Last row of maturity input, !!! only works if maturity constant over time
          R= whamEst$rep$NAA[n,n,,1],
          SSB= whamEst$rep$SSB[,n],
          J1N= tail(whamEst$rep$NAA[n,n,,1:nage],1),
          F.report = exp(whamEst$rep$log_F_tot),
          
   
          
          comF.report= apply(whamEst$rep$FAA[com_idx,,], 1, max),
          recF.report= apply(whamEst$rep$FAA[rec_idx,,], 1, max),
          
          comcatch = whamEst$rep$pred_catch[,com_idx],
          reccatch =  whamEst$rep$pred_catch[,rec_idx],
          
          catch =   rowSums(whamEst$rep$pred_catch)
        )}
        } ) # Close stock object
  return (out)
}