# Script to create containers (necessary because the main
# script uses loops that it fills)

get_containers <- function(stockPar){
  
  yxage = matrix(NA, nrow=nyear, ncol=stockPar$nage)
  yx0 = rep(NA, nyear)
  est = matrix(NA,nyear,106)
  age = stockPar$nage
  
  nomyear = nyear - (stockPar$ncaayear + fyear + nburn)
  nmproc = nrow(mproc)

  save_vector_ann = array(data = NA,
                          dim = c(nrep, nmproc, nyear),
                          dimnames = list(paste0('rep', 1:nrep), 
                                          paste0('mproc', 1:nmproc),
                                          paste0('nyear', 1:nyear)))
  
  save_vector_ann2 = array(data = NA,
                          dim = c(nrep, nmproc, nyear,nyear),
                          dimnames = list(paste0('rep', 1:nrep), 
                                          paste0('mproc', 1:nmproc),
                                          paste0('nyear', 1:nyear),
                                          paste0('nyear', 1:nyear)))
  
  save_vector_ann3 = array(data = NA,
                           dim = c(nrep, nmproc, nyear, age),
                           dimnames = list(paste0('rep', 1:nrep), 
                                           paste0('mproc', 1:nmproc),
                                           paste0('nyear', 1:nyear),
                                           paste0('nage',1:age)))
  
  
  
  # Revised container style (index by rep and year, repeated by mproc when stock object generated for each mproc)
  rep_year_container = vector(mode='list', length = nrep)
  for(irep in 1:nrep){
    rep_year_container[[irep]] <- vector(mode='list', length = nyear)
  }
  
  out <- list(
    
    # Containers that save the simulation data
    J1N = yxage,
    CN = yxage,
    CN_temp = yxage,
    codCW = yxage,
    codCW2 = yx0,
    CW = yxage,
    
    CatchProjOM = yx0,
    CatchProjEM = yx0,
    
    IN = yxage,
    IJ1= yxage,
    laa = yxage,
    waa = yxage,
    Z = yxage,
    slxC = yxage,
    slxI = yxage,
    mat = yxage,
    F_full = yx0,
    F_fullAdvice = yx0,
    FTrueTarget = yx0,
    
    F_projected = yx0,
    F_projected_cv = yx0,
    
    ABC = yx0,
    OFL = yx0,
    
    pstar_applied = yx0,
    cv_applied = yx0,
    fratio_applied_EM = yx0,
    
    ACL = yx0,
    R = yx0,
    Rhat = yx0,
    N=yx0,
    SSB = yx0,
    RPmat = matrix(NA, nrow=nyear, ncol=4,
                   dimnames = list(paste0(1:nyear), 
                                   c('FRefP', 'BRefP','FRefPT', 'BRefPT'))),
    OFdStatus = yx0,
    mxGradCAA = yx0,
    OFgStatus = yx0,
    natM = yx0,
    
    # Containers that have corresponding outputs for the
    # assessment model
    
    # catch weight
    sumCW = yx0,
    obs_sumCW = yx0,
    
    # total survey index in numbers
    sumIN = yx0,
    obs_sumIN = yx0,
    
    # total survey index in weight (if obs_sumIW is needed see note in
    # get_indexData comments)
    sumIW = yx0,
    obs_sumIW = yx0,
    
    # catch proportions-at-age
    paaCN = yxage,
    obs_paaCN = yxage,
    
    # survey proportions-at-age
    paaIN = yxage,
    obs_paaIN = yxage,
    
    # fishing effort
    effort = yx0,
    obs_effort = yx0,
    # Stock assessment model results
    relE_qI = yx0,
    relE_qC = yx0,
    relE_selCs0 = yx0,
    relE_selCs1 = yx0,
    relE_ipop_mean = yx0,
    relE_ipop_dev = yx0,
    relE_R_dev = yx0,
    relE_SSB = yx0,
    relE_N= yx0,
    relE_IN = yx0,
    relE_CW = yx0,
    relE_R = yx0, #AEW
    relE_F = yx0, #AEW
    SSB_cur = yx0, #AEW
    conv_rate = yx0,#MDM
    Mohns_Rho_SSB = yx0,
    Mohns_Rho_N = yx0,#MDM
    Mohns_Rho_F = yx0,#MDM
    Mohns_Rho_R = yx0,#MDM
    mincatchcon = yx0, #MDM
    relTermE_SSB = NA,#MDM
    relTermE_CW = NA,#MDM
    relTermE_IN = NA,#MDM
    relTermE_qI = NA,#MDM
    relTermE_R = NA,#MDM
    relTermE_F = NA,
    SSBest = save_vector_ann2, 
    Fest = save_vector_ann2, 
    Catchest = save_vector_ann2, 
    Rest = save_vector_ann2,
    
    # Econ model containers
    # Total Weight of catch
    econCW= yx0, 
    
    # container to hold operating/assessment model results
    # (operating model-assessment model comparison)
    
    dn_rep = paste0('rep', 1:nrep),
    dn_omyear = paste0('year', 1:nomyear),
    dn_mproc = paste0('mproc', 1:nmproc),
    
    omval = list(
      N = save_vector_ann,
      SSB = save_vector_ann,
      R = save_vector_ann,
      F_full = save_vector_ann,
      F_fullAdvice = save_vector_ann,
      FTrueTarget = save_vector_ann,
      
      F_projected = save_vector_ann,
      F_projected_cv = save_vector_ann,
      ABC = save_vector_ann,
      OFL = save_vector_ann,
      
      pstar_applied = save_vector_ann,
      cv_applied = save_vector_ann,
      fratio_applied_EM = save_vector_ann,
      
      ACL = save_vector_ann,
      econCW= save_vector_ann, 
      sumCW = save_vector_ann,
      
      obs_sumCW = save_vector_ann,

      Index = save_vector_ann,
      obs_Index = save_vector_ann,
      
      paaCN = save_vector_ann3,
      paaIN = save_vector_ann3,
      
      obs_paaCN = save_vector_ann3,
      obs_paaIN = save_vector_ann3,
      
      CatchProjOM = save_vector_ann,
      CatchProjEM = save_vector_ann,
      
      annPercentChange = save_vector_ann, #cheap ... not really vector.
      meanSizeCN = save_vector_ann,
      meanSizeIN = save_vector_ann,
      FPROXY = save_vector_ann,
      SSBPROXY = save_vector_ann,
      FPROXYT = save_vector_ann,
      SSBPROXYT = save_vector_ann,
      FPROXYT2 = save_vector_ann,
      SSBPROXYT2 = save_vector_ann,
      SSBRATIO = save_vector_ann,
      SSBRATIOT = save_vector_ann,
      SSBRATIOT2 = save_vector_ann,
      FRATIO = save_vector_ann,
      FRATIOT = save_vector_ann,
      FRATIOT2 = save_vector_ann,
      OFdStatus = save_vector_ann,
      mxGradCAA = save_vector_ann,
      relE_qI = save_vector_ann,
      relE_qC = save_vector_ann,
      relE_selCs0 = save_vector_ann,
      relE_selCs1 = save_vector_ann,
      relE_ipop_mean = save_vector_ann,
      relE_ipop_dev = save_vector_ann,
      relE_R_dev = save_vector_ann,
      relE_SSB = save_vector_ann,
      relE_N = save_vector_ann,
      relE_IN = save_vector_ann,
      relE_CW = save_vector_ann,
      relE_R = save_vector_ann, #AEW
      relE_F = save_vector_ann, #AEW
      OFgStatus = save_vector_ann, #AEW
      SSB_cur = save_vector_ann, #AEW
      natM = save_vector_ann, #AEW
      conv_rate = save_vector_ann, #MDM
      Mohns_Rho_SSB = save_vector_ann,
      Mohns_Rho_N = save_vector_ann,#MDM
      Mohns_Rho_F = save_vector_ann,#MDM
      Mohns_Rho_R = save_vector_ann,#MDM
      mincatchcon = save_vector_ann, #MDM
      relTermE_SSB = save_vector_ann,#MDM
      relTermE_CW = save_vector_ann,#MDM
      relTermE_IN = save_vector_ann,#MDM
      relTermE_qI = save_vector_ann,#MDM
      relTermE_R = save_vector_ann,#MDM
      relTermE_F = save_vector_ann,
      SSBest = save_vector_ann2,
      Fest = save_vector_ann2,
      Catchest = save_vector_ann2,
      Rest = save_vector_ann2
    ),
    
    om_settings = NULL, # Empty storage for OM settings/values, fill below
    wham_storage = NULL
    
  ) # End definition of "out" (returned object)
  
  # Define om_settings structure 
  out$om_settings <- list(om_qI = rep_year_container, # indexed by [[irep]][[iyear]]
                          om_qC = rep_year_container)
  
  assess_vals = list(
    assess_dat=as.data.frame(list(
      Year=c(rep(999,nyear)),
      F=c(rep(999,nyear)),
      R=c(rep(999,nyear)),
      M=c(rep(999,nyear)),
      MSEyr=c(rep(999,nyear)))),
    assess_st_yr=999,
    NAA_deviations = NA
  )
  
  out$hcr <- rep_year_container
  
  # If one of the assessment models is WHAM this storage container will be created for each stock but only populated for those stocks using WHAM
  # All items in this list can be indexed by wham_storage$listObjects[[irep]][[iyr]]
  if("WHAM" %in% mproc[,'ASSESSCLASS']){
    store_SSB = vector(mode='list', length = nrep)
    store_F = vector(mode='list', length = nrep)
    store_FAA = vector(mode='list', length = nrep)
    store_R = vector(mode='list', length = nrep)
    store_NAA = vector(mode='list', length = nrep)
    store_Catch = vector(mode='list', length = nrep)
    store_CAA = vector(mode='list', length = nrep)
    store_FMSY = vector(mode='list', length = nrep)
    store_SSBMSY = vector(mode='list', length = nrep)
    store_MSY = vector(mode='list', length = nrep)
    store_SelAA = vector(mode='list', length = nrep)
    store_fleetSelAA = vector(mode='list', length = nrep)
    store_IndSelAA = vector(mode='list', length = nrep)
    store_NAAdevs = vector(mode='list', length = nrep)

    store_Convergence = vector(mode='list', length=nrep)
    store_BadParamFlag = vector(mode='list', length=nrep)
    store_MohnsRho_SSB = vector(mode='list', length=nrep)
    store_MohnsRho_F = vector(mode='list', length=nrep)
    store_MohnsRho_R = vector(mode='list', length=nrep)
    store_MohnsRho_N = vector(mode='list', length=nrep)
    
    store_SSBcv = vector(mode='list', length = nrep)
    
    store_pars_Ecovbeta = vector(mode='list', length=nrep)
    store_pars_q = vector(mode='list', length=nrep)
    store_pars_Ecov_process = vector(mode='list', length=nrep)
    
    for(irep in 1:nrep){
      store_SSB[[irep]] <- vector(mode='list', length = nyear)
      store_F[[irep]] <- vector(mode='list', length = nyear)
      store_FAA[[irep]] <- vector(mode='list', length = nyear)
      store_R[[irep]] <- vector(mode='list', length = nyear)
      store_NAA[[irep]] <- vector(mode='list', length = nyear)
      store_Catch[[irep]] <- vector(mode='list', length = nyear)
      store_CAA[[irep]] <- vector(mode='list', length = nyear)
      store_FMSY[[irep]] <- rep(NA, nyear) # Single time series since a single value in each year
      store_SSBMSY[[irep]]  <- rep(NA, nyear) # Single time series since a single value in each year
      store_MSY[[irep]]  <- rep(NA, nyear) # Single time series since a single value in each year
      store_SelAA[[irep]] <- vector(mode='list', length = nyear)
      store_fleetSelAA[[irep]] <- vector(mode='list', length = nyear)
      store_IndSelAA[[irep]] <- vector(mode='list', length = nyear)
      store_NAAdevs[[irep]] <- vector(mode='list', length = nyear)
      
      store_Convergence[[irep]] <- rep(NA, nyear) # Single time series, will only populate years where assessment run
      store_BadParamFlag[[irep]] <- rep(NA, nyear) # Single time series, will only populate years where assessment run
      
      
      store_MohnsRho_SSB[[irep]] <- rep(NA, nyear) # Single time series since a single value in each year
      store_MohnsRho_F[[irep]] <- rep(NA, nyear) # Single time series since a single value in each year
      store_MohnsRho_R[[irep]] <- rep(NA, nyear) # Single time series since a single value in each year
      store_MohnsRho_N[[irep]] <- vector(mode='list', length = nyear)
      
      store_SSBcv[[irep]] <- vector(mode='list', length = nyear)
      
      store_pars_Ecovbeta[[irep]] <- vector(mode='list', length = nyear)
      store_pars_q[[irep]] <- vector(mode='list', length = nyear)
      store_pars_Ecov_process[[irep]] <- vector(mode='list', length = nyear)
    }
    
    wham_storage_temp <- list(
      SSB = store_SSB,
      F = store_F,
      FAA = store_FAA,
      R = store_R,
      NAA = store_NAA,
      Catch = store_Catch,
      CAA = store_CAA,
      FMSY = store_FMSY,
      SSBMSY = store_SSBMSY,
      MSY = store_MSY,
      SelAA = store_SelAA,
      fleetSelAA = store_fleetSelAA,
      IndSelAA = store_IndSelAA,
      NAAdevs = store_NAAdevs,
      checkConvergence = store_Convergence,
      checkBadParams = store_BadParamFlag,
      MohnsRho_SSB = store_MohnsRho_SSB,
      MohnsRho_F = store_MohnsRho_F,
      MohnsRho_R = store_MohnsRho_R,
      MohnsRho_N = store_MohnsRho_N,
      
      SSBcv = store_SSBcv,
      
      pars_Ecov_beta = store_pars_Ecovbeta,
      pars_Ecov_process = store_pars_Ecov_process,
      pars_q = store_pars_q
    )
    
    # Replicate for each stock (only populated if assessment uses WHAM), rather than setting multiple rows as for other MSE results above
    out$wham_storage <- wham_storage_temp # rep(list(rlang::duplicate(wham_storage_temp, shallow = FALSE)), nrow(mproc))
  }
  
  return(out)
  
}