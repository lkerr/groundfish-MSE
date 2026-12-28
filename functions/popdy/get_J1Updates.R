#Bulk of the OM
get_J1Updates <- function(stock){

  out <- within(stock, {

    # calculate length-at-age in year y
    laa[y,] <- get_lengthAtAge(type=laa_typ, par=laa_par,
                               ages=fage:page, Tanom=Tanom[y])
    # other option here is get_size which tries to take temperature
    # into account. Needs some work there though.

    # calculate weight-at-age in year y
    waa[y,] <- get_weightAtAge(type=waa_typ, par=waa_par,
                               laa=laa[y,], inputUnit='kg',y=y,fmyearIdx=fmyearIdx)

    # calculate maturity in year y
    mat[y,] <- get_maturity(type=mat_typ, par=mat_par, laa=laa[y,],y=y,fmyearIdx=fmyearIdx)

    # calculate recruits in year y based on the SSB in years previous
    # (depending on the lag) and temperature
    SSB[y] <- sum(J1N[y-fage,] * mat[y,] * waa[y-fage,])

    #If hockey-stick function is used, the early block indicates that the last
    #10 years of recruitment will be used in the cumulative distribution function (cdf)
    #The early block is used for 'historical' recruitment. This only matters if the
    #assessment history is not used for the historical time period.
    #The late block indicates that the last 20 years of recruitment will be used in
    #the cdf. The late block is used for recruitment during the management procedure
    #period.
    if (y < fmyearIdx){
    Rout <- get_recruits(type=R_typ, type2='True', par=Rpar, S=SSB[y], block = 'early',
                         TAnom=Tanom[y], pe_R = pe_R, R_ym1 = R[y-1],
                         Rhat_ym1 = Rhat[y-1],R_est=parpop$R)
    }
    if (y >= fmyearIdx){
      Rout <- get_recruits(type=R_typ, type2='True', par=Rpar, S=SSB[y], block = 'late',
                           TAnom=Tanom[y], pe_R = pe_R, R_ym1 = R[y-1],
                           Rhat_ym1 = Rhat[y-1],R_est=parpop$R)
    }
    R[y] <- Rout[['R']]
    Rhat[y] <- Rout[['Rhat']]
    R[y] <- ifelse(R[y] < 0, 0, R[y])

    # calculate the selectivity in year y (changes if the laa changes)
    slxC[y,] <- get_slx(type=selC_typ, par=selC, laa=laa[y,])
    slxR[y,] <- get_slx(type=selR_typ, par=selR, laa=laa[y,])
    slxI[y,] <- get_slx(type=selI_typ, par=selI, laa=NULL)

    if (y < fmyearIdx){
    natM[y] <- init_M
    }
    else {
    natM[y] <- M
    }

      # option to overwrite calculated values with historic assessment input values for each year
    if (histAssess == TRUE) {
      for(i in 1:nstock){ ## i doesn't appear to index anything in this code chunk or nested functions. i.e., there is only one set of historical assessment values regardless of nstocks
        if(y %in% assess_vals$assessdat$MSEyr){
        
        rep_assess <- get_AssessVals()
        F_full[y] <- rep_assess$fish_mort
        
        if(nfleet == 2){
        comF_full[y] <- rep_assess$fish_commort
        recF_full[y] <- rep_assess$fish_recmort
        }
        R[y] <- rep_assess$rec
        natM[y] <- rep_assess$nat_mort
      }
    }
  }

    # Add NAA deviations if in historical period and they exist. Otherwise, assume 0.
    devs <- if (histAssess == F |
                is.null(assess_vals$NAA_deviations)) {rep(0, nage)} else {
                  
                  if(y %in% (assess_vals$assessdat$MSEyr %>% head(-1))){
                    assess_vals$NAA_deviations %>%
                    dplyr::filter(MSEyr == y) %>% pull(re)
                  
                    }else if(y > max(assess_vals$assessdat$MSEyr)){
                    # add in mean + sd to carry forward
                      assess_vals$NAA_m_sd %>%
                        group_by(age) %>%
                        mutate(re = rnorm(1, mean = mean, sd = sd)) %>% pull(re)  # sd = sd for the true sd
                        
                    
                  }else{re = 0}
    
                }

    # calculate what the Jan 1 population numbers are for year y, which
    # depend on the numbers and mortality rate in the previous year and
    # on the recruitment and naa deviations in this year
    J1N[y,] <- get_J1Ny(J1Ny0=J1N[y-1,], Zy0=Z[y-1,], Ry1 = R[y], devs = devs)

    # calculate the predicted catch in year y, the catch weight and the
    # proportions of catch numbers-at-age. Add small number in case F=0


    
    if(nfleet == 2){
      
      
      comCN[y,] <- get_2fcatch(comF_full = comF_full[y],
                               recF_full = recF_full[y],
                               M = natM[y],
                               N = J1N[y,],
                               selC = slxC[y,],
                               selR = slxR[y,],
                               type = "com")
      
      recCN[y,] <- get_2fcatch(comF_full = comF_full[y],
                               recF_full = recF_full[y],
                               M = natM[y],
                               N = J1N[y,],
                               selC = slxC[y,],
                               selR = slxR[y,],
                               type = "rec")
      
      CN[y,] <- comCN[y,] + recCN[y,]
      
      
    }else{
      
      CN[y,] <- get_catch(F_full=F_full[y], M=natM[y],
                          N=J1N[y,], selC=slxC[y,]) + 1e-3
      
    }
    
    # get Z for the current year
    if(nfleet == 2){
      
      Z[y,] <- ((comF_full[y]*slxC[y,]) + (recF_full[y]*slxR[y,])) + natM[y]
      
    }else{
    Z[y,] <- F_full[y]*slxC[y,] + natM[y]
    }

    
    
    # calculate SSB for the current year AEW

    SSB_cur[y] <- sum(J1N[y,] * mat[y,] * waa[y,])

  })

  return(out)

}
