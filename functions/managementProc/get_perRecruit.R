## The YPR doesn't quite line up exactly with GN's version in his fishmethods
## package. It's close but not quite. This should be resolved.

# Function to return either Yield-per-recruit, Spawning biomass-per-recruit,
# or Spawning potential ratio.
# 
# parmgt: a 1-row data frame of management parameters. The operational
#         component of parmgt for this function is the (1-row) columns
#         "FREF_TYP" and "FREF_PAR0". FREF_TYP indicates the type of model
#         that should be used to calculate the F reference point and
#         FREF_PAR0 is the associate F level (e.g., 0.4 for F40% if you are
#         using SPR or 0.1 for F0.1 if you are using YPR). The options
#         and associated reference points are:
#         
#           * for YPR, the level of slope of the YPR curve that is x% of the
#             origin slope (e.g., par=0.1 for F_0.1)
#     
#           * for SSBR, the desired level of spawner biomass-per-recruit
#      
#           * for SPR, the desired ratio of spawner biomass-per-recruit 
#             relative to the level of spawner biomass-per-recruit at the 
#             origin (e.g., par=0.4 for F_40%)
# 
# parpop: named list of population parameters (vectors) needed for the 
#         simulation including selectivity (sel), weight-at-age (waa),
#         recruitment (R), maturity (mat) and natural mortality (M).
#         Natural mortality can be a vector or a scalar. Vectors have
#         one value per age class. 
# 
# nage: number of ages to consider -- some large number and doesn't really
#       need to be an argument. Note that the length of the input vectors
#       do not have to match nage -- the last values in those vectors will
#       be extended out until the vectors are the same length as nage.
#       
# nF: number of fully selected values of fishing mortality to test (i.e., 
#     the increment)
#     
# nFrep: number of fully selected values of fishing mortality to report out
#        in the matrix of results (i.e., for plotting a curve). Note that
#        the reference points will be calculated based on nF, nFrep is just
#        for the output matrix.

get_perRecruit <- function(parmgt, parpop, 
                           nage=100, nF=1000, nFrep=100){
  
  if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){
    
    if(is.null(parpop$mat_1) & is.null(parpop$mat_2) & parmgt$FREF_TYP == 'SPR'){
      stop('get_perRecruit: must provide maturity if using SPR')
  }}else if(is.null(parpop$mat) & parmgt$FREF_TYP == 'SPR'){
    stop('get_perRecruit: must provide maturity if using SPR')
  }
  
  
  if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE) & parmgt$FREF_TYP != "SPR"){
    stop("BSB two stock integration only works with SPR FREF")
  }
  

  # If M is not a vector make it a vector
  if(length(parpop$M) == 1 & nfleet == 2){
    
     if (length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){
    parpop$M <- rep(parpop$M, length(parpop$selC_1)) # sels are the same length
     }else{
       parpop$M <- rep(parpop$M, length(parpop$selC))
    }
    

    
  } else if (length(parpop$M) == 1 & nfleet != 2){
    
    parpop$M <- rep(parpop$M, length(parpop$sel)) 
    
  } 
  
  
  
  
 
  

  
    
  
  
  
  # potential levels of F for INSIDE the function (i.e., not output)
  F_full <- seq(0, 4, length.out = nF)
  #comF_full <- seq(0, 2, length.out = nF)
  #recF_full <- seq(0, 2, length.out = nF)
  
  # Initial level for number of recruits
  N_init <- 1
  
  # Adjust input vectors so they match with the number of ages
  # over which the Y/R or SSB/R is being applied.
  if(nfleet == 2){
    if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){
      selC_1 <-  c(c(parpop$selC_1), rep(tail(c(parpop$selC_1), 1), nage-length(parpop$selC_1)))
      selR_1 <-  c(c(parpop$selR_1), rep(tail(c(parpop$selR_1), 1), nage-length(parpop$selR_1))) 
      
      selC_2 <-  c(c(parpop$selC_2), rep(tail(c(parpop$selC_2), 1), nage-length(parpop$selC_2)))
      selR_2 <-  c(c(parpop$selR_2), rep(tail(c(parpop$selR_2), 1), nage-length(parpop$selR_2)))
      
    }else{
    selC <-  c(c(parpop$selC), rep(tail(c(parpop$selC), 1), nage-length(parpop$selC)))
    selR <-  c(c(parpop$selR), rep(tail(c(parpop$selR), 1), nage-length(parpop$selR)))
    }
  }else{
    sel <- c(c(parpop$sel), rep(tail(c(parpop$sel), 1), nage-length(parpop$sel)))
  }
  
  if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){
    waa_1 <- c(c(parpop$waa_1), rep(tail(c(parpop$waa_1), 1), nage-length(parpop$waa_1)))
    waa_2 <- c(c(parpop$waa_2), rep(tail(c(parpop$waa_2), 1), nage-length(parpop$waa_2)))
  }else{waa <- c(c(parpop$waa), rep(tail(c(parpop$waa), 1), nage-length(parpop$waa)))}
  
  
  #If weight-at-age is misspecified, make sure it is misspecified in per recruit estimation
  if (stock[[1]]$waa_mis==TRUE){
    waa<-c(c(stock[[1]]$waa[1,]), rep(tail(c(parpop$waa), 1), nage-length(parpop$waa)))
  }

  # M is the same for both BSB stocks
  M <- c(c(parpop$M), rep(tail(c(parpop$M), 1), nage-length(parpop$M)))
  
  
  if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){
    mat_1 <- c(c(parpop$mat_1), rep(tail(c(parpop$mat_1), 1), nage-length(parpop$mat_1)))
    mat_2 <- c(c(parpop$mat_2), rep(tail(c(parpop$mat_2), 1), nage-length(parpop$mat_2)))
  }else{mat <- c(c(parpop$mat), rep(tail(c(parpop$mat), 1), nage-length(parpop$mat)))}
  
  
  
  
  
  #if(!is.null(parpop$mat)){
  #  mat <- c(parpop$mat, rep(tail(parpop$mat, 1), nage-length(parpop$mat)))
  #}
 
  # Generate Yield- and SSB-at-age
  Y <- numeric(length(F_full))
  SSB <- numeric(length(F_full))
  
  for(i in seq_along(Y)){
    # Calculate mortality, survival and catch
    if(nfleet == 2){
     
      
      if(length(nstock == 2) & all(str_detect(stockNames, "blackseabass") == TRUE)){

        
      #### need a selectivity that is representative of all 4 fleets and their proportions  
        
        
        scom_1 <- selC_1 * parpop$pcom1.temp
        srec_1 <- selR_1 * parpop$prec1.temp
        
        scom_2 <- selC_2 * parpop$pcom2.temp
        srec_2 <- selR_2 * parpop$prec2.temp
        
        sel.z <- scom_1 + srec_1 + scom_2 + srec_2
      
        F <- sel.z * F_full[i]
        
        # need a stock percentage for mat and waa below
        
        waa <- (waa_1 * parpop$pstock1) + (waa_2 * parpop$pstock2)
        mat <- (mat_1 * parpop$pstock1) + (mat_2 * parpop$pstock2)
        }else{
        
      pcom <- parpop$pcom.temp
      
      
      scom <- selC * pcom
      srec <- selR * (1-pcom)
      sel.z <- scom + srec
      
      F <- sel.z * F_full[i]}
    
    }else{
      F <- sel * F_full[i]
    }
    
    Z <- c(0, F[-length(F)] + M[-length(M)])
    N <- N_init * exp(-cumsum(Z))
    C <- sapply(1:length(N), function(x) 
                F[x] / (F[x] + M[x]) * N[x] * (1 - exp(-F[x] - M[x])))

    # calculate yield and ssb over lifetime given the level of
    # fishing mortality
    Y[i] <- C %*% c(waa) # (use c() for proper formatting)
    SSB[i] <- sum(N * waa * mat)
    
  }
  
  if(parmgt$FREF_TYP == 'YPR'){
    ## find F(x)
    # get all slopes
    slp <- sapply(2:length(Y), function(i){
                   (Y[i] - Y[i-1]) / (F_full[i] - F_full[i-1])}) 
    
    # slope at the origin
    slpo <- slp[1]
    
    # reference slope
    slpr <- parmgt$FREF_PAR0 * slpo
    
    # find the F @ reference slope
    Fref <- F_full[which.min(abs(slp - slpr))]
         
    # SSB / R at the reference point
    SSBatRP <- SSB[which.min(abs(slp - slpr))]
   
    # for outputs
    yvalue <- Y
    
  }else if(parmgt$FREF_TYP == 'SSBR'){
    
    # find the F @ the specified level of SSB/R. Recall that SSB is the
    # expected SSB over the lifetime of a single individual and that
    # parmgt$FREF_PAR0 still refers to a level of SSB/R because we're in the 
    # realm of F-based reference points. Noting this just because subtracting
    # something that looks like F from something that looks like SSB makes
    # no sense at first blush.
    
    Fref <- F_full[which.min(abs(SSB - parmgt$FREF_PAR0))]
    
    # SSB / R at the reference point
    SSBatRP <- SSB[which.min(abs(SSB - parmgt$FREF_PAR0))]
      
    # for outputs
    yvalue <- SSB
    
  }else if(parmgt$FREF_TYP == 'SPR'){

    # maximum level for SSBR will occur at F[1] where F_full=0
    SSBRmax <- SSB[1]
    
    # ratios of SSBR to maximum SSBR
    SSBR_ratio <- SSB / SSBRmax
    
    # find the F @ the specified level of F_X%
    Fref <- F_full[which.min(abs(SSBR_ratio - parmgt$FREF_PAR0))]

    # SSB / R at the reference point
    SSBatRP <- SSB[which.min(abs(SSBR_ratio - parmgt$FREF_PAR0))]

    # for outputs
    yvalue <- SSBR_ratio
   
  }else{
    stop('get_perRecruit: type not recognized')
  }
  
  # index for outputs
  oidx <- seq(1, length(Y), by=round(length(Y)/nFrep))
  
  # output the matrix of y/r, ssb/r or spr or and the corresponding values
  # of fully-selected fishing mortality; the reference point level; and the
  # reference point value

  out <- list(PRgrid = matrix(c(F_full[oidx], yvalue[oidx]), ncol=2),
              RPlevel = parmgt$FREF_PAR0,
              RPvalue = Fref,
              SSBvalue = SSBatRP)
  
  return(out)
  
}