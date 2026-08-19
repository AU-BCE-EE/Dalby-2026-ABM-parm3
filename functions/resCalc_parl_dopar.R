resCalc_parl_dopar <- function(pars.cal, dat, to, man_pars, slurry_mass_dat, 
                               temp_dat, pH_dat, pars_list, loss_fun, 
                               manure, weights, penalty_weight, plot = plot, set_weights, 
                               excel_inputs_i, feed_dat, grp_pars, arrh_pars, VSd_apply, startup, Arrhenius){
  
  # Still gotta fix, xa_fresh and xa_init and init_pars, startup!
  
  rdat <- dat[, c("time", to)]
#if(dat[['dataset']][1] == 'kasper_P3_2024') browser()
  if(any(rdat$time < 0)) stop('negative times present in data')
  sim <- man_pars$sim
  # include only names of to in dat
  tor <- to[to %in% names(rdat)]
  obs <- obs.orig <- as.matrix(rdat[, tor])
  
  row.names(obs) <- NULL
  
  # dat may have 1 or multiple columns that are used as response variable
  # the "to" argument determines which columns to use for optimization
  # weights should have similar dimensions
  weights <- as.matrix(weights[, tor])
  row.names(weights) <- NULL
  # remove negatives
  obs[obs < 0] <- 0
  
  # output times
  times <- rdat$time
  
  # check if data is equally distributed over time and give warning. Should be ok though
  if (length(unique(diff(times))) > 1) {
    warning('Measurement data frame dat does not have fixed interval.')
  }
  
  # To prevent warning on NaNs
  
  obs[weights == 0] <- NA 
  obs[is.nan(obs)] <- NA
  
  if(any(is.na(obs[weights > 0]))) stop('NA values in observations obs, not just where weights = 0.')
  
  # Back-transform parameters, as parameters were given as log10(p) for improved optimization
  v <- 10^pars.cal
  
  if(any(names(v) == 'T_min.m1')) v['T_min.m2'] <- v['T_min.m1']
  
  if(any(names(v) == 'ki_NH4_max')){
    v['ki_NH4_max.all'] <- v['ki_NH4_max']
  } 
  
  if(any(names(v) == 'ki_NH3_max.m0')){
    v['ki_NH3_max.m1'] <- v['ki_NH3_max.m0']
    v['ki_NH3_max.m2'] <- v['ki_NH3_max.m0']
    v['ki_NH3_max.sr1'] <- v['ki_NH3_max.m0']
  } 
  
  if(any(names(v) == 'ki_H2S_int.m0')){
    v['ki_H2S_int.m1'] <- v['ki_H2S_int.m0']
    v['ki_H2S_int.m2'] <- v['ki_H2S_int.m0']
    v['ki_H2S_int.sr1'] <- v['ki_H2S_int.m0'] * 1.29380/0.93066
  } 
  
  if(any(names(v) == 'IC50_low.m0')){
    v['IC50_low.m1'] <- v['IC50_low.m0']
    v['IC50_low.m2'] <- v['IC50_low.m0']
    v['IC50_low.sr1'] <- v['IC50_low.m0'] * 0.27720/0.20854
  } 
  
  if(any(names(v) == 'ki_HAC.m0')){
    v['ki_HAC.m1'] <- v['ki_HAC.m0']
    v['ki_HAC.m2'] <- v['ki_HAC.m0']
    v['ki_HAC.sr1'] <- v['ki_HAC.m0']
  } 
  
  if(any(names(v) == 'kl.NH3')){
    v['kl.NH3_floor'] <- v['kl.NH3'] * 0.36
  } 
  
  # get parameters for the specific sub-dataset
  mng_pars <- pars_list$mng_pars
  mng_pars$slurry_mass <- slurry_mass_dat
  mng_pars$temp_C <- temp_dat
  
  evap_pars <- pars_list$evap_pars
  wthr_pars <- pars_list$wthr_pars

  # do a presimulation of the barn to estimate the conc_fresh and xa_fresh going to the storages
  if(sim){
    
    #devtools::load_all('../../ABM')
    if(dat[['dataset']][1] != 'vanderzaag_2022'){
      pars_storage <- abm_farm(excel_inputs_i[['sections']], excel_inputs_i[['storages']], excel_inputs_i[['sims_f']], years = 1, v = v, VSd_apply = VSd_apply, manure = manure, feed_dat = feed_dat, grp_pars = grp_pars, arrh_pars = arrh_pars, Arrhenius = Arrhenius)
      conc_fresh <- pars_storage$conc_fresh
      xa_fresh <- pars_storage$xa_fresh
      
    } else{
      
      pars_storage1 <- abm_farm(paste0('../inputs/', dat[['dataset']][1],'_1','.xlsm'), years = 1, v = v, VSd_apply = VSd_apply, manure = manure, feed_dat, grp_pars, arrh_pars)
      conc_fresh1 <- pars_storage1$conc_fresh
      xa_fresh1 <- pars_storage1$xa_fresh
      pars_storage2 <- abm_farm(paste0('../inputs/', dat[['dataset']][1],'_2','.xlsm'), years = 1, v = v, VSd_apply = VSd_apply, manure = manure, feed_dat, grp_pars, arrh_pars)
      conc_fresh2 <- pars_storage2$conc_fresh
      xa_fresh2 <- pars_storage2$xa_fresh
      
      conc_fresh1_mod <- lapply(conc_fresh1, function(x) rep(x, 2))
      conc_fresh2_mod <- lapply(conc_fresh2, function(x) rep(x, 2))
      conc_fresh <- as.data.frame(mapply(c, conc_fresh1_mod, conc_fresh2_mod, SIMPLIFY = FALSE))
      conc_fresh$time <- c(0, 871, 872, 1603)
      
      xa_fresh1_mod <- lapply(xa_fresh1, function(x) rep(x, 2))
      xa_fresh2_mod <- lapply(xa_fresh2, function(x) rep(x, 2))
      xa_fresh <- as.data.frame(mapply(c, xa_fresh1_mod, xa_fresh2_mod, SIMPLIFY = FALSE))
      xa_fresh$time <- c(0, 871, 872, 1603)
      
    }
    
  }
  
  approx_method <- c(temp = 'linear', pH = 'linear', slurry_mass = 'early')
  
  if(!sim){
    #standard format when not variable conc_fresh is a list 
    conc_fresh <- as.list(subset(man_pars, select = -c(dataset, sim)))
    
    if(nrow(man_pars) > 1){
      # when conc_frehs is variable we need a data.frame as input. (should change at some point)
      conc_fresh <- as.data.frame(subset(man_pars, select = -c(dataset, sim)))
    }
  }
 
  if(VSd_apply){
    VS <- sum(unlist(conc_fresh[names(conc_fresh) %in% c('CPf','CPs','Cfat','RFd','iNDF','starch', 'xa_dead')]))
    VSd <- VS + conc_fresh$VSd - conc_fresh$iNDF
    conc_fresh[names(conc_fresh) %in% c('CPf','CPs','Cfat','RFd','iNDF','starch', 'xa_dead')] <- 0
    conc_fresh$VSd <- VSd
  }
  
  # if presim is true, then it is a outdoor storage and then we need mid interplation of slurry_mass
  if(sim | manure == 'digestate') approx_method <- c(temp = 'linear', pH = 'linear', slurry_mass = 'mid')
  
  if(manure == 'pig'){
    man_pars <- man_pars_pig3.0
  } else if(manure == 'cattle'){
    man_pars <- man_pars_cattle3.0
  } else if(manure == 'digestate'){
    man_pars <- man_pars_VS_digestate3.0
  }

  if(nrow(pH_dat) == 1) pH_dat <- as.numeric(pH_dat$pH)
  man_pars$pH <- pH_dat
  man_pars$conc_fresh <- conc_fresh
  
  # handling low start concentration of methanogens when complet wash and disinfection happened.
  # if there is presimulation, then xa_init is taken from the presimulation above

  if(!sim) grp_pars$xa_init['all'] <- pars_list$xa_init
 
  if(sim) {
    grp_pars$xa_fresh <- xa_fresh
  }
  

  opt_pars <- v 
#opt_pars['ki_NH4_max.all'] <- 3
#opt_pars['ki_NH4_min.all'] <- 2.7
  # call abm, using specific sub-datasets as inputs and the guessed parameters (v)
  #if(dat[['dataset']][1] == 'kasper_C4_2024') 
  if(startup[[1]]) startup <- 1
  if(!startup[[1]]) startup <- 0

  out <- abm(days = max(times, na.rm = T), times = times, mng_pars = mng_pars,
               wthr_pars = wthr_pars, evap_pars = evap_pars, man_pars = man_pars,
               grp_pars = grp_pars, arrh_pars = arrh_pars,
               add_pars = opt_pars, 
               approx_method  = approx_method, rates_calc = 'instant', startup = startup)
#browser()
#fwrite(slurry_mass_dat, '../test/slurry_mass_C1.csv')
#fwrite(temp_dat, '../test/temp_dat_C1.csv')
#fwrite(out, '../test/out.csv')

  # extract predicted variables that should be compared to measurements, defined by the "to" argument
  if('CH4_emis_rate' %in% tor){
    min_time <- rdat[!is.na(rdat$CH4_emis_rate) & rdat$time != 0, 'time'][1]
  }
  
  # remove duplicated time in out and remove out$time that is not in times which can occur due to interpolation method
  pred <- pred.orig <- as.matrix(out[!duplicated(out$time) & out$time %in% times, tor])
  # in some instances abm does not produce the times required with the times argument. Then we have to remove those times from obs
  
  if(!all(times %in% out$time)){
    
    obs <- obs[-which(!times %in% out$time), ]
    weights <- weights[-which(!times %in% out$time), ]
  }
  
  if(nrow(obs) != nrow(pred) | nrow(weights) != nrow(obs) | ncol(obs) != ncol(pred) | ncol(obs) != ncol(weights)) stop('something is not aligned in resCalc_parl_dopar for residual estimates')
  
  
  # correct cumulatives if simulation started before before emission data
  if('CH4_emis_cum' %in% colnames(rdat)){
    pred[, 'CH4_emis_cum'] <- pred[, 'CH4_emis_cum'] - out[out$time == min_time ,'CH4_emis_cum']
  }
  
  rownames(pred) <- NULL
  
  if(any(out[!duplicated(out$time), 'time'] != times)){
    warning('data and model output times do not match even after removing duplicates in model output')
  }
  
  pred[pred < 0] <- 0
  obs[is.na(obs)] <- 0  
  obs[weights == 0] <- 0
  
  if('VFA_conc' %in% tor & 'VFA_conc' %in% colnames(weights)){
    
    VFA_weights <- ((pred[, 'VFA_conc']/obs[,'VFA_conc']) > 1.5 | (pred[, 'VFA_conc'] - obs[, 'VFA_conc']) < 0)  # find rows with lower higher prediction than observed VFA. or more than 150% of observed VFA. only those rows should count
    weights[!VFA_weights, 'VFA_conc'] <- 0 # those rows should have 0 weight, because it is only when predicted is LESS than observed it is for sure incorrect
    
  }
  
  if(loss_fun == 'L2s'){
    
    res <- (weights * (pred - obs))
    res <- res^2
    
  } else if(loss_fun == 'MAE'){
    
    res <- abs(weights * (pred - obs))
    
  } else if(loss_fun == 'ME'){
    
    res <- weights * (pred - obs)
    
  }
  
  if(max(pred[,'CH4_emis_cum'], na.rm = T) > max(obs[,'CH4_emis_cum'], na.rm = T)){
    
    bias <- 'high'}
  
  else{
    
    bias <- 'low'
  }


  if(plot){
    time_plot <- as.matrix(out[!duplicated(out$time) & out$time %in% times, 'time'])
    par(mfrow = c(1, 2)) 
    obs_plot <- as.data.frame(obs)
    pred_plot <- as.data.frame(pred)
    mx_rate <- max(c(obs_plot$CH4_emis_rate, pred_plot$CH4_emis_rate))
    mn_rate <- min(c(obs_plot$CH4_emis_rate, pred_plot$CH4_emis_rate))
    mx_cum <- max(c(obs_plot$CH4_emis_cum, pred_plot$CH4_emis_cum))
    mn_cum <- min(c(obs_plot$CH4_emis_cum, pred_plot$CH4_emis_cum))
    # mistake
    plot(time_plot, pred_plot$CH4_emis_rate, type = 'l', ylim = c(mn_rate, mx_rate),
         col = 'red', xlab = '', ylab = 'CH4 Emission rate', main = rdat[['name']][1])
    title(main = as.character(dat[['dataset']][1]))
    
    # Add observed emission rate (points)
    points(time_plot[obs_plot$CH4_emis_rate > 0], 
           obs_plot$CH4_emis_rate[obs_plot$CH4_emis_rate > 0], 
           col = 'blue', pch = 19)
    
    plot(time_plot, pred_plot$CH4_emis_cum, type = 'l', ylim = c(mn_cum, mx_cum),
         col = 'red', xlab = 'Time', ylab = 'Cumulative CH4 Emission', main = rdat[['name']][1])
    
    # Add observed cumulative emissions (points)
    points(time_plot[obs_plot$CH4_emis_rate > 0], 
           obs_plot$CH4_emis_cum[obs_plot$CH4_emis_rate > 0], 
           col = 'blue', pch = 19)
  }

  if(any(is.na(res))) {
    warning('NA in residuals, see rows ', paste(which(is.na(res.w)), collapse = ', '), '.\nReplacing with 0.')
    res[is.na(res)] <- 0
  }
  
  penalty <- 0 * penalty_weight 
  
  #print(obj)
  #print(bias)
  #print(opt_pars)
  
  return(list(sum_abs = sum(abs(res)), sum_r   = sum(res), bias = bias, dataset = dat$dataset[1], set_weight = set_weights, v = v))
  
}
