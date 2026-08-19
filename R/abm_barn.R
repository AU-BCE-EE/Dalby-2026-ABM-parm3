abm_barn <- function(sections, storages, sims_f, days, v, VSd_apply, manure, feed_dat, grp_pars, arrh_pars, Arrhenius){
  
  rem_dat <- data.frame()
  barn_dat <- data.frame()
  conc_fresh_animal <- list() 
  slurry_prod_rate_animal <- c()

    # loop through sections
  for (w in 1:sims_f){

    # get all the section and storage specific data 
    farm_dat <- get_farm(w = w, days = days, sections = sections, storages = storages, feed_dat = feed_dat)
    wthr_pars <- farm_dat$wthr_pars

    # adjust concentrations if we use VSd instead.
    if(VSd_apply) {
      conc_fresh <- farm_dat$farm_dat$conc_fresh
      VS <- sum(unlist(conc_fresh[names(conc_fresh) %in% c('CPf','CPs','Cfat','RFd','iNDF','starch', 'xa_dead')]))
      VSd <- VS + conc_fresh$VSd - conc_fresh$iNDF
      conc_fresh[names(conc_fresh) %in% c('CPf','CPs','Cfat','RFd','iNDF','starch','xa_dead')] <- 0
      conc_fresh$VSd <- VSd
      farm_dat$farm_dat$conc_fresh <- conc_fresh 
    }
    
    if(!Arrhenius){
      farm_dat$farm_dat$conc_fresh[['VSd_A']] <- NULL
      farm_dat$farm_dat$conc_fresh[['VSnd_A']] <- NULL
    }
    
    if(Arrhenius){
      farm_dat$farm_dat$conc_fresh[['VSd_A']] <- farm_dat$extra_pars$VSd_A
      farm_dat$farm_dat$conc_fresh[['VSnd_A']] <- farm_dat$extra_pars$VSnd_A
    }
    # constant temp??
    barn <- abm(3*days, 1, wthr_pars = wthr_pars, grp_pars = grp_pars, arrh_pars = arrh_pars, add_pars = c(farm_dat$farm_dat, v))  
#browser()
    # add farm_dat needed for storage simulation and more
    barn <- cbind(barn, data.frame(farm_dat$extra_pars), source = 'barn')
    
    # for manure excreted rom animals: 
    slurry_prod_rate_animal <- c(slurry_prod_rate_animal, farm_dat$farm_dat$slurry_prod_rate)
    conc_fresh_animal <- c(conc_fresh_animal, farm_dat$farm_dat$conc_fresh)

    # slurry removed to a storage
    rem.rows <- which(barn$slurry_mass_eff > 0 & !duplicated(barn$time))
    slurry_mass_dat <- data.frame(time = c(barn$time[rem.rows]), slurry_mass = c(barn$slurry_mass_eff * barn$f_ex_storage)[rem.rows])
    slurry_digestate <- data.frame(time = c(barn$time[rem.rows]), slurry_mass = c(barn$slurry_mass_eff * barn$f_biogas)[rem.rows])
    
    xa_fresh <- barn[rem.rows,grepl("m[0-9]_eff_conc|sr[0-9]_eff_conc", names(barn))]
    names(xa_fresh) <- gsub("^xa_|_eff_conc$", "", names(xa_fresh))
    xa_fresh <- as.list(xa_fresh)
    
    # NTS need to add time to conc_fresh, if variable fresh conc shall work in abm_storage
    conc_fresh <- lapply(names(ABM::man_pars_pig3.0$conc_fresh), function(x) {
       column_name <- paste0(x, '_eff_conc')
       out <- barn[rem.rows, column_name]
       return(out)
    })
    
    names(conc_fresh) <- names(ABM::man_pars_pig3.0$conc_fresh)
    
    if(!VSd_apply) conc_fresh[c('VSd')] <- 0 
    
    if(nrow(slurry_mass_dat) > 0 | nrow(slurry_digestate) > 0){
    rem_dat1 <- cbind(slurry_mass_dat, digestate = slurry_digestate, conc_fresh, xa_fresh, farm_dat$extra_pars)
    rem_dat <- rbind(rem_dat, rem_dat1)
    }
    
    barn_dat <- as.data.frame(rbind(barn_dat, assign(paste("section_type", w, sep = ""), barn)))
    
  }
  
  return(list(barn_dat = barn_dat, rem_dat = rem_dat, conc_fresh = conc_fresh, xa_fresh = xa_fresh, 
              farm_dat = farm_dat, slurry_prod_rate_animal = slurry_prod_rate_animal, conc_fresh_animal = conc_fresh_animal))
  
}
