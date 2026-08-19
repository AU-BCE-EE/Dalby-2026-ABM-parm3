# Author: Frederik Dalby
# Last modified 09-11-2022
abm_farm <- function(sections, storages, sims_f, years = 1, v, VSd_apply, manure, feed_dat, grp_pars, arrh_pars, Arrhenius){

  days <- 365 * years

  # simulate all sections in the barn
  abm_barn_out <- abm_barn(sections = sections, storages = storages, sims_f = sims_f, days = days, v = v, VSd_apply,
                           manure = manure, feed_dat = feed_dat, grp_pars = grp_pars, arrh_pars = arrh_pars, Arrhenius = Arrhenius)

  # pull out results, both barn emission (used in calcNorm.R) and removed slurry (used in abm_storage.R)
  rem_dat <- abm_barn_out$rem_dat
  barn_dat <- abm_barn_out$barn_dat
  conc_fresh <- abm_barn_out$conc_fresh
  xa_fresh <- abm_barn_out$xa_fresh
  farm_dat <- abm_barn_out$farm_dat
  slurry_prod_rate_animal <- abm_barn_out$slurry_prod_rate_animal
  conc_fresh_animal <- abm_barn_out$conc_fresh_animal

  abm_storage_out <- abm_storage(days = days, years = years, rem_dat = rem_dat, conc_fresh = conc_fresh, xa_fresh = xa_fresh, doy = doy, 
                                 slurry_prod_rate_animal = slurry_prod_rate_animal, conc_fresh_animal = conc_fresh_animal, farm_dat = farm_dat) 
  
  return(abm_storage_out)
}


