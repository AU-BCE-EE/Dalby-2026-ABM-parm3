sortVariableInput <- function(dat){
  # calculate daily or hourly average for input variables
  cols = colnames(dat)[colnames(dat) %in% c('time', 'datetime', 'slurry_mass', 'wash_water', 'temp_C', 'pH')]
  dat[, ":="(year = year(datetime), doy = yday(datetime), hoy = hour(datetime))]
  hourly <- dat[, lapply(.SD, mean, na.rm = TRUE), by = .(doy, hoy, year, dataset), .SDcols = cols]
  # ensure it is time ordered
  hourly <- hourly[order(dataset, time)]
  # temp_dat should be averaged by doy
  temp_dat <- hourly[, .(time = mean(time[!is.na(temp_C)], na.rm = T), temp_C = mean(temp_C[!is.na(temp_C)], na.rm = T)), by = .(dataset, year, doy)]
  #ggplot(temp_dat, aes(time, temp_C)) + geom_point() + facet_wrap(~dataset)
  # slurry_mass_dat with slurry mass that vary during a day due to removals. 
  slurry_mass_dat <- hourly[, .(time = time[(!is.na(slurry_mass) | !is.na(wash_water))], 
                                slurry_mass = slurry_mass[(!is.na(slurry_mass) | !is.na(wash_water))],
                                wash_water = wash_water[(!is.na(slurry_mass) | !is.na(wash_water))]), by = .(dataset)]
  #ggplot(slurry_mass_dat, aes(time, slurry_mass)) + geom_point() + facet_wrap(~dataset, scale = "free_y")
  pH_dat <- hourly[, .(time = mean(time[!is.na(pH)], na.rm = T), pH = mean(pH[!is.na(pH)], na.rm = T)), by = .(dataset, doy, year)]
  #ggplot(slurry_mass_dat, aes(time, slurry_mass)) + geom_point() + facet_wrap(~dataset, scale = "free_y")
  pH_dat <- pH_dat[!is.na(pH), .(time, pH, dataset)]
  temp_dat <- temp_dat[!is.na(temp_C), .(time, temp_C, dataset)]
  
  
  slurry_mass_dat <- slurry_mass_dat[
    !is.na(slurry_mass) | (!is.na(wash_water) & wash_water != 0),
    .(time, slurry_mass, wash_water, dataset)
  ]
  
  if(any(is.na(slurry_mass_dat$wash_water))) slurry_mass_dat$wash_water[is.na(slurry_mass_dat$wash_water)] <- 0
  if(any(is.na(slurry_mass_dat)) | any(is.na(temp_dat)) | any(is.na(pH_dat))) stop('NAs were found in temp, slurry or pH dat, see "sortVariableInput.R')
  
  
  slurry_mass_dat[, run_id := rleid(dataset, slurry_mass)]  # assign run IDs for consecutive repeats
  
  slurry_mass_dat <- slurry_mass_dat[
    , if (.N <= 2 || any(wash_water != 0)) .SD 
    else .SD[c(1, .N)],
    by = .(dataset, run_id)
  ][, run_id := NULL]  # drop helper column
  
  
  temp_dat[, run_id := rleid(dataset, temp_C)]  # assign run IDs for consecutive repeats
  
  temp_dat <- temp_dat[
    , if (.N <= 2) .SD 
    else .SD[c(1, .N)],
    by = .(dataset, run_id)
  ][, run_id := NULL]  # drop helper column
  
  pH_dat[, run_id := rleid(dataset, pH)]  # assign run IDs for consecutive repeats
  
  pH_dat <- pH_dat[
    , if (.N <= 2) .SD 
    else .SD[c(1, .N)],
    by = .(dataset, run_id)
  ][, run_id := NULL]  # drop helper column
  
  return(list(temp_dat = temp_dat, slurry_mass_dat = slurry_mass_dat, pH_dat = pH_dat))
}