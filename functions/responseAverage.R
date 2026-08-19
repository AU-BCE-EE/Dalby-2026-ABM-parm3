responseAverage <- function(dat){
  # calc daily averages of response variables
  cols = colnames(dat)[colnames(dat) %in% c('time', 'datetime', 'CH4_emis_rate', 'NH3_emis_rate', 'VFA_conc','TAN_conc', 'feed_intake', 'energy_content','animals')]
  dat[, ":="(year = year(datetime), doy = yday(datetime), hoy = hour(datetime))]
  daily <- dat[, lapply(.SD, mean, na.rm = TRUE), by = .(doy, year, dataset), .SDcols = cols]
  
  return(daily)
}