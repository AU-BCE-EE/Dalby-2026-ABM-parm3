calcCumulative <- function(dat){
  
  sorted <- dat[, .(time, CH4_emis_rate, NH3_emis_rate, VFA_conc, TAN_conc, dataset)]  
  sorted[, CH4_emis_cum := 0]
  sorted[!is.na(CH4_emis_rate), diff_time := c(0, diff(time)), by = dataset]
  sorted[!is.na(CH4_emis_rate), CH4_emis_rate_avg := (CH4_emis_rate + shift(CH4_emis_rate, type = "lag")) / 2 * diff_time,
         by = dataset]
  sorted[!is.na(CH4_emis_rate_avg), CH4_emis_cum := cumsum(CH4_emis_rate_avg), by = dataset]       
  out <- sorted[,.(time, CH4_emis_rate, CH4_emis_cum, NH3_emis_rate, VFA_conc, TAN_conc, dataset)]
  
  return(out)
  
}