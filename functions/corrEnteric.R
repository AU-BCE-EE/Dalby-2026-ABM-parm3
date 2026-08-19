corrEnteric <- function(dat, ym) {
  dat <- copy(dat)  # avoid modifying input by reference
  
  barn_datasets <- unique(dat[!is.na(animals), dataset])
  barn_rows <- dat[, dataset %in% barn_datasets & animals > 0]
  
  # Case 1: ym is a scalar
  if (is.numeric(ym) && length(ym) == 1) {
    dat[barn_rows, CH4_emis_ent := feed_intake * energy_content * (ym / 100) / 0.05565]
    
    # Case 2: ym is a data.frame or data.table with dataset and ym columns
  } else if (is.data.frame(ym) && all(c("dataset", "ym") %in% names(ym))) {
    ym_dt <- as.data.table(ym)
    dat <- merge(dat, ym_dt, by = "dataset", all.x = TRUE)
    dat[!is.na(ym), CH4_emis_ent := feed_intake * energy_content * (ym / 100) / 0.05565]
  } else {
    stop("ym must be either a numeric scalar or a data.frame/data.table with columns 'dataset' and 'ym'")
  }
  
  # Interpolate CH4_emis_ent within each dataset
  dat[!is.na(ym), CH4_emis_ent := 
      approx(datetime, CH4_emis_ent, datetime, rule = 2)$y
   , by = .(dataset)]
  
  # Subtract enteric emission from total CH4 emission
  dat[!is.na(ym) & !is.na(CH4_emis_rate),
      CH4_emis_rate := CH4_emis_rate - CH4_emis_ent]
  
  # finally remove CH4_emis_rate values that are negative
  dat[!is.na(ym) & CH4_emis_rate <= 0, CH4_emis_rate := NA]
  
  return(dat) 
}

