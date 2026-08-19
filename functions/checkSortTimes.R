checkSortTimes <- function(dat){
  
  # if empty rows remove them
  dat <- dat[!is.na(dataset),]
  # stop if any datetime is not in correct format for a whole dataset
  if(any(dat[, all(is.na(datetime)), by = dataset]$V1)){
    dt <- dat[, all(is.na(datetime)), by = dataset]
    stop(paste0('Some dataset failed in datetime ', dt[which(is.na(dataset) | V1), ]))
  } 
  
  # datasets as input
  datasets_start <- length(unique(dat$dataset))
  # make sure input and some response variables are not lost during filtering
  count_start <- dat[ , lapply(.SD, function(x) sum(!is.na(x))), .SDcols = c('pH', 'VFA_conc', 'TAN_conc','slurry_mass', 'temp_C')]
  # remove any empty rows
  dat_prep <- dat[!(rowSums(!is.na(dat[, !c("datetime", "dataset", "feed_intake", "energy_content"), with=FALSE])) == 0)]
  # make a time column
  dat_prep[, datetime := as.numeric(datetime, na.rm = T)]
  dat_prep <- dat_prep[, time:= as.numeric(datetime - min(datetime, na.rm = T))/86400, by = 'dataset']
  # remove data without a datetime stamp. 
  dat_prep <- dat_prep[!is.na(datetime)]

  count_end <- dat_prep[ , lapply(.SD, function(x) sum(!is.na(x))), .SDcols = c('pH', 'VFA_conc', 'TAN_conc','slurry_mass', 'temp_C')]

  if(any(count_end != count_start)) warning('response variables lost during filtering!')
  # remove any emp
  # make sure the data is time ordered
  dat_prep[order(dataset, datetime)]
  
  # check if any datasets were filtered away 
  if(length(unique(dat_prep$dataset)) != datasets_start) stop('Some dataset were lost during filtering og datetime')
  
  # check which datasets does not have slurry mass defined at time 0!
  check <- dat_prep[, .(datetime = min(datetime[!is.na(slurry_mass)]), time = min(time[!is.na(slurry_mass)], na.rm = T)), by = 'dataset']
  
  if(any(is.na(check[,time]))) warning('NAs in check[,time]')
  if(any(!is.finite(check[,time]))) warning('Inf in check[,time]')
  if(any(check[,.(datetime, time)] < 0)) warning('Negatives in check[, time]')
  if(any(check[,time] > 0)) warning('The first slurry_mass is not at time 0, slurry mass is fixed back to time 0 in ABM')

  return(dat_prep)
}