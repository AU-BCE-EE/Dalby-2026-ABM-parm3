weights_fun <- function(to, dat, wr){

  
  if(!all(to %in% names(dat))){
    warning(paste0(to[which(!to %in% names(out))],' not found in any of the datasets and was removed as a weighted response variable'))  
    to <- to[to %in% names(out)]
  }
  #browser()
  dat <- dat[, c(..to, 'time', 'dataset')]
  dat[dat < 0] <- 0
  dat[is.na(dat)] <- 0
  
  # Scale weights between all variables equally.
  # Eample: If CH4_emis_rate is on average 1000 in dataset 1 and 10 in dataset 2, we need to scale so they have equal importance  
  # Compute dataset-level means (ignoring zeros and negatives)
  means <- dat[, lapply(.SD, function(x) mean(x[x > 0], na.rm = TRUE)),
               by = dataset, .SDcols = to]
  
  # Join means back to the observations
  scale.weights <- dat[means, on = "dataset"]
  
  # Dataset-level inverse scaling:
  # weight = 1 / dataset_mean
  for (v in to) {
    mean_v <- paste0("i.", v)
    scale.weights[
      , (v) := ifelse(get(v) > 0,
                      1 / get(mean_v),   # dataset-level weight
                      0)                 # if value == 0 → weight 0
    ]
  }
  
  
  #scale.weights <- cbind(1/dat[, ..to], dat[, 'time'], dat[, 'dataset'])
  setDT(scale.weights)
  setDT(dat)
  
  # set cumulative weights to 0 except last one for each dataset
  if(any(grepl('cum', to))){
      for(j in to[grepl('cum', to)]){
        rows <- dat[, .I[get(j) == max(get(j))], by = 'dataset'][
          , max(V1), by = 'dataset'][
            !is.na(V1), V1]
        scale.weights[-rows, (j) := 0]
      }
  }
  
  # set weights with "inf" to 0 and with time == 0 to 0.  
  scale.weights[time == 0, (to) := 0] 
  scale.weights[, (to) := lapply(.SD, function(x) ifelse(is.infinite(x), 0, x)), .SDcols = to]
  
  # Frequency weights for each variable between datasets, 
  # Example: if two observations of VFA in dataset 1, and 200 obs of VFA in dataset 2.
  freq.weights <- copy(scale.weights) 
  freq.weights[, (to) := lapply(.SD, function(x) 1/sum(x != 0 | is.infinite(x))), by = dataset, .SDcols = to]
  
  # join
  obs.freq.weights <- cbind(scale.weights[, ..to] * freq.weights[, ..to], scale.weights[, .(time, dataset)])
  
  # weight for number of response variables
  # Example: if dataset 1 has response vars CH4 and VFA and dataset 2 has only CH4. 
  # Then CH4 in dataset 2 must twice the weight as CH4 and VFA in dataset 1.
  weight.nwr <- copy(obs.freq.weights)
  weight.nwr[, (to) := lapply(.SD, function(x) sum(!is.na(x)) > 0), by = 'dataset', .SDcols = to][
    , (to) := rowSums(.SD), .SDcols = to]
  
  # join
  obs.freq.nwr.weights <- obs.freq.weights[, ..to] * weight.nwr[, ..to]

  # weight for variable weight ratio in each dataset. 
  # If we want certain response variables to have more importance. 
  # Eg. if cumulative CH4 should be weighed three times higher tha VFA conc. 
  wr <- wr[, lapply(.SD, function(x) rep(x, ..obs.freq.nwr.weights[,.N])), .SDcols = to]
  
  obs.freq.nwr.var.weights <- copy(obs.freq.nwr.weights)
  
  # variable weight multiplied by number of response variables. When applying the weight ratio for variables
  # we must consider whether the response variables are present or not in each dataset and account for that.
  wr_sums_index <- obs.freq.weights[, lapply(.SD, function(x) sum(!is.na(x)) > 0), by = 'dataset', .SDcols = to]
  wr_sums <- obs.freq.weights[wr_sums_index, on = "dataset", (to) := mget(paste0("i.", to))][, ..to]  * wr[, ..to]

  for(i in to){
    obs.freq.nwr.var.weights[, (i) := get(i) * ..wr[, get(i)] * ..weight.nwr[, get(i)]/rowSums(..wr_sums)]
  }
  
  # join and rescale so the sum 
  weights <- cbind(obs.freq.nwr.var.weights, scale.weights[, .(time, dataset)])
  weights[is.na(weights)] <- 0
  
  sums <- cbind(weights[, ..to] * na.omit(dat[, ..to]), scale.weights[, .(time, dataset)])
  sums <- sums[, lapply(.SD, function(x) sum(x)), by = 'dataset', .SDcols = to]
  sums <- sums[, .(scale = rowSums(.SD, na.rm = T)), by = 'dataset', .SDcols = to]
  
  weights <- weights[sums, on = 'dataset']
  weights[, (to) := lapply(.SD, function(x) na.omit(x / scale)), .SDcols = to]

  # check for error in weights by multiplying weights with observations in dat (should give 1 after summing up)
  check <- cbind(weights[, ..to] * na.omit(dat[, ..to]), scale.weights[, .(time, dataset)])
  sums <- check[, lapply(.SD, function(x) sum(na.omit(x))), by = 'dataset', .SDcols = to]

  if(any(round(rowSums(sums[, ..to]), 3) != 1)) stop('weights are not adjusted properly')
  
  # return to df format
  weights <- as.data.frame(weights)
  
  # extra checks for weights
  if(!all(is.data.frame(weights) | length(weights) > 0 | !all(is.na(weights)))) stop('Problem with weights argument.')
  if(any(is.na(weights)) || any(is.null(weights))) stop('weights are NA or NULL')
  if(nrow(weights) == 1) weights <- rep(weights, nrow(dat))

  weights$scale <- NULL
  weights$time <- NULL
  
  return(weights)
  
}
