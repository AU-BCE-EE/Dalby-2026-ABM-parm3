dopar_fast_A <- function(pars.cal, dat, to, man_pars, slurry_mass_dat, temp_dat, pH_dat, pars_list, 
                       loss_fun, cores, manure, weights, penalty_weight, set_weights, parl, plot, 
                       excel_inputs, feed_dat, grp_pars, arrh_pars, VSd_apply, startup, Arrhenius) {
  
  library(parallel)
  library(doParallel)
  library(foreach)
  
  cl <- makeCluster(cores)
  doParallel::registerDoParallel(cl)
  
  # 1. List scripts
  ff <- list.files('../R', full.names = TRUE)
  
  # 2. Export 'ff' to all workers
  clusterExport(cl, varlist = 'ff', envir = environment())
  
  # 3. Source scripts inside workers
  clusterEvalQ(cl, {
    for(k in ff) source(k)
    devtools::load_all('../../ABM')
  })
  
  
  # Ensure data frames
  dat             <- as.data.frame(dat)
  man_pars        <- as.data.frame(man_pars)
  slurry_mass_dat <- as.data.frame(slurry_mass_dat)
  temp_dat        <- as.data.frame(temp_dat)
  pH_dat          <- as.data.frame(pH_dat)
  weights         <- as.data.frame(weights)
  set_weights     <- as.data.frame(set_weights)
  startup         <- as.data.frame(startup)
  
  if(parl) {
    output <- foreach(i = unique(weights[, 'dataset']), 
                      .export = 'resCalc_parl_dopar',
                      .packages = c('dplyr','readxl')) %dopar% {
                        local({
                          tryCatch({
                          
                            dat_i <- dat[dat$dataset == i, ]
                            man_pars_i <- man_pars[man_pars$dataset == i, ]
                            slurry_mass_dat_i <- slurry_mass_dat[slurry_mass_dat$dataset == i, ]
                            temp_dat_i <- temp_dat[temp_dat$dataset == i, ]
                            pH_dat_i <- pH_dat[pH_dat$dataset == i, ]
                            weights_i <- weights[weights$dataset == i, ]
                            pars_list_i <- pars_list[[i]]
                            set_weights_i <- as.numeric(set_weights[set_weights$dataset == i, "set_weight"])
                            excel_inputs_i <- excel_inputs[[i]]
                            startup_i <- startup[startup$dataset == i, "startup"]
                            
                            if(nrow(dat_i) == 0 | nrow(slurry_mass_dat_i) == 0 | nrow(temp_dat_i) == 0 | nrow(pH_dat_i) == 0)
                              stop(paste0("Data empty for dataset: ", i))
                            
                            # remove dataset column
                            slurry_mass_dat_i$dataset <- NULL
                            temp_dat_i$dataset <- NULL
                            pH_dat_i$dataset <- NULL
                            weights_i$dataset <- NULL
                            startup_i$dataset <- NULL
                            
                            # Call your function and return minimal result
                            res <- resCalc_parl_dopar_A(pars.cal, dat_i, to, man_pars_i, slurry_mass_dat_i, 
                                                      temp_dat_i, pH_dat_i, pars_list_i, loss_fun, 
                                                      manure, weights_i, penalty_weight, plot, set_weights_i, 
                                                      excel_inputs_i, feed_dat, grp_pars, arrh_pars, VSd_apply, startup_i, Arrhenius)
                            
                            list(
                              dataset = res$dataset,
                              set_weight = res$set_weight,
                              sum_abs = res$sum_abs,
                              sum_r = res$sum_r,
                              v = res$v
                            )
                            
                          }, error = function(e) {
                            message("Error in dataset ", i, ": ", e$message)
                            NULL
                          })
                        })
                      }
  } else {
    output <- list()

    ff <- list.files('../R', full.names = TRUE)
    for(k in ff) source(k)
    
    for(i in unique(weights[, 'dataset'])) {
      try({
        
        dat_i <- dat[dat$dataset == i, ]
        man_pars_i <- man_pars[man_pars$dataset == i, ]
        slurry_mass_dat_i <- slurry_mass_dat[slurry_mass_dat$dataset == i, ]
        temp_dat_i <- temp_dat[temp_dat$dataset == i, ]
        pH_dat_i <- pH_dat[pH_dat$dataset == i, ]
        weights_i <- weights[weights$dataset == i, ]
        pars_list_i <- pars_list[[i]]
        set_weights_i <- as.numeric(set_weights[set_weights$dataset == i, "set_weight"])
        excel_inputs_i <- excel_inputs[[i]]
        startup_i <- startup[startup$dataset == i, "startup"]
        
        if(nrow(dat_i) == 0 | nrow(slurry_mass_dat_i) == 0 | nrow(temp_dat_i) == 0 | nrow(pH_dat_i) == 0) next
        
        slurry_mass_dat_i$dataset <- NULL
        temp_dat_i$dataset <- NULL
        pH_dat_i$dataset <- NULL
        weights_i$dataset <- NULL
        startup_i$dataset <- NULL
        
        res <- resCalc_parl_dopar_A(pars.cal, dat_i, to, man_pars_i, slurry_mass_dat_i, 
                                  temp_dat_i, pH_dat_i, pars_list_i, loss_fun, 
                                  manure, weights_i, penalty_weight, plot, set_weights_i, 
                                  excel_inputs_i, feed_dat, grp_pars, arrh_pars, VSd_apply, startup_i, Arrhenius)
        output[[i]] <- list(
          dataset = res$dataset,
          set_weight = res$set_weight,
          sum_abs = res$sum_abs,
          sum_r = res$sum_r,
          v = res$v
        )
      }, silent = TRUE)
    }
  }
  
  stopCluster(cl)
  
  # Combine results
  results <- do.call(rbind, lapply(output, function(x) {
    data.frame(
      dataset = x$dataset,
      set_weight = as.numeric(x$set_weight),
      sum_abs = as.numeric(x$sum_abs),
      sum_r = as.numeric(x$sum_r)
    )
  }))
  
  v <- unlist(lapply(output, function(sublist) sublist$v))

  MAE_weight <- 1
  dataset_bias_weight <- 1
  global_bias_weight <- 100
  weighted_MAE <- MAE_weight * sum(results$set_weight * results$sum_abs)
  print(results$sum_abs)
  per_dataset_bias <- dataset_bias_weight * sum(results$set_weight * abs(results$sum_r))
  global_bias <- global_bias_weight * abs(sum(results$set_weight * results$sum_r))
  
  obj_all <- (weighted_MAE + per_dataset_bias + global_bias)/sum(c(MAE_weight, dataset_bias_weight, global_bias_weight))
  
  cat('Parameter estimates: ', paste0(signif(v[1:length(pars.cal)], 3), collapse = ', '), '\n')
  cat('Datasets: ', results$dataset, '\n')
  cat('Objective: ', signif(obj_all, 5), '\n')
  
  return(obj_all)
}
