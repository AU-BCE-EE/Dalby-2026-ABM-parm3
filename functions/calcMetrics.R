calcMetrics <- function(manure, datasets, VSd_apply, Arrhenius){
  
  metrics <- data.frame(
    datasets = character(),
    manure = character(),
    source = character(),
    MAE = numeric(),
    RMSE = numeric(),
    MBE = numeric(),
    NSE = numeric(),
    rel_pred_CH4 = numeric(),
    rel_obs_CH4 = numeric(),
    stringsAsFactors = FALSE
  )

  for(i in datasets){
  
  out <- readRDS(paste0('../output/parm_est/cross_val/results/', manure, '_', i,'_VSd_apply_',VSd_apply,'_Arrhenius_',Arrhenius,'.Rdata'))
  
  weights <- out$weights
  n <- length(weights[weights !=0])
  pred <- out$pred[weights != 0]
  obs <- out$obs[weights !=0]
  slurry_masses <- out$slurry_masses[weights != 0]
  
  rel_obs_CH4 <- mean(obs/slurry_masses) # g CH4/day/kg slurry
  rel_pred_CH4 <- mean(pred/slurry_masses)
  
  metrics1 <- data.frame(
    datasets = i,
    manure = ifelse(i %in% c('vechi_CN1_2023','vechi_CN2_2023',
                             'kasper_C1_2024','kasper_C2_2024', 
                             'kasper_C3_2024', 'kasper_C4_2024'),'cattle',
                    ifelse(i %in% c('kasper_AD1_2024','kasper_AD2_2024',
                                    'kasper_AD3_2024', 'kasper_AD4_2024',
                                    'vechi_DN1_2023','vechi_DC1_2023'), 'digestate', 'pig')),
    source = ifelse(i %in% c('dalby_C_2023','dalby_WF_2023','garcia_S1_2024','garcia_S2_2024',
                             'klim_fjord_WF_2024','klim_fjord_C_2024','garcia_sow_2024',
                             'grønborg_S2_2025','grønborg_S3_2025'), 'in-house','storage'),
                            
    MAE = sum(abs(pred - obs))/n/mean(obs) ,
    RMSE = sqrt(sum((pred - obs)^2)/n)/mean(obs) ,
    MBE = sum(pred - obs)/n/mean(obs),
    abs_dataset_MBE = abs(sum(pred - obs))/n/mean(obs),
    NSE = 1 - (sum((obs - pred)^2)/sum((obs - mean(obs))^2)),
    rel_pred_CH4 = rel_pred_CH4,
    rel_obs_CH4 = rel_obs_CH4,
    
    stringsAsFactors = FALSE
  )
  
  metrics <- rbind(metrics, metrics1)

  }
  
  return(metrics)
}





