  
  rm(list = ls())

  library(dplyr)
  library(data.table)
  library(readxl)
  
  #library(ABM)
  devtools::load_all('../../ABM')
  #library(ABM) #switch back on package and include package in the dopar.R script when calling with parl. 
  library(doParallel)
  library(lubridate)
  library(zoo)
  library(openxlsx)
  library(ggplot2)
  
  # load functions for setting up data and parms
  source('../functions/checkSortTimes.R')
  source('../functions/responseAverage.R')
  source('../functions/corrEnteric.R')
  source('../functions/sortVariableInput.R')
  source('../functions/makepars.R')
  source('../functions/calcCumulative.R')
  source('../functions/setInitPars.R')
  source('../functions/weights_fun.R')
  
  for (i in list.files('../R', full.names = T)){
    source(i)
  }
  

  manure <- 'pig'
  VSd_apply <- TRUE
  Arrhenius <- TRUE

  
  # read data
  dat <- setDT(read_excel('../data/all_dat2.xlsx', col_types = c("date", "numeric",'numeric',
                                                                "numeric", "numeric", "numeric", 
                                                                "numeric","numeric","numeric",
                                                                "numeric","numeric","numeric","text")))
  
  # sort out times and filter a bit
  dat <- checkSortTimes(dat)
  
  # load datset names and set weights
  datasets <- read.xlsx('../misc/description.xlsx') %>% filter(type == manure & include) %>% select(dataset, set_weight)
  set_weights <- datasets
  datasets <- datasets$dataset
  
  for (j in datasets){
    
    sets <- copy(datasets)
    datasets_select <- sets[datasets == j]

    
    # calculate daily averages for response variables 
    dailyResponse <- responseAverage(dat)
    
    # correct for enteric methane
    # read ym from csv
    ym <- fread('../data/ym.csv')
    
    # make the correction to CH4_emis_rate for relevant datasets
    dailyResponse <- corrEnteric(dailyResponse, ym = ym) 
    
    # sort response vars only and calc cumulatives
    dailyResponse <- calcCumulative(dailyResponse) 
    
    # get variable slurry mass, pH and temperature for ABM input
    VariableInput <- sortVariableInput(dat)

    # filter datasets to manure type
    dailyResponse <- dailyResponse[dataset %in% datasets_select]
    
    # remove NH3_emis_rate from Kasper data
    dailyResponse[grepl('kasper', dataset), NH3_emis_rate := NA]

    # load the initial parameter sets used in optimization
    init_pars <- setInitPars(manure, VSd_apply)
    
    # get mng_pars
    mng_pars_dat <- setDT(read.xlsx('../data/mng_pars.xlsx'))
    
    # correct xa_init to xa_fresh from grp_pars if it was 0.
    mng_pars_dat$xa_init <- fifelse(mng_pars_dat$xa_init == 0, 
                                    init_pars$grp_pars$xa_fresh[[1]], 
                                    mng_pars_dat$xa_init)
    
    # sublist it. 
    pars_list <- makepars(mng_pars_dat)
    startup <- mng_pars_dat[, .(startup = presim, dataset)]
    startup_i <- as.data.frame(startup[dataset == j, "startup"])
    
    # load manure composition
    if(Arrhenius){
      man_pars_dat <- setDT(read.xlsx('../data/man_pars_A.xlsx'))
    }
    
    if(!Arrhenius){
      man_pars_dat <- setDT(read.xlsx('../data/man_pars.xlsx')) 
      
    }
    
    grp_pars <- init_pars$grp_pars
    arrh_pars <- init_pars$arrh_pars

    # load optim pars for specific dataset
    opt_pars_files <- list.files('../output/parm_est/cross_val/', full.names = TRUE)
    opt_pars_dat <- opt_pars_files[grepl(j, opt_pars_files)]
    #opt_pars_files <- list.files('../output/parm_est/', full.names = TRUE)
    #opt_pars_dat <- opt_pars_files[grepl(manure, opt_pars_files)]
    #opt_pars_dat <- opt_pars_dat[grepl('TRUE',opt_pars_dat)]
    #opt_pars_dat <- opt_pars_dat[!grepl('Arrhenius',opt_pars_dat)]
    #opt_pars <- data.frame(t(10^readRDS(opt_pars_dat)$par))
   # opt_pars$scale.qhat_opt <- opt_pars$scale.qhat_opt# * 0.3
  #  opt_pars$scale_alpha_opt.notVSd <- opt_pars$scale_alpha_opt.notVSd# * 2
    
   if(VSd_apply){
      if(Arrhenius){
      opt_pars_dat <- opt_pars_dat[grepl("Arrhenius", opt_pars_dat)]
      opt_pars <- data.frame(t(10^readRDS(opt_pars_dat)$par))   
   }
   
  if(!Arrhenius){
    opt_pars_dat <- opt_pars_dat[grepl("TRUE", opt_pars_dat)]
    opt_pars_dat <- opt_pars_dat[!grepl("Arrhenius", opt_pars_dat)]
    opt_pars <- data.frame(t(10^readRDS(opt_pars_dat)$par))
   }}

    
  if(!VSd_apply){
      if(!Arrhenius){
       opt_pars_dat <- opt_pars_dat[!grepl("TRUE", opt_pars_dat)]
        opt_pars <- data.frame(t(10^readRDS(opt_pars_dat)$par)) 
     }
   }
    # preload all excel file inputs for presimulations
    
    excel_inputs <- list()
      
      if(paste0(j, '.xlsm') %in% list.files('../inputs/')){
        
        path <- paste0('../inputs/',j, '.xlsm')
        
        s <- read.xlsx(path, sheet = "in-barn", startRow = 2, colNames = TRUE)
        
        # new xl files
        if('Sections' %in% colnames(s)) {
          sims_f <- as.numeric(s$Sections[1])
        }
        
        # old xl files
        if(!'Sections' %in% colnames(s)){
          sims_f <- as.numeric(sum(grepl("Section ", colnames(s))))
        }
        
        excel_inputs[[j]][['sections']] <- read.xlsx(path, sheet = "in-barn", startRow = 2, colNames = TRUE)
        excel_inputs[[j]][['storages']] <- read.xlsx(path, sheet = "out-of-barn", startRow = 2, colNames = TRUE) 
        excel_inputs[[j]][['sims_f']] <- sims_f
        
      }
    
    excel_inputs <- excel_inputs[[j]]
    
    feed_dat <- list()
    feed_dat[['pig']] <- read.xlsx(paste0('../feed tables/pig_table.xlsx', sep = ""), 
                                   startRow = 1, colNames = TRUE) 
    feed_dat[['cattle']] <- read.xlsx(paste0('../feed tables/cattle_table.xlsx', sep = ""), 
                                      startRow = 1, colNames = TRUE) 
    
    wr <- data.table(CH4_emis_rate = 1)
    to = c('CH4_emis_rate')
    feed_dat <- feed_dat[[manure]]
    
    if(Arrhenius){
      
      setnames(dailyResponse, "CH4_emis_rate", "CH4_emis_rate_A")
      setnames(wr, "CH4_emis_rate", "CH4_emis_rate_A")
      to = c("CH4_emis_rate_A")
      
    }
    
    # estimate weights for data, based on number of datasets, response variables and number of observations.
    weights <- weights_fun(to, dailyResponse, wr)
    source('../functions/predictEmis.R')
#debug(predictEmis)
    output <- predictEmis(par = opt_pars, 
                              dat = as.data.frame(dailyResponse),
                              to = to, 
                              man_pars = as.data.frame(man_pars_dat[dataset == j]), 
                              slurry_mass_dat = as.data.frame(VariableInput[['slurry_mass_dat']][grepl(j, dataset)]),
                              temp_dat = as.data.frame(VariableInput[['temp_dat']][grepl(j, dataset)]),
                              pH_dat = as.data.frame(VariableInput[['pH_dat']][grepl(j, dataset)]),
                              pars_list = pars_list[[j]],
                              manure = manure,
                              weights = weights,
                              excel_inputs = excel_inputs,
                              feed_dat = feed_dat,
                              grp_pars = grp_pars,
                              arrh_pars = arrh_pars,
                              VSd_apply = VSd_apply,
                              Arrhenius = Arrhenius,
                              startup = startup_i
    )
    
    saveRDS(output, paste0('../output/parm_est/cross_val/results/', manure, '_', j,'_VSd_apply_',VSd_apply,'_Arrhenius_',Arrhenius,'.Rdata'))# write output here
  }
  
  source('../functions/calcMetrics.R')

  metrics <- calcMetrics(manure, datasets, VSd_apply, Arrhenius)
  
  # make plots
  source('../functions/saveEmis.R')

  saveEmis(manure, datasets, VSd_apply, Arrhenius)
  #comparing a single emission factor gCH4/kgslurry/day versus modeled
  NSE = 1 - (sum(metrics$rel_obs_CH4 - metrics$rel_pred_CH4)^2)/sum(metrics$rel_obs_CH4 - mean(metrics$rel_obs_CH4)^2)
  mean_metrics <- data.frame(colMeans(metrics[, !colnames(metrics) %in% c('datasets','manure','source')]))
  mean_metrics['NSE_mean',] <- NSE
  
  print(mean_metrics)
  fwrite(metrics, paste0('../output/tables/',manure,'_VSd_apply_',VSd_apply,'_Arrhenius_', Arrhenius,'_cross_val_metrics.csv'))
  fwrite(mean_metrics, paste0('../output/tables/',manure,'_VSd_apply_',VSd_apply,'_Arrhenius_', Arrhenius,'_cross_val_mean_metrics.csv'))
#    
 # mean_metrics
