saveEmis <- function(manure, datasets, VSd_apply, Arrhenius){
  
  dataset_names <- setDT(openxlsx::read.xlsx('../misc/description.xlsx'))
  dataset_names <- dataset_names[!is.na(manuscript_name),]
  dataset_names[, datasets := dataset]

  dat <- data.table()
  
  for(i in datasets){
    
    name <- dataset_names[dataset == i, manuscript_name]
    out <- readRDS(paste0('../output/parm_est/cross_val/results/', manure, '_', i,'_VSd_apply_',VSd_apply,'_Arrhenius_',Arrhenius,'.Rdata'))
    
    out <- setDT(as.data.frame(out))
    out[obs == 0, obs := NA]
    out$manuscript_name <- name
    out$model <- ifelse(!VSd_apply, "ABM MM",
                        ifelse(Arrhenius, 'Arrhenius', 'ABM VSd'))
    dat <- rbind(dat, out)
    
  }
  
  fwrite(dat, paste0('../output/emis/data_pred/', manure,"_VSd_apply_",VSd_apply,"_Arrhenius_",Arrhenius,'.csv'))
  
}
