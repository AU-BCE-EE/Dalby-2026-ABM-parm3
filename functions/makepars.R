makepars <- function(dat){
  
  evap_pars = list(evap = 0)
  mng_pars = list(slurry_prod_rate = 0, 
                  slurry_mass = 0,     
                  storage_depth = 0.6,     
                  resid_depth = 0.05,      
                  floor_area = 650,        
                  area = 715,              
                  empty_int = 42,          
                  temp_C = 20,
                  wash_water = 0,            
                  wash_int = NA,
                  rest_d = 7,
                  cover = 'none',
                  resid_enrich = 0.9,
                  graze = c(start = 'May', duration = 0, hours_day = 0),
                  scale = c(ks_coefficient = 1, qhat_opt = 1, 
                            xa_fresh = 1, yield = 1, alpha_opt = 1))
  
  dataset_names <- unique(dat$dataset)
  pars_list <- setNames(vector("list", length(dataset_names)), dataset_names)
  
  for (i in dataset_names){
    
    input <- dat[dataset == i]
    mng_pars_dataset <- mng_pars
    mng_pars_dataset$storage_depth <- input$storage_depth
    mng_pars_dataset$floor_area <- input$floor_area
    mng_pars_dataset$area <- input$area
    mng_pars_dataset$cover <- input$cover
    mng_pars_dataset$resid_enrich <- input$resid_enrich
    evap_pars_dataset <- list(evap = input$evap)
    wthr_pars_dataset <- ABM::wthr_pars2.0
    wthr_pars_dataset$rain <- input$rain

    pars_list[[i]]$mng_pars <- mng_pars_dataset 
    pars_list[[i]]$evap_pars <- evap_pars_dataset 
    pars_list[[i]]$wthr_pars <- wthr_pars_dataset 
    
    pars_list[[i]]$xa_init <- input$xa_init
    
    
  }
  
  return(pars_list)
}