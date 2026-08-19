abm_storage <- function(days, years, rem_dat, conc_fresh, xa_fresh, doy = doy, conc_fresh_animal, slurry_prod_rate_animal, farm_dat){

  #data frames for holding results. 
  stor_dat <- NULL
  
  if(exists('slurry_mass')) {rm('slurry_mass')}

  # repeat this loop for number of storages simulated
  for (i in unique(rem_dat$storage_ID)){
      
      # take out slurry mass to the first storage and sort with respect to time
      rem_dat <- rem_dat[!duplicated(names(rem_dat))]
      stor_dat <- rem_dat %>% filter(storage_ID == i) %>% arrange(time) 
      specs <- stor_dat[1,]
      # calculated slurry weighted average from different sections of conc_fresh and xa_fresh for input to storage 
      inflows <- as.data.frame(stor_dat) %>% select(names(conc_fresh), names(xa_fresh), slurry_mass, section_ID) %>% 
        group_by(section_ID) %>%
        summarise(across(c(names(conc_fresh), names(xa_fresh)), mean), across(slurry_mass, sum)) %>%
        mutate(across(-c(slurry_mass, section_ID), function(x) x*slurry_mass/sum(slurry_mass))) %>% 
        summarise_all(sum) 

      storage_conc_fresh <- as.list(inflows[names(conc_fresh)])
      storage_xa_fresh <- setNames(as.numeric(inflows[names(xa_fresh)]), names(xa_fresh))
      
      
  }
  
  if(specs$solid_liquid == 'yes'){
    
    for (j in c('starch','xa_dead','Cfat','RFd','CPs', 'CPf', 'iNDF','ash','VSd')){
      storage_conc_fresh[j] <- storage_conc_fresh[[j]] * (100 - specs$removal_SLS)/100
      
    }
    
    storage_xa_fresh <- storage_xa_fresh * (100 - specs$removal_SLS)/100
    
  }
  
  
  len <- length(conc_fresh_animal)/length(slurry_prod_rate_animal)
  slurry_prod_rate_vector <- rep(slurry_prod_rate_animal, each = len)
  numbers <- mapply(`*`, slurry_prod_rate_vector, conc_fresh_animal)
  numbers <- numbers/sum(unique(slurry_prod_rate_animal))
  matrix_numbers <- matrix(numbers, ncol = length(conc_fresh_animal)/len, byrow = FALSE)
  weighed_conc_fresh_animal <- as.list(rowSums(matrix_numbers))
  names(weighed_conc_fresh_animal) <- names(conc_fresh_animal[1:len])
  slurry_prod_rate_sum <- sum(unique(slurry_prod_rate_animal))

    return(list(conc_fresh = storage_conc_fresh, xa_fresh = storage_xa_fresh, 
                slurry_prod_rate_sum = slurry_prod_rate_sum, weighed_conc_fresh_animal = weighed_conc_fresh_animal, 
                conc_fresh_animal = conc_fresh_animal, farm_dat = farm_dat))
}