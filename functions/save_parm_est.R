library(data.table)

#get files with not joined optimized parms
ff <- list.files('../output/parm_est/', full.names = T)
ff <- ff[!grepl('parm_sample|boot|cross_validation|csv', ff)]

for (i in ff) {
  
  dat <- readRDS(i)
  
  par <- 10^dat$par
  
  write.csv(par, paste0(gsub(".RData",'', i),'_parm_estimates.csv'))
  
  } else if(grepl('join_FALSE', i)){
    
    par <- do.call(rbind, lapply(dat, function(x){
      par <- 10^x$par
      return(par)
    }))
    
    write.csv(par, paste0(gsub(".RData",'', i),'_parm_estimates.csv'))
    
  }
}



