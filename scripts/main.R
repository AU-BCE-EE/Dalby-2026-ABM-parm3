rm(list = ls())

Arrhenius <- FALSE
source('run_A.R')
source('run.R')

if(!Arrhenius){

run('digestate', VSd_apply = TRUE, parl = FALSE, plot = TRUE, cores = 1, loss_fun = 'ME', cross_val = FALSE)

}


if(Arrhenius){
# remember to have dev_Arrhenius loaded for this one.
  run_A('cattle', VSd_apply = FALSE, parl = FALSE, plot = FALSE, cores = 6, loss_fun = 'ME', cross_val = TRUE)
  
}

