rm(list = ls())

source('run_bootstrap.R')
#source('run_bootstrap_A.R')

run_bootstrap('pig', VSd_apply = TRUE, runs = 500-237, parl = FALSE, plot = FALSE, cores = 30, loss_fun = 'ME', cross_val = FALSE, Arrhenius = FALSE)
#debug(run_bootstrap_A)
#run_bootstrap_A('cattle', VSd_apply = TRUE, runs = 100, parl = FALSE, plot = FALSE, cores = 30, loss_fun = 'ME', cross_val = FALSE, Arrhenius = TRUE)


