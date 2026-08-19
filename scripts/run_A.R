run_A <- function(manure, VSd_apply, parl = FALSE, plot = FALSE, cores = 'all', loss_fun = 'ME', cross_val = FALSE, Arrhenius = TRUE){

library(dplyr)
library(data.table)
library(readxl)
devtools::load_all('../../ABM')
# TEST OM VSD approach virker nu efter ny ABM bug fix hvor VSd skaleres. 
#library(ABM)
  # TEST OM VSD approach virker nu efter ny ABM bug fix hvor VSd skaleres. 
  
ff <- list.files('../R', full.names = TRUE)
for (f in ff) source(f)
#library(ABM) #switch back on package and include package in the dopar.R script when calling with parl. 
library(doParallel)
library(lubridate)
library(openxlsx)
library(ggplot2)
library(doRNG)
#browser()
# load functions for setting up data and parms
source('../functions/checkSortTimes.R')
source('../functions/responseAverage.R')
source('../functions/corrEnteric.R')
source('../functions/sortVariableInput.R')
source('../functions/makepars.R')
source('../functions/calcCumulative.R')
source('../functions/weights_fun.R')
source('../functions/setInitPars.R')

#load functions for optimization
source('../functions/resCalc_parl_dopar_A.R')
source('../functions/dopar_fast_A_fork.R')

# read data
dat <- setDT(read_excel('../data/all_dat2.xlsx', col_types = c("date", "numeric",'numeric',
                                                              "numeric", "numeric", "numeric", 
                                                              "numeric","numeric","numeric",
                                                              "numeric","numeric","numeric","text")))

# sort out times and filter a bit
dat <- checkSortTimes(dat)
# check plot
# ggplot(dat, aes(time, CH4_emis_rate)) + geom_point() + facet_wrap(~dataset, scale = "free_y")

# load datset names and set weights
datasets <- read.xlsx('../misc/description.xlsx') %>% filter(type == manure & include) %>% select(dataset, set_weight)
set_weights <- datasets
datasets <- datasets$dataset
#datasets <- c("grønborg_S2_2025","grønborg_S3_2025", "garcia_sow_2024", "vechi_PN1_2023", "klim_fjord_C_2024", "klim_fjord_WF_2024",
##              "kasper_P2_2024", "kasper_P3_2024", "kasper_P4_2024", "kasper_P5_2024", "kasper_P6_2024", 
#              "garcia_S1_2024", "garcia_S2_2024", "vechi_PC1_2023", "vechi_PC3_2023",
#              "dalby_C_2023", "dalby_WF_2023", "kasper_P1_2024")
# datasets <- datasets[grepl('vechi', datasets)]
# exclude non-danish datasets
# datasets <- datasets[!datasets %in% c('overmeyer_C_2023','vanderzaag_2022')]
#datasets <- rev(datasets)
for (j in datasets){
  sets <- copy(datasets)
  if(cross_val){
    omitted <- j
    datasets_select <- sets[!datasets %in% j]
  } else{
    datasets_select <- sets
    omitted <- ""
  }
  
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
  

#overmeyer_C_2023','vanderzaag_2022')]
# filter datasets to manure type
dailyResponse <- dailyResponse[dataset %in% datasets_select]

# remove NH3_emis_rate from Kasper data
dailyResponse[grepl('kasper', dataset), NH3_emis_rate := NA]
#browser()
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
# load manure composition
man_pars_dat <- setDT(read.xlsx('../data/man_pars_A.xlsx'))

grp_pars <- init_pars$grp_pars
arrh_pars <- init_pars$arrh_pars

lnA <- init_pars$arrh_pars$lnA
E_CH4 <- init_pars$arrh_pars$E_CH4

# set response variable weights
wr <- data.table(CH4_emis_rate = 0, CH4_emis_cum = 0, CH4_emis_rate_A = 20, CH4_emis_cum_A = 0, NH3_emis_rate = 0, TAN_conc = 0, VFA_conc = 0)
to = c('CH4_emis_rate_A','CH4_emis_cum_A','NH3_emis_rate', 'TAN_conc','VFA_conc')
# change CH4_emis_rate adn CH4_emis_cum to arrhenius version
setnames(dailyResponse, old = c("CH4_emis_rate", "CH4_emis_cum"), new = c("CH4_emis_rate_A", "CH4_emis_cum_A"))
# estimate weights for data, based on number of datasets, response variables and number of observations.
weights <- weights_fun(to, dailyResponse, wr)

# set init guesses for optim
### IMPORTANT CHANGE VSd type in here also!

pars.cal = log10(data.frame(lnA=lnA))



lower <- log10(c(25))
upper <- log10(c(38))
parscale <- c(1)
penalty_weight <- 0

source('../functions/resCalc_parl_dopar_A.R')
source('../functions/dopar_fast_A_fork.R')

# preload all excel file inputs for presimulations

excel_inputs <- list()

for(f in unique(dailyResponse$dataset)) {
  
  if(paste0(f, '.xlsm') %in% list.files('../inputs/')){
    
    path <- paste0('../inputs/',f, '.xlsm')
    
    s <- read.xlsx(path, sheet = "in-barn", startRow = 2, colNames = TRUE)
  
  # new xl files
  if('Sections' %in% colnames(s)) {
    sims_f <- as.numeric(s$Sections[1])
  }
  
  # old xl files
  if(!'Sections' %in% colnames(s)){
    sims_f <- as.numeric(sum(grepl("Section ", colnames(s))))
  }
  
  excel_inputs[[f]][['sections']] <- read.xlsx(path, sheet = "in-barn", startRow = 2, colNames = TRUE)
  excel_inputs[[f]][['storages']] <- read.xlsx(path, sheet = "out-of-barn", startRow = 2, colNames = TRUE) 
  excel_inputs[[f]][['sims_f']] <- sims_f
  
  }
}

feed_dat <- list()
feed_dat[['pig']] <- read.xlsx(paste0('../feed tables/pig_table.xlsx', sep = ""), 
                                startRow = 1, colNames = TRUE) 
feed_dat[['cattle']] <- read.xlsx(paste0('../feed tables/cattle_table.xlsx', sep = ""), 
                                   startRow = 1, colNames = TRUE) 

if(cores == 'all') cores <- length(datasets_select)

output <- optim(par = pars.cal, 
                fn = dopar_fast_A_fork,
                dat = dailyResponse,
                to = to, 
                man_pars = man_pars_dat, 
                slurry_mass_dat = VariableInput[['slurry_mass_dat']],
                temp_dat = VariableInput[['temp_dat']],
                pH_dat = VariableInput[['pH_dat']],
                pars_list = pars_list,
                loss_fun = loss_fun,
                cores = cores,
                manure = manure,
                weights = weights,
                method = 'L-BFGS-B',
                lower = lower,
                upper = upper,
                control = list(reltol = 0.01, factr = 1e7, parscale = parscale),
                penalty_weight = penalty_weight,
                set_weights = set_weights,
                parl = parl,
                plot = plot,
                excel_inputs = excel_inputs,
                feed_dat = feed_dat[[manure]],
                grp_pars = grp_pars,
                arrh_pars = arrh_pars,
                VSd_apply = VSd_apply,
                startup = startup,
                Arrhenius = Arrhenius
                )

if(!cross_val) saveRDS(output, paste0('../output/parm_est/',manure, omitted,'_','Arrhenius_', Arrhenius,'.RData'))
if(cross_val) saveRDS(output, paste0('../output/parm_est/cross_val/',manure, '_',omitted,'_','Arrhenius_', Arrhenius,'.RData'))

#source('../functions/save_parm_est.R')
if(!cross_val) stop('finish with global parmset')
}
}
