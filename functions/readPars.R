opt_pars_files <- list.files('../output/parm_est/', full.names = TRUE)
opt_pars_dat_glob <- list.files(
  "../output/parm_est/",
  pattern = "\\.RData$",
  full.names = TRUE
)

opt_pars_dat_glob <- opt_pars_dat_glob[!grepl('Arrhenius', opt_pars_dat_glob)]
opt_pars_dat_glob <- opt_pars_dat_glob[grepl('VSd_apply_TRUE', opt_pars_dat_glob)]

dat_list <- vector("list", length(opt_pars_dat_glob))

for (k in seq_along(opt_pars_dat_glob)) {
  i <- opt_pars_dat_glob[k]
  
  ## manure type (exactly one should match)
  manure <- if (grepl("pig", i, ignore.case = TRUE)) {
    "pig"
  } else if (grepl("cattle", i, ignore.case = TRUE)) {
    "cattle"
  } else if (grepl("digestate", i, ignore.case = TRUE)) {
    "digestate"
  } else {
    NA
  }
  
  ## Arrhenius flag (independent)
  Arrhenius <- grepl("Arrhenius", i, ignore.case = TRUE)
  
  ## VSd_apply flag (independent)
  VSd_apply <- grepl("VSd_apply_TRUE", i, ignore.case = TRUE)
  
  pars <- 10^readRDS(i)$par
  
  dat_list[[k]] <- data.frame(
    t(pars),
    manure = manure,
    Arrhenius = Arrhenius,
    VSd_apply = VSd_apply,
    check.names = FALSE
  )
  
}

dat_glob <- do.call(rbind, dat_list)
dat_glob



opt_pars_files <- list.files('../output/parm_est/cross_val/', full.names = TRUE)
opt_pars_dat_single <- list.files(
  "../output/parm_est/cross_val/",
  pattern = "\\.RData$",
  full.names = TRUE
)

opt_pars_dat_single <- opt_pars_dat_single[!grepl('Arrhenius', opt_pars_dat_single)]
opt_pars_dat_single <- opt_pars_dat_single[grepl('VSd_apply_TRUE', opt_pars_dat_single)]

dat_list <- vector("list", length(opt_pars_dat_single))

for (k in seq_along(opt_pars_dat_single)) {
  i <- opt_pars_dat_single[k]
  
  ## dataset name
  dataset <- basename(i)
  dataset <- sub("^(pig|cattle|digestate)_", "", dataset)
  dataset <- sub("_VSd_apply_.*$", "", dataset)
  
  ## manure type (exactly one should match)
  manure <- if (grepl("pig", i, ignore.case = TRUE)) {
    "pig"
  } else if (grepl("cattle", i, ignore.case = TRUE)) {
    "cattle"
  } else if (grepl("digestate", i, ignore.case = TRUE)) {
    "digestate"
  } else {
    NA
  }
  
  ## Arrhenius flag (independent)
  Arrhenius <- grepl("Arrhenius", i, ignore.case = TRUE)
  
  ## VSd_apply flag (independent)
  VSd_apply <- grepl("VSd_apply_TRUE", i, ignore.case = TRUE)
  
  pars <- 10^readRDS(i)$par
  
  dat_list[[k]] <- data.frame(
    t(pars),
    dataset = dataset,
    manure = manure,
    Arrhenius = Arrhenius,
    VSd_apply = VSd_apply,
    check.names = FALSE
  )
}

dat_single <- do.call(rbind, dat_list)
dat_single
