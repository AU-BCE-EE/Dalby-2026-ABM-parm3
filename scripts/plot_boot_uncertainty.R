rm(list = ls())

library(data.table)
library(ggplot2)

# first select only X bootstrap samples. 
ff <- list.files('../output/parm_est/bootstrap', full.names = TRUE)

#test <- ff[grepl('VSd_apply_TRUE', ff)]
#test <- test[grepl('pig', test)]
#test <- test[!grepl('Arrhenius', test)]


# classify files
ff_dt <- data.table(file = ff)

ff_dt[, manure := fifelse(grepl("digestate", file), "digestate",
                          fifelse(grepl("pig", file), "pig",
                                  fifelse(grepl("cattle", file), "cattle", NA_character_)))]

ff_dt[, model := fifelse(grepl("Arrhenius", file), "Arrhenius",
                         fifelse(grepl("VSd_apply_FALSE", file), "ABM MM",
                                 "ABM VSd"))]

# define type
ff_dt[, type := paste(manure, model)]

# sample max 200 per type
#set.seed(323)  # reproducibility
ff_dt_reduced <- ff_dt[, .SD[sample(.N, min(.N, 500))], by = type]

# extract reduced file list
ff <- ff_dt_reduced$file

bootstrap_list <- vector("list", length(ff))

for (k in seq_along(ff)) {
  
  i <- ff[k]
  dat1 <- readRDS(i)
  
  # one-row data.table with named parameters
  pars <- as.data.table(as.list(10^dat1$par))
  
  # manure
  pars[, manure := fifelse(grepl("digestate", i), "digestate",
                           fifelse(grepl("pig", i), "pig",
                                   fifelse(grepl("cattle", i), "cattle", NA_character_)))]
  
  # model
  pars[, model := fifelse(grepl("Arrhenius", i), "Arrhenius",
                          fifelse(grepl("VSd_apply_FALSE", i), "ABM MM",
                                  "ABM VSd", NA_character_))]
  
  bootstrap_list[[k]] <- pars
}

bootstrap_samples <- rbindlist(bootstrap_list, fill = TRUE)
# Do not correct scale.qhat_opt to reference qhat_opt set: m0 = 1, m2 = 1.603, m3 = 6.023, m4 = 10.03, m5 = 16.05, sr1 = 17.95, because we show relative confidence intervals
# But do correct the other values
bootstrap_samples[, parmset := paste0(manure,' ', model)]
bootstrap_samples[, qhat_opt.m2 := qhat_opt.m2 * scale.qhat_opt]

bootstrap_long <- melt(bootstrap_samples, measure.vars = colnames(bootstrap_samples)[!colnames(bootstrap_samples) %in% c('parmset', 'manure','model')], variable.name = "parameter", value.name = "value")
bootstrap_long <- bootstrap_long[!(model == "ABM MM" & parameter %in% c("lnA", "scale_alpha_opt.VSd")),]
bootstrap_long <- bootstrap_long[!(model == "ABM VSd" & parameter %in% c("lnA", "scale_alpha_opt.notVSd")),]
bootstrap_long <- bootstrap_long[!(model == "Arrhenius" & parameter %in% c("T_min.m1", "scale.qhat_opt", "ki_NH4_max.all",  
                                                                           "scale_alpha_opt.notVSd", "scale_alpha_opt.VSd", "scale_alpha_opt.CP", "qhat_opt.m2")),]
bootstrap_long$type = 'conf'

summary_dt <- bootstrap_long[
  , .(
    mean  = mean(value, na.rm = T),
    lower = quantile(value, 0.025, na.rm = T),
    upper = quantile(value, 0.975, na.rm = T)
  ),
  by = .(manure, model, parmset, parameter, type)
]

ss <- list.files('../output/parm_est/', full.names = T)
ss <- ss[grepl('.RData', ss)]

pars_list <- vector("list", length(ss))

for (k in seq_along(ss)) {
  
  i <- ss[k]
  dat1 <- readRDS(i)
  
  # one-row data.table with named parameters
  pars <- as.data.table(as.list(10^dat1$par))
  
  # manure
  pars[, manure := fifelse(grepl("digestate", i), "digestate",
                           fifelse(grepl("pig", i), "pig",
                                   fifelse(grepl("cattle", i), "cattle", NA_character_)))]
  
  # model
  pars[, model := fifelse(grepl("Arrhenius", i), "Arrhenius",
                          fifelse(grepl("VSd_apply_FALSE", i), "ABM MM",
                                  "ABM VSd", NA_character_))]
  
  pars_list[[k]] <- pars
}

pars_samples <- rbindlist(pars_list, fill = TRUE)
pars_samples[, parmset := paste0(manure,' ', model)]
pars_samples[, qhat_opt.m2 := qhat_opt.m2 * scale.qhat_opt]

samples_long <- melt(pars_samples, measure.vars = colnames(pars_samples)[!colnames(pars_samples) %in% c('parmset', 'manure','model')], variable.name = "parameter", value.name = "value")
samples_long$type <- "mean"
samples_long <- samples_long[!(model == "ABM MM" & parameter %in% c("lnA", "scale_alpha_opt.VSd")),]
samples_long <- samples_long[!(model == "ABM VSd" & parameter %in% c("lnA", "scale_alpha_opt.notVSd")),]
samples_long <- samples_long[!(model == "Arrhenius" & parameter %in% c("T_min.m1", "scale.qhat_opt", "ki_NH4_max.all", 
                                                                               "scale_alpha_opt.notVSd", "scale_alpha_opt.VSd", "scale_alpha_opt.CP", "qhat_opt.m2")),]

samples_dt <- samples_long[
  , .(
    mean  = mean(value, na.rm = T),
    lower = NA,
    upper = NA
  ),
  by = .(manure, model, parmset, parameter, type)
]

samples_dt[parameter == 'scale.qhat_opt' & model != 'Arrhenius', mean := 1]

summary_dt <- rbind(summary_dt, samples_dt, fill = TRUE)

# Converting to relative CI's by dividing with the mean (best fit value)
summary_dt[, ":="(lower = lower[type == 'conf']/mean[type == 'mean'],
                  upper = upper[type == 'conf']/mean[type == 'mean']), by = .(manure, model, parameter, parmset)]

# also convert to relative in the bootstrap_long
ref_dt <- samples_dt[, .(manure, model, parmset, parameter, mean_ref = mean)]

# merge with bootstrap_long
bootstrap_long <- merge(bootstrap_long, ref_dt, by = c("manure", "model", "parmset", "parameter"), all.x = TRUE)

# compute relative value
bootstrap_long[, rel_value := value / mean_ref]  

summary_dat_plot <- summary_dt[!(model == "ABM MM" & parameter %in% c("lnA", "scale_alpha_opt.VSd")),]
summary_dat_plot <- summary_dat_plot[!(model == "ABM VSd" & parameter %in% c("lnA", "scale_alpha_opt.notVSd")),]
summary_dat_plot <- summary_dat_plot[!(model == "Arrhenius" & parameter %in% c("T_min.m1", "scale.qhat_opt", "ki_NH4_max.all", 
"scale_alpha_opt.notVSd", "scale_alpha_opt.VSd", "scale_alpha_opt.CP", "qhat_opt.m2")),]


new_names <- c(
  T_min.m1 = "T_min.m1 and T_min.m2",
  scale.qhat_opt = "scale.qhat_opt",
  ki_NH4_max.all= "ki_NH4_max.all",
  scale_alpha_opt.VSd  = "scale_alpha_opt.VSd",
  scale_alpha_opt.notVSd  = "scale_alpha_opt.notVSd",
  scale_alpha_opt.CP = "scale_alpha_opt.CP",
  qhat_opt.m2 = "qhat_opt.m2", 
  lnA = "lnA"
)

summary_dat_plot$parameter <- factor(summary_dat_plot$parameter, levels = c(
  "scale.qhat_opt",
  "qhat_opt.m2",
  "scale_alpha_opt.VSd",
  "scale_alpha_opt.notVSd",
  "scale_alpha_opt.CP",
  "T_min.m1",
  "ki_NH4_max.all",
  "lnA"
))  

summary_dat_plot$manure <- factor(summary_dat_plot$manure, levels = c("cattle", "pig", "digestate")) 

plot_dat <- summary_dat_plot[
  , .(
    y     = mean[type == "mean"],
    ymin  = lower[type == "conf"],
    ymax  = upper[type == "conf"]
  ),
  by = .(manure, model, parmset, parameter)
]

#plot_dat[parameter == 'scale.qhat_opt' & model != 'Arrhenius', y := 1]

lvl <- levels(plot_dat$manure)

plot_dat$manure        <- factor(plot_dat$manure, levels = lvl)
bootstrap_long$manure  <- factor(bootstrap_long$manure, levels = lvl)

p <- ggplot(plot_dat, aes(x = parameter, y = 0, fill = manure, group = manure)) +
  #geom_point(
  #  data = bootstrap_long,
  #  aes(y = (rel_value - 1)*100, fill = manure),
  #  position = position_jitterdodge(
  #    dodge.width = 0.4,
  #    jitter.width = 0.00
  #  ),
  #  alpha = 1,
  #  shape = 21,
  #  size = 1
  #)+
  
  geom_crossbar(
    aes(ymin = (ymin - 1) * 100, ymax = (ymax - 1)*100),
    width = 0.40,
    fatten = 0.6,
    position = position_dodge2()
  ) +
  scale_x_discrete(labels = new_names) +
  labs(x = "", y = "Relative value, % of best fit", fill = "manure", color = "manure") +
  facet_wrap(~model, scales = "free") +
  theme_minimal() + 
  theme(
    legend.position = "top",
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1)
  )
##
p

ggsave(p, filename = '../figures/bootstrap_parm_uncertainty.png', width = 8, height = 6)
  
  