plotEmis <- function(){
  
  library(ggplot2)
  library(data.table)
  library(ggh4x)

  dat <- data.table()
  
  files <- list.files('../output/emis/data_pred', full.names = T)
  
  for(i in files){
    
    dat <- rbind(dat, fread(i))
    
  }
  
  long <- melt(dat, measure.vars = c('obs','pred'), variable.name = 'type', value.name = 'CH4_emis_rate')
  
  long[, max_time := max(times[!is.na(CH4_emis_rate[type == 'obs'])]), by = .(manuscript_name, model)]
  long[, CH4_emis_rate := fifelse(times > max_time, NA_real_, CH4_emis_rate), .(manuscript_name, model)]
  longer <- melt(long, measure.vars = c('CH4_emis_rate', 'temp_C', 'slurry_masses','pH'), variable.name = 'variable', value.name = 'value')
  base <- longer[manuscript_name %in% c('PO8','PO6','PO3','PI3','CO5','DO1')]
  base[variable == 'slurry_masses', value := value/1000]
  base[variable == 'CH4_emis_rate', value := value/1000]
  base <- base[!(manuscript_name != 'DO1' & model == 'ABM VSd')]
  base <- base[variable != 'pH']
  
  unit_labels <- c(
    CH4_emis_rate = "CH[4]~rate~(kg~d^{-1})",
    temp_C        = "Slurry~temperature~(degree*C)",
    slurry_masses = "Slurry~volume~(m^3)"
  )
  
  # CH4, temp, slurry from selected data series
  
  ggplot(base, aes(times, value)) +
    geom_point(
      data = base[type == "obs" & variable == "CH4_emis_rate"],
      aes(col = "Observed"), 
      na.rm = TRUE
    ) +
    geom_line(
      data = base[type == "pred" & !variable %in% c("temp_C", "slurry_masses")],
      aes(col = model),
      na.rm = TRUE
    ) +
    geom_line(
      data = base[type == "pred" & variable %in% c("temp_C", "slurry_masses")],
      aes(col = "Observed"), 
      na.rm = TRUE
    ) + 
    scale_color_manual(
      values = c(
        "Observed" = "grey20",
        "ABM MM" = "#F8766D",
        "ABM VSd" = "#00A9FF",
        "Arrhenius" = "#7CAE00"
      )
    )+
    ggh4x::facet_grid2(
      variable ~ manuscript_name,
      scales = "free", 
      independent = "y",
      labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    labs(x = "Time, days", y = "", col = "") + 
    theme_bw() +
    theme(
      strip.text = element_text(size = 13),   # facet labels
      axis.text.y = element_text(size = 12),
      axis.text.x = element_text(size = 12),
      legend.text = element_text(size = 12),   # legend labels
      legend.title = element_text(size = 13),
      legend.position = "top"
      # y-axis numbers
       # y-axis title
    )
  
  ggsave('../figures/figure_emis_predictions.png', width = 12, height = 7)
  
  
  longer[variable == 'slurry_masses', value := value/1000]
  longer[variable == 'CH4_emis_rate', value := value/1000]
  #base2 <- longer[!(!manuscript_name %in% c('DO1','DO2','DO3','DO4','DO5','DO6') & model == 'ABM VSd')]
  
  ## CH4 from all data series
  
  ggplot(longer[variable == 'CH4_emis_rate'], aes(times, value)) +
    geom_point(
      data = longer[type == "obs" & variable == "CH4_emis_rate"],
      color = "grey20",
      na.rm = TRUE
    ) +
    geom_line(
      data = longer[type == "pred" & !variable %in% c("temp_C", "slurry_masses")],
      aes(col = model),
      na.rm = TRUE
    ) +
    facet_wrap(~manuscript_name, scales = "free", 
                labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    labs(x = "Time, days", y = "", col = "") +
    theme(
      strip.text = element_text(size = 13),   # facet labels
      axis.text.y = element_text(size = 12),
      axis.text.x = element_text(size = 12),
      legend.text = element_text(size = 12),   # legend labels
      legend.title = element_text(size = 13),
      legend.position = "top" # y-axis numbers
      # y-axis title
    )
  
  ggsave('../figures/figure_emis_predictions_all.png', width = 16, height = 11)
  
  # temp C from all data series
  
  longer[variable == 'slurry_masses', value := value/1000]
  longer[variable == 'CH4_emis_rate', value := value/1000]
  
  ggplot(longer[variable == 'temp_C'], aes(times, value)) +
    geom_point(
      data = longer[type == "obs" & variable == "temp_C"],
      color = "grey20",
      na.rm = TRUE
    ) +
    facet_wrap(~manuscript_name, scales = "free", 
               labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    labs(x = "Time, days", y = "", col = "") +
    theme_bw() +  theme(
      strip.text = element_text(size = 12),   # facet labels
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 10) # y-axis numbers
      # y-axis title
    )
  
  ggsave('../figures/figure_temp_all.png', width = 16, height = 11)
  
  # slurry mass from all data series
  
  ggplot(longer[variable == 'slurry_masses'], aes(times, value)) +
    geom_point(
      data = longer[type == "obs" & variable == "slurry_masses"],
      color = "grey20",
      na.rm = TRUE
    ) +
    facet_wrap(~manuscript_name, scales = "free", 
               labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    labs(x = "Time, days", y = "", col = "") +
    theme_bw() +  theme(
      strip.text = element_text(size = 12),   # facet labels
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 10) # y-axis numbers
      # y-axis title
    )
  
  ggsave('../figures/figure_slurry_all.png', width = 16, height = 11)
  
  # pH plot
  
  ggplot(longer[variable == 'pH'], aes(times, value)) +
    geom_point(
      data = longer[type == "obs" & variable == "pH"],
      color = "grey20",
      na.rm = TRUE
    ) +
    facet_wrap(~manuscript_name, scales = "free_x", 
               labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    scale_y_continuous(labels = scales::label_number(accuracy = 0.1)) +
    labs(x = "Time, days", y = "", col = "") +
    theme_bw() +
    theme(
      strip.text = element_text(size = 12),
      axis.text.y = element_text(size = 10),
      axis.text.x = element_text(size = 10)
    )
  
  ggsave('../figures/figure_pH_all.png', width = 16, height = 11)
  
  EAAP = longer[variable == 'CH4_emis_rate' & grepl("P", manuscript_name)]
  
  ggplot(EAAP[variable == 'CH4_emis_rate' & grepl("P", manuscript_name)], aes(times, value)) +
    geom_point(
      data = EAAP[type == "obs" & variable == "CH4_emis_rate"],
      color = "grey20",
      na.rm = TRUE
    ) + geom_line(data = EAAP[type == "pred" & variable == 'CH4_emis_rate' & model == "ABM MM"], col = "red") + 
    facet_wrap(~manuscript_name, scales = "free", 
               labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    theme_bw() +
    theme(
      strip.text = element_text(size = 12),
      axis.text.y = element_text(size = 12),
      axis.text.x = element_text(size = 12)
    )
  
  
  ggsave('../figures/figure_EAAP_CH4.png', width = 16, height = 11)
  
  # methane data only
  ggplot(longer[variable == 'CH4_emis_rate'], aes(times, value)) +
    geom_point(
      data = longer[type == "obs" & variable == "CH4_emis_rate"],
      color = "grey20",
      na.rm = TRUE
    )  +
    facet_wrap(~manuscript_name, scales = "free", 
               labeller = labeller(variable = unit_labels, .default = label_parsed)) +
    labs(x = "Time, days", y = "", col = "") +
    theme(
      strip.text = element_text(size = 13),   # facet labels
      axis.text.y = element_text(size = 12),
      axis.text.x = element_text(size = 12),
      legend.text = element_text(size = 12),   # legend labels
      legend.title = element_text(size = 13),
      legend.position = "top" # y-axis numbers
      # y-axis title
    )
  
  ggsave('../figures/CH4_dat_all.png', width = 16, height = 11)
  
  
  
  
  
}
  
  