# script for plotting mean bias error
library(data.table)
library(ggplot2)

ff <- list.files('../output/tables', full.names = T)
ff <- ff[!grepl("mean", ff)]

dat <- data.frame()

for (i in ff){
  dat1 <- fread(i)
  
  if(grepl("VSd_apply_FALSE", i)){
    
    dat1$model <- "ABM MM"
    
  }
  
  if(grepl("VSd_apply_TRUE", i)){
    
    dat1$model <- "ABM VSd"
    
  }
  
  if(grepl("Arrhenius_TRUE", i)){
    
    dat1$model <- 'Arrhenius'
  }  
  
  dat <- rbind(dat,dat1)
}

dat_long <- melt(dat, measure.vars = c("MAE", "MBE"))
manure_order <- c("pig", "cattle", "digestate")

dat_long$datasets <- with(
  dat_long,
  factor(
    datasets,
    levels = unique(datasets[order(match(manure, manure_order))])
  )
)

manure_order <- c("pig", "cattle", "digestate")
source_order <- c("in-house", "storage")  # adapt if needed

dat_long$datasets <- with(
  dat_long,
  factor(
    datasets,
    levels = unique(
      datasets[
        order(
          match(manure, manure_order),   # 1st priority
          match(source, source_order)    # 2nd priority
        )
      ]
    )
  )
)

cols <- c("ABM MM" = "#1b9e77",    # green
          "ABM VSd" = "#d95f02",  # orange/red
          "Arrhenius" = "#0072B4") # strong blue (replaces purple)

# change names of datasets to that in paper

dataset_names <- setDT(openxlsx::read.xlsx('../misc/description.xlsx'))
dataset_names <- dataset_names[!is.na(manuscript_name),]
dataset_names[, datasets := dataset]
dat_long[dataset_names, manuscript_name := i.manuscript_name, on = "datasets"]


dat_long$manuscript_name <- factor(dat_long$manuscript_name, levels = c('PI1', 'PI2', 'PI3', 'PI4', 'PI5','PI6',
                                                                        'PI7', 'PI8', 'PI9', 'PO1', 'PO2','PO3',
                                                                        'PO4','PO5', 'PO6','PO7','PO8','PO9',
                                                                        'CO1', 'CO2', 'CO3', 'CO4', 'CO5','CO6',
                                                                        'DO1', 'DO2', 'DO3', 'DO4', 'DO5','DO6'))

dat_long[, variable := fifelse(variable == 'MAE', 'NMAE', 'NMBE')]

p <- ggplot(dat_long, aes(x = manuscript_name, y = value, fill = model)) + 
  geom_col(position = "dodge", width = 0.5) + 
  geom_vline(xintercept = c(0.5, 18.5, 24.5, 30.5), colour = "grey60", linewidth = 0.6) +
  coord_flip() +  
  geom_hline(yintercept = 0, linetype = "dashed") + 
  facet_wrap(~variable) +
  labs(x = NULL, y = "", fill = "") + 
  theme_minimal() +
  theme(strip.text = element_text(size = 12),
        legend.text = element_text(size = 12)) +
  scale_fill_manual(
    values = cols,
    labels = c(
      "ABM MM",
      "ABM VSd",
      "Arrhenius"
    )
  )

p <- p + theme(
  panel.background = element_rect(fill = "white", colour = NA),
  plot.background  = element_rect(fill = "white", colour = NA)
)


p
ggsave('../figures/metrics_comparison.png', plot = p, width = 8, height = 6, dpi = 300)

