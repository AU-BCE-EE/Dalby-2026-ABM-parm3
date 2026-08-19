library(data.table)
library(ggplot2)

dat <- setDT(openxlsx::read.xlsx('../data/emission_table.xlsx'))

dat <- dat[!is.na(`CH4.emission,.enteric `)]

setnames(dat, sub(".*[.,]", "", names(dat)))
setnames(dat, sub("barnstorage", "barn + storage", names(dat)))

dat[, barn := manure]
dat[, manure := NULL]
dat[, enteric := `enteric `]
dat[, `enteric ` := NULL]

dat[, animal := "pig"]

dat_paper <- copy(dat)
dat_paper <- dat_paper[enrich == 0.9]
dat_paper[10:14, animal := "cattle"]
dat_long <- melt(dat_paper, measure.vars = c("barn", "storage", "barn + storage", "enteric"))
dat_long <- dat_long[grepl("Fin|Dairy", housing)]


desired_order <- c("Dairy cattle deep litter",
                   "Dairy cattle ring-channel",
                   "Dairy cattle ring-channel, biogas",
                   "Dairy cattle solid-drained, scrapers",
                   "Dairy cattle solid-drained, scrapers + biogas",
                   "Finisher pigs fully slatted",
                   "Fin. pigs fully slatted, weekly rem.",
                   "Fin. pigs fully slatted, daily rem. scrapers",
                   "Fin. pigs fully slatted, weekly rem. + biogas",
                   "Fin. pigs fully slatted, daily rem. scrapers + biogas"
                   )

dat_long[, housing := factor(housing, levels = desired_order)]

p <- ggplot(dat_long, aes(x = housing, value, fill = variable)) +
  geom_bar(stat = "identity") +
  facet_wrap(~animal, scale = "free") +
  scale_x_discrete(labels = function(x) gsub(", ", "\n", x)) +
  theme_bw() +
  labs(y = expression(CH[4]~rate~(kg~animal~place^{-1}~year^{-1})), fill = "") +
  theme(
    legend.position = "bottom",
    axis.title.x = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1),
    strip.text = element_text(size = 12),
    legend.text = element_text(size = 12) 
  )



ggsave('../figures/scenario_comparison.png', plot = p, width = 8, height = 6, dpi = 300)


dat_EAAP <- copy(dat)
dat_EAAP[c(10:14,24:28), animal := "cattle"]
dat_EAAP[is.na(animal), animal := "pig"]

reduced <- melt(dat_EAAP, measure.vars = c("barn", "storage", "barn + storage", "enteric"))

reduced <- reduced[housing %in% c("Finisher pigs fully slatted", "Fin. pigs fully slatted, weekly rem.",
                                   "Fin. pigs fully slatted, weekly rem. + biogas",
                                  "Fin. pigs fully slatted, daily rem. scrapers", 
                                  "Fin. pigs fully slatted, daily rem. scrapers + biogas")]
reduced <- reduced[enrich == 0.9 & variable != 'barn + storage']

p2 <- ggplot(reduced, aes(x = housing, value, fill = variable)) +
  geom_bar(stat = "identity") +
  scale_x_discrete(labels = function(x) gsub(", ", "\n", x)) +
  scale_fill_manual(values = c("#4C72B0", "#DD8452", "#55A868"))+
  theme_bw() +
  labs(y = expression(CH[4]~rate~(kg~animal~place^{-1}~year^{-1})), fill = "") +
  theme(
    legend.position = "top",
    axis.title.x = element_blank(),
    axis.text.x = element_text(angle = 45, hjust = 1, size = 12),
    axis.text.y = element_text(size = 12),
    axis.title.y = element_text(size = 14),
    strip.text = element_text(size = 12),
    legend.text = element_text(size = 12) 
  )
p2
ggsave('../figures/scenario_comparison_EAAP2.png', plot = p2, width = 6.5, height = 6, dpi = 300)
