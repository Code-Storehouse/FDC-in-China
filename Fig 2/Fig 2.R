library(tidyverse)

fig_FDC_tspanel <-
  readRDS("Fig 2.rds") %>%
  ggplot(aes(x = year, y = share)) +
  facet_grid(economic ~ hoslevel) +
  geom_bar(
    aes(y = DID_FDCnoevidence, group = FDC_class, fill = FDC_class), 
    stat = "identity", alpha = 1,
    position = position_stack(reverse = T)) +
  geom_text(
    aes(y = text_y, label = sprintf("%.1f", DID_FDC)),
    family = "serif", vjust = -0.5, size = 2, colour = "grey80") +
  scale_fill_brewer(name = "", palette = "Accent") +
  geom_line() +
  geom_point() +
  geom_text(
    aes(label = sprintf("%.1f%%", share)),
    family = "serif", vjust = 0, size = 2.3,
    position = position_nudge(y = 0.5)) +
  scale_y_continuous(
    name = "Consumption of unsupported FDC-ABs \n(DDDs per 1,000 inhabitants per year)",
    expand = expansion(mult = c(0.01, 0.1)),
    sec.axis = sec_axis(
      ~./100,
      label = scales::label_percent(),
      name = "Unsupported FDC-ABs / Total FDC-ABs")) +
  theme_classic() +
  theme(
    legend.location = "plot",
    legend.position = "bottom",
    legend.background = element_rect(fill = NA, colour = "black"),
    legend.box = "vertical",
    axis.title.x = element_blank(),
    axis.ticks.x = element_blank(),
    panel.border = element_rect(fill = NA),
    text = element_text(family = 'serif')) +
  guides(
    fill = guide_legend(byrow = T, reverse = T, nrow = 1),
    pattern = guide_legend(override.aes = list(colour = "black")))

ggsave("Fig 2.png", plot = fig_FDC_tspanel, height = 6.5, width = 6.5, dpi = 500)
