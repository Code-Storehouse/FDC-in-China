library(tidyverse)
library(ggh4x)
library(ggtext)
library(ggpattern)

fig_FDC_usage <-
  readRDS("Fig 1.rds") %>%
  ggplot(aes(y = Antibiotic_ratio, x = DID)) +
  facet_nested(
    FDC_class + Antibiotic ~., scales = "free_y", space = "free_y", switch = "y",
    strip = strip_nested(
      size = "variable",
      text_y = list(
        element_text(size = 12, hjust = 0.5),
        element_text(size = 9, hjust = 1)), 
      by_layer_y = T)) +
  geom_col_pattern(
    aes(fill = Noevidence, pattern = injection), stat = "identity", 
    colour = "grey20", width = 1,
    pattern_size = 0.5,
    pattern_angle    = 45,
    pattern_spacing = 0.15,
    pattern_units = "cm",
    pattern_density  = 0.5,    
    pattern_colour   = "grey20",
    pattern_fill     = NA,
    position = position_stack()) +
  scale_fill_manual(
    name = "Evidence consistency",
    breaks = c(T, F),
    labels = c("Unsupport", "Support"),
    values = c("#B8B8B8", "#009E73")) +
  scale_pattern_manual(
    name = "Formulation",
    breaks = c(T, F),
    labels = c("Injection", "Oral"),
    values = c("stripe", "none")) +
  scale_color_manual(
    name = "AWaRe classification",
    values = c("#4DAF4A", "#377EB8", "#E41A1C", "black", "grey50"),
    labels = c(
      "<span style='color:#4DAF4A'>Access</span>",
      "<span style='color:#377EB8'>Watch</span>",
      "<span style='color:#E41A1C'>Reserve</span>",
      "<span style='color:black'>Not recommended</span>",
      "<span style='color:grey50'>Unclassified</span>")) +
  geom_text(
    aes(x = DID_label, colour = AWaRe,
        label = sprintf("%.2f", DID_label) %>% str_c(
          " (", n_province, ")")), 
    size = 2.5, hjust = -0.1, family = "serif", key_glyph = "point") +
  geom_point(
    aes(shape = shape), colour = NA, fill = NA,
    data = . %>% mutate(shape = rep(c("China", ">=2006"), length.out = n()))) +
  scale_shape_manual(
    name = "Market & launch status",
    values = c("China" = 23, ">=2006" = 42),
    labels = c("\u2605 Only available in China",
               "\u25C6 Marketing after 2006")) +
  scale_y_discrete(
    name = "",
    labels = \(x) with(readRDS("Fig 1.rds"), setNames(ratio_label, Antibiotic_ratio))[x]) +
  scale_x_continuous(
    name = "FDC-ABs consumption (DDDs per 1,000 inhabitants per year)",
    breaks = seq(0, 100, 20),
    expand = expansion(mult = c(0, 0.13))) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.99, 0.01),
    legend.justification = c(1,0),
    legend.box.just = "right",  
    legend.title.position = "top",
    legend.text = element_markdown(size = 9),
    legend.background = element_rect(fill = NA, colour = "black"),
    axis.line = element_line(),
    axis.ticks.y = element_blank(),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust = 1),
    strip.background = element_rect(fill = NA, colour = "grey70"),
    panel.spacing.y = unit(0, "cm"),
    panel.background = element_blank(),
    text = element_text(family = 'serif')) +
  guides(
    shape = guide_legend(
      order = 1,
      theme = theme(
        legend.margin = margin(5, 5, 5, -15),
        legend.title = element_text(
          hjust  = 0,
          margin = margin(3, 5, 5, 23)),
        legend.text.position = "right")),
    pattern = guide_legend(
      order = 2, direction = "horizontal", override.aes = list(linewidth = 1, fill = "white")),
    fill = guide_legend(
      order = 4, direction = "horizontal", reverse = T, override.aes = list(pattern = "none")),
    colour = guide_legend(
      order = 3, nrow = 2, byrow = TRUE,
      theme = theme(legend.key.width = unit(0, "pt")))) +
  coord_transform(x = "sqrt")

ggsave("Fig 1.png", plot = fig_FDC_usage, height = 7.5, width = 9, dpi = 500)
