library(tidyverse)
library(ggh4x)
library(legendry)

# Fig 4A
fig_beta_MDRO <-
  readRDS("Fig 4_A.rds") %>%
  ggplot(aes(y = lag, x = estimate, colour = p.adj < 0.05)) +
  facet_nested(
    Priority + Pathogen ~ term, scales = "free_x", 
    switch = "y", labeller = labeller(.rows = label_wrap_gen(10)),
    strip = strip_nested(
      size = "variable",
      text_y = list(
        element_text(size = 10),
        element_text(size = 8, face = "italic")), 
      by_layer_y = T)) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "red") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.5) +
  geom_point(size = 1) +
  scale_x_continuous(
    name = expression("Regression coefficient and coefficient difference (" 
                      * beta * "\u00d7" * 10^-3 * ")"),
    expand = expansion(mult = c(-0.3, -0.3)),
    labels = \(x) scales::number(x*1000)) + 
  scale_y_reverse(
    name = "Lag period (years)", position = "right", 
    breaks = 0:3, expand = 0.15) +
  scale_color_manual(
    name = "FDR-adjusted P values",
    labels = c("TRUE" = "Significant", "FALSE" = "Not significant"),
    values = c("TRUE" = "black", "FALSE" = "grey70")) +
  theme(
    legend.position = "bottom",
    strip.text.y.left = element_text(angle = 0),
    panel.grid.major.x = element_line(
      colour = "grey90", linetype = "dashed", linewidth = 0.25),
    panel.background = element_rect(fill = "white"),
    text = element_text(family = "serif"))

# Fig 4B
# x_axis
fig_cfboot_xscale <- 
  readRDS("Fig 4_Bdata.rds") %>%
  filter(Boot != "Beta") %>% 
  summarise(
    median = median(value, na.rm = TRUE),
    conf.low = quantile(value, 0.025, na.rm = TRUE),
    conf.high = quantile(value, 0.975, na.rm = TRUE),
    .by = c(Priority, Pathogen, scenario)) %>% 
  pivot_longer(matches("median|conf"), values_to = "breaks") %>% 
  bind_rows(
    readRDS("Fig 4_Bdata.rds") %>% 
      filter(Boot == "Beta") %>% 
      rename(name = Boot, breaks = value)) %>% 
  filter(name != "median") %>% 
  mutate(
    colour = if_else(grepl("cf1", scenario), "#2C7BB6", "#D7191C"),
    label = round(breaks, 0) %>% as.integer,
    vjust = if_else(grepl("cf1", scenario), 1, 2),
    face = if_else(name == "Beta", "bold", "plain")) %>%
  summarise(
    across(c(breaks, colour, label, vjust, face), list),
    .by = Pathogen) %>% 
  mutate(
    x_scale = pmap(
      list(breaks, label, colour, vjust, face), 
      ~ scale_x_continuous(
        name = "Antimicrobial resistance-attributable deaths in China compared to baseline",
        breaks = ..1,
        expand = 0,
        guide = guide_axis_base(
          key = key_manual(..1, label = ..2, colour = ..3, vjust = ..4, face = ..5)))) %>% 
      set_names(Pathogen))

# plot
fig_cfboot <-
  readRDS("Fig 4_Bdata.rds") %>% 
  filter(Priority != "Unclassified") %>% 
  mutate(Pathogen = as.character(Pathogen) %>% replace_values(
    "CR-aba" ~ "CRAB",
    "CR-eco" ~ "CREC",
    "CR-kpn" ~ "CRKP",
    "CtxCroR-eco" ~ "3GCREC",
    "CtxCroR-kpn" ~ "3GCRKP",
    "CR-pae" ~ "CRPA",
    "VR-efm" ~ "VRE")) %>% 
  ggplot(aes(x = value)) +
  facet_nested_wrap(
    ~ Priority + Pathogen, ncol = 4, scales = "free",
    strip = strip_nested(
      size = "variable",
      text_x = list(
        element_text(size = 12),
        element_text(size = 10, face = "italic")), 
      by_layer_x = T)) +
  geom_density(aes(fill = scenario), alpha = 0.3) +
  geom_density(aes(x = -value, group = scenario), colour = NA, alpha = 0) +
  scale_fill_manual(
    name = "Counterfactual scenario",
    breaks = c("cf1", "cf2"),
    labels = c("FDC-ABs with evidence only",
               "Single-component ABs only"),
    values = c("#2C7BB6", "#D7191C")) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "red") +
  facetted_pos_scales(x = fig_cfboot_xscale$x_scale) +
  scale_y_continuous(
    name = "Probability density", expand = expansion(c(0, 0.1))) +
  theme(
    legend.position = "inside",
    legend.position.inside = c(0.9, 0.01),
    legend.justification = c(1,0),
    legend.title.position = "top",
    legend.background = element_rect(fill = NA, colour = "black"),
    legend.title = element_text(size = 12),
    legend.text = element_text(size = 10),
    panel.grid.major.x = element_line(
      colour = "grey90", linetype = "dashed", linewidth = 0.25),
    panel.background = element_rect(fill = "white"),
    axis.text = element_text(size = 6),
    axis.text.y = element_text(colour = "black"),
    axis.title =  element_text(size = 12),
    text = element_text(family = 'serif')) +
  coord_transform(x = scales::pseudo_log_trans(sigma = 30))

# patchwork
{free(fig_beta_MDRO) + fig_cfboot +
    plot_layout(ncol = 1, height = c(1.5, 1)) +
    plot_annotation(tag_levels = 'A') &
    theme(
      axis.text = element_text(size = 7),
      legend.background = element_rect(
        fill = NA, colour = "black", linewidth = 0.2),
      legend.box.spacing = unit(0.1, "cm"),
      legend.text = element_text(size = 12),
      axis.title = element_text(size = 13),
      panel.spacing.y = unit(0.1, "cm"),
      plot.tag = element_text(size = 25, face = "bold"))} %>% 
  ggsave("Fig 4.png", plot = ., width = 10, height = 12, dpi = 500)
