library(tidyverse)
library(patchwork)

# Fig 3A
fig_beta_AST <-
  readRDS("Fig 3_A.rds") %>%
  ggplot(aes(y = lag, x = estimate, colour = p.adj < 0.05)) +
  facet_grid(
    Pathogen ~ term, scales = "free_x", 
    switch = "y", labeller = labeller(.rows = label_wrap_gen(10))) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "red") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.5) +
  geom_point(size = 1) +
  scale_x_continuous(
    name = expression("Regression coefficient and coefficient difference (" 
                      * beta * "\u00d7" * 10^-3 * ")"),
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
    strip.text.y.left = element_text(face = "italic", angle = 0),
    text = element_text(family = "serif"))

# Fig 3B
fig_beta_AST_add <-
  readRDS("Fig 3_B.rds") %>%
  ggplot(aes(y = lag, x = estimate, colour = p.adj < 0.05)) +
  facet_grid(
    Antibiotic ~ Pathogen, scales = "free_x", 
    switch = "y", labeller = labeller(.rows = label_wrap_gen(10))) +
  geom_vline(xintercept = 0, linetype = "dashed", colour = "red") +
  geom_errorbar(aes(xmin = conf.low, xmax = conf.high), width = 0.5) +
  geom_point(size = 1) +
  scale_x_continuous(
    name = expression("Regression coefficient and coefficient difference (" 
                      * beta * "\u00d7" * 10^-3 * ")"),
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
    strip.text.x.top = element_text(face = "italic", angle = 0),
    strip.text.y.left = element_text(angle = 0),
    text = element_text(family = "serif"))

# patchwork
{free(fig_beta_AST + theme(axis.title.x = element_blank())) + 
    fig_beta_AST_add +
    plot_layout(
      ncol = 1, guides = "collect", axis_titles = "collect", height = c(14, 9)) +
    plot_annotation(tag_levels = 'A') &
    theme(
      axis.text = element_text(size = 7),
      legend.position = "bottom",
      legend.key = element_blank(),
      legend.location = "plot",
      legend.background = element_rect(fill = NA, colour = "black", linewidth = 0.2),
      legend.box.spacing = unit(0.1, "cm"),
      legend.text = element_text(size = 12),
      axis.title = element_text(size = 13),
      strip.text.x.top = element_text(size = 10),
      panel.grid.major.x = element_line(
        colour = "grey90", linetype = "dashed", linewidth = 0.25),
      panel.background = element_rect(fill = "white"),
      panel.spacing.y = unit(0.1, "cm"),
      plot.tag = element_text(size = 25, face = "bold"))} %>% 
  ggsave("Fig 3.png", plot = ., width = 8.5, height = 10, dpi = 500)
