# scatterplot of values
# Maeve H 11/22/2026


# --- load libraries ---

library(here)
library(tidyverse)
library(patchwork)

# ---- Load data ----

dimen_data <- read.csv(here("data", "SES_scores_FINAL.csv"))


# ---- Settings ----
# Order matches the Baja paper: variables across the bottom (x) go
# Governance -> Actors -> Resource Units; variables down the side (y) go
# Actors -> Resource Units -> Resource System
dims <- c(gov_score = "Governance\nSystem",
          actors_sco = "Actors",
          res_unit_s = "Resource\nUnits",
          res_syst_s = "Resource\nSystem")

x_vars <- names(dims)[1:3]   # gov, actors, res_unit
y_vars <- names(dims)[2:4]   # actors, res_unit, res_syst

# ---- Significance asterisk helper ----
# using Spearman
cor_method <- "spearman"
alpha <- 0.05 # setting the statistical cutoff (95%)

get_sig <- function(x, y) {
  suppressWarnings(cor.test(dimen_data[[x]], dimen_data[[y]], method = cor_method)$p.value) < alpha
}

# ---- Build a single panel ----
make_panel <- function(xv, yv, show_x, show_y) {
  
  p <- ggplot(dimen_data, aes(x = .data[[xv]], y = .data[[yv]])) +
    geom_smooth(method = "lm", formula = y ~ x, se = TRUE,
                color = "#E8334A", fill = "#F4A6B0", alpha = 0.5,
                linewidth = 0.6) +
    geom_point(size = 1.8, color = "black") +
    scale_x_continuous(limits = c(0, 1), breaks = seq(0, 0.8, 0.2),
                       expand = expansion(mult = 0.02)) +
    scale_y_continuous(limits = c(0, 1), breaks = seq(0, 0.8, 0.2),
                       expand = expansion(mult = 0.02)) +
    coord_cartesian(ylim = c(0, 1), xlim = c(0, 1)) +
    theme_bw(base_size = 11) +
    theme(panel.grid = element_blank(),
          panel.border = element_rect(color = "grey60", linewidth = 0.6),
          axis.title = element_blank(),
          plot.margin = margin(2, 2, 2, 2))
  
  # Asterisk for significant correlations (bottom-right of panel)
  if (get_sig(xv, yv)) {
    p <- p + annotate("text", x = 0.88, y = 0.06, label = "*", size = 9)
  }
  
  # Axis labels only on the outer edges
  if (!show_x) p <- p + theme(axis.text.x = element_blank(), axis.ticks.x = element_blank())
  if (!show_y) p <- p + theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
  
  # Row labels on the far-left column, column labels on the bottom row
  if (show_x) p <- p + labs(x = dims[[xv]]) +
      theme(axis.title.x = element_text(size = 12, margin = margin(t = 6)))
  if (show_y) p <- p + labs(y = dims[[yv]]) +
      theme(axis.title.y = element_text(size = 12, margin = margin(r = 6)))
  
  p
}

# ---- Assemble lower-triangle grid ----
# Rows = y_vars, columns = x_vars. Keep cell only if column index <= row index
n <- 3
panels <- list()

for (r in 1:n) {
  for (c in 1:n) {
    idx <- (r - 1) * n + c
    if (c <= r) {
      panels[[idx]] <- make_panel(
        xv = x_vars[c], yv = y_vars[r],
        show_x = (r == n),   # x labels on bottom row only
        show_y = (c == 1)    # y labels on first column only
      )
    } else {
      panels[[idx]] <- plot_spacer()
    }
  }
}

final_plot <- wrap_plots(panels, nrow = n, ncol = n)
final_plot

# ---- Save ----
ggsave(here("figures", "dimension_scatterplot_matrix_v1.jpg"), final_plot,
       width = 7, height = 7, dpi = 300, bg = "white")