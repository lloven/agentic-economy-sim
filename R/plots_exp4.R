# plots_exp4.R
# ---------------------------------------------------------------------------
# Experiment 4 figures -- IEEE TSC style, single-column (~3.5 in width).
#
# Four-panel combined figure:
#   (a) Latency (median with p95 error bars), faceted by topology
#   (b) Drop rate, faceted by topology
#   (c) Welfare, faceted by topology
#   (d) Price volatility, faceted by topology
#
# Three architectures (naive, hybrid EMA-only, hybrid full) across SP and
# entangled topologies, medium and high load, varying N.
# Greyscale-safe: linetype = architecture, colour = load level.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
})


#' Prepare Exp4 summary data for plotting.
exp4_prepare <- function(df) {
  df %>%
    mutate(
      architecture = factor(architecture,
                            levels = c("naive", "hybrid_ema", "hybrid"),
                            labels = c("Naive", "Hybrid (EMA only)", "Hybrid (full)")),
      graph_type   = factor(graph_type, levels = c("sp", "entangled")),
      load_level   = factor(load_level, levels = c("medium", "high")),
      N            = as.integer(N)
    )
}

# Linetype + shape for architecture (three levels)
linetype_arch <- c("Naive" = "solid", "Hybrid (EMA only)" = "dotted", "Hybrid (full)" = "dashed")
shape_arch    <- c("Naive" = 16, "Hybrid (EMA only)" = 2, "Hybrid (full)" = 5)

# Shared legend guides
exp4_guide_colour <- guide_legend(title = "Load level", order = 1)
exp4_guide_arch   <- guide_legend(title = "Architecture", order = 2)

#' Panel (a): Median latency with p95 error bars.
plot_exp4_latency <- function(df) {
  x <- exp4_prepare(df)
  ggplot(x, aes(x = N, y = median_latency,
                colour = load_level, linetype = architecture,
                shape = architecture,
                group = interaction(architecture, load_level))) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.0) +
    geom_errorbar(aes(ymin = median_latency, ymax = p95_latency),
                  linewidth = 0.5, width = 2) +
    facet_wrap(~ graph_type, scales = "free_y",
               labeller = labeller(graph_type = c(sp = "SP", entangled = "Entangled"))) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp4_guide_colour) +
    scale_linetype_manual(values = linetype_arch, guide = exp4_guide_arch) +
    scale_shape_manual(values = shape_arch, guide = exp4_guide_arch) +
    labs(x = "Number of agents (N)", y = "Latency (ms)") +
    theme_ieee()
}

#' Panel (b): Drop rate.
plot_exp4_drop <- function(df) {
  x <- exp4_prepare(df)
  ggplot(x, aes(x = N, y = drop_rate,
                colour = load_level, linetype = architecture,
                shape = architecture,
                group = interaction(architecture, load_level))) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.0) +
    facet_wrap(~ graph_type, scales = "free_y",
               labeller = labeller(graph_type = c(sp = "SP", entangled = "Entangled"))) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp4_guide_colour) +
    scale_linetype_manual(values = linetype_arch, guide = exp4_guide_arch) +
    scale_shape_manual(values = shape_arch, guide = exp4_guide_arch) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "Number of agents (N)", y = "Drop rate (%)") +
    theme_ieee()
}

#' Panel (c): Welfare.
plot_exp4_welfare <- function(df) {
  x <- exp4_prepare(df)
  ggplot(x, aes(x = N, y = welfare,
                colour = load_level, linetype = architecture,
                shape = architecture,
                group = interaction(architecture, load_level))) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.0) +
    facet_wrap(~ graph_type, scales = "free_y",
               labeller = labeller(graph_type = c(sp = "SP", entangled = "Entangled"))) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp4_guide_colour) +
    scale_linetype_manual(values = linetype_arch, guide = exp4_guide_arch) +
    scale_shape_manual(values = shape_arch, guide = exp4_guide_arch) +
    labs(x = "Number of agents (N)", y = "Welfare (a.u.)") +
    theme_ieee()
}

#' Panel (d): Price volatility.
plot_exp4_volatility <- function(df) {
  x <- exp4_prepare(df)
  ggplot(x, aes(x = N, y = mean_price_volatility,
                colour = load_level, linetype = architecture,
                shape = architecture,
                group = interaction(architecture, load_level))) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 2.0) +
    facet_wrap(~ graph_type, scales = "free_y",
               labeller = labeller(graph_type = c(sp = "SP", entangled = "Entangled"))) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp4_guide_colour) +
    scale_linetype_manual(values = linetype_arch, guide = exp4_guide_arch) +
    scale_shape_manual(values = shape_arch, guide = exp4_guide_arch) +
    labs(x = "Number of agents (N)",
         y = expression(paste("Price vol. (", sigma, ")"))) +
    theme_ieee()
}

#' Combined 2x2 multi-panel figure for Exp4.
#'
#' @param df Summary tibble from exp4_aggregate().
#' @return A patchwork object.
make_exp4_combined <- function(df) {
  no_legend <- theme(legend.position = "none")
  top_legend <- theme(legend.position = "top",
                      legend.justification = "center",
                      legend.direction = "horizontal",
                      legend.box = "vertical")
  no_xaxis <- theme(axis.title.x = element_blank(),
                    axis.text.x  = element_blank(),
                    axis.ticks.x = element_blank())

  p_lat  <- plot_exp4_latency(df)    + top_legend + no_xaxis
  p_drop <- plot_exp4_drop(df)       + no_legend  + no_xaxis
  p_wel  <- plot_exp4_welfare(df)    + no_legend
  p_vol  <- plot_exp4_volatility(df) + no_legend

  (p_lat + p_drop + p_wel + p_vol +
    plot_layout(ncol = 2, nrow = 2)) &
    theme(strip.text = element_text(size = rel(0.75), face = "bold"),
          panel.spacing.x = unit(3, "pt"),
          plot.margin = margin(2, 2, 2, 2))
}
