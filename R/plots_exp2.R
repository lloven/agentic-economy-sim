# plots_exp2.R
# ---------------------------------------------------------------------------
# Experiment 2 figures -- IEEE TSC style, single-column (~3.5 in width).
#
# Four-panel combined figure:
#   (a) Latency (median with p95 error bars)
#   (b) Drop rate
#   (c) Deadline satisfaction
#   (d) Price volatility (sd of log-returns)
#
# Multi-topology scaling: x = N, colour/linetype/shape = topology.
# Shows that degradation rate depends on DAG structure.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(patchwork)
  library(scales)
})


#' Prepare Exp2 summary data for plotting.
exp2_prepare <- function(df) {
  df %>%
    mutate(
      graph_type = factor(graph_type, levels = c("tree", "sp", "entangled")),
      N          = as.integer(N)
    )
}

# Shared legend guide
exp2_guide <- guide_legend(title = "Topology")

#' Panel (a): Median latency with p95 error bars.
plot_exp2_latency <- function(df) {
  x <- exp2_prepare(df)
  ggplot(x, aes(x = N, y = median_latency, colour = graph_type,
                linetype = graph_type, shape = graph_type)) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 2.5) +
    geom_errorbar(aes(ymin = median_latency, ymax = p95_latency),
                  linewidth = 0.7, width = 2) +
    scale_colour_manual(values = palette_topo[c("tree", "sp", "entangled")],
                        guide = exp2_guide) +
    scale_linetype_manual(
      values = c("tree" = "solid", "sp" = "dashed", "entangled" = "dotted"),
      guide = exp2_guide
    ) +
    scale_shape_manual(values = shape_topo[c("tree", "sp", "entangled")],
                       guide = exp2_guide) +
    labs(x = "Number of agents (N)", y = "Latency (ms)") +
    theme_ieee()
}

#' Panel (b): Drop rate.
plot_exp2_drop <- function(df) {
  x <- exp2_prepare(df)
  ggplot(x, aes(x = N, y = drop_rate, colour = graph_type,
                linetype = graph_type, shape = graph_type)) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = palette_topo[c("tree", "sp", "entangled")],
                        guide = exp2_guide) +
    scale_linetype_manual(
      values = c("tree" = "solid", "sp" = "dashed", "entangled" = "dotted"),
      guide = exp2_guide
    ) +
    scale_shape_manual(values = shape_topo[c("tree", "sp", "entangled")],
                       guide = exp2_guide) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "Number of agents (N)", y = "Drop rate (%)") +
    theme_ieee()
}

#' Panel (c): Deadline satisfaction.
plot_exp2_deadline_sat <- function(df) {
  x <- exp2_prepare(df)
  ggplot(x, aes(x = N, y = deadline_sat, colour = graph_type,
                linetype = graph_type, shape = graph_type)) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = palette_topo[c("tree", "sp", "entangled")],
                        guide = exp2_guide) +
    scale_linetype_manual(
      values = c("tree" = "solid", "sp" = "dashed", "entangled" = "dotted"),
      guide = exp2_guide
    ) +
    scale_shape_manual(values = shape_topo[c("tree", "sp", "entangled")],
                       guide = exp2_guide) +
    scale_y_continuous(labels = percent_format(accuracy = 1), limits = c(0, 1)) +
    labs(x = "Number of agents (N)", y = "Deadline satisfaction (%)") +
    theme_ieee()
}

#' Panel (d): Price volatility.
plot_exp2_volatility <- function(df) {
  x <- exp2_prepare(df)
  ggplot(x, aes(x = N, y = mean_price_volatility, colour = graph_type,
                linetype = graph_type, shape = graph_type)) +
    geom_line(linewidth = 1.0) +
    geom_point(size = 2.5) +
    scale_colour_manual(values = palette_topo[c("tree", "sp", "entangled")],
                        guide = exp2_guide) +
    scale_linetype_manual(
      values = c("tree" = "solid", "sp" = "dashed", "entangled" = "dotted"),
      guide = exp2_guide
    ) +
    scale_shape_manual(values = shape_topo[c("tree", "sp", "entangled")],
                       guide = exp2_guide) +
    labs(x = "Number of agents (N)",
         y = expression(paste("Price vol. (", sigma, ")"))) +
    theme_ieee()
}

#' Combined 2x2 multi-panel figure for Exp2.
#'
#' @param df Summary tibble from exp2_aggregate().
#' @return A patchwork object.
make_exp2_combined <- function(df) {
  no_legend <- theme(legend.position = "none")
  top_legend <- theme(legend.position = "top",
                      legend.justification = "center",
                      legend.direction = "horizontal")
  no_xaxis <- theme(axis.title.x = element_blank(),
                    axis.text.x  = element_blank(),
                    axis.ticks.x = element_blank())

  p_lat  <- plot_exp2_latency(df)      + top_legend + no_xaxis
  p_drop <- plot_exp2_drop(df)         + no_legend  + no_xaxis
  p_dsat <- plot_exp2_deadline_sat(df) + no_legend
  p_vol  <- plot_exp2_volatility(df)   + no_legend

  p_lat + p_drop + p_dsat + p_vol +
    plot_layout(ncol = 2, nrow = 2)
}
