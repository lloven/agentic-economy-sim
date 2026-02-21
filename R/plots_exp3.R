# plots_exp3.R
# ---------------------------------------------------------------------------
# Experiment 3 figures -- IEEE TSC style, single-column (~3.5 in width).
#
# Four-panel combined figure:
#   (a) Latency (median with p95 error bars)
#   (b) Drop rate
#   (c) Service coverage (fraction of tasks that receive service)
#   (d) Price volatility
#
# Governance policies (none/moderate/strict) under medium/high load for
# tree vs entangled topologies.
# Greyscale-safe: colour = load level, linetype = topology.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(RColorBrewer)
  library(patchwork)
  library(scales)
})


#' Prepare Exp3 summary data for plotting.
exp3_prepare <- function(df) {
  df %>%
    mutate(
      policy     = factor(policy, levels = c("none", "moderate", "strict")),
      load_level = factor(load_level, levels = c("medium", "high")),
      graph_type = factor(graph_type, levels = c("tree", "entangled"))
    )
}

# Shared legend guides
exp3_guide_colour   <- guide_legend(title = "Load level", order = 1)
exp3_guide_linetype <- guide_legend(title = "Topology", order = 2)

#' Panel (a): Median latency with p95 error bars.
plot_exp3_latency <- function(df) {
  x <- exp3_prepare(df)
  ggplot(x, aes(x = policy, y = median_latency,
                colour = load_level, linetype = graph_type,
                group = interaction(load_level, graph_type))) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.20)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.20)) +
    geom_errorbar(aes(ymin = median_latency, ymax = p95_latency),
                  linewidth = 0.7,
                  width = 0.12, position = position_dodge(width = 0.20)) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp3_guide_colour) +
    scale_linetype_manual(
      values = c("tree" = "solid", "entangled" = "dashed"),
      guide = exp3_guide_linetype
    ) +
    labs(x = "Policy", y = "Latency (ms)") +
    theme_ieee()
}

#' Panel (b): Drop rate.
plot_exp3_drop <- function(df) {
  x <- exp3_prepare(df)
  ggplot(x, aes(x = policy, y = drop_rate,
                colour = load_level, linetype = graph_type,
                group = interaction(load_level, graph_type))) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.20)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.20)) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp3_guide_colour) +
    scale_linetype_manual(
      values = c("tree" = "solid", "entangled" = "dashed"),
      guide = exp3_guide_linetype
    ) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "Policy", y = "Drop rate (%)") +
    theme_ieee()
}

#' Panel (c): Service coverage.
plot_exp3_coverage <- function(df) {
  x <- exp3_prepare(df)
  ggplot(x, aes(x = policy, y = coverage,
                colour = load_level, linetype = graph_type,
                group = interaction(load_level, graph_type))) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.20)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.20)) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp3_guide_colour) +
    scale_linetype_manual(
      values = c("tree" = "solid", "entangled" = "dashed"),
      guide = exp3_guide_linetype
    ) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "Policy", y = "Service coverage (%)") +
    theme_ieee()
}

#' Panel (d): Price volatility (general pool).
plot_exp3_volatility <- function(df) {
  x <- exp3_prepare(df)
  ggplot(x, aes(x = policy, y = price_volatility_general,
                colour = load_level, linetype = graph_type,
                group = interaction(load_level, graph_type))) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.20)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.20)) +
    scale_colour_manual(values = palette_load[c("medium", "high")],
                        guide = exp3_guide_colour) +
    scale_linetype_manual(
      values = c("tree" = "solid", "entangled" = "dashed"),
      guide = exp3_guide_linetype
    ) +
    labs(x = "Policy",
         y = expression(paste("Price volatility (", sigma, ")"))) +
    theme_ieee()
}

#' Combined 2x2 multi-panel figure for Exp3.
#'
#' @param df Summary tibble from exp3_aggregate().
#' @return A patchwork object.
make_exp3_combined <- function(df) {
  no_legend <- theme(legend.position = "none")
  top_legend <- theme(legend.position = "top",
                      legend.justification = "center",
                      legend.direction = "horizontal",
                      legend.box = "vertical")
  no_xaxis <- theme(axis.title.x = element_blank(),
                    axis.text.x  = element_blank(),
                    axis.ticks.x = element_blank())

  p_lat  <- plot_exp3_latency(df)    + top_legend + no_xaxis
  p_drop <- plot_exp3_drop(df)       + no_legend  + no_xaxis
  p_cov  <- plot_exp3_coverage(df)   + no_legend
  p_vol  <- plot_exp3_volatility(df) + no_legend

  p_lat + p_drop + p_cov + p_vol +
    plot_layout(ncol = 2, nrow = 2)
}
