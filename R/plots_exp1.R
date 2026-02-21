# plots_exp1.R
# ---------------------------------------------------------------------------
# Experiment 1 figures -- IEEE TSC style, single-column (~3.5 in width).
#
# Four-panel combined figure:
#   (a) Latency (median with p95 error band)
#   (b) Drop rate
#   (c) Utilisation index (demand / capacity)
#   (d) Price volatility (sd of log-returns)
#
# Greyscale-safe: colour encodes load level; linetype also encodes load level.
# ---------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(tidyverse)
  library(RColorBrewer)
  library(patchwork)
  library(scales)
})


#' Prepare Exp1 summary data for plotting.
#'
#' Converts graph_type and load_level to ordered factors for consistent
#' axis ordering across panels.
#'
#' @param df Summary tibble from exp1_aggregate().
#' @return Tibble with factored columns.
exp1_prepare <- function(df) {
  df %>%
    mutate(
      graph_type = factor(graph_type, levels = c("linear", "tree", "sp", "entangled")),
      load_level = factor(load_level, levels = c("low", "medium", "high"))
    )
}

# Shared legend guide
exp1_guide <- guide_legend(title = "Load level")

#' Panel (a): Median latency with p95 error bars.
plot_exp1_latency <- function(df) {
  x <- exp1_prepare(df)
  ggplot(x, aes(x = graph_type, y = median_latency, colour = load_level,
                linetype = load_level, group = load_level)) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.25)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.25)) +
    geom_errorbar(aes(ymin = median_latency, ymax = p95_latency),
                  linewidth = 0.7,
                  width = 0.12, position = position_dodge(width = 0.25)) +
    scale_colour_manual(values = palette_load, guide = exp1_guide) +
    scale_linetype_manual(values = linetype_load, guide = exp1_guide) +
    labs(x = "DAG topology", y = "Latency (ms)") +
    theme_ieee() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

#' Panel (b): Drop rate.
plot_exp1_drop <- function(df) {
  x <- exp1_prepare(df)
  ggplot(x, aes(x = graph_type, y = drop_rate, colour = load_level,
                linetype = load_level, group = load_level)) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.25)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.25)) +
    scale_colour_manual(values = palette_load, guide = exp1_guide) +
    scale_linetype_manual(values = linetype_load, guide = exp1_guide) +
    scale_y_continuous(labels = percent_format(accuracy = 1)) +
    labs(x = "DAG topology", y = "Drop rate (%)") +
    theme_ieee() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

#' Panel (c): Utilisation index (demand / capacity).
plot_exp1_util <- function(df) {
  x <- exp1_prepare(df)
  ggplot(x, aes(x = graph_type, y = utilisation, colour = load_level,
                linetype = load_level, group = load_level)) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.25)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.25)) +
    scale_colour_manual(values = palette_load, guide = exp1_guide) +
    scale_linetype_manual(values = linetype_load, guide = exp1_guide) +
    labs(x = "DAG topology", y = "Utilisation") +
    theme_ieee() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

#' Panel (d): Price volatility (sd of log-returns).
plot_exp1_volatility <- function(df) {
  x <- exp1_prepare(df)
  ggplot(x, aes(x = graph_type, y = .data$mean_price_volatility,
                colour = load_level, linetype = load_level,
                group = load_level)) +
    geom_line(linewidth = 1.0, position = position_dodge(width = 0.25)) +
    geom_point(size = 2.5, position = position_dodge(width = 0.25)) +
    scale_colour_manual(values = palette_load, guide = exp1_guide) +
    scale_linetype_manual(values = linetype_load, guide = exp1_guide) +
    labs(x = "DAG topology",
         y = expression(paste("Price vol. (", sigma, ")"))) +
    theme_ieee() +
    theme(axis.text.x = element_text(angle = 30, hjust = 1))
}

#' Combined 2x2 multi-panel figure for Exp1.
#'
#' @param df Summary tibble from exp1_aggregate().
#' @return A patchwork object.
make_exp1_combined <- function(df) {
  no_legend <- theme(legend.position = "none")
  top_legend <- theme(legend.position = "top",
                      legend.justification = "center",
                      legend.direction = "horizontal")
  no_xaxis <- theme(axis.title.x = element_blank(),
                    axis.text.x  = element_blank(),
                    axis.ticks.x = element_blank())

  p_lat  <- plot_exp1_latency(df)    + top_legend + no_xaxis
  p_drop <- plot_exp1_drop(df)       + no_legend  + no_xaxis
  p_util <- plot_exp1_util(df)       + no_legend
  p_vol  <- plot_exp1_volatility(df) + no_legend

  p_lat + p_drop + p_util + p_vol +
    plot_layout(ncol = 2, nrow = 2)
}
