rm(list = ls())

if (dir.exists(".Rlibs")) .libPaths(c(normalizePath(".Rlibs"), .libPaths()))

suppressPackageStartupMessages({
  library(dplyr)
  library(readr)
  library(ggplot2)
  library(grid)
  library(gtable)
})

FINAL_DATA_ROOT <- Sys.getenv("ESMO_MIDAS_DATA_ROOT", "data/final")
GROWTH_ROOT <- Sys.getenv("QUARTERLY_GROWTH_ROOT", file.path(FINAL_DATA_ROOT, "growth_rate"))
PATH_PANEL <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/distribution/data/drug_level_quarterly_panel_su_usd_per10k.csv")
OUT_DIR <- file.path(GROWTH_ROOT, "quarterly_drug_level_distribution/trajectory")
OUT_FIG_DIR <- file.path(OUT_DIR, "figures")
OUT_COMBINED_PNG <- file.path(OUT_FIG_DIR, "trajectory_quarterly_su_usd_per10k_by_esmo_raw_combined.png")
OUT_COMBINED_PDF <- file.path(OUT_FIG_DIR, "trajectory_quarterly_su_usd_per10k_by_esmo_raw_combined.pdf")


if (!file.exists(PATH_PANEL)) {
  stop(paste("Quarterly drug-level panel not found:", PATH_PANEL))
}

panel_df <- read_csv(PATH_PANEL, show_col_types = FALSE)
required <- c("drug", "post_q", "esmo_group", "su_per_10k_q_drug", "usd_per_10k_q_drug")
if (!all(required %in% names(panel_df))) stop("Quarterly panel is missing required columns.")
if (!nrow(panel_df) || anyNA(panel_df[required]) || any(panel_df$drug == "") ||
    anyDuplicated(panel_df[c("drug", "post_q")]) || any(!panel_df$post_q %in% 1:8) ||
    any(!panel_df$esmo_group %in% c("with benefit", "without benefit")))
  stop("Invalid drug-quarter keys, quarter numbers or SCB labels.")
coverage <- panel_df %>% group_by(drug) %>%
  summarise(n_quarters = n(), n_classes = n_distinct(esmo_group), .groups = "drop")
if (any(coverage$n_quarters != 8L) || any(coverage$n_classes != 1L))
  stop("Each drug must have eight quarters and one consistent SCB classification.")
if (any(!vapply(panel_df[c("su_per_10k_q_drug", "usd_per_10k_q_drug")],
                function(x) is.numeric(x) && all(is.finite(x)), logical(1))))
  stop("Quarterly outcomes must be finite; do not silently omit observations.")
panel_df <- panel_df %>% mutate(esmo_group = factor(esmo_group, levels = c("with benefit", "without benefit")),
                                post_q = as.integer(post_q))

traj_summary <- panel_df %>%
  group_by(esmo_group, post_q) %>%
  summarise(
    su_median = median(su_per_10k_q_drug),
    su_q1 = quantile(su_per_10k_q_drug, 0.25),
    su_q3 = quantile(su_per_10k_q_drug, 0.75),
    usd_median = median(usd_per_10k_q_drug),
    usd_q1 = quantile(usd_per_10k_q_drug, 0.25),
    usd_q3 = quantile(usd_per_10k_q_drug, 0.75),
    .groups = "drop"
  )

# Use identical display-only offsets for the lines, points and IQR bars.
traj_summary <- traj_summary %>%
  mutate(plot_q = post_q + if_else(esmo_group == "with benefit", -0.045, 0.045))

make_traj_plot <- function(df, metric_prefix, top_left_title, panel_tag, show_legend = FALSE) {
  median_col <- paste0(metric_prefix, "_median")
  q1_col <- paste0(metric_prefix, "_q1")
  q3_col <- paste0(metric_prefix, "_q3")

  ggplot(df, aes(x = plot_q, color = esmo_group, group = esmo_group)) +
    geom_errorbar(
      aes(ymin = .data[[q1_col]], ymax = .data[[q3_col]]),
      width = 0.14,
      linewidth = 0.85,
      alpha = 0.95
    ) +
    geom_line(aes(y = .data[[median_col]]), linewidth = 1.18) +
    geom_point(aes(y = .data[[median_col]]), size = 2.6) +
    scale_color_manual(
      values = c("with benefit" = "#2166AC", "without benefit" = "#B2182B"),
      labels = c(
        "with benefit" = "Substantial clinical benefit",
        "without benefit" = "Without substantial clinical benefit"
      ),
      guide = guide_legend(
        nrow = 1,
        byrow = TRUE,
        override.aes = list(linewidth = 1.3, size = 3.0)
      )
    ) +
    scale_x_continuous(breaks = 1:8, labels = paste0("Q", 1:8)) +
    labs(
      x = "Post-approval quarter",
      y = NULL,
      color = "ESMO-MCBS group",
      title = top_left_title,
      tag = panel_tag,
      subtitle = ""
    ) +
    theme_minimal(base_size = 14) +
    theme(
      legend.position = if (show_legend) "top" else "none",
      legend.justification = 0.5,
      legend.title = element_text(size = 13.0, face = "bold"),
      legend.text = element_text(size = 12.5),
      legend.key.width = unit(1.1, "cm"),
      legend.spacing.x = unit(0.6, "cm"),
      legend.margin = margin(b = 6),
      axis.text = element_text(size = 12.7),
      axis.title.x = element_text(size = 14.0),
      plot.title = element_text(size = 13.6, hjust = 0, margin = margin(b = 8)),
      plot.tag = element_text(face = "bold", size = 16, hjust = 0),
      plot.tag.position = c(0.01, 0.99),
      panel.grid.minor = element_blank(),
      plot.margin = margin(12, 10, 10, 10)
    )
}

get_legend_grob <- function(plot_obj) {
  gt <- ggplotGrob(plot_obj)
  guide_idx <- which(gt$layout$name == "guide-box-top")
  if (length(guide_idx) == 0) {
    guide_idx <- which(grepl("^guide-box", gt$layout$name))
  }
  if (length(guide_idx) == 0) return(NULL)

  non_empty_idx <- guide_idx[!vapply(gt$grobs[guide_idx], inherits, logical(1), what = "zeroGrob")]
  if (length(non_empty_idx) == 0) return(NULL)
  gt$grobs[[non_empty_idx[1]]]
}

p_su <- make_traj_plot(
  traj_summary,
  metric_prefix = "su",
  top_left_title = "Quarterly consumption per 10,000 population",
  panel_tag = "A",
  show_legend = FALSE
)

p_usd <- make_traj_plot(
  traj_summary,
  metric_prefix = "usd",
  top_left_title = "Quarterly expenditure per 10,000 population",
  panel_tag = "B",
  show_legend = FALSE
)

# Build grobs on a non-file device, avoiding an implicit Rplots.pdf.
pdf(NULL)
p_legend <- make_traj_plot(
  traj_summary,
  metric_prefix = "su",
  top_left_title = "",
  panel_tag = "",
  show_legend = TRUE
) + theme(plot.title = element_blank(), plot.tag = element_blank())
legend_grob <- get_legend_grob(p_legend)

su_grob <- ggplotGrob(p_su)
usd_grob <- ggplotGrob(p_usd)
invisible(dev.off())

draw_combined <- function() {
  grid.newpage()
  lay <- grid.layout(
    nrow = 3,
    ncol = 2,
    heights = unit.c(unit(1.35, "cm"), unit(1, "npc") - unit(2.25, "cm"), unit(0.9, "cm")),
    widths = unit(c(0.5, 0.5), "npc")
  )
  pushViewport(viewport(layout = lay))

  if (!is.null(legend_grob)) {
    pushViewport(viewport(layout.pos.row = 1, layout.pos.col = 1:2))
    grid.draw(legend_grob)
    popViewport()
  }

  pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 1))
  grid.draw(su_grob)
  popViewport()

  pushViewport(viewport(layout.pos.row = 2, layout.pos.col = 2))
  grid.draw(usd_grob)
  popViewport()

  pushViewport(viewport(layout.pos.row = 3, layout.pos.col = 1:2))
  popViewport()

  popViewport()
}

dir.create(OUT_FIG_DIR, recursive = TRUE, showWarnings = FALSE)

png(OUT_COMBINED_PNG, width = 14.2, height = 6.4, units = "in", res = 320)
draw_combined()
dev.off()

cairo_pdf(OUT_COMBINED_PDF, width = 14.2, height = 6.4)
draw_combined()
dev.off()

cat("Saved combined quarterly trajectory figures in:", OUT_FIG_DIR, "\n")
cat("-", OUT_COMBINED_PNG, "\n")
cat("-", OUT_COMBINED_PDF, "\n")
