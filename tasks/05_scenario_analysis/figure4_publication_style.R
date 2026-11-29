# Figure-4-only styling for the original OS plotting function.
# Reproduce from the repository root (no Python/PDF postprocessing):
# TMPDIR=/tmp Rscript tasks/05_scenario_analysis/01_country_level_os_benefit.R \
#   --figure4-only output/manuscripts/nature_medicine/final_revision_20261125/figures/main_figure_04.pdf

figure4_final_totals <- function(path) {
  # November 10 final OS run receipt: never silently consume different results.
  expected <- "e07ca092b0a52be818445dac9e90500e5673b004643e61312329b4f309b87a3f"
  if (!identical(digest::digest(file = path, algo = "sha256"), expected))
    stop("Figure 4 finalized totals changed; verify the retained OS run before exporting.")
  data <- readr::read_csv(path, show_col_types = FALSE) %>%
    filter(group %in% c("US", "European sample"))
  stopifnot(nrow(data) == 53L, n_distinct(data$country) == 27L,
            all(data$has_record), !anyNA(data$su_total), !anyNA(data$usd_total))
  data
}

figure4_publication_style <- function(plot) {
  # Same opaque palette as Figure 1. The original scripts have no alpha override.
  before <- lapply(1:2, function(i) ggplot_build(plot[[i]]))
  for (i in 1:2) {
    panel <- plot[[i]]
    for (layer in panel$layers) {
      if (inherits(layer$geom, "GeomCol")) layer$aes_params$linewidth <- 0.05313
      if (inherits(layer$geom, "GeomText")) layer$aes_params$size <- 5.1 / ggplot2::.pt
      if (inherits(layer$geom, "GeomVline")) {
        layer$aes_params$linewidth <- 0.12454
        layer$aes_params$linetype <- "11"
      }
    }
    plot[[i]] <- panel + labs(x = NULL)
  }
  plot <- plot & theme(
    text = element_text(family = "Helvetica", size = 5.1),
    axis.title = element_text(size = 5.1, lineheight = 0.84),
    axis.title.y = element_text(size = 5.1, margin = margin(r = 0)),
    axis.text.y = element_text(size = 5.1, margin = margin(r = 1)),
    axis.line = element_line(linewidth = 0.22582),
    axis.ticks = element_line(linewidth = 0.22582),
    axis.ticks.length = grid::unit(1.2366, "pt"),
    plot.title = element_text(size = 5.1, face = "bold", margin = margin(b = 1.5)),
    plot.tag = element_text(size = 5.6693, face = "bold", hjust = 0),
    plot.tag.position = c(0.01, 0.9766),
    plot.margin = margin(t = 3.9, r = 8.5, b = 2.5, l = 4.38),
    legend.position = "bottom",
    legend.location = "plot",
    legend.justification = "center",
    legend.box.just = "center",
    legend.text = element_text(size = 5.1, margin = margin(l = 2.5, r = 10)),
    legend.key.height = grid::unit(5.1, "pt"),
    legend.key.width = grid::unit(5.1, "pt"),
    legend.spacing.x = grid::unit(0, "pt"),
    legend.key.spacing.x = grid::unit(0, "pt"),
    legend.box.spacing = grid::unit(3, "pt"),
    legend.margin = margin(t = 2.2, r = 0, b = 4.4, l = 0),
    # Collected guides align to the panel area; balance the visible key over the page.
    legend.box.margin = margin(t = 0, r = 24, b = 0, l = 0)
  )
  # Patchwork has an outer margin in addition to each panel's margin.
  plot <- plot + plot_annotation(theme = theme(plot.margin = margin(1.94, 1.94, 1.94, 1.94)))
  plot[[1]] <- plot[[1]] + theme(axis.text.x = element_blank(),
    plot.margin = margin(t = 3.9, r = 8.5, b = 4.244, l = 4.38))
  plot[[2]] <- plot[[2]] + theme(axis.text.x = element_text(
    size = 5.6675, angle = 45, hjust = 1, vjust = 1, margin = margin(t = 1)))
  # Styling must not change any scientific coordinate, label or scale range.
  for (i in 1:2) {
    after <- ggplot_build(plot[[i]])
    for (j in seq_along(before[[i]]$data)) {
      fields <- intersect(c("x", "y", "ymin", "ymax", "xmin", "xmax", "label"),
                          names(before[[i]]$data[[j]]))
      stopifnot(identical(before[[i]]$data[[j]][fields], after$data[[j]][fields]))
    }
    stopifnot(identical(before[[i]]$layout$panel_params[[1]]$y.range,
                        after$layout$panel_params[[1]]$y.range))
  }
  plot
}
