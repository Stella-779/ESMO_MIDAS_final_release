figure_collection_country_axis_titles <- function(population = "population") {
  if (length(population) != 1L || is.na(population) || !nzchar(population))
    stop("Provide one population denominator label.")
  list(
    consumption = paste0("Standard units\nper 10,000\n", population),
    expenditure = paste0("2024 Q4 US dollars\nper 10,000\n", population)
  )
}

figure_collection_plot_leaves <- function(plot) {
  if (inherits(plot, "patchwork")) {
    n <- length(plot$patches$plots) + 1L
    return(unlist(lapply(seq_len(n), function(i) figure_collection_plot_leaves(plot[[i]])), recursive = FALSE))
  }
  if (inherits(plot, "ggplot")) return(list(plot))
  stop("Unsupported plot object: ", paste(class(plot), collapse = ", "))
}

figure_collection_assert_labels_only <- function(before, after, label) {
  old_plots <- figure_collection_plot_leaves(before)
  new_plots <- figure_collection_plot_leaves(after)
  if (length(old_plots) != length(new_plots)) stop(label, ": plot panel count changed.")
  for (i in seq_along(old_plots)) {
    old <- ggplot2::ggplot_build(old_plots[[i]])
    new <- ggplot2::ggplot_build(new_plots[[i]])
    old_ranges <- lapply(old$layout$panel_params, function(p) list(x = p$x.range, y = p$y.range))
    new_ranges <- lapply(new$layout$panel_params, function(p) list(x = p$x.range, y = p$y.range))
    text_layers <- function(plot) which(vapply(plot$layers, function(layer) {
      inherits(layer$geom, "GeomText") &&
        "size" %in% names(layer$aes_params) &&
        !"size" %in% names(layer$mapping) &&
        !"size" %in% names(plot$mapping)
    }, logical(1)))
    old_text_layers <- text_layers(old_plots[[i]])
    new_text_layers <- text_layers(new_plots[[i]])
    old_data <- old$data
    new_data <- new$data
    if (!identical(old_text_layers, new_text_layers))
      stop(label, ": fixed text layers changed.")
    for (layer in old_text_layers) {
      if ("size" %in% names(old_data[[layer]])) old_data[[layer]]$size <- NULL
      if ("size" %in% names(new_data[[layer]])) new_data[[layer]]$size <- NULL
    }
    if (!identical(old_data, new_data) || !identical(old_ranges, new_ranges))
      stop(label, ": axis annotation changed plotted data or scale ranges.")
  }
  invisible(TRUE)
}

figure_collection_appendix_theme <- function() {
  ggplot2::theme(
    text = ggplot2::element_text(family = "sans", size = 7),
    plot.title = ggplot2::element_text(face = "bold", size = 7.2),
    axis.title = ggplot2::element_text(size = 7.2),
    axis.title.y = ggplot2::element_text(size = 7.2),
    axis.text.y = ggplot2::element_text(size = 6.8),
    legend.title = ggplot2::element_text(size = 6.7),
    legend.text = ggplot2::element_text(size = 6.7),
    strip.text = ggplot2::element_text(face = "bold", size = 7),
    plot.tag = ggplot2::element_text(face = "bold", size = 8.5)
  )
}

figure_collection_country_layout_theme <- function() {
  ggplot2::theme(
    legend.key.height = grid::unit(2, "mm"),
    legend.key.width = grid::unit(3, "mm"),
    legend.spacing.x = grid::unit(1, "mm"),
    legend.spacing.y = grid::unit(0.5, "mm"),
    legend.margin = ggplot2::margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"),
    legend.box.margin = ggplot2::margin(t = 0, r = 0, b = 0, l = 0, unit = "pt"),
    legend.box.spacing = grid::unit(1, "mm")
  )
}

figure_collection_set_fixed_text_size <- function(plot, size_mm) {
  if (inherits(plot, "patchwork")) stop("Set text size on individual country panels.")
  for (i in seq_along(plot$layers)) {
    layer <- plot$layers[[i]]
    if (!inherits(layer$geom, "GeomText")) next
    if ("size" %in% names(layer$mapping) || "size" %in% names(plot$mapping))
      stop("Cannot normalize mapped text size without changing plotted data.")
    plot$layers[[i]]$aes_params$size <- size_mm
  }
  plot
}

figure_collection_set_country_axis_layout <- function(plot, label) {
  x_scale <- plot$scales$get_scales("x")
  if (is.null(x_scale) || !inherits(x_scale, "ScaleDiscrete") || !is.function(x_scale$labels))
    stop(label, ": expected a discrete scale with an existing country-label function.")
  breaks <- x_scale$get_breaks()
  original_label_fn <- x_scale$labels
  original_labels <- as.character(original_label_fn(breaks))
  if (length(original_labels) != length(breaks) || anyNA(original_labels))
    stop(label, ": country labels do not match the existing category breaks.")
  wrapped_label_fn <- function(x) {
    labels <- as.character(original_label_fn(x))
    if (length(labels) != length(x) || anyNA(labels))
      stop(label, ": country labels do not match the requested category breaks.")
    wrapped <- vapply(labels, function(value) paste(strwrap(value, width = 12L), collapse = "\n"),
      character(1), USE.NAMES = FALSE)
    if (!identical(unname(gsub("\n", " ", wrapped, fixed = TRUE)), unname(labels)))
      stop(label, ": wrapping changed country-label text.")
    wrapped
  }
  x_scale$labels <- wrapped_label_fn
  wrapped_labels <- as.character(x_scale$labels(breaks))
  if (!identical(x_scale$get_breaks(), breaks) ||
      !identical(unname(gsub("\n", " ", wrapped_labels, fixed = TRUE)), unname(original_labels)))
    stop(label, ": country-label order or text changed during wrapping.")

  current_margin <- plot$theme$plot.margin
  if (is.null(current_margin) || length(current_margin) != 4L)
    stop(label, ": expected an explicit four-sided plot margin.")
  right_margin <- grid::convertUnit(current_margin[2], "pt", valueOnly = TRUE)
  left_margin <- grid::convertUnit(current_margin[4], "pt", valueOnly = TRUE)
  plot <- plot + ggplot2::theme(plot.margin = ggplot2::margin(
    t = 3, r = right_margin, b = 2, l = left_margin, unit = "pt"
  ))
  if (inherits(plot$theme$axis.text.x, "element_blank")) return(plot)
  plot + ggplot2::theme(axis.text.x = ggplot2::element_text(
    size = 6.8, angle = 45, hjust = 1, vjust = 1,
    margin = ggplot2::margin(t = 1, b = 0, l = 0, r = 0, unit = "pt")
  ))
}

figure_collection_style_appendix_plot <- function(plot, label) {
  if (inherits(plot, "patchwork")) stop("Style source panels before composing patchwork plots.")
  before <- plot
  if (!inherits(plot$theme$axis.text.x, "element_blank"))
    plot <- plot + ggplot2::theme(axis.text.x = ggplot2::element_text(size = 6.8))
  plot <- plot + figure_collection_appendix_theme()
  figure_collection_assert_labels_only(before, plot, label)
  plot
}

figure_collection_set_compact_plot_margins <- function(plot, label, top = 2, right = 3, bottom = 2, left = 3) {
  before <- plot
  plot <- plot + ggplot2::theme(plot.margin = ggplot2::margin(
    t = top, r = right, b = bottom, l = left, unit = "pt"
  ))
  figure_collection_assert_labels_only(before, plot, label)
  plot
}

figure_collection_style_country_pair <- function(plot, label) {
  if (!inherits(plot, "patchwork")) stop("Expected a two-panel country plot.")
  before <- plot
  plot[[1]] <- figure_collection_set_fixed_text_size(plot[[1]], 2.45)
  plot[[2]] <- figure_collection_set_fixed_text_size(plot[[2]], 2.45)
  plot[[1]] <- figure_collection_set_country_axis_layout(plot[[1]], paste(label, "upper panel"))
  plot[[2]] <- figure_collection_set_country_axis_layout(plot[[2]], paste(label, "lower panel"))
  plot <- plot & figure_collection_appendix_theme()
  plot <- plot & figure_collection_country_layout_theme()
  plot <- plot & ggplot2::theme(plot.tag.position = c(0, 0.98))
  figure_collection_assert_labels_only(before, plot, label)
  plot
}

figure_collection_set_pair_axis_titles <- function(plot, top_y, bottom_y) {
  if (!inherits(plot, "patchwork")) stop("Expected a two-panel patchwork plot.")
  before <- plot
  plot[[1]] <- plot[[1]] + ggplot2::labs(x = NULL, y = top_y)
  plot[[2]] <- plot[[2]] + ggplot2::labs(x = "Country", y = bottom_y)
  plot <- plot & ggplot2::theme(plot.tag.position = c(0.08, 0.98))
  figure_collection_assert_labels_only(before, plot, "Two-panel axis labels")
  plot
}

figure_collection_style_quarterly_boxplot <- function(plot, label, y_title) {
  before <- plot
  plot <- plot + ggplot2::labs(y = y_title) + ggplot2::theme(plot.tag.position = c(0.05, 0.995))
  figure_collection_assert_labels_only(before, plot, label)
  plot <- figure_collection_style_appendix_plot(plot, label)
  figure_collection_set_compact_plot_margins(plot, label, right = 12, left = 18)
}

figure_collection_style_uptake_timing_plot <- function(plot, label) {
  before <- plot
  plot <- plot + ggplot2::labs(x = "Country", y = "Quarter since first FDA/EMA approval") +
    ggplot2::theme(plot.margin = ggplot2::margin(10, 36, 10, 10))
  if (!inherits(plot$coordinates, "CoordCartesian"))
    stop(label, ": Cartesian coordinates are required to preserve source axes.")
  plot$coordinates$clip <- "off"
  figure_collection_assert_labels_only(before, plot, label)
  count_label_layer <- length(plot$layers)
  if (!inherits(plot$layers[[count_label_layer]]$geom, "GeomText") ||
      !all(c("x", "y", "label") %in% names(plot$layers[[count_label_layer]]$data)))
    stop(label, ": count-label layer is no longer the final text layer.")
  plot$layers[[count_label_layer]]$aes_params$size <- 2.2
  figure_collection_assert_labels_only(before, plot, label)
  plot
}
