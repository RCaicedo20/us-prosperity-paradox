# The Prosperity Paradox — Afterglow palette for ggplot2.
# From the project root: source("notebooks/plot_palette.R")
# Required packages: ggplot2, jsonlite.

find_afterglow_root <- function(start = getwd()) {
  current <- normalizePath(start, mustWork = TRUE)
  repeat {
    candidate <- file.path(current, "assets", "afterglow_palette.json")
    if (file.exists(candidate)) return(current)
    parent <- dirname(current)
    if (parent == current) stop("Cannot find assets/afterglow_palette.json")
    current <- parent
  }
}

.palette_path <- file.path(find_afterglow_root(), "assets", "afterglow_palette.json")
afterglow <- jsonlite::fromJSON(.palette_path)

foundation <- unlist(afterglow$foundations, use.names = TRUE)
domain_colors <- unlist(afterglow$domains$dark, use.names = TRUE)
domain_colors_light <- unlist(afterglow$domains$light, use.names = TRUE)
categorical_colors <- unlist(afterglow$categorical$dark, use.names = FALSE)
categorical_colors_light <- unlist(afterglow$categorical$light, use.names = FALSE)

# Use with ggplot(education, aes(...)) + theme_afterglow(dark=FALSE)
theme_afterglow <- function(dark = TRUE, base_size = 12) {
  s <- if (dark) afterglow$surface$dark else afterglow$surface$light
  ggplot2::theme_minimal(base_size = base_size, base_family = "sans") +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = s$background, color = NA),
      panel.background = ggplot2::element_rect(fill = s$card, color = NA),
      legend.background = ggplot2::element_rect(fill = s$card, color = NA),
      plot.title = ggplot2::element_text(color = s$text, face = "bold"),
      plot.subtitle = ggplot2::element_text(color = s$text_secondary),
      plot.caption = ggplot2::element_text(color = s$text_secondary),
      text = ggplot2::element_text(color = s$text),
      axis.text = ggplot2::element_text(color = s$text_secondary),
      axis.title = ggplot2::element_text(color = s$text),
      panel.grid.major = ggplot2::element_line(color = s$grid, linewidth = 0.3),
      panel.grid.minor = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(color = s$text),
      legend.title = ggplot2::element_text(color = s$text),
      strip.text = ggplot2::element_text(color = s$text),
      plot.margin = ggplot2::margin(14, 14, 14, 14)
    )
}

# One series per main domain: ggplot(aes(color=domain)) + scale_color_afterglow()
scale_color_afterglow <- function(dark = TRUE, ...) {
  ggplot2::scale_color_manual(
    values = if (dark) domain_colors else domain_colors_light, ...
  )
}

scale_fill_afterglow <- function(dark = TRUE, ...) {
  ggplot2::scale_fill_manual(
    values = if (dark) domain_colors else domain_colors_light, ...
  )
}

# For 0-100 DLS scores, map fill to a continuous variable:
# + scale_color_afterglow_gradient("dls")
scale_color_afterglow_gradient <- function(domain, dark = TRUE, ...) {
  mode <- if (dark) "dark" else "light"
  stops <- unlist(afterglow$sequential[[mode]][[domain]], use.names = FALSE)
  ggplot2::scale_color_gradientn(colors = stops, ...)
}

scale_fill_afterglow_gradient <- function(domain, dark = TRUE, ...) {
  mode <- if (dark) "dark" else "light"
  stops <- unlist(afterglow$sequential[[mode]][[domain]], use.names = FALSE)
  ggplot2::scale_fill_gradientn(colors = stops, ...)
}

scale_fill_afterglow_correlation <- function(dark = TRUE, ...) {
  mode <- if (dark) "dark" else "light"
  stops <- unlist(afterglow$diverging_correlation[[mode]], use.names = FALSE)
  ggplot2::scale_fill_gradientn(colors = stops, limits = c(-1, 1), ...)
}