# ============================================================
# ECONS301 Custom ggplot2 Theme
# ============================================================
# Matches the color palette and styling from econs301-template.sty
# for visual consistency between R figures and LaTeX slides.
#
# Usage:
#   source("R/utils/theme_econs301.R")
#   ggplot(data, aes(x, y, color = country)) +
#     geom_line() +
#     scale_color_econs301() +
#     theme_econs301()
# ============================================================

library(ggplot2)

# ============================================================
# COLOR PALETTE
# ============================================================
# Matches RGB values from econs301-template.sty

econs301_colors <- list(
  primary   = "#2D3E50",   # RGB(45, 62, 80) - Dark blue-gray

secondary = "#3498DB",   # RGB(52, 152, 219) - Bright blue
  accent    = "#E74C3C",   # RGB(231, 76, 60) - Coral red
  success   = "#2ECC71",   # RGB(46, 204, 113) - Green
  lightgray = "#F5F5F5",   # RGB(245, 245, 245) - Background
  darktext  = "#2C3E50",   # RGB(44, 62, 80) - Main text
  mutedtext = "#7F8C8D"    # RGB(127, 140, 141) - Secondary text
)

# Country color mapping for consistent visualization
# NZ = Blue (secondary), US = Red (accent), Euro = Green (success)
country_colors <- c(
  "New Zealand"   = econs301_colors$secondary,
  "United States" = econs301_colors$accent,
  "Euro Area"     = econs301_colors$success
)

# ============================================================
# CUSTOM THEME FUNCTION
# ============================================================

#' ECONS301 ggplot2 Theme
#'
#' A clean, minimal theme matching the Beamer slide design.
#' Optimized for 16:9 aspect ratio figures.
#'
#' @param base_size Base font size (default 12)
#' @param base_family Font family (default "")
#' @return A ggplot2 theme object
#'
#' @examples
#' ggplot(mtcars, aes(mpg, hp)) + geom_point() + theme_econs301()
#'
theme_econs301 <- function(base_size = 12, base_family = "") {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      # Plot title and subtitle
      plot.title = element_text(
        color = econs301_colors$primary,
        face = "bold",
        size = rel(1.3),
        hjust = 0,
        margin = margin(b = 5)
      ),
      plot.subtitle = element_text(
        color = econs301_colors$mutedtext,
        size = rel(0.95),
        hjust = 0,
        margin = margin(b = 10)
      ),
      plot.caption = element_text(
        color = econs301_colors$mutedtext,
        size = rel(0.75),
        hjust = 1,
        margin = margin(t = 10)
      ),

      # Axis elements
      axis.title = element_text(
        color = econs301_colors$darktext,
        size = rel(0.95),
        face = "plain"
      ),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      axis.text = element_text(
        color = econs301_colors$darktext,
        size = rel(0.85)
      ),
      axis.line = element_line(
        color = econs301_colors$primary,
        linewidth = 0.4
      ),
      axis.ticks = element_line(
        color = econs301_colors$mutedtext,
        linewidth = 0.3
      ),

      # Grid lines - subtle
      panel.grid.major = element_line(
        color = "#E8E8E8",
        linewidth = 0.3
      ),
      panel.grid.minor = element_blank(),

      # Legend - bottom position for slides
      legend.position = "bottom",
      legend.title = element_blank(),
      legend.text = element_text(
        color = econs301_colors$darktext,
        size = rel(0.9)
      ),
      legend.key = element_rect(fill = "transparent"),
      legend.key.width = unit(1.5, "cm"),
      legend.margin = margin(t = 5),

      # Background - clean white
      panel.background = element_rect(
        fill = "white",
        color = NA
      ),
      plot.background = element_rect(
        fill = "white",
        color = NA
      ),

      # Margins optimized for Beamer slides
      plot.margin = margin(15, 20, 10, 15)
    )
}

# ============================================================
# COLOR SCALE FUNCTIONS
# ============================================================

#' ECONS301 Color Scale for Countries
#'
#' Applies consistent country colors:
#' - New Zealand: Blue (#3498DB)
#' - United States: Coral red (#E74C3C)
#' - Euro Area: Green (#2ECC71)
#'
#' @param ... Additional arguments passed to scale_color_manual
#' @return A ggplot2 color scale
#'
scale_color_econs301 <- function(...) {
  scale_color_manual(values = country_colors, ...)
}

#' ECONS301 Fill Scale for Countries
#'
#' @param ... Additional arguments passed to scale_fill_manual
#' @return A ggplot2 fill scale
#'
scale_fill_econs301 <- function(...) {
  scale_fill_manual(values = country_colors, ...)
}

# ============================================================
# HELPER FUNCTIONS
# ============================================================

#' Get ECONS301 Color by Name
#'
#' @param name Color name (primary, secondary, accent, success, mutedtext)
#' @return Hex color string
#'
get_econs301_color <- function(name) {
  if (!name %in% names(econs301_colors)) {
    stop("Unknown color: ", name,
         ". Available: ", paste(names(econs301_colors), collapse = ", "))
  }
  econs301_colors[[name]]
}

#' Add Recession Shading to Plot
#'
#' Adds semi-transparent rectangles for major economic events.
#'
#' @param include_gfc Include 2008-09 GFC shading (default TRUE)
#' @param include_covid Include 2020-21 COVID shading (default TRUE)
#' @return List of ggplot2 annotation layers
#'
add_recession_shading <- function(include_gfc = TRUE, include_covid = TRUE) {
  layers <- list()

  if (include_gfc) {
    layers <- c(layers, list(
      annotate("rect",
               xmin = as.Date("2008-09-01"), xmax = as.Date("2009-06-01"),
               ymin = -Inf, ymax = Inf,
               fill = econs301_colors$mutedtext, alpha = 0.15)
    ))
  }

  if (include_covid) {
    layers <- c(layers, list(
      annotate("rect",
               xmin = as.Date("2020-03-01"), xmax = as.Date("2021-06-01"),
               ymin = -Inf, ymax = Inf,
               fill = econs301_colors$accent, alpha = 0.1)
    ))
  }

  layers
}

# ============================================================
# FIGURE EXPORT SETTINGS
# ============================================================

# Standard dimensions for 16:9 Beamer slides
FIGURE_WIDTH <- 10      # inches
FIGURE_HEIGHT <- 5.625  # 10 / (16/9) = 5.625
FIGURE_DPI <- 300       # for PNG export

#' Save Figure for Beamer Slides
#'
#' Saves plot as PDF (vector) and optionally PNG.
#' Uses dimensions optimized for 16:9 Beamer slides.
#'
#' @param plot The ggplot object to save
#' @param filename Base filename without extension
#' @param path Output directory (default "figures")
#' @param save_png Also save PNG version (default TRUE)
#'
save_figure <- function(plot, filename, path = "figures", save_png = TRUE) {
  # Ensure directory exists
  if (!dir.exists(path)) {
    dir.create(path, recursive = TRUE)
  }

  # Save PDF (vector graphics, preferred for LaTeX)
  pdf_path <- file.path(path, paste0(filename, ".pdf"))

  # Try cairo_pdf first, fall back to standard pdf if it fails
  tryCatch({
    ggsave(
      pdf_path,
      plot = plot,
      width = FIGURE_WIDTH,
      height = FIGURE_HEIGHT,
      device = cairo_pdf
    )
  }, error = function(e) {
    message("Cairo PDF failed, using standard PDF device...")
    ggsave(
      pdf_path,
      plot = plot,
      width = FIGURE_WIDTH,
      height = FIGURE_HEIGHT,
      device = "pdf"
    )
  })
  message("Saved: ", pdf_path)

  # Optionally save PNG backup
  if (save_png) {
    png_path <- file.path(path, paste0(filename, ".png"))
    ggsave(
      png_path,
      plot = plot,
      width = FIGURE_WIDTH,
      height = FIGURE_HEIGHT,
      dpi = FIGURE_DPI
    )
    message("Saved: ", png_path)
  }

  invisible(plot)
}

# ============================================================
# PRINT PALETTE (for reference)
# ============================================================

message("ECONS301 theme loaded successfully!")
message("Colors: ", paste(names(econs301_colors), "=", unlist(econs301_colors), collapse = ", "))
