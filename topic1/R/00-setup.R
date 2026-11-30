# ===================================================================
#  ECONS501 Topic 1 — shared R setup
#  Run with working directory = topic1/R  (see README).
#  Sourced by each section script: source("00-setup.R")
# ===================================================================

suppressPackageStartupMessages({
  library(ggplot2)
  library(dplyr)
  library(tidyr)
  library(readr)
  library(scales)
  library(zoo)
})

# ---- Paths ------------------------------------------------------
# Assumes cwd = topic1/R. figures/ is a sibling of R/.
DIR_R    <- getwd()
DIR_FIG  <- normalizePath(file.path(DIR_R, "..", "figures"), mustWork = FALSE)
DIR_RAW  <- file.path(DIR_R, "data", "raw")
DIR_PROC <- file.path(DIR_R, "data", "processed")
for (d in c(DIR_FIG, DIR_RAW, DIR_PROC)) if (!dir.exists(d)) dir.create(d, recursive = TRUE)

# ---- House palette (Okabe-Ito, colourblind-safe) ----------------
oi <- c(blue="#0072B2", vermillion="#D55E00", green="#009E73",
        purple="#CC79A7", sky="#56B4E9", orange="#E69F00",
        yellow="#F0E442", black="#000000", grey="#5B6B6B")
wk_accent <- "#0C6E5C"   # matches slide preamble accent

# ---- House ggplot theme -----------------------------------------
theme_econs501 <- function(base_size = 13) {
  theme_minimal(base_size = base_size, base_family = "sans") +
    theme(
      plot.title      = element_text(face = "bold", size = rel(1.05), colour = "#1A2B2B"),
      plot.subtitle   = element_text(colour = "#5B6B6B", size = rel(0.9)),
      plot.caption    = element_text(colour = "#5B6B6B", size = rel(0.72), hjust = 0),
      axis.title      = element_text(colour = "#1A2B2B"),
      axis.text       = element_text(colour = "#5B6B6B"),
      panel.grid.minor = element_blank(),
      panel.grid.major = element_line(colour = "#E3E8E6", linewidth = 0.3),
      legend.position = "bottom",
      legend.title    = element_blank(),
      plot.margin     = margin(6, 10, 6, 6)
    )
}

# ---- FRED CSV download + cache (no API key) ---------------------
# Pulls https://fred.stlouisfed.org/graph/fredgraph.csv?id=<id>
# Caches to data/raw/<id>.csv. Returns tibble(date, value) with id as value name.
fred_csv <- function(id, refresh = FALSE) {
  f <- file.path(DIR_RAW, paste0(id, ".csv"))
  if (refresh || !file.exists(f)) {
    url <- sprintf("https://fred.stlouisfed.org/graph/fredgraph.csv?id=%s", id)
    ok <- tryCatch({ download.file(url, f, quiet = TRUE, mode = "wb"); TRUE },
                   error = function(e) FALSE)
    if (!ok) stop(sprintf("Could not download FRED series '%s' (no cache available).", id))
  }
  d <- readr::read_csv(f, show_col_types = FALSE)
  # FRED's date column is 'observation_date' (older files: 'DATE')
  datecol <- intersect(c("observation_date", "DATE", "date"), names(d))[1]
  valcol  <- setdiff(names(d), datecol)[1]
  tibble(
    date  = as.Date(d[[datecol]]),
    value = suppressWarnings(as.numeric(d[[valcol]]))
  ) |> rename(!!id := value)
}

# ---- Save a figure as PDF (for LaTeX) + PNG (for quick view) -----
save_fig <- function(plot, name, w = 6.2, h = 3.6) {
  pdf_path <- file.path(DIR_FIG, paste0(name, ".pdf"))
  png_path <- file.path(DIR_FIG, paste0(name, ".png"))
  ggsave(pdf_path, plot, width = w, height = h, device = cairo_pdf)  # cairo: full UTF-8 (Greek, dashes)
  ggsave(png_path, plot, width = w, height = h, dpi = 150, type = "cairo")
  message("wrote ", pdf_path)
  invisible(pdf_path)
}
