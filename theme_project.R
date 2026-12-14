# theme_project.R
# Visual system for my FARS portfolio (client: Mississippi Office of Highway Safety).
# Use it at the top of every document:  source("R/theme_project.R")
# Requires ggplot2 (and scales, which installs with ggplot2).
# systemfonts is optional: it is only used to check which fonts are installed.

library(ggplot2)

# ---- 1. Core color roles ---------------------------------------------------
proj_col <- c(
  text         = "#1A1A1A",  # all main text
  text_muted   = "#595959",  # captions, axis titles, annotations
  background   = "#FFFFFF",  # plot and page background
  context_gray = "#B3B3B3",  # anything that is not the point (other states, earlier years)
  grid_light   = "#E6E6E6",  # gridlines and borders
  highlight    = "#BD0026",  # Mississippi or the single finding; never decoration
  missing      = "#D9D9D9"   # missing data, always labeled "No data"
)

# ---- 2. Domain palettes ----------------------------------------------------

# Fatal crashes per 100,000 residents: five fixed bins, yellow (low) to red (high).
# The darkest bin equals the highlight color.
rate_breaks <- c(8, 11, 14, 17)
pal_rate <- c(
  "Under 8"    = "#FFFFB2",
  "8 to 11"    = "#FECC5C",
  "11 to 14"   = "#FD8D3C",
  "14 to 17"   = "#F03B20",
  "17 or more" = "#BD0026"
)

# Share of a year's fatal crashes (hour of day, day of week): single-hue blue.
pal_share <- c(
  "Lowest"  = "#EFF3FF",
  "Low"     = "#BDD7E7",
  "Middle"  = "#6BAED6",
  "High"    = "#3182BD",
  "Highest" = "#08519C"
)

# Change from 2020 to 2024: purple (decrease) - white (no change) - orange (increase).
pal_change <- c(
  "Large decrease" = "#5E3C99",
  "Decrease"       = "#B2ABD2",
  "No change"      = "#F7F7F7",
  "Increase"       = "#FDB863",
  "Large increase" = "#E66101"
)

# Behavioral factors (Okabe-Ito colors): fixed color AND fixed order in every chart.
# "Unknown" is light gray so it stays distinct from "Unrestrained" under color blindness.
pal_factor <- c(
  "Alcohol-involved" = "#0072B2",
  "Speeding-related" = "#E69F00",
  "Unrestrained"     = "#CC79A7",
  "Unknown"          = "#E0E0E0"
)

# Years: earlier years in grays (light = oldest), the latest year in the highlight.
pal_year <- c(
  "2020" = "#D9D9D9",
  "2021" = "#BDBDBD",
  "2022" = "#969696",
  "2023" = "#737373",
  "2024" = "#BD0026"
)

# ---- 3. Typography ---------------------------------------------------------
# Font stack, most preferred first. "sans" is R's built-in default and always works.
font_stack <- c("Source Sans 3", "Arial", "sans")

# Use the first font in the stack that is installed on this computer.
pick_font <- function(stack = font_stack) {
  if (!requireNamespace("systemfonts", quietly = TRUE)) return("sans")
  installed <- unique(systemfonts::system_fonts()$family)
  available <- stack[stack %in% installed]
  if (length(available) == 0) "sans" else available[1]
}
proj_font <- pick_font()

# Type sizes in points.
proj_type <- list(
  title      = 15,  # bold; a sentence that states the finding
  subtitle   = 11,  # regular; measure, unit, and years
  axis       = 10,  # axis text and direct labels
  annotation = 9,   # italic, muted; placed next to the data
  caption    = 8    # muted; source and denominator
)

# ---- 4. The theme ----------------------------------------------------------
theme_project <- function(base_size = proj_type$axis, base_family = proj_font) {
  theme_minimal(base_size = base_size, base_family = base_family) +
    theme(
      text                  = element_text(color = proj_col[["text"]]),
      plot.title            = element_text(size = proj_type$title, face = "bold",
                                           margin = margin(b = 4)),
      plot.subtitle         = element_text(size = proj_type$subtitle,
                                           margin = margin(b = 10)),
      plot.caption          = element_text(size = proj_type$caption, hjust = 0,
                                           color = proj_col[["text_muted"]],
                                           margin = margin(t = 10)),
      plot.title.position   = "plot",   # title aligns with the left edge of the figure
      plot.caption.position = "plot",
      axis.text             = element_text(size = proj_type$axis, color = proj_col[["text"]]),
      axis.title            = element_text(size = proj_type$axis, color = proj_col[["text_muted"]]),
      panel.grid            = element_line(color = proj_col[["grid_light"]], linewidth = 0.3),
      panel.grid.minor      = element_blank(),
      legend.position       = "bottom",
      legend.title          = element_text(size = proj_type$axis),
      legend.text           = element_text(size = proj_type$axis - 1),
      plot.background       = element_rect(fill = proj_col[["background"]], color = NA),
      plot.margin           = margin(12, 12, 12, 12)
    )
}

# Annotation text with the project's font, size, and color.
annotate_project <- function(x, y, label, hjust = 0, ...) {
  annotate("text", x = x, y = y, label = label, hjust = hjust,
           family = proj_font, fontface = "italic",
           size = proj_type$annotation / .pt, color = proj_col[["text_muted"]], ...)
}

# ---- 5. Scale helpers (used from the restyle onward) -----------------------

# Turn rates into the five fixed bins; missing values become "No data".
bin_rate <- function(x) {
  out <- as.character(cut(x, breaks = c(-Inf, rate_breaks, Inf),
                          right = FALSE, labels = names(pal_rate)))
  out[is.na(out)] <- "No data"
  factor(out, levels = c(names(pal_rate), "No data"))
}

# All five bins always appear in the legend, even if a bin is empty.
scale_fill_rate <- function(name = "Fatal crashes per 100,000 residents",
                            show_missing = FALSE, ...) {
  lims <- names(pal_rate)
  if (show_missing) lims <- c(lims, "No data")
  scale_fill_manual(name = name,
                    values = c(pal_rate, "No data" = proj_col[["missing"]]),
                    limits = lims, na.value = proj_col[["missing"]], ...)
}

scale_fill_share <- function(name = "Share of the year's fatal crashes", ...) {
  scale_fill_gradientn(name = name, colours = unname(pal_share),
                       labels = scales::label_percent(accuracy = 1),
                       na.value = proj_col[["missing"]], ...)
}

scale_fill_change <- function(name = "Change, 2020 to 2024", ...) {
  scale_fill_gradient2(name = name, low = pal_change[[1]], mid = pal_change[[3]],
                       high = pal_change[[5]], midpoint = 0,
                       na.value = proj_col[["missing"]], ...)
}

scale_fill_factor  <- function(name = NULL, ...) {
  scale_fill_manual(name = name, values = pal_factor, limits = names(pal_factor), ...)
}
scale_color_factor <- function(name = NULL, ...) {
  scale_color_manual(name = name, values = pal_factor, limits = names(pal_factor), ...)
}
scale_color_year   <- function(name = NULL, ...) {
  scale_color_manual(name = name, values = pal_year, ...)
}