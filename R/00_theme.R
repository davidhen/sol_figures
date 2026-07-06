# ==============================================================================
# 00_theme.R
# Shared ggplot theme, colour palettes, and helper functions for SOL figures.
# Source this at the top of every plotting script.
# ==============================================================================

library(tidyverse)
library(patchwork)

# --- Colour palettes ---------------------------------------------------------

# Case type: prevalent vs incident
pal_case <- c(
  "prevalent" = "#1E2761",   # dark navy
  "incident"  = "#8B1A4A"    # dark crimson
)

# Age groups (sequential blues, darkening with age)
pal_age <- c(
  "70-79" = "#85B7EB",   # light blue
  "80-89" = "#378ADD",   # mid blue
  "90+"   = "#1E2761"    # dark navy
)

# Sex
pal_sex <- c(
  "male"   = "#378ADD",
  "female" = "#8B1A4A"
)

# Care type
pal_care <- c(
  "personal" = "#1E2761",
  "nursing"  = "#0F6E56"
)

# Service sub-types
pal_service <- c(
  "alarm"   = "#A32D2D",   # muted red
  "serv"    = "#0F6E56"    # teal
)

# --- Theme -------------------------------------------------------------------

theme_sol <- function(base_size = 11) {
  theme_minimal(base_size = base_size) %+replace%
    theme(
      # Text
      text             = element_text(colour = "grey20"),
      plot.title       = element_text(size = rel(1.1), face = "bold",
                                      margin = margin(b = 6), hjust = 0),
      plot.subtitle    = element_text(size = rel(0.85), colour = "grey40",
                                      margin = margin(b = 10), hjust = 0),
      strip.text       = element_text(size = rel(0.9), face = "bold",
                                      hjust = 0, margin = margin(b = 4)),
      axis.title       = element_text(size = rel(0.85), colour = "grey40"),
      axis.text        = element_text(size = rel(0.8), colour = "grey50"),
      legend.title     = element_text(size = rel(0.85), face = "bold"),
      legend.text      = element_text(size = rel(0.8)),
      
      # Grid
      panel.grid.major.x = element_blank(),
      panel.grid.minor   = element_blank(),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
      
      # Axes
      axis.line.x      = element_line(colour = "grey70", linewidth = 0.3),
      axis.ticks.x     = element_line(colour = "grey70", linewidth = 0.3),
      axis.ticks.length = unit(3, "pt"),
      
      # Legend
      legend.position  = "top",
      legend.justification = "left",
      legend.key.size  = unit(14, "pt"),
      legend.margin    = margin(b = -4),
      
      # Spacing
      plot.margin      = margin(8, 12, 8, 8),
      panel.spacing    = unit(12, "pt"),
      
      # Tag (panel label A, B, C)
      plot.tag          = element_text(size = rel(1.1), face = "bold"),
      plot.tag.position = "topleft"
    )
}

# Set as default
theme_set(theme_sol())

# --- Helper: nice year labels for incident data ------------------------------

# Incident years run 2013–2021 but represent 2013/14–2021/22.
# For a shared x-axis with prevalent, we plot on the start year integer 
# and use this labeller when we want the slash format.

label_incident_year <- function(x) {
  paste0(x, "/", str_sub(as.character(x + 1), 3, 4))
}

# --- Helper: format percent axis ---------------------------------------------

scale_y_pct <- function(...) {
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1, scale = 100), ...)
}

# (for values already in 0-1 decimal form)
scale_y_pct_decimal <- function(...) {
  scale_y_continuous(labels = scales::label_percent(accuracy = 0.1), ...)
}

# --- Helper: shared x scale for year -----------------------------------------

scale_x_year <- function(breaks = 2013:2022, ...) {
  scale_x_continuous(breaks = breaks, ...)
}

# --- Helper: panel label tag -------------------------------------------------
# Use with patchwork: p1 + p2 + plot_annotation(tag_levels = "A")

cat("Theme and palettes loaded.\n")
