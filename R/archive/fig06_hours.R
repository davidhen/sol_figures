# ==============================================================================
# fig06_hours.R
#
# FIGURE 6 (exploratory). Home-help intensity, personal home care, 2013-2022.
# Personal home care only (nursing home = institutional 24h, no htjtim).
# Two panels:
#   A  Median home-help hours per recipient  (the intensity signal)
#   B  % of recipients with no recorded hours (the completeness caveat)
# Prevalent vs incident are the two series in each panel.
#
# WHY BOTH PANELS: median hours drift down over the period, but the share with
# no recorded hours roughly doubles, so the two must be read together - the
# intensity trend can't be separated from the data-quality trend by eye alone.
#
# Data: data/dat_hours.csv  (personal only; see 01_ingest.R).
#   NB: incident 2022 median hours is missing in this extract (line stops early).
#   NB: confirm the hours unit/period (per month vs week) against the SSR
#       reference before captioning for the manuscript.
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (series = case type, as fig01) ---------------------
GREYSCALE <- FALSE

if (GREYSCALE) {
  pal_case_use <- c("prevalent" = "grey20", "incident" = "grey55")
  lty_case_use <- c("prevalent" = "solid",  "incident" = "longdash")
} else {
  pal_case_use <- pal_case
  lty_case_use <- c("prevalent" = "solid",  "incident" = "solid")
}

dat <- read_csv("data/dat_hours.csv", show_col_types = FALSE)

# --- Panel builder -----------------------------------------------------------

make_panel <- function(data, yvar, y_lab, y_lim, tag = NULL, title = NULL) {
  data %>%
    filter(!is.na(.data[[yvar]])) %>%
    ggplot(aes(x = index_year, y = .data[[yvar]],
               colour = case_type, linetype = case_type)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
    scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
    scale_x_year() +
    scale_y_continuous(limits = y_lim,
                       labels = if (grepl("%", y_lab)) function(x) paste0(x, "%")
                                else waiver()) +
    labs(y = y_lab, x = NULL, colour = NULL, linetype = NULL,
         tag = tag, title = title) +
    theme(legend.position = "none")
}

pA <- make_panel(dat, "median_hours", "Median home-help hours", c(0, 40),
                 tag = "A", title = "Median hours per recipient")
pB <- make_panel(dat, "pct_none", "% with no recorded hours", c(0, 20),
                 tag = "B", title = "Recording completeness")

# --- Single centred legend ---------------------------------------------------

legend_plot <- dat %>%
  filter(!is.na(median_hours)) %>%
  ggplot(aes(x = index_year, y = median_hours,
             colour = case_type, linetype = case_type)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
  scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
  guides(colour   = guide_legend(override.aes = list(linewidth = 1.2)),
         linetype = guide_legend(override.aes = list(linewidth = 1.2))) +
  labs(colour = NULL, linetype = NULL) +
  theme(legend.position = "top", legend.justification = "center",
        legend.key.width = unit(24, "pt"), legend.text = element_text(size = 10))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Assemble ----------------------------------------------------------------

fig6 <- free(wrap_elements(legend_grob)) /
  (pA + pB) +
  plot_layout(heights = c(1, 12)) +
  plot_annotation(
    title    = "Home-help intensity, personal home care, adults aged 70+, Sweden 2013\u20132022",
    subtitle = "Median hours fall over the period, but read alongside rising non-recording (panel B).",
    caption  = "Personal home care only. Incident 2022 hours not available in this extract.",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40"),
      plot.caption  = element_text(size = 8.5, colour = "grey50", hjust = 0)
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig06_hours", suffix, ".pdf"), fig6, width = 10, height = 5, dpi = 300)
ggsave(paste0("output/fig06_hours", suffix, ".png"), fig6, width = 10, height = 5, dpi = 300)

cat("Saved fig06_hours", suffix, " to output/\n", sep = "")
