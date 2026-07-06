# ==============================================================================
# fig05_polypharmacy.R
#
# FIGURE 5. Polypharmacy (distinct ATC level-3 drug classes) distribution,
# 2013-2022. Four panels, {care type} x {case type} (the fig02 shell):
#   A  Personal home care - Prevalent     B  Personal home care - Incident
#   C  Nursing home       - Prevalent     D  Nursing home       - Incident
#
# Same fan chart as fig04: median line (P50) + IQR ribbon (P25-P75) + outer
# ribbon (P5-P95). A characteristic of the care cohort, not a rate of anything.
# Unlike frailty, P5 is non-zero here, so the lower ribbon carries information.
#
# Data: data/dat_bounds.csv  (measure == "polypharmacy")
#   x = index_year (prevalent 2014-2022, incident 2013-2021; see 01_ingest.R).
#
# NB: polypharmacy is the measure under review for a consistent 12-month
# lookback (David vs Oskar's construction); numbers may be refreshed.
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (hue = care type; bands = alpha) --------------------
GREYSCALE <- FALSE

if (GREYSCALE) {
  hue_care <- c("personal" = "grey45", "nursing" = "grey20")
} else {
  hue_care <- pal_care                                        # navy / teal
}

bounds <- read_csv("data/dat_bounds.csv", show_col_types = FALSE) %>%
  filter(measure == "polypharmacy")

# --- Fan-chart panel builder -------------------------------------------------
# Shared 0-22 y-scale (max P95 ~20, nursing incident) so care types compare.

make_panel <- function(data, care, case, tag = NULL, title = NULL,
                       show_y = TRUE) {
  hue <- hue_care[[care]]
  data %>%
    filter(care_type == care, case_type == case) %>%
    ggplot(aes(x = index_year)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = hue, alpha = 0.15) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = hue, alpha = 0.32) +
    geom_line(aes(y = p50), colour = hue, linewidth = 0.9) +
    geom_point(aes(y = p50), colour = hue, size = 1.6) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, 22)) +
    labs(y = if (show_y) "Distinct drug classes (ATC-3)" else NULL,
         x = NULL, tag = tag, title = title) +
    theme(legend.position = "none")
}

pA <- make_panel(bounds, "personal", "prevalent", tag = "A", title = "Prevalent")
pB <- make_panel(bounds, "personal", "incident",  tag = "B", title = "Incident",
                 show_y = FALSE)
pC <- make_panel(bounds, "nursing",  "prevalent", tag = "C", title = "Prevalent")
pD <- make_panel(bounds, "nursing",  "incident",  tag = "D", title = "Incident",
                 show_y = FALSE)

# --- Shared legend explaining the fan (grey = structural, not care colour) ----

leg_df <- tibble(index_year = 2013:2015, p05 = 0, p25 = 1, p50 = 2, p75 = 3, p95 = 4)
legend_plot <- ggplot(leg_df, aes(x = index_year)) +
  geom_ribbon(aes(ymin = p05, ymax = p95, fill = "P5\u2013P95")) +
  geom_ribbon(aes(ymin = p25, ymax = p75, fill = "P25\u2013P75 (IQR)")) +
  geom_line(aes(y = p50, linetype = "Median"), colour = "grey20", linewidth = 0.9) +
  scale_fill_manual(
    name = NULL,
    values = c("P25\u2013P75 (IQR)" = scales::alpha("grey30", 0.40),
               "P5\u2013P95"        = scales::alpha("grey30", 0.15)),
    breaks = c("P25\u2013P75 (IQR)", "P5\u2013P95")) +
  scale_linetype_manual(name = NULL, values = c("Median" = "solid")) +
  guides(fill = guide_legend(order = 1), linetype = guide_legend(order = 2)) +
  theme(legend.position = "top", legend.justification = "center",
        legend.key.width = unit(24, "pt"), legend.text = element_text(size = 10),
        legend.spacing.x = unit(6, "pt"))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Care-type row banners ---------------------------------------------------

banner <- function(txt) {
  wrap_elements(full = grid::textGrob(
    txt, x = 0.01, hjust = 0,
    gp = grid::gpar(fontface = "bold", fontsize = 11, col = "grey20")
  ))
}

# --- Subtitle ----------------------------------------------------------------

subtitle_text <- paste0(
  "Distribution of distinct ATC level-3 drug classes among recipients: median ",
  "(line), interquartile range, and P5\u2013P95 spread. Panel colour = care type."
)

# --- Assemble ----------------------------------------------------------------

fig5 <- free(wrap_elements(legend_grob)) /
  banner("Personal home care") /
  (pA + pB) /
  banner("Nursing home") /
  (pC + pD) +
  plot_layout(heights = c(1, 0.5, 12, 0.5, 12)) +
  plot_annotation(
    title    = "Polypharmacy among care recipients, adults aged 70+, Sweden 2013\u20132022",
    subtitle = subtitle_text,
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_markdown(size = 10, colour = "grey40")
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig05_polypharmacy", suffix, ".pdf"), fig5, width = 10, height = 8.5, dpi = 300)
ggsave(paste0("output/fig05_polypharmacy", suffix, ".png"), fig5, width = 10, height = 8.5, dpi = 300)

cat("Saved fig05_polypharmacy", suffix, " to output/\n", sep = "")
