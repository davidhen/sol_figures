# ==============================================================================
# fig04_frailty.R
#
# FIGURE 4. Hospital Frailty Risk Score (HFRS) distribution, 2013-2022.
# Four panels, {care type} x {case type} (the fig02 shell):
#   A  Personal home care - Prevalent     B  Personal home care - Incident
#   C  Nursing home       - Prevalent     D  Nursing home       - Incident
#
# Each panel is a fan chart of the HFRS distribution over time:
#   median line (P50) + IQR ribbon (P25-P75) + outer ribbon (P5-P95).
# HFRS is a characteristic of the care cohort (higher = frailer); this is the
# frailty profile of recipients, not the incidence/prevalence of frailty.
#
# Data: data/dat_bounds.csv  (measure == "frailty")
#   x = index_year (prevalent 2014-2022, incident 2013-2021; see 01_ingest.R).
#   For frailty, P5 = 0 in every block, so the outer ribbon sits on the axis.
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (hue = care type; bands = alpha, greyscale-friendly)-
GREYSCALE <- FALSE

if (GREYSCALE) {
  hue_care <- c("personal" = "grey45", "nursing" = "grey20")
} else {
  hue_care <- pal_care                                        # navy / teal
}

HFRS_REF <- 5   # HFRS 5 = low/intermediate-risk boundary; set NA to drop the line

bounds <- read_csv("data/dat_bounds.csv", show_col_types = FALSE) %>%
  filter(measure == "frailty")

# --- Fan-chart panel builder -------------------------------------------------
# Shared 0-28 y-scale (nursing P95 ~26; home care lower) so care types compare.

make_panel <- function(data, care, case, tag = NULL, title = NULL,
                       show_y = TRUE) {
  hue <- hue_care[[care]]
  p <- data %>%
    filter(care_type == care, case_type == case) %>%
    ggplot(aes(x = index_year)) +
    geom_ribbon(aes(ymin = p05, ymax = p95), fill = hue, alpha = 0.15) +
    geom_ribbon(aes(ymin = p25, ymax = p75), fill = hue, alpha = 0.32) +
    geom_line(aes(y = p50), colour = hue, linewidth = 0.9) +
    geom_point(aes(y = p50), colour = hue, size = 1.6) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, 28)) +
    labs(y = if (show_y) "Hospital Frailty Risk Score" else NULL,
         x = NULL, tag = tag, title = title) +
    theme(legend.position = "none")

  #if (!is.na(HFRS_REF)) {
  #  p <- p + geom_hline(yintercept = HFRS_REF, linetype = "dashed",
  #                      colour = "grey55", linewidth = 0.4)
  #}
  p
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

# --- Subtitle & caption ------------------------------------------------------

subtitle_text <- paste0(
  "HFRS distribution among recipients: median (line), interquartile range, and ",
  "P5\u2013P95 spread. Panel colour = care type (home care / nursing home)."
)
caption_text <- if (!is.na(HFRS_REF))
  "Dashed line: HFRS 5 (low / intermediate-risk boundary)." else NULL

# --- Assemble ----------------------------------------------------------------

fig4 <- free(wrap_elements(legend_grob)) /
  banner("Personal home care") /
  (pA + pB) /
  banner("Nursing home") /
  (pC + pD) +
  plot_layout(heights = c(1, 0.5, 12, 0.5, 12)) +
  plot_annotation(
    title    = "Hospital Frailty Risk Score among care recipients, adults aged 70+, Sweden 2013\u20132022",
    subtitle = subtitle_text,
    caption  = caption_text,
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_markdown(size = 10, colour = "grey40"),
      plot.caption  = element_text(size = 8.5, colour = "grey50", hjust = 0)
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig04_frailty", suffix, ".pdf"), fig4, width = 10, height = 8.5, dpi = 300)
ggsave(paste0("output/fig04_frailty", suffix, ".png"), fig4, width = 10, height = 8.5, dpi = 300)

cat("Saved fig04_frailty", suffix, " to output/\n", sep = "")
