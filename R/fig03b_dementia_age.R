# ==============================================================================
# fig03b_dementia_age.R
#
# FIGURE 3b. Dementia diagnosis by age band, % only, 2013-2022.
# Four panels, {care type} x {case type} (the fig02 shell); series = age band:
#   A  Personal home care - Prevalent     B  Personal home care - Incident
#   C  Nursing home       - Prevalent     D  Nursing home       - Incident
#
# SOURCE-DATA ISSUE: the incident dementia-by-age block is corrupted in this
# extract (p_dementia_70/80 read exactly 0, p_dementia_90 is nonsensical, e.g.
# >100%). The whole block is unusable, so incident is excluded here and panels
# B/D are flagged as pending. When Oskar rebuilds the block, delete the
# `incident` exclusion below and set placeholder = NULL on panels B and D.
#
# Data: data/dat_long.csv  (variable == "p_dementia", age-band groups)
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (mirrors fig02: series = age band) -----------------
GREYSCALE <- FALSE

if (GREYSCALE) {
  pal_age_use <- c("70-79" = "grey70", "80-89" = "grey45", "90+" = "grey15")
  lty_age_use <- c("70-79" = "dotted", "80-89" = "dashed", "90+" = "solid")
} else {
  pal_age_use <- pal_age
  lty_age_use <- c("70-79" = "solid",  "80-89" = "solid",  "90+" = "solid")
}

age_levels <- c("70-79", "80-89", "90+")

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Valid dementia-by-age data ----------------------------------------------
# Keep age-band p_dementia in (0,1]; drop the corrupted incident block and the
# prevalent-2022 missing/artefact cells in one pass.
df <- dat %>%
  filter(variable == "p_dementia", group %in% age_levels,
         case_type != "incident",                     # <-- remove when block fixed
         !is.na(value), value > 0, value <= 1) %>%
  mutate(value = value * 100,
         group = factor(group, levels = age_levels))

# --- Panel builder -----------------------------------------------------------
# `placeholder` prints a centred note for panels with no valid data yet.

make_panel <- function(data, care, case, y_lim, tag = NULL, title = NULL,
                       show_y = TRUE, placeholder = NULL) {
  p <- data %>%
    filter(care_type == care, case_type == case) %>%
    ggplot(aes(x = year, y = value, colour = group, linetype = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.7) +
    scale_colour_manual(values = pal_age_use, drop = FALSE) +
    scale_linetype_manual(values = lty_age_use, drop = FALSE) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, y_lim), labels = function(x) paste0(x, "%")) +
    labs(y = if (show_y) "% with dementia diagnosis" else NULL,
         x = NULL, colour = NULL, linetype = NULL, tag = tag, title = title) +
    theme(legend.position = "none")

  if (!is.null(placeholder)) {
    p <- p + annotate("text", x = 2017.5, y = y_lim / 2, label = placeholder,
                      colour = "grey55", size = 3.2, fontface = "italic",
                      lineheight = 0.95)
  }
  p
}

# Per-care y-scale (nursing dementia runs far higher than personal).
pending <- "Incident by-age\npending source-data fix"
pA <- make_panel(df, "personal", "prevalent", 20, tag = "A", title = "Prevalent")
pB <- make_panel(df, "personal", "incident",  20, tag = "B", title = "Incident",
                 show_y = FALSE, placeholder = pending)
pC <- make_panel(df, "nursing",  "prevalent", 60, tag = "C", title = "Prevalent")
pD <- make_panel(df, "nursing",  "incident",  60, tag = "D", title = "Incident",
                 show_y = FALSE, placeholder = pending)

# --- Single centred legend ---------------------------------------------------

legend_plot <- df %>%
  filter(care_type == "personal", case_type == "prevalent") %>%
  ggplot(aes(x = year, y = value, colour = group, linetype = group)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_age_use, drop = FALSE) +
  scale_linetype_manual(values = lty_age_use, drop = FALSE) +
  guides(colour   = guide_legend(override.aes = list(linewidth = 1.2)),
         linetype = guide_legend(override.aes = list(linewidth = 1.2))) +
  labs(colour = "Age band", linetype = "Age band") +
  theme(legend.position = "top", legend.justification = "center",
        legend.key.width = unit(24, "pt"), legend.text = element_text(size = 10))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Care-type row banners ---------------------------------------------------

banner <- function(txt) {
  wrap_elements(full = grid::textGrob(
    txt, x = 0.01, hjust = 0,
    gp = grid::gpar(fontface = "bold", fontsize = 11, col = "grey20")
  ))
}

# --- Assemble ----------------------------------------------------------------

fig3b <- free(wrap_elements(legend_grob)) /
  banner("Personal home care") /
  (pA + pB) /
  banner("Nursing home") /
  (pC + pD) +
  plot_layout(heights = c(1, 0.5, 12, 0.5, 12)) +
  plot_annotation(
    title    = "Dementia by age band among care recipients, adults aged 70+, Sweden 2013\u20132022",
    subtitle = "Share of each age band's caseload with a recorded dementia diagnosis",
    caption  = "Incident-by-age panels await correction of the source dementia block.",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40"),
      plot.caption  = element_text(size = 8.5, colour = "grey50", hjust = 0)
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig03b_dementia_age", suffix, ".pdf"), fig3b, width = 10, height = 8.5, dpi = 300)
ggsave(paste0("output/fig03b_dementia_age", suffix, ".png"), fig3b, width = 10, height = 8.5, dpi = 300)

cat("Saved fig03b_dementia_age", suffix, " to output/\n", sep = "")
