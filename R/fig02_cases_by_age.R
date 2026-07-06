# ==============================================================================
# fig02_age.R
#
# FIGURE 2. Age composition of the caseload, % only, 2013-2022.
# Four panels, {care type} x {case type}:
#   A  Personal home care - Prevalent     B  Personal home care - Incident
#   C  Nursing home       - Prevalent     D  Nursing home       - Incident
# Series within each panel = age band (70-79, 80-89, 90+).
# "Composition" = each band's share of that population's caseload
# (n_band / n_all * 100); the three bands sum to 100% within a panel.
#
# This is the template layout reused by Figs 3-5 (same care x case grid, age
# bands or measures as the series). Only the measure and y-scale change.
#
# Data: data/dat_long.csv  (variable == "n", group in the three age bands)
#   Prevalent x = calendar year (2013-2022); incident x = window start year
#   (2013-2021), so incident panels stop at 2021 on the shared axis.
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (mirrors fig01) ------------------------------------
GREYSCALE <- FALSE

if (GREYSCALE) {
  pal_age_use <- c("70-79" = "grey70", "80-89" = "grey45", "90+" = "grey15")
  lty_age_use <- c("70-79" = "dotted", "80-89" = "dashed", "90+" = "solid")
} else {
  pal_age_use <- pal_age                                     # from 00_theme.R
  lty_age_use <- c("70-79" = "solid",  "80-89" = "solid",  "90+" = "solid")
}

age_levels <- c("70-79", "80-89", "90+")

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Compute age shares within each care x case x year -----------------------
# The three age-band counts sum to n_all, so share = n_band / n_all.

df <- dat %>%
  filter(variable == "n", group %in% age_levels) %>%
  group_by(care_type, case_type, year) %>%
  mutate(share = value / sum(value) * 100) %>%
  ungroup() %>%
  mutate(group = factor(group, levels = age_levels))

# --- Panel builder (shared 0-60% scale across all four) ----------------------

make_panel <- function(data, care, case, tag = NULL, title = NULL,
                       show_y = TRUE) {
  data %>%
    filter(care_type == care, case_type == case) %>%
    ggplot(aes(x = year, y = share, colour = group, linetype = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.7) +
    scale_colour_manual(values = pal_age_use, drop = FALSE) +
    scale_linetype_manual(values = lty_age_use, drop = FALSE) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, 60), labels = function(x) paste0(x, "%")) +
    labs(y = if (show_y) "% of caseload" else NULL,
         x = NULL, colour = NULL, linetype = NULL, tag = tag, title = title) +
    theme(legend.position = "none")
}
# Note: incident x-axis uses integer years for visual consistency with the
# prevalent panels (cf. fig01). To label incident panels as windows instead,
# add  scale_x_year(labels = label_incident_year)  to panels B and D.

pA <- make_panel(df, "personal", "prevalent", tag = "A", title = "Prevalent")
pB <- make_panel(df, "personal", "incident",  tag = "B", title = "Incident",
                 show_y = FALSE)
pC <- make_panel(df, "nursing",  "prevalent", tag = "C", title = "Prevalent")
pD <- make_panel(df, "nursing",  "incident",  tag = "D", title = "Incident",
                 show_y = FALSE)

# --- Single centred legend as a grob -----------------------------------------

legend_plot <- df %>%
  filter(care_type == "personal", case_type == "prevalent") %>%
  ggplot(aes(x = year, y = share, colour = group, linetype = group)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_age_use, drop = FALSE) +
  scale_linetype_manual(values = lty_age_use, drop = FALSE) +
  guides(colour   = guide_legend(override.aes = list(linewidth = 1.2)),
         linetype = guide_legend(override.aes = list(linewidth = 1.2))) +
  labs(colour = "Age band", linetype = "Age band") +
  theme(legend.position = "top",
        legend.justification = "center",
        legend.key.width = unit(24, "pt"),
        legend.text = element_text(size = 10))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Care-type row banners (bold strip above each pair of panels) ------------

banner <- function(txt) {
  wrap_elements(full = grid::textGrob(
    txt, x = 0.01, hjust = 0,
    gp = grid::gpar(fontface = "bold", fontsize = 11, col = "grey20")
  ))
}

# --- Subtitle ----------------------------------------------------------------

subtitle_text <- paste0(
  "Each line is an age band's **share of the caseload** (bands sum to 100% ",
  "within a panel).<br>Columns: **prevalent** (1 April point prevalence) vs ",
  "**incident** (new April\u2013March uptake)."
)

# --- Assemble: legend / care banner / panels / care banner / panels ----------

fig2 <- free(wrap_elements(legend_grob)) /
  banner("Personal home care") /
  (pA + pB) /
  banner("Nursing home") /
  (pC + pD) +
  plot_layout(heights = c(1, 0.5, 12, 0.5, 12)) +
  plot_annotation(
    title    = "Age composition of prevalent and incident cases, adults aged 70+, Sweden 2013\u20132022",
    subtitle = subtitle_text,
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_markdown(size = 10, colour = "grey40")
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig02_age", suffix, ".pdf"), fig2, width = 10, height = 8.5, dpi = 300)
ggsave(paste0("output/fig02_age", suffix, ".png"), fig2, width = 10, height = 8.5, dpi = 300)

cat("Saved fig02_age", suffix, " to output/\n", sep = "")
