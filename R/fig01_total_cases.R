# ==============================================================================
# fig01_cases.R
#
# FIGURE 1. Counts and proportions of prevalent & incident cases, 2013-2022.
# Four panels (2 x 2):
#   A  Personal home care - number of cases      B  Personal home care - % of 70+
#   C  Nursing home       - number of cases      D  Nursing home       - % of 70+
# Prevalent vs incident are the two series within each panel.
# Shared centred legend on top; coloured markdown subtitle defines the series.
#
# This is the ONLY figure that keeps absolute numbers; Figs 2-5 are % only.
#
# Data: data/dat_long.csv  (variable %in% c("n","p"), group == "all")
#   Prevalent year = calendar year (10 points, 2013-2022).
#   Incident  year = window START year (9 points, 2013-2021 = 2013/14-2021/22),
#                    so incident lines stop at 2021 on the shared integer axis.
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch ----------------------------------------------------
# FALSE = the colour house style (navy/crimson, solid lines).
# TRUE  = greyscale + line textures for print / colour-blind-safe output
#         (the alternative Oskar raised at the meeting). Prevalent stays solid,
#         incident becomes dashed, so the series remain distinct without colour.
GREYSCALE <- FALSE

if (GREYSCALE) {
  pal_case_use <- c("prevalent" = "grey20", "incident" = "grey55")
  lty_case_use <- c("prevalent" = "solid",  "incident" = "longdash")
} else {
  pal_case_use <- pal_case                                   # from 00_theme.R
  lty_case_use <- c("prevalent" = "solid",  "incident" = "solid")
}

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Filter to counts + proportions, overall (all ages, both sexes) ----------

df <- dat %>%
  filter(variable %in% c("n", "p"), group == "all") %>%
  mutate(value = if_else(variable == "p", value * 100, value))  # p is a 0-1 decimal

# --- Panel builder (no legend; legend is added once, centred, below) ---------

make_panel <- function(data, care, var, y_lab, y_lim, y_fmt = waiver(),
                       tag = NULL, title = NULL) {
  data %>%
    filter(care_type == care, variable == var) %>%
    ggplot(aes(x = year, y = value, colour = case_type, linetype = case_type)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
    scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
    scale_x_year() +
    scale_y_continuous(limits = y_lim, labels = y_fmt) +
    labs(y = y_lab, x = NULL, colour = NULL, linetype = NULL,
         tag = tag, title = title) +
    theme(legend.position = "none")
}

# y-limits set from the new extract's ranges (round headroom above the max):
#   personal n up to ~128k, nursing n up to ~81k;
#   personal p up to ~8.0%, nursing p up to ~5.9%.
# Kept care-specific (as before). Easy to switch the two % panels to a common
# 0-9 scale if you'd rather compare home care vs nursing home levels directly.
p1a <- make_panel(df, "personal", "n", "Number of cases",
                  c(0, 150000), scales::label_comma(),
                  tag = "A", title = "Personal home care")
p1b <- make_panel(df, "personal", "p", "% of 70+ population",
                  c(0, 10), function(x) paste0(x, "%"),
                  tag = "B")
p2a <- make_panel(df, "nursing", "n", "Number of cases",
                  c(0, 100000), scales::label_comma(),
                  tag = "C", title = "Nursing home")
p2b <- make_panel(df, "nursing", "p", "% of 70+ population",
                  c(0, 8), function(x) paste0(x, "%"),
                  tag = "D")

# --- Extract a single centred legend as a grob -------------------------------
# Map colour AND linetype with identical labels so ggplot merges them into one
# key per series (matters in greyscale, where the dash pattern is the cue).

legend_plot <- df %>%
  filter(care_type == "personal", variable == "n") %>%
  ggplot(aes(x = year, y = value, colour = case_type, linetype = case_type)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
  scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
  guides(colour   = guide_legend(override.aes = list(linewidth = 1.2)),
         linetype = guide_legend(override.aes = list(linewidth = 1.2))) +
  labs(colour = NULL, linetype = NULL) +
  theme(legend.position = "top",
        legend.justification = "center",
        legend.key.width = unit(24, "pt"),
        legend.text = element_text(size = 10))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Coloured markdown subtitle (defines the two series) ---------------------

subtitle_text <- paste0(
  "<span style='color:", pal_case_use["prevalent"], ";'>**Prevalent:**</span> ",
  "point prevalence on 1 April each year; ",
  "<span style='color:", pal_case_use["incident"], ";'>**Incident:**</span> ",
  "new uptake within each April\u2013March year"
)

# --- Assemble: legend strip / personal row / nursing row ---------------------

fig1 <- free(wrap_elements(legend_grob)) /
  (p1a + p1b) /
  (p2a + p2b) +
  plot_layout(heights = c(1, 12, 12)) +
  plot_annotation(
    title    = "Prevalent and incident cases among adults aged 70+, Sweden 2013\u20132022",
    subtitle = subtitle_text,
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_markdown(size = 10, colour = "grey40")
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig01_cases", suffix, ".pdf"), fig1, width = 10, height = 8, dpi = 300)
ggsave(paste0("output/fig01_cases", suffix, ".png"), fig1, width = 10, height = 8, dpi = 300)

cat("Saved fig01_cases", suffix, " to output/\n", sep = "")
