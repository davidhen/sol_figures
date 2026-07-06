# ==============================================================================
# fig03a_dementia_total.R
#
# FIGURE 3a. Overall dementia diagnosis among care recipients, % only, 2013-2022.
# Two panels by care type; prevalent vs incident are the two series (as fig01):
#   A  Personal home care     B  Nursing home
# "% with dementia" = share of that care population carrying a dementia flag
# (a characteristic of the caseload, NOT dementia incidence/prevalence).
#
# 3a = the headline total; 3b = the age-band breakdown. Overall p_dementia_all
# is clean for all four care x case series, so this figure is complete now.
#
# Data: data/dat_long.csv  (variable == "p_dementia", group == "all")
# ==============================================================================

source("R/00_theme.R")
library(ggtext)
library(cowplot)

# --- Colour-scheme switch (mirrors fig01: series = case type) ----------------
GREYSCALE <- FALSE

if (GREYSCALE) {
  pal_case_use <- c("prevalent" = "grey20", "incident" = "grey55")
  lty_case_use <- c("prevalent" = "solid",  "incident" = "longdash")
} else {
  pal_case_use <- pal_case
  lty_case_use <- c("prevalent" = "solid",  "incident" = "solid")
}

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Overall dementia %, dropping the known missing/artefact cells ------------
# Prevalent 2022 dementia isn't linked in this extract (personal = NA,
# nursing = 0); drop any non-positive / NA / >1 p_dementia so nothing spurious
# is plotted.

df <- dat %>%
  filter(variable == "p_dementia", group == "all",
         !is.na(value), value > 0, value <= 1) %>%
  mutate(value = value * 100)

# --- Panel builder (per-care y-scale; dementia level differs a lot) ----------

make_panel <- function(data, care, y_lim, tag = NULL, title = NULL,
                       show_y = TRUE) {
  data %>%
    filter(care_type == care) %>%
    ggplot(aes(x = year, y = value, colour = case_type, linetype = case_type)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
    scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, y_lim), labels = function(x) paste0(x, "%")) +
    labs(y = if (show_y) "% with dementia diagnosis" else NULL,
         x = NULL, colour = NULL, linetype = NULL, tag = tag, title = title) +
    theme(legend.position = "none")
}

pA <- make_panel(df, "personal", 15, tag = "A", title = "Personal home care")
pB <- make_panel(df, "nursing",  50, tag = "B", title = "Nursing home",
                 show_y = FALSE)

# --- Single centred legend ---------------------------------------------------

legend_plot <- df %>%
  filter(care_type == "personal") %>%
  ggplot(aes(x = year, y = value, colour = case_type, linetype = case_type)) +
  geom_line(linewidth = 0.8) +
  scale_colour_manual(values = pal_case_use, labels = str_to_sentence) +
  scale_linetype_manual(values = lty_case_use, labels = str_to_sentence) +
  guides(colour   = guide_legend(override.aes = list(linewidth = 1.2)),
         linetype = guide_legend(override.aes = list(linewidth = 1.2))) +
  labs(colour = NULL, linetype = NULL) +
  theme(legend.position = "top", legend.justification = "center",
        legend.key.width = unit(24, "pt"), legend.text = element_text(size = 10))

legend_grob <- cowplot::get_legend(legend_plot)

# --- Subtitle ----------------------------------------------------------------

subtitle_text <- paste0(
  "Share of each care population with a recorded dementia diagnosis. ",
  "<span style='color:", pal_case_use["prevalent"], ";'>**Prevalent:**</span> ",
  "1 April point prevalence; ",
  "<span style='color:", pal_case_use["incident"], ";'>**Incident:**</span> ",
  "new April\u2013March uptake."
)

# --- Assemble ----------------------------------------------------------------

fig3a <- free(wrap_elements(legend_grob)) /
  (pA + pB) +
  plot_layout(heights = c(1, 12)) +
  plot_annotation(
    title    = "Dementia among care recipients, adults aged 70+, Sweden 2013\u20132022",
    subtitle = subtitle_text,
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_markdown(size = 10, colour = "grey40")
    )
  )

# --- Save --------------------------------------------------------------------

dir.create("output", showWarnings = FALSE)
suffix <- if (GREYSCALE) "_grey" else ""
ggsave(paste0("output/fig03a_dementia_total", suffix, ".pdf"), fig3a, width = 10, height = 5, dpi = 300)
ggsave(paste0("output/fig03a_dementia_total", suffix, ".png"), fig3a, width = 10, height = 5, dpi = 300)

cat("Saved fig03a_dementia_total", suffix, " to output/\n", sep = "")
