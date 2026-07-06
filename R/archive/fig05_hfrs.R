# ==============================================================================
# fig05_hfrs.R
#
# Median Hospital Frailty Risk Score (HFRS) by age group.
# Layout: 2 rows (personal care | nursing home) × 2 facet columns (prevalent | incident)
# Age groups as coloured lines. Care type label on each row.
#
# Maps to slides 21-22 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Prepare data ------------------------------------------------------------

df <- dat %>%
  filter(variable == "hfrs",
         group %in% c("70-79", "80-89", "90+")) %>%
  mutate(
    case_label = factor(str_to_sentence(case_type),
                        levels = c("Prevalent", "Incident"))
  )

# --- Build panels ------------------------------------------------------------

make_hfrs_panel <- function(data, care, care_title, tag) {
  data %>%
    filter(care_type == care) %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = pal_age) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, 12)) +
    labs(y = "Median HFRS", x = NULL, colour = "Age group",
         tag = tag, title = care_title) +
    theme(legend.position = "none")
}

p_a <- make_hfrs_panel(df, "personal", "Personal home care", "A")
p_b <- make_hfrs_panel(df, "nursing",  "Nursing home",       "B")

# --- Shared legend -----------------------------------------------------------

legend_grob <- cowplot::get_legend(
  p_a +
    guides(colour = guide_legend(override.aes = list(linewidth = 1.2))) +
    theme(legend.position = "top",
          legend.justification = "center",
          legend.key.width = unit(20, "pt"),
          legend.text = element_text(size = 10))
)

# --- Assemble ----------------------------------------------------------------

fig5 <- free(wrap_elements(legend_grob)) / p_a / p_b +
  plot_layout(heights = c(1, 12, 12)) +
  plot_annotation(
    title    = "Median Hospital Frailty Risk Score (HFRS)",
    subtitle = "By age group, adults aged 70+, Sweden 2013\u20132022",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40")
    )
  )

ggsave("output/fig05_hfrs.pdf", fig5, width = 10, height = 8, dpi = 300)
ggsave("output/fig05_hfrs.png", fig5, width = 10, height = 8, dpi = 300)

cat("Saved fig05_hfrs to output/\n")

