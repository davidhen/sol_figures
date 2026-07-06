# ==============================================================================
# fig08_atc3.R
#
# Median number of unique 3rd-level ATC codes (polypharmacy proxy).
# Layout: 2 rows (personal care | nursing home), each faceted by
# prevalent | incident. Age groups as coloured lines.
#
# ATC3 medians are integers so age groups often share the same value.
# position_dodge separates the points horizontally to show all three.
#
# Maps to slides 27-34 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Prepare data ------------------------------------------------------------

df <- dat %>%
  filter(variable == "atc3",
         group %in% c("70-79", "80-89", "90+")) %>%
  mutate(
    case_label = factor(str_to_sentence(case_type),
                        levels = c("Prevalent", "Incident"))
  )

# --- Panel builder -----------------------------------------------------------

dodge <- position_dodge(width = 0.3)

make_atc_panel <- function(data, care, care_title, tag) {
  data %>%
    filter(care_type == care) %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.7, position = dodge) +
    geom_point(size = 2, position = dodge) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = pal_age) +
    scale_x_year() +
    scale_y_continuous(limits = c(0, 10), breaks = seq(0, 10, 2)) +
    labs(y = "Median ATC-3 count", x = NULL, colour = "Age group",
         tag = tag, title = care_title) +
    theme(legend.position = "none")
}

p_a <- make_atc_panel(df, "personal", "Personal home care", "A")
p_b <- make_atc_panel(df, "nursing",  "Nursing home",       "B")

# --- Legend ------------------------------------------------------------------

legend_grob <- cowplot::get_legend(
  p_a +
    guides(colour = guide_legend(override.aes = list(linewidth = 1.2, size = 3))) +
    theme(legend.position = "top", legend.justification = "center",
          legend.key.width = unit(20, "pt"), legend.text = element_text(size = 10))
)

# --- Assemble ----------------------------------------------------------------

fig8 <- free(wrap_elements(legend_grob)) / p_a / p_b +
  plot_layout(heights = c(1, 12, 12)) +
  plot_annotation(
    title    = "Median number of unique 3rd-level ATC prescriptions",
    subtitle = "By age group, adults aged 70+, Sweden 2013\u20132022",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40")
    )
  )

ggsave("output/fig08_atc3.pdf", fig8, width = 10, height = 8, dpi = 300)
ggsave("output/fig08_atc3.png", fig8, width = 10, height = 8, dpi = 300)

cat("Saved fig08_atc3 to output/\n")

