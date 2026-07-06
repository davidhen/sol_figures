# ==============================================================================
# fig03_hours.R
#
# Median approved home care hours.
# Panel A: By sex, faceted by case type (prevalent | incident)
# Panel B: By age group, prevalent only (incident age breakdown not yet released)
#
# Maps to slide 18 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Panel A: Sex × case type ------------------------------------------------

df_sex <- dat %>%
  filter(care_type == "personal",
         variable == "htjtim",
         group %in% c("male", "female")) %>%
  mutate(
    case_label = factor(str_to_sentence(case_type),
                        levels = c("Prevalent", "Incident")),
    group = str_to_sentence(group)
  )

p_a <- df_sex %>%
  ggplot(aes(x = year, y = value, colour = group)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  facet_wrap(~case_label) +
  scale_colour_manual(values = c("Male" = "#378ADD", "Female" = "#8B1A4A")) +
  scale_x_year() +
  scale_y_continuous(limits = c(0, 45)) +
  labs(y = "Median hours", x = NULL, colour = "Sex",
       tag = "A", title = "By sex") +
  theme(legend.position = "none")

# --- Panel B: Age, prevalent only --------------------------------------------

df_age <- dat %>%
  filter(care_type == "personal",
         case_type == "prevalent",
         variable == "htjtim",
         group %in% c("70-79", "80-89", "90+"))

p_b <- df_age %>%
  ggplot(aes(x = year, y = value, colour = group)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  scale_colour_manual(values = pal_age) +
  scale_x_year() +
  scale_y_continuous(limits = c(0, 45)) +
  labs(y = "Median hours", x = NULL, colour = "Age group",
       tag = "B", title = "By age group (prevalent only)") +
  theme(legend.position = "none")

# --- Extract legends as standalone grobs -------------------------------------

legend_sex <- cowplot::get_legend(
  p_a + theme(legend.position = "top", legend.justification = "center")
)
legend_age <- cowplot::get_legend(
  p_b + theme(legend.position = "top", legend.justification = "center")
)

# --- Assemble ----------------------------------------------------------------

fig3 <- (free(wrap_elements(legend_sex)) / p_a / free(wrap_elements(legend_age)) / p_b) +
  plot_layout(heights = c(1, 12, 1, 12)) +
  plot_annotation(
    title    = "Median approved home care hours per month",
    subtitle = "Among personal home care recipients aged 70+, Sweden 2013\u20132022",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40")
    )
  )

ggsave("output/fig03_hours.pdf", fig3, width = 10, height = 8, dpi = 300)
ggsave("output/fig03_hours.png", fig3, width = 10, height = 8, dpi = 300)

cat("Saved fig03_hours to output/\n")

