# ==============================================================================
# fig07_social.R
#
# Living alone and widowed among personal home care recipients, by sex.
# Separate figure per variable (7a living alone, 7b widowed).
# Each figure: count (top row) and proportion (bottom row), faceted by
# prevalent | incident. Sex as colour.
#
# Maps to slides 25-26 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Figure builder ----------------------------------------------------------

make_social_figure <- function(data, count_var, prop_var, title_text,
                               y_lim_n, y_lim_p) {

  df <- data %>%
    filter(care_type == "personal",
           variable %in% c(count_var, prop_var),
           group %in% c("male", "female")) %>%
    mutate(
      case_label = factor(str_to_sentence(case_type),
                          levels = c("Prevalent", "Incident")),
      group = str_to_sentence(group),
      value = if_else(variable == prop_var, value * 100, value)
    )

  p_n <- df %>%
    filter(variable == count_var) %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = c("Male" = "#378ADD", "Female" = "#8B1A4A")) +
    scale_x_year() +
    scale_y_continuous(labels = scales::label_comma(), limits = c(0, y_lim_n)) +
    labs(y = "Number of cases", x = NULL, colour = "Sex",
         tag = "A") +
    theme(legend.position = "none")

  p_p <- df %>%
    filter(variable == prop_var) %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = c("Male" = "#378ADD", "Female" = "#8B1A4A")) +
    scale_x_year() +
    scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, y_lim_p)) +
    labs(y = "% of personal care cases", x = NULL, colour = "Sex",
         tag = "B") +
    theme(legend.position = "none")

  legend_grob <- cowplot::get_legend(
    p_n +
      guides(colour = guide_legend(override.aes = list(linewidth = 1.2))) +
      theme(legend.position = "top", legend.justification = "center",
            legend.key.width = unit(20, "pt"), legend.text = element_text(size = 10))
  )

  fig <- free(wrap_elements(legend_grob)) / p_n / p_p +
    plot_layout(heights = c(1, 12, 12)) +
    plot_annotation(
      title    = title_text,
      subtitle = "By sex, personal home care recipients aged 70+, Sweden 2013\u20132022",
      theme = theme(
        plot.title    = element_text(size = 13, face = "bold"),
        plot.subtitle = element_text(size = 10, colour = "grey40")
      )
    )

  return(fig)
}

# --- Build and save ----------------------------------------------------------

fig7a <- make_social_figure(dat, "alone", "p_alone",
                            "Living alone among personal home care recipients",
                            y_lim_n = 80000, y_lim_p = 100)
fig7b <- make_social_figure(dat, "widow", "p_widow",
                            "Widowed among personal home care recipients",
                            y_lim_n = 60000, y_lim_p = 100)

ggsave("output/fig07a_living_alone.pdf", fig7a, width = 10, height = 7, dpi = 300)
ggsave("output/fig07a_living_alone.png", fig7a, width = 10, height = 7, dpi = 300)
ggsave("output/fig07b_widowed.pdf", fig7b, width = 10, height = 7, dpi = 300)
ggsave("output/fig07b_widowed.png", fig7b, width = 10, height = 7, dpi = 300)

cat("Saved fig07a and fig07b to output/\n")

