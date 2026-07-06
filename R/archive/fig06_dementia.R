# ==============================================================================
# fig06_dementia.R
#
# Dementia diagnosis among care recipients, by age group.
# Same layout as fig02: count (top) and proportion (bottom), faceted by
# prevalent | incident. Separate figure per care type (6a, 6b).
#
# Nursing home prevalent 2022 has NaN dementia count → filtered out.
# X-axis forced to 2013–2022 for all panels (shows gap where data missing).
#
# Maps to slides 23-24 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Filter out nursing prevalent 2022 artefact ------------------------------

dat <- dat %>%
  filter(!(care_type == "nursing" & year == 2022 &
             variable %in% c("dementia", "p_dementia") &
             (is.na(value) | value == 0)))

# --- Figure builder ----------------------------------------------------------

make_dementia_figure <- function(data, care, title_text, y_lim_n, y_lim_p) {

  df <- data %>%
    filter(care_type == care,
           variable %in% c("dementia", "p_dementia"),
           group %in% c("70-79", "80-89", "90+")) %>%
    mutate(
      case_label = factor(str_to_sentence(case_type),
                          levels = c("Prevalent", "Incident")),
      value = if_else(variable == "p_dementia", value * 100, value)
    )

  p_n <- df %>%
    filter(variable == "dementia") %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = pal_age) +
    scale_x_year(limits = c(2013, 2022)) +
    scale_y_continuous(labels = scales::label_comma(), limits = c(0, y_lim_n)) +
    labs(y = "Number with dementia", x = NULL, colour = "Age group",
         tag = "A") +
    theme(legend.position = "none")

  p_p <- df %>%
    filter(variable == "p_dementia") %>%
    ggplot(aes(x = year, y = value, colour = group)) +
    geom_line(linewidth = 0.8) +
    geom_point(size = 1.8) +
    facet_wrap(~case_label) +
    scale_colour_manual(values = pal_age) +
    scale_x_year(limits = c(2013, 2022)) +
    scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, y_lim_p)) +
    labs(y = "% with dementia diagnosis", x = NULL, colour = "Age group",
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
      subtitle = "By age group, adults aged 70+, Sweden 2013\u20132022",
      theme = theme(
        plot.title    = element_text(size = 13, face = "bold"),
        plot.subtitle = element_text(size = 10, colour = "grey40")
      )
    )

  return(fig)
}

# --- Build and save ----------------------------------------------------------

fig6a <- make_dementia_figure(dat, "personal",
                              "Dementia diagnosis among personal home care recipients",
                              y_lim_n = 12000, y_lim_p = 20)
fig6b <- make_dementia_figure(dat, "nursing",
                              "Dementia diagnosis among nursing home residents",
                              y_lim_n = 22000, y_lim_p = 60)

ggsave("output/fig06a_dementia_personal.pdf", fig6a, width = 10, height = 7, dpi = 300)
ggsave("output/fig06a_dementia_personal.png", fig6a, width = 10, height = 7, dpi = 300)
ggsave("output/fig06b_dementia_nursing.pdf", fig6b, width = 10, height = 7, dpi = 300)
ggsave("output/fig06b_dementia_nursing.png", fig6b, width = 10, height = 7, dpi = 300)

cat("Saved fig06a and fig06b to output/\n")


