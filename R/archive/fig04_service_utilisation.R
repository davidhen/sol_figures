# ==============================================================================
# fig04_service_utilisation.R
#
# Co-receipt of instrumental service and security alarms among personal home
# care recipients. Service type (alarm vs instrumental) as colour to highlight
# the substitution pattern.
#
# Panel A: Absolute counts, faceted by prevalent | incident
# Panel B: Proportions (% of personal care cases), faceted by prevalent | incident
#
# Maps to slides 19-20 in the presentation.
# ==============================================================================

source("R/00_theme.R")
library(cowplot)

dat <- read_csv("data/dat_long.csv", show_col_types = FALSE)

# --- Palette for service types -----------------------------------------------

pal_svc <- c(
  "Security alarm"       = "#A32D2D",
  "Instrumental service" = "#0F6E56"
)

# --- Prepare data ------------------------------------------------------------

df_n <- dat %>%
  filter(care_type == "personal",
         variable %in% c("alarm", "serv"),
         group == "all") %>%
  mutate(
    case_label = factor(str_to_sentence(case_type),
                        levels = c("Prevalent", "Incident")),
    service = case_when(
      variable == "alarm" ~ "Security alarm",
      variable == "serv"  ~ "Instrumental service"
    )
  )

df_p <- dat %>%
  filter(care_type == "personal",
         variable %in% c("p_alarm", "p_serv"),
         group == "all") %>%
  mutate(
    case_label = factor(str_to_sentence(case_type),
                        levels = c("Prevalent", "Incident")),
    service = case_when(
      variable == "p_alarm" ~ "Security alarm",
      variable == "p_serv"  ~ "Instrumental service"
    ),
    value = value * 100
  )

# --- Panels ------------------------------------------------------------------

p_a <- df_n %>%
  ggplot(aes(x = year, y = value, colour = service)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  facet_wrap(~case_label) +
  scale_colour_manual(values = pal_svc) +
  scale_x_year() +
  scale_y_continuous(labels = scales::label_comma(), limits = c(0, 125000)) +
  labs(y = "Number of recipients", x = NULL, colour = NULL,
       tag = "A", title = "Absolute number of recipients") +
  theme(legend.position = "none")

p_b <- df_p %>%
  ggplot(aes(x = year, y = value, colour = service)) +
  geom_line(linewidth = 0.8) +
  geom_point(size = 1.8) +
  facet_wrap(~case_label) +
  scale_colour_manual(values = pal_svc) +
  scale_x_year() +
  scale_y_continuous(labels = function(x) paste0(x, "%"), limits = c(0, 100)) +
  labs(y = "% of personal care cases", x = NULL, colour = NULL,
       tag = "B", title = "Proportion of personal care cases") +
  theme(legend.position = "none")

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

fig4 <- free(wrap_elements(legend_grob)) / p_a / p_b +
  plot_layout(heights = c(1, 12, 12)) +
  plot_annotation(
    title    = "Co-receipt of instrumental service and security alarms",
    subtitle = "Among personal home care recipients aged 70+, Sweden 2013\u20132022",
    theme = theme(
      plot.title    = element_text(size = 13, face = "bold"),
      plot.subtitle = element_text(size = 10, colour = "grey40")
    )
  )

ggsave("output/fig04_service_utilisation.pdf", fig4, width = 10, height = 8, dpi = 300)
ggsave("output/fig04_service_utilisation.png", fig4, width = 10, height = 8, dpi = 300)

cat("Saved fig04_service_utilisation to output/\n")
