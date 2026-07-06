# ==============================================================================
# diag_hours_recording.R   *** DIAGNOSTIC - NOT FOR PUBLICATION ***
#
# Home-help hours (htjtim) recording status over time, personal home care.
# Purpose: hand Oskar a clear view of the 2017/18 recording discontinuity so he
# can check it against his own coding decisions (which codes were kept/excluded,
# how the median was built) and decide whether an hours trend is salvageable -
# e.g. via a balanced panel of consistently-reporting municipalities in the TRE.
#
# Each bar = 100% of that year's recipients, split by htjtim status:
#   recorded            a real hours value (1-9h ... 100+ ... 24h/777)
#   no decision (0/888) substantive: personal-care recipient, no home-help hours
#   missing (999)       genuine missing / not reported
#   unknown
#
# Key features to note:
#   - genuine missing (999) is ~0 and FALLING to 2016 (matches Meyer coverage),
#     then STEP-JUMPS at 2018 in the prevalent series (~0.4% -> 4.6% -> ~6%).
#   - incident has ~0% 999 throughout; its non-recording is all 0/888.
#   A step-change like this = a specific municipal reporting / system change,
#   not a secular trend. Vet WHICH municipalities drive the post-2018 999s.
#
# Not part of the numbered figure set; keep under diagnostics/ or archive/.
# Data: data/dat_hours.csv
# ==============================================================================

source("R/00_theme.R")

dat <- read_csv("data/dat_hours.csv", show_col_types = FALSE)

status_levels <- c("Recorded", "No decision (0/888)", "Missing (999)", "Unknown")

plot_df <- dat %>%
  select(case_type, index_year,
         Recorded = pct_recorded,
         `No decision (0/888)` = pct_nodecision,
         `Missing (999)` = pct_miss999,
         Unknown = pct_unknown) %>%
  pivot_longer(-c(case_type, index_year),
               names_to = "status", values_to = "pct") %>%
  mutate(status    = factor(status, levels = status_levels),
         case_type = factor(case_type, levels = c("prevalent", "incident"),
                            labels = c("Prevalent", "Incident")))

# Diagnostic palette: recorded recedes (grey), problems pop (colour-blind safe).
pal_status <- c("Recorded"            = "grey80",
                "No decision (0/888)" = "#E69F00",
                "Missing (999)"       = "#D55E00",
                "Unknown"             = "#4D4D4D")

diag <- ggplot(plot_df, aes(x = index_year, y = pct, fill = status)) +
  geom_col(width = 0.8) +
  geom_vline(xintercept = 2017.5, linetype = "dashed", colour = "grey30",
             linewidth = 0.4) +
  annotate("text", x = 2017.4, y = 101, label = "recording break", hjust = 1,
           vjust = 0, size = 3, colour = "grey30", fontface = "italic") +
  facet_wrap(~case_type) +
  scale_fill_manual(values = pal_status, name = NULL) +
  scale_x_continuous(breaks = 2013:2022) +
  scale_y_continuous(limits = c(0, 105), breaks = seq(0, 100, 25),
                     labels = function(x) paste0(x, "%")) +
  labs(
    title    = "DIAGNOSTIC (not for publication): home-help hours recording status",
    subtitle = "Personal home care. Genuine missing (999) steps up at 2018 in the prevalent series; incident has none.",
    caption  = paste0("htjtim codes: 0/888 = no home-help decision or zero (substantive); ",
                      "999 = genuine missing. For investigating the discontinuity before any hours analysis."),
    x = NULL, y = "% of recipients"
  ) +
  theme(legend.position = "top",
        plot.title    = element_text(size = 13, face = "bold"),
        plot.subtitle = element_text(size = 10, colour = "grey40"),
        plot.caption  = element_text(size = 8, colour = "grey50", hjust = 0),
        panel.grid.major.x = element_blank())

dir.create("output", showWarnings = FALSE)
ggsave("output/diag_hours_recording.pdf", diag, width = 10, height = 5, dpi = 300)
ggsave("output/diag_hours_recording.png", diag, width = 10, height = 5, dpi = 300)

cat("Saved diag_hours_recording to output/\n")

