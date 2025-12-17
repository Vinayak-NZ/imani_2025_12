## ---- visualise-differences

# self-reported-health-plot

table_hc501 <- analytic_data %>%
  filter(!is.na(hc501)) %>%
  count(pd_diagnosis, hc501) %>%
  group_by(pd_diagnosis) %>%
  mutate(frequency = n / sum(n)) %>%
  ungroup() %>%
  mutate(
    group = ifelse(pd_diagnosis == 1, "PD", "HC"),
    hc501 = factor(hc501)
  )

labels.hc501 <- c(
  "Very good",
  "Good",
  "Fair",
  "Poor",
  "Very poor"
)

self_report_health_plot <- 
  ggplot(table_hc501,
       aes(fill = hc501,
           y = frequency,
           x = group)) +
  geom_bar(position = "fill", stat = "identity") +
  scale_fill_manual(
    values = c(
      "#000",
      "#46e7fd",
      "#4739a2",
      "#e18b22",
      "#fefe62"
    ),
    labels = labels.hc501
  ) +
  labs(
    title = "Self-rated health",
    subtitle = "Distribution of self-rated health by PD status",
    caption = "Data source: Analytic dataset",
    fill = "Self-rated health"
  ) +
  xlab("Group") +
  ylab("Proportion") +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    plot.title = element_text(color = "#2F2E41", size = 12, face = "bold"),
    plot.subtitle = element_text(color = "#454543"),
    plot.caption = element_text(color = "#454543", face = "italic")
  )

ggsave("output/self_report_health_plot.png", 
       plot = self_report_health_plot)

# stress-plot

data_stress <- analytic_data |>
  dplyr::select(pd_diagnosis, stress_14) |>
  dplyr::filter(!is.na(stress_14)) |>
  dplyr::mutate(
    group = factor(pd_diagnosis,
                   levels = c(0, 1),
                   labels = c("Healthy controls", "Parkinson’s disease"))
  )

stress_plot <- 
  ggplot(data_stress, aes(x = group, y = stress_14, fill = group)) +
  geom_violin(trim = FALSE, alpha = 0.45) +
  geom_boxplot(width = 0.18, alpha = 0.65, outlier.shape = NA) +
  geom_jitter(width = 0.12, alpha = 0.45, size = 1.6) +
  scale_fill_manual(values = c("#46e7fd", "#4739a2")) +
  labs(
    title = "Perceived stress",
    subtitle = "Continuous score (2014) — PD vs healthy controls",
    caption = "Data source: Analytic dataset",
    x = "",
    y = "Stress score",
    fill = ""
  ) +
  theme(
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.background = element_blank(),
    axis.line = element_line(colour = "black"),
    plot.title = element_text(color = "#2F2E41", size = 12, face = "bold"),
    plot.subtitle = element_text(color = "#454543"),
    plot.caption = element_text(color = "#454543", face = "italic"),
    legend.position = "none"
  )

ggsave("output/stress_plot.png", 
       plot = stress_plot)