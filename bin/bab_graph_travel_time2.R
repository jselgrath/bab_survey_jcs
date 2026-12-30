# California Ocean Access: Benefits and Barriers (bab)
# Jennifer Selgrath 
# California Marine Sanctuary Foundation

# Goal: graph mean time people traveled to ocean

# ----------------------------------------------------------
# Load libraries ------
library(tidyverse)
library(viridis)
library(partykit)
library(segmented)

# ----------------------------------------------------------
rm(list = ls(all = TRUE))
setwd("C:/Users/Jennifer.Selgrath/Documents/r_projects/bab_survey_jcs")

d1<-read_csv("./results/data_final.csv")%>% glimpse()
d2<-read_csv("./results/data_final_weighted.csv")%>% glimpse()

unique(d1$QActual_Time)
unique(d1$QTransport_Time)
unique(d1$QE_TimeSpent)

d3 <- d1 %>%
  mutate(
    # Simplify the overnight text and set order
    trip_type = case_when(
      QE_TimeSpent == "I went for the day" ~ "Day trip",
      str_detect(QE_TimeSpent, "stayed overnight") ~ "Overnight",
      TRUE ~ NA_character_
    ) %>%
      factor(levels = c("Day trip", "Overnight")),
    
    # Order travel time from shortest to longest
    transport_time = factor(
      QTransport_Time,
      levels = c(
        "Less than 30 minutes",
        "Less than 1 hour",
        "Less than 2 hours",
        "More than 2 hours"
      )
    ),
    
    # Order visit frequency from least to most frequent
    Frequency = factor(
      QActual_Time,
      levels = c(
        "Several times per week",
        "Several times per month",
        "Once every couple months",
        "Once a year",
        "Less than once a year")))

# summary
# Distance by visit frequency
dist_by_freq <- d3 %>%
  filter(!is.na(Frequency), !is.na(Distance)) %>%
  group_by(Frequency) %>%
  summarise(
    n           = n(),
    km_u     = mean(Distance, na.rm = TRUE),
    km_sd       = sd(Distance, na.rm = TRUE),
    km_median   = median(Distance, na.rm = TRUE),
    km_sem      = km_sd/sqrt(n),
    km_min      = min(Distance, na.rm = TRUE),
    km_max      = max(Distance, na.rm = TRUE),
    .groups     = "drop"
  )%>%
  glimpse()

dist_by_freq

# Distance by self-reported transport time
dist_by_time <- d3 %>%
  filter(!is.na(transport_time), !is.na(Distance)) %>%
  group_by(transport_time) %>%
  summarise(
    n           = n(),
    km_u        = mean(Distance, na.rm = TRUE),
    km_sd       = sd(Distance, na.rm = TRUE),
    km_median   = median(Distance, na.rm = TRUE),
    km_sem      = km_sd/sqrt(n),
    km_min      = min(Distance, na.rm = TRUE),
    km_max      = max(Distance, na.rm = TRUE),
    .groups     = "drop"
  )%>%
  glimpse()

dist_by_time


# graph: boxplot of Distance by Visit Frequency ----------
d3 %>%
  filter(!is.na(Frequency), !is.na(Distance)) %>%
  ggplot(aes(x = Frequency, y = Distance, fill = Frequency)) +
  geom_boxplot(alpha = 0.85, outlier.alpha = 0.3) +
  stat_summary(fun = mean, geom = "point", shape = 18, size = 3, color = "black") +
  # Mako palette: begin/end trims the extreme black & near-white ends for better readability
  scale_fill_viridis_d(option = "mako", begin = 0.2, end = 0.9, direction = -1) +
  labs(
    title = "Travel Distance by Visit Frequency",
    x = "Visit Frequency",
    y = "Distance (km)"
  ) +
  theme_minimal() +
  theme(
    legend.position = "none",
    axis.text.x = element_text(angle = 90, hjust = 1))
ggsave("./doc/bab_graph_dist_freq.png")

# graph distribution of day vs overnight trips  -----
# NOTE: geom_density() scales each group separately so its area equals 1, the plot shows relative shape rather than raw sample size (n)

# by distance----------
d3 %>%
  filter(!is.na(Distance), !is.na(trip_type)) %>%
  ggplot(aes(x = Distance, fill = trip_type)) +
  geom_density(alpha = 0.5) +
  # Try log10 scale to clearly see the two peaks (coastal locals vs. inland travelers)
  scale_x_log10() +
  labs(
    title = "Distribution of Travel Distance By Trip Type (Log Scale)",
    x = "Distance (km, log10 scale)",
    y = "Density"
  ) +
    scale_fill_viridis_d(option = "mako", begin = 0.3, end = 0.7, direction = -1) +
  theme_minimal()

ggsave("./doc/bab_graph_dist_type_density_log.png", width = 12, height = 10, units = "in", dpi = 300, bg = "white")


d3 %>%
  filter(!is.na(Distance), !is.na(trip_type)) %>%
  ggplot(aes(x = Distance, fill = trip_type)) +
  geom_density(alpha = 0.5) +
  labs(
    title = "Distribution of Travel Distance By Trip Type",
    x = "Distance (km)",
    y = "Density"
  ) +
    scale_fill_viridis_d(option = "mako", begin = 0.3, end = 0.7, direction = -1) +
  theme_minimal()

ggsave("./doc/bab_graph_dist_type_density.png", width = 12, height = 10, units = "in", dpi = 300, bg = "white")

# by frequency----------
d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  ggplot(aes(x = Distance, fill = Frequency)) +
  geom_density(alpha = 0.5) +
  # Try log10 scale to clearly see the two peaks (coastal locals vs. inland travelers)
  scale_x_log10() +
  labs(
    title = "Distribution of Travel Distance By Frequency (Log Scale)",
    x = "Distance (km, log10 scale)",
    y = "Density"
  ) +
  scale_fill_viridis_d(option = "mako", begin = 0.3, end = 0.7, direction = -1) +
  theme_minimal()
ggsave("./doc/fig_dist_freq_density_log.png", width = 12, height = 10, units = "in", dpi = 300, bg = "white")

d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  ggplot(aes(x = Distance, fill = Frequency)) +
  geom_density(alpha = 0.5) +
  labs(
    title = "Distribution of Travel Distance By Frequency",
    x = "Distance (km)",
    y = "Density"
  ) +
  scale_fill_viridis_d(option = "mako", begin = 0.3, end = 0.7, direction = -1) +
  theme_minimal()

ggsave("./doc/bab_graph_freq_dist_density.png", width = 12, height = 10, units = "in", dpi = 300, bg = "white")


# 1. Table of sample sizes (n) across candidate distance cutoffs
cutoffs <- c(0, 10, 15, 20, 30, 50, 75, 100, 150, 250)

d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  mutate(dist_bin = cut(Distance, breaks = cutoffs, include.lowest = TRUE)) %>%
  count(dist_bin, Frequency) %>%
  pivot_wider(names_from = Frequency, values_from = n, values_fill = 0) %>%
  mutate(total_n = rowSums(across(where(is.numeric))))


# 2. Plot exact cumulative counts (how many people remain at or beyond X km)
# wherever your Several times per week line crosses below ~30 is the exact distance where your power to compare all five Frequency levels starts breaking down. ~ 50km
d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  arrange(desc(Distance)) %>%
  group_by(Frequency) %>%
  mutate(n_remaining = row_number()) %>%
  ggplot(aes(x = Distance, y = n_remaining, color = Frequency)) +
  geom_line(linewidth = 1) +
  geom_hline(yintercept = 30, linetype = "dashed", color = "red") + # common min cell-size rule of thumb
  scale_color_viridis_d(option = "mako", begin = 0.2, end = 0.9, direction = -1) +
  labs(
    title = "Remaining Sample Size by Distance Cutoff",
    subtitle = "Dashed red line = n = 30",
    x = "Minimum Distance (km)",
    y = "Number of Respondents (>= Distance)"
  ) +
  theme_minimal()

ggsave("./doc/bab_graph_freq_dist_sample_sz.png", width = 12, height = 10, units = "in", dpi = 300, bg = "white")

# conditional inference tree -----
# Filter NAs and ensure Frequency is an ordered factor
d_tree <- d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  mutate(Frequency = factor(Frequency, ordered = TRUE))

# Fit conditional inference tree (minbucket prevents tiny, underpowered splits)
ct <- ctree(Frequency ~ Distance, data = d_tree, control = ctree_control(minbucket = 30))

# Print exact cutoffs
print(ct)

# View in RStudio plot pane
plot(ct)

# Save using png() + dev.off() (not ggsave)
png("./doc/bab_graph_freq_dist_cart.png", width = 12, height = 8, units = "in", res = 300, bg = "white")
# plot(ct)
# dev.off()


# elbow breaks ------
d_seg <- d3 %>%
  filter(!is.na(Distance), !is.na(Frequency)) %>%
  mutate(freq_num = as.numeric(Frequency))

# 1. Fit a simple base linear model
m_base <- lm(freq_num ~ Distance, data = d_seg)

# 2. Estimate 2 breakpoints (seed psi with rough guesses like 20 and 75 km)
m_seg <- segmented(m_base, seg.Z = ~Distance, psi = c(20, 75))

# View exact breakpoints, standard errors, and slopes in each zone
summary(m_seg)
confint(m_seg) # 95% CIs for each cutoff

# View in RStudio plot pane
plot(m_seg, ylim = c(1, 5), xlab = "Distance (km)", ylab = "Visit Freq (1=Weekly, 5=<Yearly)")

# Save 
png("./doc/bab_graph_freq_dist_piecewise.png", width = 10, height = 7, units = "in", res = 300, bg = "white")
# dev.off()
