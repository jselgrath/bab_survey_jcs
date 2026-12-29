# California Ocean Access: Benefits and Barriers (bab)
# Jennifer Selgrath 
# California Marine Sanctuary Foundation

# Goal: graph mean time people traveled to ocean

# ----------------------------------------------------------
# Load libraries ------
library(tidyverse)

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
    visit_freq = factor(
      QActual_Time,
      levels = c(
        "Several times per week",
        "Several times per month",
        "Once every couple months",
        "Once a year",
        "Less than once a year")))


# summarize
travel_summary <- d3 %>%
  filter(!is.na(trip_type), !is.na(visit_freq), !is.na(transport_time)) %>%
  count(trip_type, visit_freq, transport_time, name = "n") %>%
  group_by(trip_type, visit_freq) %>%
  mutate(
    total_group = sum(n),
    pct = round(n / total_group * 100, 1)
  ) %>%
  ungroup()%>%
  glimpse()

travel_summary

# wide summary 
travel_summary_wide <- travel_summary %>%
  select(trip_type, visit_freq, total_group, transport_time, pct) %>%
  pivot_wider(
    names_from = transport_time,
    values_from = pct,
    values_fill = 0
  )%>%
  glimpse()

travel_summary_wide

# graph ----
ggplot(travel_summary, aes(x = visit_freq, y = pct, fill = transport_time)) +
  geom_col(position = position_dodge(preserve = "single")) +
  facet_wrap(~ trip_type) +
  scale_fill_brewer(palette = "YlGnBu", name = "Travel Time") +
  labs(
    title = "Travel Time by Visit Frequency and Trip Type",
    x = "Visit Frequency",
    y = "Percent of Respondents (%)"
  ) +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 35, hjust = 1))


# Chi-square test: Travel Time vs. Trip Type (Day vs. Overnight)
#contingency table
tbl_trip_time <- d3 %>%
  filter(!is.na(trip_type), !is.na(transport_time)) %>%
  { table(.$trip_type, .$transport_time) }

tbl_trip_time

# Run chi-square test
chi_trip_time <- chisq.test(tbl_trip_time)
chi_trip_time

# Standardized residuals (values > |2| show which specific cells drive the difference)
round(chi_trip_time$stdres, 2)


# Relationship between Travel Time and Visit Frequency ------------
tbl_freq_time <- d3 %>%
  filter(!is.na(visit_freq), !is.na(transport_time)) %>%
  { table(.$visit_freq, .$transport_time) }

tbl_freq_time

chi_freq_time <- chisq.test(tbl_freq_time)
chi_freq_time
fisher.test(tbl_freq_time, simulate.p.value = TRUE, B = 10000)
