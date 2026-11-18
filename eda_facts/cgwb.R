# =============================================================================
# Feed inputs to THESIS. and section 2 of the paper.
# Establish numeric facts about the CGWB dataset.
# =============================================================================
library(readr)
library(lubridate)
library(dplyr)
library(ggplot2)
library(forcats)
library(Rcpp)
library(tidyr)

cgwb <- read_csv("data/CGWB.csv")
india_population <- 1210854977
india_area_sqkm <- 3287240

# date conversion
# depth filter, choose carefully after consultation with prof
# log transform
# remove infinite log values
cgwb <- cgwb %>%
  filter(!is.na(reading)) %>%
  mutate(timestamp = ym(timestamp),
         reading = abs(reading)) %>%
  filter(reading < 200) %>%
  mutate(reading_log = log(reading)) %>%
  filter(is.finite(reading_log))
summary(cgwb)

# do seasonal encoding as follows:
# Feb-May = Premonsoon [2,5]
# Jun-Sep = Monsoon [6,9]
# Oct-Jan = Postmonsoon [10, 12] \union [1]
# aggregate over season+yr and note how much was done
# create artificial timestamps for better behaviour(?)
cgwb_further <- cgwb %>%
  mutate(
    mth = month(timestamp),
    yr = year(timestamp),
    season = case_when(
      mth >= 2 & mth <= 5 ~ "Premonsoon",
      mth >= 6 & mth <= 9 ~ "Monsoon",
      .default = "Postmonsoon"
    )) %>%
  group_by(station_code, season, yr) %>%
  summarise(count = n(),
    reading = mean(reading),
    reading_log = mean(reading_log), .groups = "drop")

summary(cgwb_further)
# rejoin results (or is this needed? Forget it for now.)
cgwb_joined <- cgwb_further %>%
  left_join(cgwb, multiple = "any") # works cos everything else is qualitative data

# table stats
mean(cgwb_further$reading_log)
sd(cgwb_further$reading_log) # lesser than the overall dataset (1.005 > 1.0198)

# hist plot of resulting dataset
p <- ggplot(cgwb_further, aes(reading)) +
  geom_histogram(bins = 70) +
  xlab("GWL") +
  ylab("Frequency")
p
# ggsave("plots/GWL_values.png", p, dpi = 150)

# hist plot of log-transformed dataset
p <- ggplot(cgwb_further, aes(reading_log)) +
  geom_histogram(bins = 70) +
  xlab("ln(GWL)") +
  ylab("Frequency")
p
# ggsave("plots/GWL_log_values.png", p, dpi = 150)

# find unique station count in the dataset
station_count <- as.numeric(cgwb %>% summarise(n_unique = n_distinct(station_code))) # 25680

# find well density
well_density <- station_count / india_area_sqkm # 0.007812025

# Observation count per month
# line plot of time series
# need to reconstruct this for aggregated...
cgwb_further <- cgwb_further %>%
  mutate(
    fake_timestamp = case_when(
      season == "Premonsoon" ~ as.POSIXct(paste0(yr, "-02-01")),
      season == "Monsoon" ~ as.POSIXct(paste0(yr, "-06-01")),
      .default = as.POSIXct(paste0(yr, "-10-01")),
    )
  )

per_month_count <- cgwb_further %>%
  group_by(fake_timestamp) %>%
  summarise(n = n())
png("plots/observations_per_month_fake.png",
    width = 1920, height = 1080, units = "px")
base::plot(per_month_count, type = "l")
dev.off()

# sparseness plot
cgwb_sparseness_summary <- cgwb_further %>%
  arrange(fake_timestamp) %>%
  mutate(
    location_id = factor(station_code, levels = rev(unique(station_code)))
  ) %>%
  group_by(location_id, fake_timestamp) %>%
  summarise(has_data = TRUE, .groups = 'drop') %>%
  complete(location_id, fake_timestamp, fill = list(has_data = FALSE))

ggplot(
  cgwb_sparseness_summary,
  aes(x = fake_timestamp, y = location_id, fill = has_data)
) +
  geom_tile() +
  scale_fill_manual(
    values = c("TRUE" = "steelblue", "FALSE" = "white"),
    labels = c("TRUE" = "Has data", "FALSE" = "No data"),
    name = "Data Available"
  ) +
  theme(
    axis.text.y = element_blank(),
    axis.line.y = element_blank(),
    axis.ticks.y = element_blank()
  )
# ggsave("plots/sparseness_plot.png", dpi = 150)

# sparseness percentage
nrow(cgwb_further) / nrow(cgwb_sparseness_summary)

write_csv(cgwb_further, "data/CGWB_post_cgwb_seasonal.csv")
