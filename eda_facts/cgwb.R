# cgwb.R ======================================================================
# Establish numeric facts about the CGWB dataset
# Do a seasonal aggregation of the data
# Visualisations: histograms, observations/mth, sparseness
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
india_area_sqkm <- 3287263

# date conversion
# depth filter, choose carefully after consultation with prof
# log transform
# remove infinite log values

# do seasonal encoding as follows:
# Feb-May = Premonsoon [2,5]
# Jun-Sep = Monsoon [6,9]
# Oct-Jan = Postmonsoon [10, 12] \union [1]
# convert seasons to integer, locate on time axis
cgwb <- cgwb %>%
  filter(!is.na(reading)) %>%
  mutate(timestamp = ym(timestamp),
         reading = abs(reading)) %>%
  filter(reading < 200) %>%
  mutate(reading_log = log(reading)) %>%
  filter(is.finite(reading_log)) %>%
  mutate(
    mth = month(timestamp),
    yr = year(timestamp),
    season = case_when(
      mth >= 2 & mth <= 5 ~ "Premonsoon",
      mth >= 6 & mth <= 9 ~ "Monsoon",
      .default = "Postmonsoon"
    ),
    season_int = case_when(
      season == "Premonsoon" ~ 0,
      season == "Monsoon" ~ 1,
      .default = 2
    ),
    timeseq_int = ((yr - 1994) * 3) + season_int
  )
summary(cgwb)

# aggregate over timeseq_int and note how much was done
cgwb_seasonal <- cgwb %>%
  group_by(station_code, timeseq_int) %>%
  summarise(
    count = n(),
    reading = mean(reading),
    reading_log = mean(reading_log),
    .groups = "drop"
  )
summary(cgwb_seasonal)
nrow(distinct(cgwb_seasonal, station_code, timeseq_int))

# rejoin results (or is this needed? Let it be for now.)
cgwb_joined <- cgwb_seasonal %>%
  left_join(cgwb, multiple = "first", join_by(station_code, timeseq_int)) %>% # works cos everything else is qualitative data
  select(-reading.y, -reading_log.y) %>%
  rename(reading = reading.x,
    reading_log = reading_log.x)
summary(cgwb_joined)

# table stats
mean(cgwb_joined$reading_log)
sd(cgwb_joined$reading_log) # lesser than the overall dataset (1.005 > 1.0198)

# hist plot of resulting dataset
ggplot(cgwb_joined, aes(reading)) +
  geom_histogram(bins = 70) +
  xlab("GWL") +
  ylab("Frequency")
ggsave("plots/GWL_values.png", dpi = 150)

# hist plot of log-transformed dataset
ggplot(cgwb_joined, aes(reading_log)) +
  geom_histogram(bins = 70) +
  xlab("ln(GWL)") +
  ylab("Frequency")
ggsave("plots/GWL_log_values.png", dpi = 150)

station_count <- as.numeric(cgwb %>% summarise(n_unique = n_distinct(station_code))) # 25680
well_density <- station_count / india_area_sqkm # 0.007811

# create pseudo-timestamps out of timeseq with (t=0) -> "1994-01-01", delta_t = 1 day 
# seasonal_timestamp convention: Premonsoon=Feb, Monsoon=June, Postmonsoon=October
cgwb_joined <- cgwb_joined %>%
  mutate(
    pseudo_timestamp = as.Date("1994-01-01") + timeseq_int,
    seasonal_timestamp = case_when(
      timeseq_int %% 3 == 0 ~ as.POSIXct(paste0(year(timestamp), "-02-01")),
      timeseq_int %% 3 == 1 ~ as.POSIXct(paste0(year(timestamp), "-06-01")),
      .default = as.POSIXct(paste0(year(timestamp), "-10-01")),
    ),
  )

# Observation count per month
# line plot of time series
per_month_count <- cgwb_joined %>%
  group_by(seasonal_timestamp) %>%
  summarise(n = n())
png("plots/observations_per_month_fake.png",
    width = 1920, height = 1080, units = "px")
base::plot(per_month_count, type = "l")
dev.off()

# sparseness plot
cgwb_sparseness_summary <- cgwb_joined %>%
  arrange(seasonal_timestamp) %>%
  mutate(
    location_id = factor(station_code, levels = rev(unique(station_code)))
  ) %>%
  group_by(location_id, seasonal_timestamp) %>%
  summarise(has_data = TRUE, .groups = 'drop') %>%
  complete(location_id, seasonal_timestamp, fill = list(has_data = FALSE))

ggplot(
  cgwb_sparseness_summary,
  aes(x = seasonal_timestamp, y = location_id, fill = has_data)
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
ggsave("plots/sparseness_plot.png", dpi = 150)

# sparseness percentage
nrow(cgwb_joined) / nrow(cgwb_sparseness_summary) # 0.3514904

# season-aggregated data is ready
write_csv(cgwb_joined, "data/CGWB_post_cgwb_seasonal.csv")
