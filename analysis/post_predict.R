library(sp)
library(spacetime)
library(RColorBrewer)
library(dplyr)
library(ggplot2)
library(gganimate)

grid_BAUs <- readRDS("data/prediction_stfdf.rds")

colour_regions <- (brewer.pal(11, "Spectral") %>% # construct spectral brewer palette
  colorRampPalette())(16) %>% # at 16 levels
  rev() # reverse direction

stplot(
  grid_BAUs[, c(96, 97), "se"], # plot the FRK predictor
  main = "Predictions (degrees Fahrenheit)", # title
  layout = c(2, 1), # trellis layout
  col.regions = colour_regions, # color scale
  #  xlim=c(-100,-80),ylim=c(32,46),                    # axes limits
  aspect = 1
) # fixed aspect ratio


df_long <- as.data.frame(grid_BAUs)
# Note: Coordinate columns match your sp object (e.g., 'lon', 'lat' or 'coords.x1', 'coords.x2')
# Time column defaults to 'time'

# 3. Build the animated plot
p <- ggplot(df_long, aes(x = coords.x1, y = coords.x2, fill = se)) +
  geom_tile(alpha = 0.85) +
  scale_color_viridis_c(option = "viridis") +
  theme_minimal() +
  labs(
    title = "Spatiotemporal Process — Date: {frame_time}",
    x = "Longitude",
    y = "Latitude",
    fill = "Temp (°C)",
  ) +
  transition_time(time) +
  ease_aes("linear")

# 4. Render and save
anim <- animate(
  p,
  nframes = 60,
  fps = 3,
  width = 700,
  height = 500,
  renderer = gifski_renderer()
)
# anim_save("plots/spatiotemporal_process.mp4", animation = anim)

anim
anim_save("plots/spatiotemporal_process_se.gif", animation = anim)
