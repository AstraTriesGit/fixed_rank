# st_predict.R ================================================================
# Convert spatiotemporal dataset to STIDF
# Specify basis functions
# Run FRK
# visualise predictions + stderrs
# =============================================================================
library(sf)
library(dplyr)
library(tidyr)
library(purrr)
library(spacetime)
library(FRK)
library(sp)
library(ggplot2)
library(RColorBrewer)
library(maps)

start_time <- Sys.time()
cgwb <- read_sf("data/gpkg/CGWB_seasonal.gpkg")
end_time <- Sys.time()
# SITREP: It takes the order of minutes to read this file. Fml
end_time - start_time
# but caching sure makes a difference, lol (?)

# remove the Andaman and Nicobar Islands
# remove EVERYTHING
cgwb <- cgwb %>%
  filter(state != "Andaman & Nicobar") %>%
  select(
    station_code, pseudo_timestamp, reading, reading_log
  )
  # SITREP: Are we being fr here?

# create STIDF here itself without the workaround
sp_geom <- as(st_geometry(cgwb), "Spatial")
time_vec <- cgwb$pseudo_timestamp
attr_data <- st_drop_geometry(cgwb)

# is this right? Any ordering bs that is bound to arise?
stidf_obj <- STIDF(sp_geom, time_vec, attr_data)
summary(stidf_obj$reading_log)
stidf_obj <- stidf_obj[!is.na(stidf_obj$reading_log), ] # prob does nothing

# ST-grid creation
BAUs <- auto_BAUs(
  manifold = STplane(),
  type = "grid",
  data = stidf_obj,
  cellsize = c(50000, 50000, 1), # BAU cell size
  nonconvex_hull = TRUE,
  tunit = "days",
  convex = -0.02
) # time unit is "days"
plot(as(BAUs[, 1], "SpatialPixels")) # plot pixel BAUs
plot(SpatialPoints(stidf_obj), add = TRUE, col = "red") # plot data points
# cellsize = c(50000, 50000, 1) gives 137k BAUs
# stick to 137k grid for now and only gradually make it finer

# spatial basis functions
G_spatial <- auto_basis(
  manifold = plane(), # fns on plane
  data = as(stidf_obj, "Spatial"), # project
  nres = 2,
  type = "bisquare",
  regular = 0
) # irregular

# temporal basis functions
t_grid <- matrix(seq(min(BAUs@time), max(BAUs@time), length.out = 20))
G_temporal <- local_basis(
  manifold = real_line(), # fns on R1
  type = "bisquare",
  loc = t_grid,
  scale = rep(2, 20)
) # aperture par.

G <- TensorP(G_spatial, G_temporal) # tensor product

# basis function viz
show_basis(G_spatial) +
  xlab("Northing (m)") +
  ylab("Easting (m)") +
  coord_fixed()
ggsave("plots/spatial_basis_functions.png", dpi = 150)
show_basis(G_temporal) + xlab("t (days)") + ylab(expression(varphi(t)))
ggsave("plots/temporal_basis_functions.png", dpi = 150)

# fine-scale var
BAUs$fs <- 1

# measurement error (replace this with variogram OLS)
stidf_obj$std <- sqrt(0.049)

f <- reading_log ~ 1

# hotbed
start_time <- Sys.time()
S <- FRK(
  f = f,
  data = list(stidf_obj), # (list of) data
  basis = G,
  BAUs = BAUs,
  n_EM = 3, # max. no. of EM iterations: figure this out
  tol = 0.01
) # tol. on change in log-likelihood
end_time <- Sys.time()
# 2.5 hours, baby.
# 20 mins if you choose bisquare basis functions tho

# fill up the grid with predictions
grid_BAUs <- predict(S)
# runs out of memory trying to predict on exp basis functions

# dataviz
grid_BAUs@sp <- SpatialPoints(grid_BAUs@sp) # convert to Spatial points object
gridded(grid_BAUs@sp) <- TRUE # and assert that it is gridded
colour_regions <- (brewer.pal(11, "Spectral") %>% # construct spectral brewer palette
  colorRampPalette())(16) %>% # at 16 levels
  rev() # reverse direction


# grid_BAUs$mu_trunc <- pmin(pmax(grid_BAUs$mu,68),105) # nonsense in our case
grid_BAUs$mu_transformed <- exp(grid_BAUs$mu)
stplot(
  grid_BAUs[, c(4, 9, 14, 19, 24, 29), "mu_transformed"], # plot the FRK predictor
  main = "Predictions (degrees Fahrenheit)", # title
  layout = c(3, 2), # trellis layout
  col.regions = colour_regions, # color scale
  #  xlim=c(-100,-80),ylim=c(32,46),                    # axes limits
  aspect = 1
) # fixed aspect ratio

grid_BAUs$se <- (sqrt(grid_BAUs$var))
stplot(
  grid_BAUs[, c(4, 9, 14, 19, 24, 29), "se"], # plot the FRK predictor
  main = "Prediction std. errors (degrees Fahrenheit)", # title
  layout = c(3, 2), # trellis layout
  col.regions = colour_regions, # color scale
  #  xlim=c(-100,-80),ylim=c(32,46),                    # axes limits
  aspect = 1
) # fixed aspect ratio

# saving this in case
saveRDS(grid_BAUs, file = "data/prediction_stfdf.rds")
