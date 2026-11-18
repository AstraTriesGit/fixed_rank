# =============================================================================
# Conduct a linear regression to de-mean the data, duh
# How contentious. How dare you assume a linear model does the trick? Wtf.
# =============================================================================

library(sf)
library(stargazer)
library(dplyr)
library(ggplot2)
library(gstat)
library(units)


cgwb <- read_sf("data/gpkg/CGWB.gpkg")


# basic ass placeholder regression
lm_model <- lm(reading_log ~ timestamp, data = cgwb)
summary(lm_model)
cgwb$reading_res <- residuals(lm_model)

# collect for paper
stargazer::stargazer(lm_model)


# =============================================================================
# Estimate sigma2_eps, sigma2_xi, matrix parameters K_t, H_{t+1} and U_{t+1} for model dynamics
# Note the order of the parameters, as it must be carried out in that order!

# Estimate sigma^2_epsilon with robust variogram with gstat
# =============================================================================
# this is purely spatial.
# Should I update it every step? Because otherwise fixing one is contentious
t0 <- min(cgwb$timestamp)
cgwb_t0 <- cgwb %>%
  filter(timestamp == t0) # 505 obs

cgwb_t0_sp <- as(cgwb_t0, "Spatial")
sp_var <- variogram(
  reading_res ~ 1,
  cgwb_t0_sp,
  cressie = TRUE,
  width = 10000,
  cutoff = 50000
)

# get the intercept
variogram_ols <- lm(gamma ~ dist, data = sp_var)
summary(variogram_ols)

# plot
plot(sp_var$dist, sp_var$gamma)
abline(a = variogram_ols$coefficients[1], b = variogram_ols$coefficients[2])

# and hence...
sigma_hat_2_epsilon <- coef(variogram_ols)[1]
plot(sp_var)

# =============================================================================
# Estimate sigma^2_xi from the variogram output itself
# =============================================================================
sigma_hat_2_xi <- sp_var$gamma[1] # ?

# =============================================================================
# K(ovariance) matrix params K_t
# =============================================================================
# select M time-invariant bin centres
set.seed(69)

# M = 1000, without any care for spatial representation?
# probably contentious, change later
stations <- cgwb %>%
  select(station_code, geom) %>%
  distinct(station_code, .keep_all = TRUE)
bin_centres <- stations %>%
  slice_sample(n = 1000, replace = FALSE)

# little sanity check to see that we got 1k stations with some semblance of representation
sum(st_is_empty(bin_centres))
ggplot(data = bin_centres) +
  geom_sf()

# make the entire weights matrix (10 km bins for now)
bin_length <- set_units(10000, m)
distance_matrix <- st_distance(bin_centres)
distance_matrix <- drop_units(distance_matrix)
weights <- as.numeric(distance_matrix <= bin_length)
dim(weights) <- dim(distance_matrix)
# Set diag(weights) <- 0 if you don't want a point to be a neighbor of itself
sum(weights)

vignette("units",package = "units")

png("plots/weights.png", width = 2000, height = 2000, units = "px")
plot(weights, main = "Weights")
dev.off()

library(FRK)
vignette("FRK_intro", package = "FRK")

GridBAU_bins <- auto_BAUs(manifold = plane(),
cellsize = c(10000, 10000),
type = "grid",
data = as(bin_centres, "Spatial"), 
convex = -0.05,
nonconvex_hull = FALSE
)

plot(GridBAU)
# with bin_centres you get 65721 BAUs
# with stations there are 70k BAUs. Are we just lucky or what.

sbf <- auto_basis(
  manifold = plane(),
  data = as(stations, "Spatial"),
  nres = 3,
  type = "Gaussian",
  regular = 1
)

sbf_bin_centres <- auto_basis(
  manifold = plane(),
  data = as(bin_centres, "Spatial"),
  nres = 2,
  type = "Gaussian",
  regular = 1
)

sbf
show_basis(sbf_bin_centres) + coord_fixed()
