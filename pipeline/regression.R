# =============================================================================
# Conduct a linear regression to de-mean the data, duh
# How contentious. How dare you assume a linear model does the trick? Wtf.
# =============================================================================

library(sf)
library(stargazer)

cgwb <- read_sf("data/gpkg/CGWB.gpkg")


# basic ass placeholder regression
lm_model <- lm(reading_log ~ timestamp, data = cgwb)
summary(lm_model)
cgwb$reading_res <- residuals(lm_model)

# collect for paper
stargazer::stargazer(lm_model)
