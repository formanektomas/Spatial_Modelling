#-------------------------------------------------------------------------------
library(tidyverse)
library(mapview)
mapview::mapviewOptions(basemaps = "OpenStreetMap")
library(sf)
library(gstat)
library(spdep)
library(spatialreg)
#-------------------------------------------------------------------------------
# We want to explain the price of a property advertised on AirBnb as a function
# of some of its characteristics, such as the number of people it accommodates, 
# and how many bathrooms, bedrooms and beds it features. 
# location: San Diego, Pacific Beach

SD <- st_read(here::here("data", "SanDiegoAirbnb.gpkg"))

mapview::mapview(SD[,"price"])
mapview::mapview(SD[,"log_price"])
#

#-------------------------------------------------------------------------------
# OLS-based estimation

m1 <- lm(log_price ~ accommodates + bathrooms + bedrooms + beds, SD)
summary(m1)

#-------------------------------------------------------------------------------

# diagnostics

knns <- knearneigh(SD, k=10) # returns 10 nearest neighbors
nb.knn <- knn2nb(knns, sym = T) # converts object into neighbours list
W.matrix <- nb2listw(nb.knn) # calculates spatial weights

spdep::lm.RStests(m1,listw = W.matrix, test=c("RSlag", "RSerr", "adjRSlag", "adjRSerr"))

#-------------------------------------------------------------------------------

# SAR 

sp.m1 <- lagsarlm(log_price ~ accommodates + bathrooms + bedrooms + beds,
                        data=SD, W.matrix)

summary(sp.m1)
PseudoRsq1 <- (cor(sp.m1[["fitted.values"]],SD$log_price)^2)
PseudoRsq1

imp.sp.m1 <- impacts(sp.m1, listw= W.matrix, R=100)
summary(imp.sp.m1, zstats=T, short=T)

#-------------------------------------------------------------------------------


# SAC model

sp.m2 <- spatialreg::sacsarlm(log_price ~ accommodates 
                              + bathrooms + bedrooms + beds,
                  data=SD, W.matrix, type="sac",method = "eigen")
summary(sp.m2)
# given the p-value of the SER element, SAR specification is likely sufficient
PseudoRsq2 <- (cor(sp.m2[["fitted.values"]],SD$log_price)^2)
PseudoRsq2

imp.sp.m2 <- impacts(sp.m2, listw= W.matrix, R=100)
summary(imp.sp.m2, zstats=T, short=T)

#-------------------------------------------------------------------------------

# SER

sp.m3 <- errorsarlm(log_price ~ accommodates + bathrooms + bedrooms + beds,
                  data=SD, W.matrix)

summary(sp.m3)
PseudoRsq3 <- (cor(sp.m3[["fitted.values"]],SD$log_price)^2)
PseudoRsq3

#-------------------------------------------------------------------------------
