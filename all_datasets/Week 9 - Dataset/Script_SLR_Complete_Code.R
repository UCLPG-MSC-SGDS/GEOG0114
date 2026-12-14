# clear out all objects and memory in R 
rm(list = ls())
gc()

setwd("/Users/anwar/Documents/GEOG0114/Week 9 - Dataset")

# Load packages using library() function
library("sf")
library("tmap")
library("spdep")
library("sp")
library("spatialreg")

# Use read.csv() to import 
datafile <- read.csv(file = "London LSOA 2015 data.csv", 
  header = TRUE, sep = ",")

# Use read_sf() function to load shape file 
LSOAshp <- read_sf("London LSOA Areas.shp")
BOROUGHshp <- read_sf("London Borough Areas.shp")

# Merge datafile to LSOAshp uniquely by using "LSOACODE column
spatialdatafile <- merge(LSOAshp, datafile, 
  by.x = "LSOACODE", by.y = "LSOACODE")

# lm() performs the linear regression
modelMLR <- lm(
  log10(AVEPRICE) ~ log10(AVEINCOME) + log10(IMDSCORE) + log10(PTAINDEX),
  data = spatialdatafile
)

options(scipen = 7)
summary(modelMLR)

spatialdatafile$RESIDUALS <- modelMLR$residuals
summary(spatialdatafile$RESIDUALS)
hist(spatialdatafile$RESIDUALS)

# PREPARE DATASET FOR LOCAL MORAN'S I TEST ON RESIDUALS
#generate unique number for each row
spatialdatafile$ROWNUM <- 1:nrow(spatialdatafile)
# We need to coerce the sf spatialdatafile object into a new sp object
spatialdatafile_2.0 <- as(spatialdatafile, "Spatial")
# Create spatial weights matrix for areas
Weights <- poly2nb(spatialdatafile_2.0, row.names = spatialdatafile_2.0$ROWNUM)
WeightsMatrix <- nb2mat(Weights, style='B')
Residual_WeightMatrix <- mat2listw(WeightsMatrix , style='W')
# This performs the Moran's I test on the residuals from the linear regression model (modelMLR object)
lm.morantest(modelMLR, Residual_WeightMatrix, alternative="two.sided")

# Model SLY
modelSLY <- lagsarlm(
  log10(AVEPRICE) ~ log10(AVEINCOME) + log10(IMDSCORE) + log10(PTAINDEX),
  data = spatialdatafile_2.0, Residual_WeightMatrix
)

# USE SUMMARY TO GET RHO COEFFICIENT, log-likelihood ratio test's p-value and the AIC
summary(modelSLY)

# This performs the Moran's I test on the residuals from the spatial linear regression model lagged on Y
spatialdatafile$RESID_SLY <- modelSLY$residuals
moran.mc(spatialdatafile$RESID_SLY, 
  Residual_WeightMatrix, 1000, zero.policy = T)

# Interpretation of results using impacts
# impacts
Weights_2.0 <- as(Residual_WeightMatrix, "CsparseMatrix")
trMC <- trW(Weights_2.0, type="MC")
summary(impacts(modelSLY, tr = trMC, R=100), zstats=TRUE)

# SPATIAL REGRESSION MODEL LAG-X
modelSLX <- lmSLX(
  log10(AVEPRICE) ~ log10(IMDSCORE) + log10(AVEINCOME) + log10(PTAINDEX), 
  data = spatialdatafile_2.0, Residual_WeightMatrix)

# REPORT RESULTS - WE INTERPRET THIS TABLE
summary(modelSLX)
AIC(modelSLX)

# DIRECT EFFECTS ARE X; INDIRECT IS THETAs 
IMPACTS_SLX <- impacts(modelSLX)
summary(IMPACTS_SLX)

# This performs the Moran's I test on the residuals from the spatial linear regression model lagged on X
spatialdatafile$RESID_SLX <- modelSLX$residuals
# use Moran's I test using moran.mc() function
moran.mc(spatialdatafile$RESID_SLX, Residual_WeightMatrix, 
  1000, zero.policy = T)

# SPATIAL DURBIN MODEL LAG-XY
modelSLXY <- lagsarlm(
  log10(AVEPRICE) ~ log10(IMDSCORE) + log10(AVEINCOME) + log10(PTAINDEX),
  data = spatialdatafile_2.0, listw = Residual_WeightMatrix,
  Durbin = TRUE
)
summary(modelSLXY)

# Rho: 0.69064

IMPACTS_SLXY <- impacts(modelSLXY, tr = trMC, R = 100)
summary(IMPACTS_SLXY, zstats = TRUE)

# This performs the Moran's I test on the residuals from the spatial linear regression model lagged on XY
spatialdatafile$RESID_SLXY <- modelSLXY$residuals
# use Moran's I test using moran.mc() function
moran.mc(spatialdatafile$RESID_SLXY, Residual_WeightMatrix, 
  1000, zero.policy = T)

# SPATIAL ERROR REGRESSION MODEL
modelSER <- errorsarlm(
  log10(AVEPRICE) ~ log10(IMDSCORE) + log10(AVEINCOME) + log10(PTAINDEX), 
  data = spatialdatafile_2.0, Residual_WeightMatrix)

# No need for impacts() on error model

# Report results with summary()
# We are interested in the rho-coefficient, log-likelihood ratio test's p-value and the AIC
summary(modelSER)
spatialdatafile$RESID_SER <- modelSER$residuals
moran.mc(spatialdatafile$RESID_SER, Residual_WeightMatrix, 
  1000, zero.policy = T)