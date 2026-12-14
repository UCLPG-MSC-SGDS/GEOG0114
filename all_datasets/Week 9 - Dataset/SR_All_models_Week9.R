
setwd("/Users/anwar/Documents/GEOG0114/Week 9 - Dataset")

# Load packages using library() function
library("sf")
library("tmap")
library("spdep")
library("sp")
library("spatialreg")

# Use read.csv() to import 
datafile <- read.csv(file = "London LSOA 2015 data.csv", header = TRUE, sep = ",")

# Use read_sf() function to load shape file 
LSOAshp <- read_sf("London LSOA Areas.shp")
BOROUGHshp <- read_sf("London Borough Areas.shp")

# Generate an empty map
tm_shape(LSOAshp) + 
    tm_polygons() +
tm_shape(BOROUGHshp) + 
    tm_polygons(fill_alpha = 0, col = "black") +
tm_compass(position = c("right", "top")) + 
tm_scalebar(position = c("left", "bottom"))

# Merge datafile to LSOAshp uniquely by using "LSOACODE column
spatialdatafile <- merge(LSOAshp, datafile, by.x = "LSOACODE", by.y = "LSOACODE")

# lm() function builds a regression model and stores model output into the object 'modelMLR'
modelMLR <- lm(
  log10(AVEPRICE) ~ log10(AVEINCOME) + log10(IMDSCORE) + log10(PTAINDEX), 
  data = spatialdatafile)

# summary() calls report the output stored in object 'modelMLR'
options(scipen = 7)
summary(modelMLR)

# DIAGNOSTICS OF RESIDUALS
# Extract residuals from "modelLMR" object and dump into "spatialdatafile" and call the column "RESIDUALS"
spatialdatafile$RESIDUALS <- modelMLR$residuals
# Reporting basic summary measures to have an idea of its distribution before plotting them on map
summary(spatialdatafile$RESIDUALS)
hist(spatialdatafile$RESIDUALS)

# plot the residuals
tm_shape(spatialdatafile) + 
    tm_polygons(fill = "RESIDUALS", 
        col_alpha = 0.1, 
        fill.scale = tm_scale_continuous(midpoint = 0, values = "-brewer.rd_bu"),
        fill.legend = tm_legend(
          frame = FALSE, 
          orientation = "landscape",
          position = tm_pos_out("center", "bottom", pos.h = "center"))) +
tm_shape(BOROUGHshp) + tm_polygons(fill_alpha = 0, col = "black") +
    tm_text("BOROUGHN", size = "AREA") +
    tm_compass(position = c("right", "top")) +
    tm_scalebar(position = c("left", "bottom")) +
    tm_layout(frame = FALSE)

# PREPARE DATASET FOR LOCAL MORAN'S I TEST ON RESIDUALS
#generate unique number for each row
spatialdatafile$ROWNUM <- 1:nrow(spatialdatafile)
# We need to coerce the sf spatialdatafile object into a new sp object
spatialdatafile_2.0 <- as(spatialdatafile, "Spatial")
# Create spatial weights matrix for areas
Weights <- poly2nb(spatialdatafile_2.0, row.names = spatialdatafile_2.0$ROWNUM)
WeightsMatrix <- nb2mat(Weights, style='B')
Residual_WeightMatrix <- mat2listw(WeightsMatrix , style='W')
# Run the test on the regression model output object "modelMLR" using lm.morantest()
lm.morantest(modelMLR, Residual_WeightMatrix, alternative="two.sided")

# SPATIAL REGRESSION MODEL LAG-Y
# Fit model using lagsarlm()
# reuse spatial weight matrix created earlier as an object called "Residual_WeighMatrix" 
modelSLY <- lagsarlm(
  log10(AVEPRICE) ~ log10(IMDSCORE) + log10(AVEINCOME) + log10(PTAINDEX), 
  data = spatialdatafile_2.0, Residual_WeightMatrix)

# USE SUMMARY TO GET RHO COEFFICIENT, log-likelihood ratio test's p-value and the AIC
summary(modelSLY)

# ANOTHER DIAGNOSTIC TEST ON THE RESIDUALS FROM LAG-Y MODEL
# extract the residuals for modelSLY object and dump back to original sf spatialdatafile object
spatialdatafile$RESID_SLY <- modelSLY$residuals
# use Moran's I test using moran.mc() function
moran.mc(spatialdatafile$RESID_SLY, Residual_WeightMatrix, 1000, zero.policy = T)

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

spatialdatafile$RESID_SLX <- modelSLX$residuals
# use Moran's I test using moran.mc() function
moran.mc(spatialdatafile$RESID_SLX, Residual_WeightMatrix, 1000, zero.policy = T)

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

spatialdatafile$RESID_SLXY <- modelSLXY$residuals
# use Moran's I test using moran.mc() function
moran.mc(spatialdatafile$RESID_SLXY, Residual_WeightMatrix, 1000, zero.policy = T)

# SPATIAL ERROR REGRESSION MODEL
modelSER <- errorsarlm(
  log10(AVEPRICE) ~ log10(IMDSCORE) + log10(AVEINCOME) + log10(PTAINDEX), 
  data = spatialdatafile_2.0, Residual_WeightMatrix)

# Report results with summary()
# We are interested in the rho-coefficient, log-likelihood ratio test's p-value and the AIC
summary(modelSER)
spatialdatafile$RESID_SER <- modelSER$residuals
moran.mc(spatialdatafile$RESID_SER, Residual_WeightMatrix, 1000, zero.policy = T)