# EXTERNAL VARIABLES FOR WIND MODEL
# to be used in resonate WP4 framwork / post-storm inventory-based framework
# Vars needed: max 10a return windspeed (venäläinen 2017 rasters), soil type (mineral, coarse / mineral, fine / organic) and soil depth <30cm



library(sf)
library(raster)
library(data.table)
library(ggplot2)
library(mapview)
library(stars)


gf <- fread("data/gfdat_laststage_v0.1.csv")
ps <- fread("data/psdat_laststage_v0.1.csv")

gf <- gf[layer==1,]
ps <- ps[layer==1,]

gf_sf <- st_as_sf(gf, coords=c("longitude", "latitude"))
st_crs(gf_sf) <- "EPSG:3067"

ps_sf <- st_as_sf(ps, coords=c("x", "y"))
st_crs(ps_sf) <- "EPSG:3067"

# mapview(gf_sf)
# mapview(ps_sf)

#### WIND SPEED ####

# read wind speed dataset
ws_full <- read_stars("/appl/data/geo/ilmatiede/wind_speed/Wind_10y_return_level.tif")
mapview(ws_full)

# extract wspeed at plot locations
ps_wspeed = st_extract(ws_full, ps_sf)
gf_wspeed = st_extract(ws_full, gf_sf)

ps[, wspeed:=ps_wspeed$Wind_10y_return_level.tif]
gf[, wspeed:=gf_wspeed$Wind_10y_return_level.tif]


#### SOIL VARS ####
# susanne's soil types: 0 = mineral, coarse; 1= mineral, fine; 2 = organic/peat
# soil data should be directly available from the nfi itself 
nfi9<- data.table(read.delim2("/projappl/project_2000994/snow-wind-reanalysis/data/vmi9_kuv.dat", sep=" "))

table(nfi9$kuvio)

nfi_aoi <- nfi9[kuvio==1 & kaid%in%c(ps$kaid, gf$kaid)] #subset & only stand within which plot centre lies
nrow(nfi_aoi) #ok

## SOIL TYPE ##
# target: 0 = mineral, coarse; 1 = mineral, fine; 2 = organic

# paatyy
# should be 'principal site class'
#1 Forest on mineral soil
#2 Spruce mires
#3 Pine mires
# 4 Treeless peatland (open bogs and fens)
range(nfi_aoi$paatyy)
range(nfi9$paatyy, na.rm=T)
table(nfi9$paatyy)

nfi_aoi[, soil_minorg:=ifelse(paatyy==1, "mineral", "organic")]


names(nfi9)
# raekoko = grain size?
table(nfi9$raekoko)
# suvanto2019:3: fine = up to fine sands. nfi9manual:27: keskiraekoko: 0 = organic or rocky, 1 = up to fine sand, 2&3 coarser --> only 1 fine according to susanne's definition
nfi_aoi[, grainsize:=ifelse(raekoko==1, "fine", "coarse")]
table(nfi_aoi$grainsize)

nfi_aoi[, soiltype:=ifelse(soil_minorg=="organic", 2, ifelse(soil_minorg=="mineral" & grainsize=="fine", 1, 0))]
prop.table(table(nfi_aoi$soiltype)) #almost identical with susanne's (national) shares, should be ok.

## SOIL DEPTH ##

# Maaperän paksuus / $maapak?
# nfi9manual:28 1 = <10cm, 2 = 10-30, 3 = >30 
prop.table(table(nfi9$maapak)) # yes, fits susanne's distribution very well
prop.table(table(nfi9$maapak, useNA = "ifany")) # yes, fits susanne's distribution very well

prop.table(table(nfi_aoi$maapak, useNA = "ifany")) # no NAs

nfi_aoi[, shallowsoil:=ifelse(maapak==3,0,1)]

table(nfi_aoi$shallowsoil)


#######







hist(ps_wspeed$Wind_10y_return_level.tif)
hist(gf_wspeed$Wind_10y_return_level.tif)

mean(ps_wspeed$Wind_10y_return_level.tif)
mean(gf_wspeed$Wind_10y_return_level.tif)








