.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# use run for site number
runs <- 14 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
addinf1 <- "_distx1.5_salvlogtest"

dist_x_1.5 <- T
harvprio.thresh <- 10

runx <- 14
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

totharvxx[3]-harvlimxx[3]


plot(totharvxx)
lines(harvlimxx, col="blue")
moutxx[2399,1:7, "V", ,1]
moutxx[2399,1:7, 37, ,1]
moutxx[2399,1:7, 30, ,2]


salvsites<- siteorderxx[1:137, 3]

# site 20: discrepancy between harvested volume and pre-disturbance vol:
moutxx[salvsites[1], 3, 37, , 1]
moutxx[salvsites[1], 3, 30, , 2]
moutxx[salvsites[1], 2, 30, , 1]


moutxx[salvsites[1], 3, 37, , 1]-
  moutxx[salvsites[1], 2, 30, , 1]*0.9

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")


av_ps[id==20, V_killedstorm]

# ok, looks like the directly disturbed volume harvested via the thinmat is overwritten by the salvage loggings (auto tapio mgmt)
# ,3,30,,1 (pre-disturbance growing stock) - ,2,30,,2 (vol of removed trees prior to energyratio) ~ distvol

# check for a site that should be salvage logged in later years
sx=1
round(moutxx[salvsites[sx], 1, 30, , 1], 1) # V first year
round(moutxx[salvsites[sx], 2, 30, , 1], 1) # V second year: 428
round(moutxx[salvsites[sx], 3, 30, , 1], 1) # V third year = 0, salvlog cc
round(moutxx[salvsites[sx], 3, 37, , 1], 1) # harvested V: 362
round(moutxx[salvsites[sx], 3, 30, , 2], 1) # killed trees' V: 402 (i.e. still including 10% harvest residues / energywood) 
round(moutxx[salvsites[sx], 3, 8, , 1], 1) # deadwood: 3

av_ps[id==salvsites[sx], V_killedstorm] # directly disturbed vol: 20

#(pre-dist year vol) - (killed tree V) - (increment y1-y2) = disturbed volume
428-402-5
#pre-dist year growing stci




sx=2
round(moutxx[salvsites[sx], 1, 30, , 1], 1) # V first year
round(moutxx[salvsites[sx], 2, 30, , 1], 1) # V second year: 428
round(moutxx[salvsites[sx], 3, 30, , 1], 1) # V third year = 0, salvlog cc
round(moutxx[salvsites[sx], 3, 37, , 1], 1) # harvested V: 362
round(moutxx[salvsites[sx], 3, 30, , 2], 1) # killed trees' V: 402 (i.e. still including 10% harvest residues / energywood) 
round(moutxx[salvsites[sx], 3, 8, , 1], 1) # deadwood: 3

av_ps[id==salvsites[sx], V_killedstorm] # directly disturbed vol: 41 

#(pre-dist year vol) - (killed tree V) - (increment y1-y2) = disturbed volume
342-281


#pre-dist year growing stci







125.9-119.8
125.9-121.3

round(moutxx[salvsites[sx], 3, 37, , 1], 1)
#90: ok
source("r/functions.R")

plot_site(salvsites[90], moutxx)
plot_site(salvsites[1], moutxx)


moutxx[salvsites, 3, 30, , 1]





plot(siteorderxx[1:137, 3]~siteorderxx[1:137, 4])
plot(siteorderxx[1:137, 7]~siteorderxx[1:137, 4])
plot(siteorderxx[1:137, 8]~siteorderxx[1:137, 8])
plot(siteorderxx[1:137, 9]~siteorderxx[1:137, 8])





moutxx[2399,3:7,37,,1]
moutxx[2399,3:7,30,,2]

