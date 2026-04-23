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
nrepl <- 2
runs <- 1 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "NDNM"
distx1 <- 0 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
#mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
addinf1 <- "_ndistnomgmt_resonate"

pout_dist1_pharv0_mgmt.reg.updt.full_repl5test_fullmgmt_run1.Rdata
dist_x_1.5 <- F
harvprio.thresh <- 10
# 
 runx <- 1
 distx1 <- 0
    runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
   load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
#
# # 