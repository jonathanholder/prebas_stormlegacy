libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths()))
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
nrepl <- 7
runs <- 1:10 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
#mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_mgmtno12_7repl5runs"
addinf1 <- "_mgmtreact.update_test2_7repl10runs_hoversh1e6_mthresh20"

dist_x_1.5 <- F
salvlog.thresh <- 4
#pout_dist0_pharv0_mgmt.reg.updt.full_7repl10runs_nosalv_nomgmtreact_run6.Rdata
# subsetx="all"
#load(paste0("plots/plotobjs_absolute_", addinf1, "_", subsetx, ".Rdata"))

distyear <- 4# year of disturbance (yos)
mgmtreact.period <- 2 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)

#mgmtreact.share <- 0.23
mgmtreact.share <- 0.15

mgmtreact.rand <- F

mgmtreact <- F
salvlog <- F



#harv.overshoot <-  2.25e6 # missmatch between harvest limit and realised harvests in year of disturbance (m3); as thinning matrix induced removal of directly damaged volume over salvlog.thresh ia applied even after tapio-based management stops due to harvlim being met.
# differs btw different settings salvlog, mgmtreact and distintensity settings.
# source: single-run manual checking of several runs (Xsingleruncheck_v0.3_overshoot.R)

if(mgmtreact == T & mgmtreact.share == 0.15 & salvlog.thresh ==4) harv_overshoot <- 2.25e6
if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4) harv_overshoot <- 1.75e6
if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4 & dist_x_1.5 == T) harv_overshoot <- 3.3e6
if(mgmtreact == F & salvlog==T) harv_overshoot <- 5.8e6
if(mgmtreact == F & salvlog==F) harv_overshoot <- 0


# mgmtreact.share <- 0.15, salvlog.thresh = 4: # --> 2.25e6
# mgmtreact.share <- 0.23, salvlog.thresh = 4: # --> 1.7e6
# mgmtreact.share <- 0.23, salvlog.thresh = 4: dist_x_1.5=T --> 3.2e6

# mgmtreact=F: --> 5.8e6




source("r/multirun_disteffectplot_v0.9.1_sourceversion.R")
