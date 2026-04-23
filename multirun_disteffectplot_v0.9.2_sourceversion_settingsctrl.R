.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]libpath <- .libPaths()[1]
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
runs <- 1:9# runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
#mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_mgmtno12_7repl5runs"
addinf <- "_nomgmtreact_7re10ru" # lead with "_"
dist_x_1.5 <- F
salvlog.thresh <- 4
#pout_dist0_pharv0_mgmt.reg.updt.full_7repl10runs_nosalv_nomgmtreact_run6.Rdata
# subsetx="all"
#load(paste0("plots/plotobjs_absolute_", addinf1, "_", subsetx, ".Rdata"))

distyear <- 4# year of disturbance (yos)
mgmtreact.period <- 2 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)

#mgmtreact.share <- 0.23
#mgmtreact.share <- 0.15
salvlog.thresh <- 4
mgmtreact.thresh <- 20
mgmtreact.rand <- F

mgmtreact <- F
salvlog <- F
bioind.thresh <- 0.7

harv.overshoot <- 0 # missmatch between harvest limit and realised harvests in year of disturbance (m3); as thinning matrix induced removal of directly damaged volume over salvlog.thresh is applied even after tapio-based management stops due to harvlim being met.
# differs btw different settings salvlog, mgmtreact, distintensity, and salv.conduct.share settings.
# source: single-run manual checking of several runs (Xsingleruncheck_v0.3_overshoot.R)
# 0: no mgmt reaction, no salvage logging

if(mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4 & salvlog.conduct.share==0.5 & dist_x_1.5==F) harv.overshoot <- 1.06e6
if(mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4 & salvlog.conduct.share==0.5 & dist_x_1.5==T) harv.overshoot <- 1.55e6

# if(mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4) harv.overshoot <- 2.25e6 # !!! NEEDS TO BE CHECKED!!
# 
# if(mgmtreact == T & mgmtreact.share == 0.15 & salvlog.thresh ==4) harv.overshoot <- 2.25e6
# if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4) harv.overshoot <- 1.75e6
# if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4 & dist_x_1.5 == T) harv.overshoot <- 3.3e6
# if(mgmtreact == F & salvlog==T) harv.overshoot <- 5.8e6
if(mgmtreact == F & salvlog==F) harv.overshoot <- 0

nSitesrepl = 2616*nrepl

disttab <- fread("data/disttab_v0.1.csv")


if(dist_x_1.5) disttab[, distv:=distv*1.5] # increase disturbance intensity by 50% (resonate scenario)
salvlogonly_ids<- disttab[distv>=salvlog.thresh & distv<mgmtreact.thresh, site_exprepl(id)] # sites were only salvage logging is performed (potentially, if salvlog.conduct.share<1, these are not all put into action. see thinmat )
mgmtreact_ids<- disttab[distv>=mgmtreact.thresh, site_exprepl(id)] # sites which are prioritised in siteorder during mgmtreact.period. Salvage logging of directly damaged vol everywhere, regardless of wether prioritisation leads to tapio mgmt
nosalvlog_ids <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(salvlogonly_ids, mgmtreact_ids)] # nothing of the above (undisturbed and distvol< salvlog.thresh)
dist.nosalv_ids <- site_exprepl(disttab[distv<salvlog.thresh, id]) # disturbed, no salvage logging or mgmt reaction
dist_0 <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(site_exprepl(disttab[, id]))] # undisturbed
dist_all <- c(dist.nosalv_ids, salvlogonly_ids, mgmtreact_ids)



# nSitesrepl==
# length(dist_0)+
# length(dist.nosalv_ids)+
# length(salvlogonly_ids)+
# length(mgmtreact_ids)
# 

# redefine id groups for plotting. here? or rather in sourced script? 
# corresponding to plotting 'subsets': nodist, dist but no salvlog, all dist, all...












# 
# (length(salvlogonly_ids)+length(mgmtreact_ids)+ length(nosalvlog_ids))/2616
# 
# 
# nodist_ids<- disttab[distv<=mgmtreact.thresh, site_exprepl(id)] # sites where salvage logging is performed, and which are in addition prioritised in siteorder during mgmtreact.period
# 
# 

source("r/multirun_disteffectplot_v0.9.2_sourceversion.R")
