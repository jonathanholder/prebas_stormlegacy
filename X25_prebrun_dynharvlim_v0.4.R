## ATTENTION: CUTAREAS DISABLED; TROUBLESHOOTING CCLIMITER
## DEVELOPMENT VERSION, COPY TO HOTBATCH SCRIPT


#####
# TROUBLESHOOTING: ADJUSTMENTS
# - ignore_thinadjust = T: ptapiox 0 ptapio to use default thins
# - l1429: de<ctivate ptapio&balim inputs in initmultisite directly, safer

#####





### v0.2: couple harvlim across run pairs, externalise settings
### v0.3: turn on yasso, harvlim init changed to constant 16m m3 for yos 1:4
### v0.4: adressing high mortality/scarce thinning issue: tamper with thinning parameters to push thinnings

### SOLVED:
# LOW GROWTH ISSUE IN DISTRUN
# troubleshooting low growth / inability to meet harvlim in disturbed runs


# based on X25_prebrun_full_v0.9.5_mgmtreact.thresh.R

#### SETTINGS ####


ts25=T # save init objects for dist=0 and dist=1 to /testout/

# current development version --  copy for batch jobs

# .libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
# libpath <- .libPaths()[1]

if(FALSE){
RprebassoFolder = "/projappl/project_2000994/Rpackages/Rprebasso_master"
.libPaths(c(RprebassoFolder,
            "/projappl/project_2000994/Rpackages/project_rpackages",
            .libPaths()))
}
if(T){
RprebassoFolder = "/projappl/project_2000994/Rpackages/rpackages_testing_jh"
.libPaths(c(RprebassoFolder,
            "/projappl/project_2000994/Rpackages/project_rpackages",
            .libPaths()))
}

if(F){# do not install within batchjobs; several instances running this simultaneously will fail 
  library(devtools)
  vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
  install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = F)
}
if(F){# do not install within batchjobs; several instances running this simultaneously will fail 
  library(devtools)
  vPREBAS <- "update.reineke"   #### choose PREBAS version to run the model  "master" "v0.2.x"
  install_github("jonathanholder/Rprebasso", ref=vPREBAS, force = F)
}

# library("devtools")
# package_info("Rprebasso")




# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)
#
setwd("/scratch/project_2000994/jholder/reswp2_25")
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
source("r/functions.R") # plotting and summary functions
source("r/functions_brosock.R") # plotting and summary functions
#### SETTINGS ####
ignore_thinadjust =T

# increasing preineke, lowering mortality from competition
preineke_adjust = 1.
pcrob_original <- pCROB
pCROB[17,] <- pCROB[17,]*preineke_adjust

# tapio thinning adjustments
thin_ba.range.position = 0. # tapio thinning ba thresholds are given as ranges, this choses position within range (0 = lower limit, 1 = upper limit)


tapiothin_increase_upperHlim <- 2. # increases upper H limit for stands to be considered for thinnings (cutoff); unit: m
tapiothin_reduce_lowerBAlim <- 2. # reduces BA thresholds of tapio thinnings (upper and lower, to keep limPer functional in its original sense); unit: m2

pTapioX <- pTapio

dim(pTapio)

pTapioX[,,,"HthinLim"] <- pTapio[,,,"HthinLim"] + tapiothin_increase_upperHlim
pTapioX[,,,"p4BAlimL"] <- pTapio[,,,"p4BAlimL"] - tapiothin_reduce_lowerBAlim

plot_thinlims(ptapio_original = pTapio, ptapio_adjusted=pTapioX)
if(ignore_thinadjust) pTapioX <- pTapio
# 
# pTapio[1,1,1,]
# pTapioX[1,1,1,]


if(F){ # externalise these settings for scenruns
  
  addinfo00 <- "distintenstest"
  nrepl <- 1# replication factor; splits each plot into nrepl subplots with identical init and thinmat treatment; aim: internalise variation due to randomised mgmt (btw runs --> plot level)
  runs <- 1
  doplot <- T # plot summaries (source multirun_disteffectplot_v0.9.1_sourceversion.R )
  clim.resample <- F
  dist_x_1.5 <- F  #switch to increase dist intensity by 50% (multiply distvol...)
  protectedareas = T #switch to exclude plots within protected areas from mgmt
  simperiod_98.2097 = T #changes climate data and harvlims from 1991-2090 (resonate wp2 harmonisation across case studies) to 1998-2097 (real init/storm timing)
  # PARAMETERS
  # NEW FOR PAPER 1
  cutarealimits = F
  harvlimscaler <- 1
  dynharvlim <- 0.4 # dynamic harvest limit: 0 = off/recorded harvests constant after 2020; >0 & <10 share of increment of previous 10 year to be harvested
  cutarea_manual_cc <- 35000
  mgmtreactswitch = F
  
}
if(T){ # testing sbatch settings, segment error occurring if run as batch job
  dynharvlim <- 0.7
  
  addinfo00 <- "ccl0.8_rnk.old"
  mortmodx = 4.
  
  nrepl <- 1# replication factor; splits each plot into nrepl subplots with identical init and thinmat treatment; aim: internalise variation due to randomised mgmt (btw runs --> plot level)
  runs <- 1
  doplot <- T # plot summaries (source multirun_disteffectplot_v0.9.1_sourceversion.R )
  clim.resample <- F
  dist_x_1.5 <- F  #switch to increase dist intensity by 50% (multiply distvol...)
  protectedareas = T #switch to exclude plots within protected areas from mgmt
  simperiod_98.2097 = T #changes climate data and harvlims from 1991-2090 (resonate wp2 harmonisation across case studies) to 1998-2097 (real init/storm timing)
  # PARAMETERS
  # NEW FOR PAPER 1
  cutarealimits = F
  harvlimscaler <- 1
  #dynharvlim <- 0.9 # dynamic harvest limit: 0 = off/recorded harvests constant after 2020; >0 & <10 share of increment of previous 10 year to be harvested
  #cutarea_manual_cc <- -0.8
  mgmtreactswitch = F
  #thin_ba.range.position = 0 # tapio thinning ba thresholds are given as ranges, this choses position within range (0 = lower limit, 1 = upper limit)

  # cclim_y1 = 60000
  # cclimy100=  25000
  # 
  # cutarea_manual_cc_variable <- cclim_y1+0:99*(cclimy100-cclim_y1)/99
  # plot(cutarea_manual_cc_variable)
  # 
  #cutarea_manual_cc_variable <- c(rep(1,5), rep(0.8, 95)) 
  thin_ba.range.position = 0. # tapio thinning ba thresholds are given as ranges, this choses position within range (0 = lower limit, 1 = upper limit)
  
  cclimiter <- c(rep(1.0,5), rep(0.8, 95)) #  first 5 yos turned off to prevent it hampering mgmt reaction to storm, thereafter 20% of vol from thinnings
  

  
  
}
# thin_ba.range.position = 0. # tapio thinning ba thresholds are given as ranges, this choses position within range (0 = lower limit, 1 = upper limit)
# 
# cclimiter <- c(rep(1.0,5), rep(0.8, 95)) #  first 5 yos turned off to prevent it hampering mgmt reaction to storm, thereafter 20% of vol from thinnings

# 
# cutarea_manual_cc_seq <- 
## cut area limitation cc changing over time


  
### TURNING ON YASSO
load("/scratch/project_2000994/jholder/resonate_wp4/data/soilinit/initsoilc_test1.Rdata")
initsoilc<- initsoilc_test1
dim(initsoilc_test1)
str(initsoilc_test1)

initsoilc[,,,,] <- 0.


#### SALVAGE LOGGING PARAMETERS
pharvx <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
pharv_salvage <- 0.9 # pharv for those plots that are salvage logged, i.e. share of damaged wood collected. note: 0.9 should correspond to 'all harvested', as the rest is considered harvest residues in reg mgmt...
salvlog <- F # salvage logging switch //UPDATE: now representing salvage logging in narrow sense, i.e. the removal of directly damaged trees
salvlog.thresh <- 4 # threshold (m3/ha) for disturbance intensity over which stands are potentially salvage logged / prioritised in tapio mgmt // UPDATE: now used as threshold for removal of directly damaged timber; share (of these!) that is prioritised for additional management reaction steered by mgmtreact.share
salvlog.conduct.share <- 0.5 # share of potential salvlog only sites (>=salvlog.thresh & <mgmtreact.thresh) where salvage logging is performed

#### MGMT REACTION PARAMETERS
mgmtreact <- F # additional switch: extended management reaction , i.e. prioritisation of stands to be checked for tapio maturity (siteorder)
mgmtreact.thresh <- 20 # threshold (m3 /ha distvol) for mgmt reaction/siteorder prioritisation
mgmtreact.period <- 2 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)
mgmtreact.rand <- F # legacy, probably not to be used (formerly: mgmtreact.share as share of sites above salvlog.thresh to be prioritised; switch here btw random allocation of those to be prioritised (T) vs by order of disturbed volume (F))


if(mgmtreactswitch==T){ #2025: switch all mgmtreact/salvlog to default values
  salvlog <- T
  salvlog.thresh <- 4 
  salvlog.conduct.share <- 0.9 #
  #### MGMT REACTION PARAMETERS
  mgmtreact <- T # additional switch: extended management reaction , i.e. prioritisation of stands to be checked for tapio maturity (siteorder)
  mgmtreact.thresh <- 20 # threshold (m3 /ha distvol) for mgmt reaction/siteorder prioritisation
  mgmtreact.period <- 2 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)
  mgmtreact.rand <- F # legacy, probably not to be used (formerly: mgmtreact.share as share of sites above salvlog.thresh to be prioritised; switch here btw random allocation of those to be prioritised (T) vs by order of disturbed volume (F))
  
}


mgmtx<- "reg.updt.full" # harvest level & mgmt switches; reg.updt.full: harvest levels from statistics (actual years, i.e. yos1=1998, distyear=2001)
#mgmtx <- "reg.updt.none1-2" # mgmt regime:
# "reg.none1-3" = default management starting in yos 4 (i.e. after disturbance)
# "reg.none1-2" = in year of dist (i.e. for salvlog=T)
# "none" = well...
regrowfact <- 0.5 #regrowth factor (share of relative disturbed ba that is introduced as 1.3m seedlings, relative to default initial planting density)

fixso <- T # fixing the siteorder between run pairs wherever possible (i.e. in all but salvage logging years) !!! including prioritisation of undisturbed plots prior to disturbance year
distyear <- 4 # year of disturbance (yos)

bioind.thresh=0.7 # suitability threshold for biodiversity indicators (bdi). bdis unitless value 0-1 at plot level, mean not very meaningful due to the vast number of zeroes and very low values. threshold above which site can be seen as suitable; main variable of interest number of suitable sites.

addinf <- "_nomreact_1re1ru_dynharvtest2_dharv0.8" # lead with "_"
addinf <- paste0("_", addinfo00, "_", nrepl, "re", length(runs), "ru_dharv", dynharvlim, "_mreact", mgmtreact)#" # lead with "_"

if(!exists("cclimiter")){
  cclimiter <- NA
}

#### // SETTINGS ####


harv.overshoot <- 0 # missmatch between harvest limit and realised harvests in year of disturbance (m3); as thinning matrix induced removal of directly damaged volume over salvlog.thresh is applied even after tapio-based management stops due to harvlim being met.
# differs btw different settings salvlog, mgmtreact, distintensity, and salv.conduct.share settings.
# source: single-run manual checking of several runs (Xsingleruncheck_v0.3_overshoot.R)
# 0: no mgmt reaction, no salvage logging

# original for resonate runs, using absolute harvest limits:
if(mgmtreactswitch==F & mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4 & salvlog.conduct.share==0.5 & dist_x_1.5==F) harv.overshoot <- 1.10e6
if(mgmtreactswitch==F & mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4 & salvlog.conduct.share==0.5 & dist_x_1.5==T) harv.overshoot <- 1.8e6
# for paper runs, based on 
if(mgmtreactswitch==T) harv.overshoot <- 2e6 #NOTE: first test, based on single run with dynharvlim=0.7. some deviations across runs might occur (check!), but certainly across dynharvlim gradient. UPDATE: harvest limits for first 4 yos now fixed - after all, we want to compare different POST-disturbance harvest pressures. This means that we can use a common harest overshoot value across the dynharvlim gradient, as these are not in action yet in the year of disturbance (yos 4)





# if(mgmtreact == T & mgmtreact.thresh == 20 & salvlog.thresh ==4) harv.overshoot <- 2.25e6 # !!! NEEDS TO BE CHECKED!!
# 
# if(mgmtreact == T & mgmtreact.share == 0.15 & salvlog.thresh ==4) harv.overshoot <- 2.25e6
# if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4) harv.overshoot <- 1.75e6
# if(mgmtreact == T & mgmtreact.share == 0.23 & salvlog.thresh ==4 & dist_x_1.5 == T) harv.overshoot <- 3.3e6
# if(mgmtreact == F & salvlog==T) harv.overshoot <- 5.8e6
if(mgmtreact == F & salvlog==F) harv.overshoot <- 0
# 
# 
# totharvxx[4]-harvlimxx[4]
#harv.overshoot <- 0
#distx <- 1 # disturbance switch 0/1 --> removed, prebas is run with and without dist automatically (keeping siteorder identical when possible between run pairs)


### next: 20 runs nosalvlog_v0.ibfra
# then: multirun_disteffectplot v0.6 for salvlog and nosalvlog
# then: multiscenplotting, first for all, then create loop for all
# --> common scales etc

# LOADING DATA ####
disttab <- fread("data/disttab_v0.1.csv") #retrieved
#disttab[, sum(distv)]*1621 #7m, that's fine 

load("data/siteInfo_ps.gapf_v0.1.Rdata") #siteInfoX #retrieved
load("data/thinningmat_toinit_v0.1.Rdata")# thinmat #retrieved
#load("data/multiInitVar_gapf.ps_v0.1.Rdata")# multiInitVarX; no species indicated for regrowth layers
#load("data/harvlims_v0.1.Rdata") #harvlim_y1.98_plateau14

load("data/harvlims_v2_91.2090.2100.Rdata") # harvlim_1991.2090, harvlim_1991.2100; based on recorded harvest 1991-2022; disaggregated from regional harvest data (1991-2014: metsäkeskus, 2015-22: maakunta)
#retrieved
#harvlimxx  

#plot(harvlim_1991.2090)
load("data/plotareas_v0.1.rData") #areasx #retrieved
areasx<- rep(areasx/nrepl, nrepl)


load("data/thinmat_dists_v0.3_psgf.Rdata") #thinmat_dists_v0.3_psgf // version with regrowth!! #retrieved
load("data/multiInitVar_ps.gf_v0.2.Rdata") #multiInitVarX; v0.2 includes regrowth layer species indication; should work without disturbance as well, then nothing gets introduced in that layer and it stays empty (to check) #retrieved
load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact", regrowfact, ".Rdata"))#thinmat_dists_v0.4_psgf #retrieved



# load("data/thinmat_dists_v0.5_psgf_distvol*1.5.Rdata")# thinmat_dists_v0.5_psgf
load("data/thinmat_dists_v0.5.1_psgf_distvol*1.5.Rdata")# hidistcheck outcommented //thinmat_dists_v0.5_psgf; update 11/23, spec in thinmat...

thinmat_dists_v0.5_psgf[2399,,]
thinmat_dists_v0.4_psgf[2399,,]
thinmat_dists_v0.5_psgf[38,,]
thinmat_dists_v0.4_psgf[38,,]



load("data/initCLcutRatio_fixba_v0.1.Rdata") # initCLcutRatio_yos0.10, fixBAinitClearcut_1; ba shares: automatically for devclasses >3, devclasses 1,2: based on yos 10  #retrieved
#load("data/cutareasX_v0.1.Rdata") #cutareasX, based on 2015-2020 means of most relevant maakuntas
#load("data/cutareasX_plusccarea3.Rdata") # cutareasX_plusccarea3
load("data/cutareasX_v0.2.Rdata") # updated for new higher harvlims (fc/mkta/1991-2022) #retrieved




#### SIMPLE ADD INFO ####
nSites <- nrow(siteInfoX)
maxNlayers <- 6
nYears <- 100
nSitesrepl <- nSites*nrepl


#### PROTECTED AREAS
# vector to switch off management in protected areas 
pareatab<- fread("data/protectedareas_idtab.csv") #protected areas flag #retrieved
setkey(pareatab, id)

mgmt_switch <- rep(1, nSitesrepl)
if(protectedareas) mgmt_switch <- pareatab[, rep(ifelse(protected==T, 0, 1), each=nrepl)]



# check <- pareatab[disttab, ]
# check[protected==T, distv]
#   

# plot(cutareasX_plusccarea3[,1])
# points(cutareasX[,1], col="red", pch=3)
# cutareasX <- cutareasX_plusccarea3
cutareasX <- cutareasX2
cutareasX[1:40,1] <- cutareasX[1:40,1]*1.8

# simperiod_98.2097
# cutareasX[1:22,] <- cutareasX[8:29,]
# plot(cutareasX[,1])
# 

# multiInitVar has some non-integer ages in regrowth layers, which might be converted to 999 
distids_all_norepl<- disttab[, id]
check.integer <- function(x) {
  x == round(x)
}

#multiInitVarX[distids_all_norepl,2,4] <- round(multiInitVarX[distids_all_norepl,2,4])
range(multiInitVarX[distids_all_norepl,2,])
multiInitVarX[distids_all_norepl,2,4]
table(check.integer(multiInitVarX[distids_all_norepl,2,4]))


multiInitVarX[,2,] <- as.integer(round(multiInitVarX[,2,]))


multiInitVarX[,2,][which(multiInitVarX[,2,]==0)] <- 1
range(multiInitVarX[,2,])

# NA for all init Hcs
# sometimes 0, maybe that hinders correct introduction
multiInitVarX[1,6,] <- 0


# troubleshooting 2025: init has some (4) sites with values for ba. but none for other dims, that's prone to cause issues.
phantombas<- which(multiInitVarX[,"h",]==0 & multiInitVarX[,"dbh",]==0 & multiInitVarX[,"ba",]>0, arr.ind = T)
multiInitVarX[,"ba",][phantombas] <- 0




#
#### THINNINGS MATRIX ####
if(dist_x_1.5==F) thinmat_dist <- thinmat_dists_v0.4_psgf
if(dist_x_1.5==T) thinmat_dist <- thinmat_dists_v0.5_psgf






thinmat_dist[,,6] <- pmax(0, (thinmat_dist[,,6])) # if distv > V, there can be negative ba 'disturbance thinnings' --> set ba to 0 (=CC) // important for dist*1.5

# thinmat_dist[38,,]
# thinmat_dist[1807,,]
# 
# originally, year of disturbance was hardcoded as 3 everywhere. elsewhere, it has been replaced by param distyear. In pre-processed thinning matrix, everything connected to disturbance is in thinningnums 4:7 (4:6 disturbance as thinning, 7 regrowth)
# --> just replace all yos 3s here by distyear
distyear3<- which(thinmat_dist[,4:7,"yos"]==3, arr.ind = T) 
thinmat_dist[,4:7,"yos"][distyear3] <- distyear
#table(thinmat_dist[,,"yos"]) #checking

### troubleshooting devclass 2 test
#thinmat_dist[1768,c(2,3,7:9), 2] <- 0 # init via thin with h=1.31 gets delayed and uses higher init values. try setting siteid to 0 for 'empty' thinningnos 
#  thinmat_dist[1768,1, 11] <- 1 # init via thin with h=1.31 gets delayed and uses higher init values. try setting siteid to 0 for 'empty' thinningnos 





thinmat_nodist <- thinmat



#load("data/prebruns_devclass3init_v0.1.Rdata") # for checking init values

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")


# transect weather data (provided manually by f)
#load("data/weatherTran.rda")

# UPDATE
# new weather data: RCP 2.6 CanESM2 AOI means, see
load("data/weather_aoimeans_91-2090_r26_canesm.Rdata")



### RERUNNING FOR PAPER 1
### using 'real' time window 1998-2097
# resonate wp2: shifted to have the storm occur in 1994, i.e. 1991-2090






# ####
# plot(tair[1:(30*365)])
# mean(tair[1:(30*365)])
# mean(tair[(31*365):length(tair)])
# nwet<- weather_resample_yos30.100(tair, par, precip, vpd, co2)
# 
# tair2 <- nwet$tair
# 
# mean(tair2[(31*365):length(tair2)])
# 
# 
# ####



# RESONATE CLIMATE DATA SAMPLING
# resonate: use historical data until 2020, then sample from hist data
# to keep variation btw runs low, use one common sampling set
# see function file for details
if(clim.resample==T & simperiod_98.2097==F){
  nwet<- weather_resample_yos30.100(tair, par, precip, vpd, co2)
  # R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
  tair <- nwet$tair
  par <- nwet$par
  precip <- nwet$precip
  vpd <- nwet$vpd
  co2 <- nwet$co2
  
}


# ttest <- data.table(year=rep(1:100, each=365), doy=rep(1:365, 100), t=tair)
# ttest[, mean(t), by=year]
# ggplot(data=ttest[, mean(t), by=year], aes(x=year, y=V1))+
#   geom_point()+
#   geom_smooth()



if(simperiod_98.2097==T){
  nwet<- weather_fullresample_1998.2097(tair, par, precip, vpd, co2)
  # R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
  tair <- nwet$tair
  par <- nwet$par
  precip <- nwet$precip
  vpd <- nwet$vpd
  co2 <- nwet$co2
  
}





# legacy
# extract/convert climate data
# values from transect weather data
# there: 20 years *365d, for all 7 transect sites
# for now: identical weather data from site 2
# -> one climID


#### WEATHER DATA ####
# transectno <- 2
# 
# par_20y_1s <- PARtran[transectno,]
# par <- matrix(rep(par_20y_1s, 5), 1, 365*100)
# tair_20y_1s <- TAirtran[transectno,]
# tair <- matrix(rep(tair_20y_1s, 5), 1, 365*100)
# precip_20y_1s <- Preciptran[transectno,]
# precip <- matrix(rep(precip_20y_1s, 5), 1, 365*100)
# vpd_20y_1s <- VPDtran[transectno,]
# vpd <- matrix(rep(vpd_20y_1s, 5), 1, 365*100)
# co2_20y_1s <- CO2tran[transectno,]
# co2 <- matrix(rep(co2_20y_1s, 5), 1, 365*100)

# //legacy




#### THINNING MATRIX #### 
# pharvtrees: ratio of windthrown trees that are collected
# # 0 = all left in stand, 1=all collected/harvested
# # note: no salvage logging besides directly damaged trees whatsoever
# if(distx==1){
#   thinmatx<- thinmat_dists_v0.4_psgf
#   # distthin<- which(thinmat_pharvtest[,,"pHarvTrees"]==1)
#   # thinmat_pharvtest[,,"pHarvTrees"][distthin] <- pharvx
#   
#   thinmatx[,,"pHarvTrees"] <- pharvx
#   
#   
#   
#   
# }
# 
# 
# # disturbance switch off: untampered thinning matrix
# if(distx==0) thinmatx <- thinmat
# 

#### HARVEST TARGET/LIMIT ####
# meanrem_plot=3
# harvlim<- matrix(rep(nSites*meanrem_plot*areasx[1],100), ncol=1, nrow=100)
if(mgmtx=="reg.none1-3"){
  harvlim_stat<- matrix(harvlim_y1.98_noharvprior01_plateau14*1000, ncol=1, nrow=100)
  harvlim_stat[1:3,1] <- 100
  defaultThinx <- 1.
  ClCutx <- 1.
}
if(mgmtx=="reg.none1-2"){
  harvlim_stat<- matrix(harvlim_y1.98_plateau14*1000, ncol=1, nrow=100)
  harvlim_stat[1:2,1] <- 100
  defaultThinx <- 1.
  ClCutx <- 1.
}
if(mgmtx=="reg.updt.none1-2"){
  harvlim_stat<- matrix(harvlim_1991.2090*1000, ncol=1, nrow=100)
  harvlim_stat[1:2,1] <- 100
  defaultThinx <- 1.
  ClCutx <- 1.
}
if(mgmtx=="reg.updt.full"){
  harvlim_stat<- matrix(harvlim_1991.2090*1000, ncol=1, nrow=100)
  defaultThinx <- 1.
  ClCutx <- 1.
}
if(mgmtx=="none"){
  harvlim_stat<- matrix(harvlim_y1.98_noharvprior01_plateau14*1000, ncol=1, nrow=100)
  harvlim_stat[1:3,1] <- 100
  defaultThinx <- 0.
  ClCutx <- 0.
}


# harv.overshoot: harvlim exceeded in distyear, as thinmat-induced collection of directly damaged timber continues after harvlim is met. here: subtracting that overshoot in next year
harvlim_stat_nodist <- harvlim_stat # first create separate harvlims for disturbed/undisturbed run
harvlim_stat_dist <- harvlim_stat
if(harv.overshoot>0){ # decrease by overshoot if exists, otherwise leave both identical 
  harvlim_stat_dist[distyear+1,] <-   harvlim_stat_dist[distyear+1,]-harv.overshoot
}

harvlim_stat_nodist <- matrix(c(harvlim_stat_nodist, rep(1e10, 100)), 100, 2, byrow=F)
harvlim_stat_dist <- matrix(c(harvlim_stat_dist, rep(1e10, 100)), 100, 2, byrow=F)




### siteorder / salvage logging stuff



av_gf[, vkilled_tot:=max(vkilled_tot), by=id] # gapfilling: some undisturbed cohorts in diturbed plots have vkilled_tot == 0, leads to double-accounting as disturbed and undisturbed

#### SALVAGE LOGGING & MANAGEMENT REACTION ALLOCATION ####

if(dist_x_1.5) disttab[, distv:=distv*1.5] # increase disturbance intensity by 50% (resonate scenario)

salvlogonly_ids<- disttab[distv>=salvlog.thresh & distv<mgmtreact.thresh, site_exprepl(id)] # sites were only salvage logging is performed (potentially, if salvlog.conduct.share<1, these are not all put into action. see thinmat )

mgmtreact_ids<- disttab[distv>=mgmtreact.thresh, site_exprepl(id)] # sites where salvage logging is performed, and which are in addition prioritised in siteorder during mgmtreact.period
nosalvlog_ids <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(salvlogonly_ids, mgmtreact_ids)] # nothing of the above (undisturbed and distvol< salvlog.thresh)

# additional subsets of ids, mainly for plotting/summarising
all <- c(1:nSitesrepl)
dist.nosalv_ids <- site_exprepl(disttab[distv<salvlog.thresh, id]) # disturbed, no salvage logging or mgmt reaction
dist_0 <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(site_exprepl(disttab[, id]))] # undisturbed
dist_all <- c(dist.nosalv_ids, salvlogonly_ids, mgmtreact_ids)

sites_harvprio<- mgmtreact_ids
sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(mgmtreact_ids)] # nothing of the above (undisturbed and distvol< salvlog.thresh)
n_harvprio <- length(sites_harvprio)
n_noharvprio <- length(sites_noharvprio)



#### SALVAGE LOGGING: HARVEST PRIORISATION ####
# salvage logging by putting disturbed (>=salvlog.thresh) on top of siteorder for 3 (4) years
# # main bit in loop, here: get disturbed ids 
# if(mgmtreact==T){
#   if(nrepl==1){
#     if(dist_x_1.5==F){
#       
#       
#       
#       
#       av_gf[vkilled_tot>=salvlog.thresh, salvlog:=T]
#       av_gf[vkilled_tot<salvlog.thresh, salvlog:=F]
#       av_ps[V_killedstorm>=salvlog.thresh, salvlog:=T]
#       av_ps[V_killedstorm<salvlog.thresh, salvlog:=F]
#       
#       sites_harvprio<- c(av_ps[V_killedstorm>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
#       sites_noharvprio<- c(av_ps[V_killedstorm<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
#       
#       n_harvprio <- length(sites_harvprio)
#       n_noharvprio <- length(sites_noharvprio)
#       
#       
#       
#       
#       
#     } #dist_x_1.5==F
#     if(dist_x_1.5==T){# a bit awkward, but consistent. 
#       av_gf[vkilled_tot*1.5>=salvlog.thresh, salvlog:=T]
#       av_gf[vkilled_tot*1.5<salvlog.thresh, salvlog:=F]
#       av_ps[V_killedstorm*1.5>=salvlog.thresh, salvlog:=T]
#       av_ps[V_killedstorm*1.5<salvlog.thresh, salvlog:=F]
#       
#       sites_harvprio<- c(av_ps[V_killedstorm*1.5>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
#       sites_noharvprio<- c(av_ps[V_killedstorm*1.5<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
#       
#       n_harvprio <- length(sites_harvprio)
#       n_noharvprio <- length(sites_noharvprio)
#     } #dist_x_1.5==T
#   } # nrepl==1
#   if(nrepl>1){
#     if(dist_x_1.5==F){
#       # av_gf[vkilled_tot>=salvlog.thresh, salvlog:=T]
#       # av_gf[vkilled_tot<salvlog.thresh, salvlog:=F]
#       # av_ps[V_killedstorm>=salvlog.thresh, salvlog:=T]
# av_ps[V_killedstorm<salvlog.thresh, salvlog:=F]
# 
# sites_harvprio<- c(av_ps[V_killedstorm>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
# sites_noharvprio<- c(av_ps[V_killedstorm<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
# 
# 
# 
# sites_harvprio<- site_exprepl(sites_harvprio) # expand for replicates
# sites_noharvprio<- c(sapply(sites_noharvprio, site_exprepl))
# 
# n_harvprio <- length(sites_harvprio)
# n_noharvprio <- length(sites_noharvprio)
# dist_x_1.5 = T
#  if(dist_x_1.5) disttab[, distv:=distv*1.5] # increase disturbance intensity by 50%
#  
#  salvlogonly_ids<- disttab[distv>=salvlog.thresh & distv<mgmtreact.thresh, site_exprepl(id)]
#  mgmtreact_ids<- disttab[distv>=mgmtreact.thresh, site_exprepl(id)]
#  nosalvlog_ids <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(salvlogonly_ids, mgmtreact_ids)]

# length(unique(salvlogonly_ids))
#   length(unique(mgmtreact_ids))
#   length(unique(nosalvlog_ids))
# length(unique(salvlogonly_ids))+
#   length(unique(mgmtreact_ids))+
#   length(unique(nosalvlog_ids))
# nSitesrepl
# 
#         
#     } #dist_x_1.5==F
#     if(dist_x_1.5==T){# a bit awkward, but consistent. // and wrong? needs to be checked (harvests>harvlim...) 
#       av_gf[vkilled_tot*1.5>=salvlog.thresh, salvlog:=T]
#       av_gf[vkilled_tot*1.5<salvlog.thresh, salvlog:=F]
#       av_ps[V_killedstorm*1.5>=salvlog.thresh, salvlog:=T]
#       av_ps[V_killedstorm*1.5<salvlog.thresh, salvlog:=F]
#       
#       sites_harvprio<- c(av_ps[V_killedstorm*1.5>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
#       sites_noharvprio<- c(av_ps[V_killedstorm*1.5<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
#       
#       sites_harvprio<- site_exprepl(sites_harvprio) # expand for replicates
#       sites_noharvprio<- c(sapply(sites_noharvprio, site_exprepl))
#       
#       n_harvprio <- length(sites_harvprio)
#       n_noharvprio <- length(sites_noharvprio)
#     } #dist_x_1.5==T
#   } #if nrepl>1
# } #salvlog ==T

# troubleshooting R crash

# hprio_o <- sites_harvprio
# hprio_o
# n_hprio_o <- length(sites_harvprio)
# 
# nohprio_o <- sites_noharvprio
# nohprio_o
# n_nohprio_o <- length(sites_noharvprio)
# n_nohprio_o
# n_hprio_o


# //troubleshooting R crash


#  PRIORITISE ONLY A SHARE OF POTENTIAL SALVLOG SITES 
#  -- prioritise by disturbed vol
# if(salvlog==T & mgmtreact.share<1 & mgmtreact.rand==F){
#   # expand disttab (lookup table for id and disturbed v) for replication
#   setkey(disttab, id)
#   disttab_exp <- data.table(id=as.numeric(NULL), distv=as.numeric(NULL))
#   for(sx in disttab[, id]){
#     disttab_exp <- rbind(disttab_exp, data.table(id=site_exprepl(sx, nrepl), distv=rep(disttab[id==sx, distv], nrepl)))
#   }
#   dtabx <- disttab_exp[id%in%sites_harvprio, ] # limit to all potential salvlog ids (based on threshold)
#   
#   sites_harvprio <- dtabx[order(-distv)][1:round(mgmtreact.share*n_harvprio)]$id # order by distvol & take the highest distvol's ids until prescirbed share is met
#   sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%sites_harvprio] # those not selected above
#   n_harvprio <- length(sites_harvprio)
#   n_noharvprio <- length(sites_noharvprio)
#   print("harvprio according to salvlogshare done")
#   ### checking 
#   any(sites_harvprio%in%sites_noharvprio)
#   any(sites_noharvprio%in%sites_harvprio)
#   range(sites_harvprio)
#   range(sites_noharvprio)
#   


### //checking 


#. }

# troubleshooting R crash
# print(paste("n_harvprio:",  n_harvprio))
# print(paste("n_noharvprio", n_noharvprio))
# 
# # nSites*nrepl
# # n_hprio_o+n_nohprio_o
# # 
# # length(unique(sites_harvprio))
# print(paste("unique sites in c(sites_noharvprio, sites_harvprio):", length(unique(c(sites_noharvprio, sites_harvprio)))))

# //troubleshooting R crash


# -- randomised //NOTE: MOVED INTO LOOP!! 
# --> randomised allocation of mgmt reaction (exceeding salv log) across runs
# otherwise: one common randomisation (which can be  biased) across all runs
# move all into loop for consistency

# if(salvlog==T & mgmtreact.share<1 & mgmtreact.rand==T){
#   
#   sites_harvprio <- sample(sites_harvprio, round(length(sites_harvprio)*mgmtreact.share), replace=F) # sampling from original sites_harprio 
#   n_harvprio<-  length(sites_harvprio)
#   sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%sites_harvprio] # those not selected above
#   n_noharvprio<-  length(sites_noharvprio)
#   
# }

# non-random, attemopt 2
# if(salvlog==T & mgmtreact.share<1 & mgmtreact.rand==F){
#   
#   
#   setorder(disttab, -distv, id)
#   disttabx <- disttab[distv>=salvlog.thresh,]
#  hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))]
#  sites_harvprio <-  c(sapply(hprio_ids, site_exprepl))
#  n_harvprio<- length(sites_harvprio)
#  
#   nohpriotemp <- c(1:nSitesrepl)
#   sites_noharvprio<- nohpriotemp[!nohpriotemp%in%sites_harvprio]
#   
#   n_noharvprio <- length(sites_noharvprio)
# print("n_harvprio+n_noharvprio")  
# print(n_harvprio+n_noharvprio)
#   print("unique ids:")
# print(length(unique(c(sites_harvprio, sites_noharvprio)))  )
# 
# }





#### GET DISTURBED SITE IDS ####
sites_harvprio<- mgmtreact_ids
sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(mgmtreact_ids)] # nothing of the above (undisturbed and distvol< salvlog.thresh)

n_harvprio <- length(sites_harvprio)
n_noharvprio <- length(sites_noharvprio)

# sites_dist<- site_exprepl(c(av_ps[V_killedstorm>0, unique(id)], av_gf[vkilled_tot>0, unique(id)]))
# sites_nodist<- site_exprepl(c(av_ps[V_killedstorm==0, unique(id)], av_gf[vkilled_tot==0, unique(id)]))

sites_dist <- site_exprepl(disttab[, id])
sites_nodist <- (1:nSitesrepl)[!(1:nSitesrepl)%in%c(site_exprepl(disttab[, id]))] # undisturbed

n_dist <- length(sites_dist)
n_nodist <- length(sites_nodist)



#### //REPLICATE
if(nrepl>1){
  # siteinfo
  
  
  siteInfoXrepl<- matrix(NA, nrow=nSitesrepl, ncol=12)
  dim(siteInfoXrepl)
  
  # multiinitvar
  dim(multiInitVarX)
  multiInitVarXrepl <- array(NA, dim=c(nSitesrepl,7,6))
  dim(multiInitVarXrepl)
  
  
  # thinmat
  dim(thinmat_dist)
  thinmat_distrepl <- thinmat_nodistrepl <- array(NA, dim=c(nSitesrepl,9,11))
  
  # initClcutRatio
  dim(initCLcutRatio_yos0.10)
  initCLcutRatio_yos0.10repl <- matrix(NA, nrow=nSitesrepl, ncol=6)
  
  dim(initsoilc)
  
  initsoilc <- array(0., dim=c(nSitesrepl, 100, 5,3,6)) # all set to 0 anyway, fill driectly here
  
  
  
  
  for(sitex in 1:nSites){
    #sitex=1807
    
    sitex_xpand <- site_exprepl(sitex)#((sitex-1)*nrepl+1):((sitex-1)*nrepl+nrepl)
    
    for(sx in sitex_xpand){
      # sx <- sitex_xpand[1]
      siteInfoXrepl[sx, ] <- siteInfoX[sitex,]
      multiInitVarXrepl[sx,,] <- multiInitVarX[sitex,,]
      thinmat_nodistrepl[sx,,] <- thinmat_nodist[sitex,,]
      #thinmat_nodistrepl[sx,,2] <- sx # changed from siteid to spec
      thinmat_distrepl[sx,,] <- thinmat_dist[sitex,,]
      #thinmat_distrepl[sx,,2] <- sx #see above
      # thinmat_distrepl[187,,] 
      
      initCLcutRatio_yos0.10repl[sx,] <- initCLcutRatio_yos0.10[sitex,]
    } # sx loop
    
    
    # thinmat_nodistrepl[sitex_xpand[1],,]
    # thinmat_distrepl[sitex_xpand[1],,]
    # thinmat_dist[1807,,]
    # thinmat_nodist[1807,,]
    # 
    # 
    
    
    #siteInfoXrepl[11,] # checking
    
    
  }# sitex loop
  
  
  
  # reassigning
  siteInfoX<- siteInfoXrepl
  multiInitVarX <- multiInitVarXrepl
  thinmat_dist <- thinmat_distrepl
  thinmat_nodist <- thinmat_nodistrepl
  initCLcutRatio_yos0.10 <- initCLcutRatio_yos0.10repl
  
  
}# if repl>1


# thinmat_distrepl[38*2,,]
# thinmat_nodistrepl[38*2,,]
# 



# 
# thinmat_dist[1807*2,,]
# thinmat_nodist[1807*2,,]
# 



# if(salvlog==T){
#   thinmat_dist[arvprioarvprio,4:6,11] <- pharv_salvage
#   thinmat_dist[sites_noharvprio,4:6,11] <- pharvx
# }

# thinmat_dist[site_exprepl(38),,]
# 
# 
# #  used in loop to prioritise disturbed plots 
# # change pharvtrees of salv logged sites in thinmat processing below. 
# n_harvprio

# trun$HarvLim
# trun$totHarv
# harvlim_stat2 <- harvlim_stat
# harvlim_stat2[1:5,1] <- 100
# harvlim_nomgmt <- harvlim_stat2
# harvlim_nomgmt[,1] <- 100



# thinmat_dist[site_exprepl(38)[1],,]
# thinmat_dist[site_exprepl(38)[2],,]
# 
# thinmat_dist[site_exprepl(409)[2],,]
# 
# dim(thinmat_dist)
# dim(multiInitVarX)
# dim(siteInfoXrepl)
# 
# 
# 
# length(sites_nodist)+length(sites_dist)
# any(sites_nodist%in%sites_dist)
# 
# length(sites_harvprio)
# length(sites_noharvprio)
# 



#########
# THINNING MATRIX UPDATE #
##########

#thinmat_dist[sitex,,]
# thinmat_dist[, ,2] <- 2
# thinmat_nodist[, ,2] <- 2

#for(sitex in 1:nSitesrepl){
# sitex <- 38
# thinmat_dist[sitex,,]
# 
#  multiInitVarX[]



#  }







######################
### STARTING LOOP ####
######################
#### PREBAS LOOP RUNS ####

# distx=0
# runx=1
# id10<- site_exprepl(disttab[distv==10, id])
# 
# x <- 2
# multiInitVarX[id10[x],, ]
# thinmat_dist[id10[x],,]


harvlim_stat_dist <- harvlim_stat_dist*harvlimscaler 
harvlim_stat_nodist <- harvlim_stat_nodist*harvlimscaler 



if(dynharvlim>0){
  harvlim_stat_nodist[,1] <- dynharvlim
  harvlim_stat_nodist[1:4,1] <- 0.7 # keeping pre-disturbance (including year of disturbance 4) at same harvest level, so harvest overshoot can be adressed across harvest level gradient...
  
  # harvlim_stat_nodist[1,1] <- 17595.12*1000 #1998 input, dyn harvlim in yos 1 is converted to 0, i.e. no harvlim (full tapio potential harvested)
  
  ## dynamic harvest limit: first year
  # default harvlim i year 1 when dynharvlim is switched on 0, indicating 'no harvest limit', i.e. all tapio potential is harvested.
  # workaround: grossgrowth-mortality of first year as basis, with the dynamic harvest limit share applied, so the first year harvlim is consistent with the following years
  # not possible within run (grossgrowth of all sites can only be estimated once all sites are run, harvest limit needs to be set before any site is run), use single run (no substantiual variation)
  #mdt_d0[year==1, (sum(grossgrowth)-sum(Vmort))*1621.909]
  # gg.minus.mort_yos1 <- 24168423
  # harvlim_stat_nodist[1,1] <- gg.minus.mort_yos1*dynharvlim
  harvlim_stat_nodist[1:4,1] <- 16e6 #consistent with 
  
  
}




#################################################
if(F){ #testing for gg = nan / harvlim = nan
  pout$HarvLim
  pout$totHarv/1e6
  
  any(is.na(pout$multiOut[,1,43,4,1]))
  which(is.na(pout$multiOut[,,43,,1]), arr.ind = T)
  
  multiInitVarX[417,,]
  
  
  plot_site(417, pout$multiOut)
  pout$multiOut[417, 1:5, 43, , 1]
  pout$multiOut[417, 1:5, 30, , 1]
  pout$multiOut[417, 1:5, 37, , 1]
  pout$multiOut[417, 1:5, "D", , 1]
  pout$multiOut[417, 1:5, "Hc_base", , 1]
  dim(pout$multiInitVar)
  pout$multiInitVar[417,,]
  pout$thinning[417,,]
  
  sx=1231 #1231: doesn't grow prior to cc, constant high mortlity, no change in dim vars
  plot_site(sx, pout$multiOut)
  pout$multiOut[sx, 1:15, 43, , 1]
  pout$multiOut[sx, 1:15, 30, , 1]
  pout$multiOut[sx, 1:15, 37, , 1]
  pout$multiOut[sx, 1:15, "D", , 1]
  pout$multiOut[sx, 1:15, "H", , 1]
  pout$multiOut[sx, 1:15, "Hc_base", , 1]
  pout$multiOut[sx, 1:15, "BA", , 1]
  pout$multiOut[sx, 1:15, "species", , 1]
  
  pout$multiOut[sx, 1:15, "ETS", , 1]
  pout$multiOut[sx, 1:15, "P0", , 1]
  pout$thinning[sx,,]
  
  
  #dim(pout$multiInitVar)
  pout$multiInitVar[sx,,]
  multiInitVarX[sx,,]
  # ok, looks like there's (417) some BA in an otherwise empty layerin init, that is very likely to not go down smoothly.
  
  
  multiInitVarX[1310,,]
  pout$multiInitVar[1310,,]
  which(pout$siteOrder[,1]==1310)
  pout$multiInitVar[407,,]
  pout$multiOut[1310,1,"D",,1]
  
  # ok, looks like there's (417) some BA in an otherwise empty layerin init, that is very likely to not go down smoothly
  
  
  
  
  
  
  pout$multiInitVar[1,,]
  pout$multiOut[1,1,"H",,1]
  pout$multiOut[1,1,"age",,1]
  
  
  
  thinmat_dist[1310,,]
  
  
  thinmatx_d0
  
  
  
  
  
  
  
}# end testing
###


######################################
#### STARTING RUN & DIST 0/1 LOOP ####
######################################
distxs <- 0:1
for(runx in runs){
  print(paste("run:", runx))
  for(distx in distxs){
    print(paste("dist", distx))
    #distx=1
    #runx=1
    starttime <- Sys.time()
    
    #### THINMAT ####
    if(distx==1) {
      
      # SALVAGE LOGGING WITHIN THINNING MATRIX
      # i.e. handling directly damaged volume
      
      if(salvlog==T){
        thinmat_dist[salvlogonly_ids,4:6,11] <- sample(c(pharv_salvage, 0), length(salvlogonly_ids), prob=c(salvlog.conduct.share, 1-salvlog.conduct.share), replace=T) # sample if salvage logging is performed with salvlog.conduct.share as probability
        thinmat_dist[mgmtreact_ids,4:6,11] <- pharv_salvage
      }
      
      if(mgmtreact==T){
        thinmat_dist[mgmtreact_ids,4:6,11] <- pharv_salvage
      } 
      
      
      if(mgmtreact==F & salvlog==F){
        thinmat_dist[dist_all,4:6,11] <- pharvx
      } 
      
      
      thinmat_dist[nosalvlog_ids,4:6,11] <- pharvx
      
      if(protectedareas) thinmat_dist[,4:6,11] <- thinmat_dist[,4:6,11] * mgmt_switch #0=protection, sets pharv to 0 
      
      
      # sxx <- 1781
      # sitex_xpand <- site_exprepl(sxx)
      # thinmat_nodistrepl[sitex_xpand[1],,]
      # thinmat_distrepl[sitex_xpand[1],,]
      # thinmat_dist[sitex_xpand[1],,]
      # thinmat_nodist[sitex_xpand[1],,]
      # thinmat_dists_v0.4_psgf[sxx,,]
      # 
      
      
      thinmat_dists_v0.4_psgf[38,,]
      thinmat_dist[38*2,,]
      site_exprepl(38)
      
      
      #dist_all
      
      
      thinmatx <- thinmat_dist
    }
    # disturbance switch off: untampered thinning matrix (just init)
    if(distx==0) thinmatx <- thinmat_nodist
    
    
    
    
    
    #### MGMT REACTION TO DISTURBANCE ####
    # salvage logging (i.e. removal of directly disturbed volume) controlled by thinning matrix
    # here: prioritisation of severely disturbed sites (> harprio.thresh)
    
    # mgmtreact.share: share of potential sites of mgmt reaction (>salvlog.thresh) where the mgmt reaction (= prioritisation in siteorder for tapio) is applied
    #### -- BY ORDER OF DAMAGED VOLUME ###
    # if(distx==1 & mgmtreact==T & mgmtreact.share<1 & mgmtreact.rand==F){
    #   setorder(disttab, -distv, id)
    #   disttabx <- disttab[distv>=salvlog.thresh,] # subset oreder list of disturbed sites > salvlog.thresh
    #   hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))] # extract ids, apply share
    #   sites_harvprio <-  site_exprepl(hprio_ids) # expand for replications
    #   n_harvprio<- length(sites_harvprio)
    #   
    #   nohpriotemp <- c(1:nSitesrepl)
    #   sites_noharvprio<- nohpriotemp[!nohpriotemp%in%sites_harvprio] # those not prioritised above
    #   n_noharvprio <- length(sites_noharvprio)
    #   print("n_harvprio+n_noharvprio")
    #   print(n_harvprio+n_noharvprio)
    #   print("unique ids:")
    #   print(length(unique(c(sites_harvprio, sites_noharvprio)))  )
    #   
    # }
    
    #### UPDATE: Replace mgmtreact.share with mgmtreact.thresh
    #### -- BY ORDER OF DAMAGED VOLUME ###
    # if(distx==1 & mgmtreact==T & mgmtreact.thresh>0 & mgmtreact.rand==F){
    #   setorder(disttab, -distv, id)
    #   hprio_ids <- disttab[distv>=mgmtreact.thresh, id] # subset oreder list of disturbed sites > salvlog.thresh
    #   #hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))] # extract ids, apply share
    #   sites_harvprio <-  site_exprepl(hprio_ids) # expand for replications
    #   n_harvprio<- length(sites_harvprio)
    #   
    #   nohpriotemp <- c(1:nSitesrepl)
    #   sites_noharvprio<- nohpriotemp[!nohpriotemp%in%sites_harvprio] # those not prioritised above
    #   n_noharvprio <- length(sites_noharvprio)
    #   print("n_harvprio+n_noharvprio")
    #   print(n_harvprio+n_noharvprio)
    #   print("unique ids:")
    #   print(length(unique(c(sites_harvprio, sites_noharvprio)))  )
    #   
    # }
    #####
    if(distx==1 & mgmtreact==T & mgmtreact.thresh>0 & mgmtreact.rand==F){
      sites_harvprio <- mgmtreact_ids
      sites_noharvprio <- c(nosalvlog_ids, salvlogonly_ids)
    }
    ####
    
    
    #### -- RANDOM SELECTION ### // not used, update if this should become necessary
    # if(distx==1 & mgmtreact==T & mgmtreact.share<1 & mgmtreact.rand==T){
    #   sites_harvprio <- sample(sites_harvprio, round(length(sites_harvprio)*mgmtreact.share), replace=F) # sampling from original sites_harprio 
    #   n_harvprio<-  length(sites_harvprio)
    #   sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%sites_harvprio] # those not selected above
    #   n_noharvprio<-  length(sites_noharvprio)
    #   
    # } 
    
    
    
    
    
    ##### CONTROL SITEORDER OUTSIDE OF SALVAGE LOGGING ####
    # Note: nodist is run first, so the siteorder needs to be set here
    
    
    if(distx==0 & fixso==T){
      siteorderX <- matrix(NA, nSitesrepl, nYears)
      ## PRE-DIST: prioritise undisturbed
      for(soy in 1:(distyear-1)){# 
        # for non-salvage logging years: first sample all nodist sites, then distsites (i.e. prioritise undisturbed sites)
        siteorderX[1:n_nodist,soy] <- sample(sites_nodist, length(sites_nodist), replace=F) #sample >10m3 disturbed sites first...
        siteorderX[(n_nodist+1):(n_nodist+n_dist),soy] <- sample(sites_dist, length(sites_dist), replace=F) #... then rest.
      }# for(soy in 1:(distyear-1))
      
      
      ## DIST - end: randomly sample (overwritten for salvage logging dist runs)
      for(soy in distyear:nYears){# 
        # random sampling (= back to prebas-internal randomised distribution)
        siteorderX[,soy] <- sample(c(1:nSitesrepl), nSitesrepl, replace=F) #sample >10m3 disturbed sites first...
      }
    }# if(distx==0 & fixso==T)
    
    # sites_dist
    # 
    # siteorderX[1:200,1]
    # 
    # any(sites_dist%in%siteorderX[1:200,1])
    # table(sites_dist%in%siteorderX[1:3700,1:3])
    # length(sites_nodist)
    # length(sites_dist)
    # 
    # 
    # #########
    
    
    
    
    
    
    ##### //CONTROL SITEORDER OUTSIDE OF MANAGEMENT REACTION ####
    
    
    
    # CONTROLLING SITE ORDER FOR SMANAGEMENT REACTION PRIORISATION ####
    
    if(distx==1 & mgmtreact==T){
      
      
      # UPDATE: previously, the siteorder of the prioritised stands (dist>10m3) was randomised each year for 3-5 years. all directly damaged volume is collected in the year of disturbance. salvage logging continues for 3-5 years in order to be able to go through all prioritised stands.
      # problem with that: the prioritised stands are tapio-managed until the harvlim is met, but the thinningmatrix/disturbance-induced harvests further down the siteorder list are still conducted in the year of disturbance, and (correctly) accounted for in totharv. --> harvlim is exceeded by 2-3million m3 in year of disturbance
      
      # solution: keep identical order of the prioritised stands, let the harvest limit be exceeded in the year of disturbance, and reduce the harvest limit by the overshoot in the next year
      
      # UPDATE #2:
      # salvage logging period should be a s short as possible to limit difference between disturbed/undisturbed runs
      # may vary according to final salvage logging approach and disturbance intensity, so use new parameter mgmtreact.period = n years of salvage logging (needs to be determined by sensitvity analysis)
      # --> loop
      
      for(salvlogyear in distyear:(distyear+mgmtreact.period-1)){
        siteorderX[1:n_harvprio,salvlogyear] <- sites_harvprio #sample >10m3 disturbed sites first...
        siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),salvlogyear] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
        
        
      }
      
      save(siteorderX, file="data/so_rcrashtest.Rdata")
      
      
      # 
      # siteorderX[1:n_harvprio,3] <- sites_harvprio #sample >10m3 disturbed sites first...
      # siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),3] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
      # ## !! these are then accounting for all harvests in year of disturbance, and salvage logging is not fully conducted (because harvesting stops before it reaches the end of harvprio sites)
      # ## --> continue like this in the next 2 years as well
      # # directly damaged wood still all collected in year of disturbance, but that should be fine
      # siteorderX[1:n_harvprio,4] <- sites_harvprio #sample/UPDATE: INSERT/ >10m3 disturbed sites first...
      # siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),4] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
      # siteorderX[1:n_harvprio,5] <- sites_harvprio
      # siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),5] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
      # # siteorderX[1:n_harvprio,6] <- sites_harvprio
      # # siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),6] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
      # # siteorderX[1:n_harvprio,7] <- sites_harvprio
      # # siteorderX[(n_harvprio+1):(n_harvprio+n_noharvprio),7] <- sample(sites_noharvprio, length(sites_noharvprio), replace=F) #... then rest.
      # # 
    }
    
    
    
    
    
    
    
    
    
    
    
    
    
    # if(fixsiteorder==1 & distx==0){ #ordererd by siteID until end of mgmtreact.period, after that randomised (but identical within run)
    #   siteorderX <- matrix(rep(1:nSites, 100), ncol=100, nrow=nSites, byrow=F)
    #   for(y in 7:100){
    #     siteorderX[,y] <- sample(1:nSites, nSites, replace=T)
    #   }
    # }
    
    #### REPLICATE
    
    # if(nrepl>1){
    #   
    #   
    #   #### //REPLICATE
    #   
    #   
    #   
    #   # siteinfo
    #   dim(siteInfoX)
    #   siteInfoX[1,]
    #   
    #   siteInfoXrepl<- matrix(NA, nrow=nSitesrepl, ncol=12)
    #   dim(siteInfoXrepl)
    #   
    #   # multiinitvar
    #   
    #   
    #   dim(multiInitVarX)
    #   multiInitVarXrepl <- array(NA, dim=c(nSitesrepl,7,6))
    #   dim(multiInitVarXrepl)
    #   
    #   # areas
    #   areasxrepl <- rep(areasx/nrepl, nrepl)
    #   
    #   
    #   # thinmat
    #   
    #   dim(thinmatx)
    #   thinmatxrepl <- array(NA, dim=c(nSitesrepl,9,11))
    #   
    #   # initClcutRatio
    #   dim(initCLcutRatio_yos0.10)
    #   initCLcutRatio_yos0.10repl <- matrix(NA, nrow=nSitesrepl, ncol=6)
    #   
    #   
    #   for(sitex in 1:nSites){
    #     
    #     #sitex=2
    #     sitex_xpand <- ((sitex-1)*nrepl+1):((sitex-1)*nrepl+nrepl)
    #     
    #     for(sx in sitex_xpand){
    #       siteInfoXrepl[sx, ] <- siteInfoX[sitex,]
    #       multiInitVarXrepl[sx,,] <- multiInitVarX[sitex,,]
    #       thinmatxrepl[sx,,] <- thinmatx[sitex,,]
    #       initCLcutRatio_yos0.10repl[sx,] <- initCLcutRatio_yos0.10[sitex,]
    #       
    #     } # sx loop
    #     
    #     
    #     
    #     
    #     #siteInfoXrepl[11,] # checking
    #     
    #     
    #   }# sitex loop
    #   
    #   
    #   # reassigning
    #   siteInfoX<- siteInfoXrepl
    #   multiInitVarX <- multiInitVarXrepl
    #   thinmatx <- thinmatxrepl
    #   initCLcutRatio_yos0.10 <- initCLcutRatio_yos0.10repl
    #   
    #   
    # }# if repl>1
    
    
    ## BUGIFX/WORKAROUND (2025): nesterov index calculations (always switched on) do not get along with single-climID input. 
    # so here: introducing identical climid 2 (so the input is in multi-row matrix format) used by sites 1:10
    par2 <- matrix(rep(par,2), 2, length(par), byrow=T)
    tair2 <- matrix(rep(tair,2), 2, length(tair), byrow=T)
    vpd2 <- matrix(rep(vpd,2), 2, length(vpd), byrow=T)
    precip2 <- matrix(rep(precip,2), 2, length(precip), byrow=T)
    co22 <-matrix(rep(co2,2), 2, length(co2), byrow=T)
    
    siteInfoX[, 2] <- 1
    siteInfoX[1:10, 2] <- 2
    
    
    
    #### INITIALISE PREBAS ####
    
    
    ##### 2510 TROUBLESHOOTING ####
    #ts25
    
    if(ts25) save(siteInfoX, multiInitVarX, thinmatx, defaultThinx, mgmt_switch, ClCutx, initCLcutRatio_yos0.10, par2, tair2, vpd2, precip2, co22, harvlim_stat_nodist, siteorderX, cutareasX, areasx, thin_ba.range.position, initsoilc, pTapioX, file=paste0("testout/initobj_d", distx, "_v0.1.Rdata"))
    
    
    
    if(cutarealimits==F){
      cutareasX[,c(1,3,5)] <- -999.1
    }
    
    if(exists("cutarea_manual_cc")){
      cutareasX[,1] <- cutarea_manual_cc
    }
    
    # if(exists("cclimiter")){
    #   cutareasX[,1] <- 1e9
    # }
 
    
    
    
    
    if(!exists("thin_ba.range.position")) thin_ba.range.position <- 0.5 # create thinning ba range modifier if it's not manipulated (0.5 default)
    
    initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites*nrepl), 
                             #initPrebas=initmultisite2(nYearsMS = rep(nYears, nSites), 
                             #siteInfo=as.matrix(si10), 
                             #multiInitVar=as.array(miv10), 
                             siteInfo=as.matrix(siteInfoX), 
                             multiInitVar=as.array(multiInitVarX),
                             area=areasx,
                             mortMod = mortmodx,
                             #multiThin=thinmat, #no disturbances, just init via thinmat
                             #multiThin=thinmat_dists_v0.4_psgf,
                             multiThin=thinmatx, 
                             multiNthin=rep(9, nSites*nrepl),
                             defaultThin = defaultThinx*mgmt_switch, # 1:nsitesrepl; all 1 except for 0 for protected areas (if protectedareas=T)
                             ClCut = ClCutx*mgmt_switch, 
                             fixBAinitClearcut = 1.,
                             initCLcutRatio=as.matrix(initCLcutRatio_yos0.10),
                             energyCut = 1.,
                             PAR = as.matrix(par2),
                             TAir = as.matrix(tair2),
                             VPD = as.matrix(vpd2),
                             Precip = as.matrix(precip2),
                             CO2 = as.matrix(co22),
                             yassoRun=1,
                             soilC=initsoilc)
                            # limPer = thin_ba.range.position,
                             #tapioPars=as.array(pTapioX))
    # initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.
    print("init done")
    if(exists("getinitonly")) stop("stop here, getinitonly exists...")
    
    #### RUN PREBAS ####
    if(distx==0){
      pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat_nodist, siteOrder = siteorderX,  clcutlimiter = cclimiter)
      #  stop("d0 run in pout")
      #pout<- multiPrebas(initPrebas)
      if(dynharvlim>0){
        harvlim_stat_dist <- pout$HarvLim # fixing harvest limit as output by the nodist run for the dist run to keep things comparable; 
        if(harv.overshoot>0){ # decrease by overshoot if exists, otherwise leave both identical 
          harvlim_stat_dist[distyear+1,1] <-   harvlim_stat_dist[distyear+1,1]-harv.overshoot
        }
      }
      #NOTE: harvovershoot needs to be checked!!
      # pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat)
    }
    #stop("stop after d0 run, remove me please!")
    if(distx==1){
      #pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat, siteOrder = siteorderX)
      #
      print("distrun starts...")
      pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat_dist, siteOrder = siteorderX, clcutlimiter = cclimiter)
      #pout<- multiPrebas(initPrebas)
      print("distrun done")
      #save(pout, file=paste0("data/prebout_deadwoodimplementtest.Rdata"))
      
      
      
    }
    
    
    
    
    
    # !! first 3 yos set to low harvests to check dist via thin
    
    runname <- paste0("dist", distx, "_pharv", pharvx, "_mgmt.", mgmtx, addinf, "_run", runx)
    
    
    moutxx <- pout$multiOut
    cutareasxx <- pout$cutAreas
    harvlimxx <- pout$HarvLim
    totharvxx <- pout$totHarv
    siteorderxx <-pout$siteOrder
    thinmatxx <-pout$thinning
    menergyxx <-pout$multiEnergyWood
    soilcxx <-pout$soilC
    outdistxx <- pout$outDist
    
    
    #### DEADWOOD INIT ####
    # post-processing, based on NFI9 2.8m3/ha average for southern Finland 
    # calculate decay based on max diameter (min 10cm, otherwise not counted in NFI...) here, then add to output deadwood
    #  
    # 
    #  par1 <- c(0.22406007,195.16571750,20.00788979,0.25003240,3.90739583,0.90777990,
    #                 0.29990356,0.40000000,0.50000000,0.03002172,1.79017546,0.28690180,
    #                 0.39976573,0.38006730,180.23481660,0.01052194,855.00952220,0.97559558,
    #                 0.80000000,0.68700000,0.40000000,0.44000000,0.47000000,0.64000000,
    #                 0.84000000,1.00000000,1.00000000,1.00000000,1.40000000,1250.00000000,
    #                 0.00000000, 33.00000000,0.03000000,0.00066900, -2.65300000,0.05500000,
    #                 -0.03000000,0.07000000,20.00788979,0.00000000,1,2.7801,0.9395,1.191,1,2.5,0.8,
    #                 9.999,.66)
    # par2 <- c(1.585611e-01,1.833353e+02,2.002536e+01,2.503559e-01,9.728822e+00,1.764810e+00,
    #                 2.694873e-01,4.000000e-01,5.000000e-01,3.005746e-02,1.700265e+00,2.567875e-01,
    #                 4.996872e-01,4.660972e-01,2.000728e+02,5.568057e-03,1.037631e+03,4.001300e-01,
    #                 6.000000e-01,8.740000e-01,1.000000e-01,2.800000e-01,3.800000e-01,4.800000e-01,
    #                 5.800000e-01,2.000000e+00,2.000000e+00,1.000000e+00,1.400000e+00,1.250000e+03,
    #                 0.000000e+00,3.700000e+01,3.000000e-02,3.270000e-04,-2.948000e+00,5.900000e-02,
    #                 -3.000000e-02,8.000000e-02,2.002536e+01,0.000000e+00,1,4.1263,0.9428,0.912,1,2.5,0.8,
    #                 9.999,.60)
    # par3 <- c(0.17815383,216.13110400, 40.56651551,0.31592870,0.96149996,1.43787917,
    #                 0.21899819,0.40000000,0.50000000,0.03011309,1.94740316,0.49585742,
    #                 0.38946665,0.48527250,101.14578740,0.02440534,1064.46260000,0.40215544,
    #                 0.80000000,0.00000000,0.35000000,0.50000000,0.64000000,0.75000000,
    #                 0.94000000,1.00000000,1.00000000,2.00000000,1.40000000,1250.00000000,
    #                 0.00000000,37.00000000,0.03000000,0.00064400,-3.32400000,0.13500000,
    #                 -0.03000000,0.01500000,40.56651551,0.00000000,1,0,1.1,1.091,1,2.5,0.8,
    #                 9.999,.46)
    #  library(data.table)
    #  dwpar <- data.table(spec=1:3)
    #  dwpar[, p1:=c(par1[35], par2[35], par3[35])]
    #  dwpar[, p2:=c(par1[36], par2[36], par3[36])]
    #  dwpar[, p3:=c(par1[37], par2[37], par3[37])]
    #  dwpar[, p4:=c(par1[44], par2[44], par3[44])]
    #  dwpar
    #  fwrite(dwpar, file="data/deadwood_parameters.csv")
    #  dwpar <- fread("data/deadwood_parameters.csv")
    #  
    #  
    #  
    #  
    #  
    #  
    #  initVolume (Vinit)
    #  percentage of Volume across the years (perV)
    #  diameter (D)
    #  perV = 
    #    exp(-exp(pCrobas[35,species] + pCrobas[36,species]*(1:nYears) + 
    #               pCrobas[37,species]*D + pCrobas[44,species]))
    #  deadWood = Vinit * perV
    #  deadWood is the volume of dead wood from year 2 to the end of the simulations
    #  11:39
    #  you can then add this values to the output of the model
    #  
    #  load("data/prebout_deadwoodimplementtest.Rdata")
    
    dwpar <- fread("data/deadwood_parameters.csv")
    dw_initvol <- 2.8 # initial m3/ha deadwood
    spec <- moutxx[,1,"species",1,1]
    d <- moutxx[,1,"D",1,1]
    d <- pmax(d, 10) # min dimension for NFI to consider something deadwood...
    
    nYears=100
    initdw <- matrix(0, nSitesrepl, nYears)
    # calculate remaining vol based on prebas-internal equation using d & spec-specific parameters
    for(y in c(1:nYears)){
      initdw[,y] <- round(unlist(exp(-exp(dwpar[spec,2] + dwpar[spec,3]*y + dwpar[spec,4]*d + dwpar[spec,5]))*dw_initvol), 3)
    }
    
    pout$multiOut[,,"DeadWoodVolume",1,1] <-  pout$multiOut[,,"DeadWoodVolume",1,1] + initdw # and add to prebas output deadwood vol
    
    #        
    #     plot(moutxx[88,,"DeadWoodVolume",1,1])
    # moutxx[88,,"DeadWoodVolume",1,1]
    #     
    #     plot(initdw[1,])
    #     plot(initdw[2,])
    #     points(initdw[777, ])
    #        initdw[,100]
    #       range(initdw[, 77]) 
    #        plot(unlist(c))
    #        
    #        initdw[2,90]
    #       
    #       
    #     
    #########
    
    moutxx <- pout$multiOut
    bioindxx<- calBioIndices(pout)
    gvxx <- GVmodByVegType(pout)
    
    
    
    save(moutxx, cutareasxx, harvlimxx, totharvxx, siteorderxx, thinmatxx, bioindxx, gvxx, menergyxx, soilcxx, outdistxx, file=paste0("data/prebasout/pout_", runname, ".Rdata"))
    
    print(paste("Run", runname, "saved. SiteOrder check: ", pout$siteOrder[42, 42], "; runtime: ", round(Sys.time()-starttime)))
    
    
    if(distx==0){
      siteorderX <- pout$siteOrder
    }
    if(distx==1){
      rm(siteorderX)
    }
    
    
    
    vmeans <- data.table(year=1998:2097, vmean=apply(moutxx[,,"V",,1], 2, sum, na.rm=T)/dim(moutxx)[1])
    print(ggplot(vmeans, aes(x=year, y=vmean))+
            geom_line()+
            ggtitle(paste(runname))+
            ylim(0, max(vmeans$vmean)))
    
  }
  
}

if(doplot){
  source("r/multirun_disteffectplot_v0.9.2_sourceversion.R")
}

if(FALSE){
  # ENDRUN
  # 
  
  
  
  
  plot(totharvxx/1e6)
  
  plot(pout$HarvLim[,1])
  plot(pout$totHarv)
  
  plot(apply(moutxx[,,30,,1], 2, sum))
  
  
  #  lines(harvlimxx[,1]/1e6)
  # #  which(mgmt_switch==0)
  # # 
  # # disttab[distv>20,]
  # # which(mgmt_switch==0)
  # # plot_site(2491, mout)
  # # 
  # # disttab[id==2491,]
  # # mout[20,,8,,1]
  # # mout[2399,,8,,1]
  # # 
  # # disttab[id==2399,]
  # # mout <- pout$multiOut
  # # pout$multiOut[20, 1:100, 42, ,1]
  # #   
  #  
  # str(gvxx)
  # str(gvxx$GVmod)
  # gvxx["Wag_srhb",1,]
  # gvxx[,1,1]
  # 
  
  
  ##### PREBAS OUTPUT CHECK FOR LAURI
  
  # pout: multiPrebas or regionPrebas output object
  str(pout)
  
  moutxx <- pout$multiOut
  names(moutxx[1,1,,1,1])
  
  # annual means
  varx=30
  varsum <- data.table(year=1998:2097, varx=apply(moutxx[,,varx,,1], 2, sum, na.rm=T)/dim(moutxx)[1])
  
  
  ggplot(varsum, aes(x=year, y=varx))+
    geom_line()+
    ggtitle(paste(runname))+
    ylim(0, max(varsum$varx))+
    ylab(paste0(varx))
  
  varx=7
  varsum <- data.table(year=1998:2097, varx=apply(moutxx[,,varx,,1], 2, sum, na.rm=T)/dim(moutxx)[1])
  
  
  ggplot(varsum, aes(x=year, y=varx))+
    geom_line()+
    ggtitle(paste(runname))+
    ylim(0, max(varsum$varx))+
    ylab(paste0(varx))
  
  
  plot_site(1690*2)
  varx="age"
  yx=1
  hist(moutxx[,yx,varx,,1], breaks=100)
  
  yx=100
  hist(moutxx[,yx,varx,,1], breaks=100)
  
  yx=50
  hist(moutxx[,yx,varx,,1])
  
  moutxx[3400,,7,,1]
  
  
  
  
  
  
  
  
  sitex=3000
  lx=6
  plot(moutxx[sitex,, "age",lx,1])
  
  modt<- mout_to_dt(1:44, moutxx)
  
  
  str(modt)
  modt[BA>0, mean(age), by=year]
  
  
  
  
  dim(initCLcutRatio_yos0.10)
  
  initCLcutRatio_yos0.10[1:10,]
  
  # # annual totals
  # totrems <- data.table(year=1998:2097, totrems=apply(moutxx[,,"VroundWood",,1], 2, sum, na.rm=T))
  # 
  # 
  # plot_site(42)
}

