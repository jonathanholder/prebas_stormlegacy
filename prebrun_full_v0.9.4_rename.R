# current development version --  copy for batch jobs

.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)

setwd("/scratch/project_2000994/jholder/resonate_cs1/prebastest")
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
source("r/functions.R") # plotting and summary functions

#### SETTINGS ####

runs <- 1:2 # runs, integer vector !! NOT NUMBER OF RUNS
nrepl <- 2 # replication factor; splits each plot into nrepl subplots with identical init and thinmat treatment; aim: internalise variation due to randomised mgmt (btw runs --> plot level)
addinf <- "_distx1.5test" # lead with "_"

pharvx <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
pharv_salvage <- 0.9 # pharv for those plots that are salvage logged, i.e. share of damaged wood collected. note: 0.9 should correspond to 'all harvested', as the rest is considered harvest residues in reg mgmt...
salvlog <- T # salvage logging switch //UPDATE: now representing salvage logging in narrow sense, i.e. the removal of directly damaged trees
mgmtreact <- T # additional switch: extended management reaction , i.e. prioritisation of stands to be checked for tapio maturity (siteorder)

mgmtx<- "reg.updt.full"
#mgmtx <- "reg.updt.none1-2" # mgmt regime:
# "reg.none1-3" = default management starting in yos 4 (i.e. after disturbance)
# "reg.none1-2" = in year of dist (i.e. for salvlog=T)
# "none" = well...
regrowfact <- 0.5 #regrowth factor (share of relative disturbed ba that is introduced as 1.3m seedlings, relative to default initial planting density)
dist_x_1.5 <- T  #switch to increase dist intensity by 50% (just multiply distvol...)
salvlog.thresh <- 4 # threshold (m3/ha) for disturbance intensity over which stands are potentially salvage logged / prioritised in tapio mgmt // UPDATE: now used as threshold for removal of directly damaged timber; share (of these!) that is prioritised for additional management reaction steered by mgmtreact.share
fixso <- T # fixing the siteorder between run pairs wherever possible (i.e. in all but salvage logging years) !!! including prioritisation of undisturbed plots prior to disturbance year
distyear <- 4 # year of disturbance (yos)
mgmtreact.period <- 3 # n years of salvage logging/prioritisation of intensively disturbed sites (or those sites earmarked....)

#mgmtreact.share <- 0.23
mgmtreact.share <- 0.23

mgmtreact.rand <- F


harv.overshoot <-  0 # missmatch between harvest limit and realised harvests (m3); as thinning matrix induced removal of directly damaged volume over harvprio.thres is applied even after tapio-based management stops due to harvlim being met.
# differs btw different settings of mgmtreact.share and especially salvlog.thresh.

# mgmtreact.share <- 0.15, salvlog.thresh = 4: # --> 2.25e6
# mgmtreact.share <- 0.23, salvlog.thresh = 4: # --> 1.7e6
# mgmtreact=F: --> 5.8e6 (randomisation includes few disturbed stands)




#distx <- 1 # disturbance switch 0/1 --> removed, prebas is run with and without dist automatically (keeping siteorder identical when possible between run pairs)


### next: 20 runs nosalvlog_v0.ibfra
# then: multirun_disteffectplot v0.6 for salvlog and nosalvlog
# then: multiscenplotting, first for all, then create loop for all
# --> common scales etc

# LOADING DATA ####
disttab <- fread("data/disttab_v0.1.csv")
load("data/siteInfo_ps.gapf_v0.1.Rdata") #siteInfoX
load("data/thinningmat_toinit_v0.1.Rdata")# thinmat
#load("data/multiInitVar_gapf.ps_v0.1.Rdata")# multiInitVarX; no species indicated for regrowth layers
load("data/harvlims_v0.1.Rdata") #harvlim_y1.98_plateau14

load("data/harvlims_v2_91.2090.2100.Rdata") # harvlim_1991.2090, harvlim_1991.2100; based on recorded harvest 1991-2022; disaggregated from regional harvest data (1991-2014: metsäkeskus, 2015-22: maakunta)


load("data/plotareas_v0.1.rData") #areasx
areasx<- rep(areasx/nrepl, nrepl)


load("data/thinmat_dists_v0.3_psgf.Rdata") #thinmat_dists_v0.3_psgf // version with regrowth!!
load("data/multiInitVar_ps.gf_v0.2.Rdata") #multiInitVarX; v0.2 includes regrowth layer species indication; should work without disturbance as well, then nothing gets introduced in that layer and it stays empty (to check)
load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact", regrowfact, ".Rdata"))#thinmat_dists_v0.4_psgf



load("data/thinmat_dists_v0.5_psgf_distvol*1.5.Rdata")# thinmat_dists_v0.5_psgf


load("data/initCLcutRatio_fixba_v0.1.Rdata") # initCLcutRatio_yos0.10, fixBAinitClearcut_1; ba shares: automatically for devclasses >3, devclasses 1,2: based on yos 10 
#load("data/cutareasX_v0.1.Rdata") #cutareasX, based on 2015-2020 means of most relevant maakuntas
#load("data/cutareasX_plusccarea3.Rdata") # cutareasX_plusccarea3
load("data/cutareasX_v0.2.Rdata") # updated for new higher harvlims (fc/mkta/1991-2022)

#### SIMPLE ADD INFO ####
nSites <- nrow(siteInfoX)
maxNlayers <- 6
nYears <- 100
nSitesrepl <- nSites*nrepl


# plot(cutareasX_plusccarea3[,1])
# points(cutareasX[,1], col="red", pch=3)
# cutareasX <- cutareasX_plusccarea3
cutareasX <- cutareasX2
cutareasX[1:40,1] <- cutareasX[1:40,1]*1.8


#
#### THINNINGS MATRIX ####
if(dist_x_1.5==F) thinmat_dist <- thinmat_dists_v0.4_psgf
if(dist_x_1.5==T) thinmat_dist <- thinmat_dists_v0.5_psgf


thinmat_dist[,,6] <- pmax(0, (thinmat_dist[,,6])) # if distv > V, there can be negative ba 'disturbance thinnings' --> set ba to 0 (=CC) // important for dist*1.5

thinmat_dist[38,,]

# originally, year of disturbance was hardcoded as 3 everywhere. elsewhere, it has been replaced by param distyear. In pre-processed thinning matrix, everything connected to disturbance is in thinningnums 4:7 (4:6 disturbance as thinning, 7 regrowth)
# --> just replace all yos 3s here by distyear
distyear3<- which(thinmat_dist[,4:7,"yos"]==3, arr.ind = T) 
thinmat_dist[,4:7,"yos"][distyear3] <- distyear
#table(thinmat_dist[,,"yos"]) #checking
thinmat_dist[38,,]


thinmat_nodist <- thinmat




#load("data/prebruns_devclass3init_v0.1.Rdata") # for checking init values

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")


# transect weather data (provided manually by francesco)
#load("data/weatherTran.rda")

# UPDATE
# new weather data: RCP 2.6 CanESM2 AOI means, see
load("data/weather_aoimeans_91-2090_r26_canesm.Rdata")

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


### siteorder / salvage logging stuff



av_gf[, vkilled_tot:=max(vkilled_tot), by=id] # gapfilling: some undisturbed cohorts in diturbed plots have vkilled_tot == 0, leads to double-accounting as disturbed and undisturbed

#### SALVAGE LOGGING: HARVEST PRIORISATION ####
# salvage logging by putting disturbed (>=salvlog.thresh) on top of siteorder for 3 (4) years
# main bit in loop, here: get disturbed ids 
if(mgmtreact==T){
  if(nrepl==1){
    if(dist_x_1.5==F){
      av_gf[vkilled_tot>=salvlog.thresh, salvlog:=T]
      av_gf[vkilled_tot<salvlog.thresh, salvlog:=F]
      av_ps[V_killedstorm>=salvlog.thresh, salvlog:=T]
      av_ps[V_killedstorm<salvlog.thresh, salvlog:=F]
      
      sites_harvprio<- c(av_ps[V_killedstorm>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
      sites_noharvprio<- c(av_ps[V_killedstorm<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
      
      n_harvprio <- length(sites_harvprio)
      n_noharvprio <- length(sites_noharvprio)
      
      
      
      
      
    } #dist_x_1.5==F
    if(dist_x_1.5==T){# a bit awkward, but consistent. 
      av_gf[vkilled_tot*1.5>=salvlog.thresh, salvlog:=T]
      av_gf[vkilled_tot*1.5<salvlog.thresh, salvlog:=F]
      av_ps[V_killedstorm*1.5>=salvlog.thresh, salvlog:=T]
      av_ps[V_killedstorm*1.5<salvlog.thresh, salvlog:=F]
      
      sites_harvprio<- c(av_ps[V_killedstorm*1.5>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
      sites_noharvprio<- c(av_ps[V_killedstorm*1.5<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
      
      n_harvprio <- length(sites_harvprio)
      n_noharvprio <- length(sites_noharvprio)
    } #dist_x_1.5==T
  } # nrepl==1
  if(nrepl>1){
    if(dist_x_1.5==F){
      av_gf[vkilled_tot>=salvlog.thresh, salvlog:=T]
      av_gf[vkilled_tot<salvlog.thresh, salvlog:=F]
      av_ps[V_killedstorm>=salvlog.thresh, salvlog:=T]
      av_ps[V_killedstorm<salvlog.thresh, salvlog:=F]
      
      sites_harvprio<- c(av_ps[V_killedstorm>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
      sites_noharvprio<- c(av_ps[V_killedstorm<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])

      
      
      sites_harvprio<- site_exprepl(sites_harvprio) # expand for replicates
      sites_noharvprio<- c(sapply(sites_noharvprio, site_exprepl))
      
      n_harvprio <- length(sites_harvprio)
      n_noharvprio <- length(sites_noharvprio)
    } #dist_x_1.5==F
    if(dist_x_1.5==T){# a bit awkward, but consistent. // and wrong? needs to be checked (harvests>harvlim...) 
      av_gf[vkilled_tot*1.5>=salvlog.thresh, salvlog:=T]
      av_gf[vkilled_tot*1.5<salvlog.thresh, salvlog:=F]
      av_ps[V_killedstorm*1.5>=salvlog.thresh, salvlog:=T]
      av_ps[V_killedstorm*1.5<salvlog.thresh, salvlog:=F]
      
      sites_harvprio<- c(av_ps[V_killedstorm*1.5>=salvlog.thresh, unique(id)], av_gf[vkilled_tot>=salvlog.thresh, unique(id)])
      sites_noharvprio<- c(av_ps[V_killedstorm*1.5<salvlog.thresh, unique(id)], av_gf[vkilled_tot<salvlog.thresh, unique(id)])
      
      sites_harvprio<- site_exprepl(sites_harvprio) # expand for replicates
      sites_noharvprio<- c(sapply(sites_noharvprio, site_exprepl))
      
      n_harvprio <- length(sites_harvprio)
      n_noharvprio <- length(sites_noharvprio)
    } #dist_x_1.5==T
  } #if nrepl>1
} #salvlog ==T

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

# sites_harvprio<- c(sapply(sites_harvprio, site_exprepl))# expand for replicates
# sites_noharvprio<- c(sapply(sites_noharvprio, site_exprepl))
# n_harvprio <- length(sites_harvprio)
# n_noharvprio <- length(sites_noharvprio)

sites_dist<- c(av_ps[V_killedstorm>0, unique(id)], av_gf[vkilled_tot>0, unique(id)])
sites_nodist<- c(av_ps[V_killedstorm==0, unique(id)], av_gf[vkilled_tot==0, unique(id)])

n_dist <- length(sites_dist)
n_nodist <- length(sites_nodist)

if(nrepl>1){ #expand if there's replication 
  sites_dist <- c(sapply(sites_dist, site_exprepl))# expand for replicates
  sites_nodist<- c(sapply(sites_nodist, site_exprepl))
  n_dist <- length(sites_dist)
  n_nodist <- length(sites_nodist)
}



if(nrepl>1){
  
  
  #### //REPLICATE
  
  
  
  # siteinfo
  dim(siteInfoX)
  siteInfoX[1,]
  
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
  
  
  for(sitex in 1:nSites){
    
    #sitex=2
    sitex_xpand <- site_exprepl(sitex)#((sitex-1)*nrepl+1):((sitex-1)*nrepl+nrepl)
    
    for(sx in sitex_xpand){
      siteInfoXrepl[sx, ] <- siteInfoX[sitex,]
      multiInitVarXrepl[sx,,] <- multiInitVarX[sitex,,]
      thinmat_nodistrepl[sx,,] <- thinmat_nodist[sitex,,]
      thinmat_nodistrepl[sx,,2] <- sx
      thinmat_distrepl[sx,,] <- thinmat_dist[sitex,,]
      thinmat_distrepl[sx,,2] <- sx
      # thinmat_distrepl[187,,] 
      
      
      initCLcutRatio_yos0.10repl[sx,] <- initCLcutRatio_yos0.10[sitex,]
      
    } # sx loop
    
    
    
    
    #siteInfoXrepl[11,] # checking
    
    
  }# sitex loop
  
  
  
  # reassigning
  siteInfoX<- siteInfoXrepl
  multiInitVarX <- multiInitVarXrepl
  thinmat_dist <- thinmat_distrepl
  thinmat_nodist <- thinmat_nodistrepl
  initCLcutRatio_yos0.10 <- initCLcutRatio_yos0.10repl
  
  
}# if repl>1


if(salvlog==T){
  thinmat_dist[sites_harvprio,4:6,11] <- pharv_salvage
  thinmat_dist[sites_noharvprio,4:6,11] <- pharvx
}


# if(salvlog==T){
#   thinmat_dist[sites_harvprio,4:6,11] <- pharv_salvage
#   thinmat_dist[sites_noharvprio,4:6,11] <- pharvx
# }

thinmat_dist[site_exprepl(38),,]


#  used in loop to prioritise disturbed plots 
# change pharvtrees of salv logged sites in thinmat processing below. 
n_harvprio

# trun$HarvLim
# trun$totHarv
# harvlim_stat2 <- harvlim_stat
# harvlim_stat2[1:5,1] <- 100
# harvlim_nomgmt <- harvlim_stat2
# harvlim_nomgmt[,1] <- 100

#### PREBAS LOOP RUNS ####
thinmat_dists_v0.4_psgf[2399,,]

distxs <- 0:1

thinmat_dist[site_exprepl(38)[1],,]
thinmat_dist[site_exprepl(38)[2],,]

thinmat_dist[site_exprepl(409)[2],,]

dim(thinmat_dist)
dim(multiInitVarX)
dim(siteInfoXrepl)



length(sites_nodist)+length(sites_dist)
any(sites_nodist%in%sites_dist)

length(sites_harvprio)
length(sites_noharvprio)



######################
### STARTING LOOP ####
######################

# distx=0
# runx=1


for(runx in runs){
  print(paste("run:", runx))
  starttime <- Sys.time()
  for(distx in distxs){
    print(paste("dist", distx))
    #distx=1
    #runx=1
    
    #### THINMAT ####
    if(distx==1) thinmatx <- thinmat_dist
    
    # disturbance switch off: untampered thinning matrix (just init)
    if(distx==0) thinmatx <- thinmat_nodist
    
    
    #### MGMT REACTION TO DISTURBANCE ####
    # salvage logging (i.e. removal of directly disturbed volume) controlled by thinning matrix
    # here: prioritisation of severely disturbed sites (> harprio.thresh)
    
    # mgmtreact.share: share of potential sites of mgmt reaction (>salvlog.thresh) where the mgmt reaction (= prioritisation in siteorder for tapio) is applied
    #### -- BY ORDER OF DAMAGED VOLUME ###
    if(distx==1 & mgmtreact==T & mgmtreact.share<1 & mgmtreact.rand==F){
      setorder(disttab, -distv, id)
      disttabx <- disttab[distv>=salvlog.thresh,] # subset oreder list of disturbed sites > salvlog.thresh
      hprio_ids<-  disttabx[, id][1:(round(nrow(disttabx)*mgmtreact.share))] # extract ids, apply share
      sites_harvprio <-  site_exprepl(hprio_ids) # expand for replications
      n_harvprio<- length(sites_harvprio)
      
      nohpriotemp <- c(1:nSitesrepl)
      sites_noharvprio<- nohpriotemp[!nohpriotemp%in%sites_harvprio] # those not prioritised above
      n_noharvprio <- length(sites_noharvprio)
      print("n_harvprio+n_noharvprio")
      print(n_harvprio+n_noharvprio)
      print("unique ids:")
      print(length(unique(c(sites_harvprio, sites_noharvprio)))  )
      
    }
    #### -- RANDOM SELECTION ###
    if(distx==1 & mgmtreact==T & mgmtreact.share<1 & mgmtreact.rand==T){
      sites_harvprio <- sample(sites_harvprio, round(length(sites_harvprio)*mgmtreact.share), replace=F) # sampling from original sites_harprio 
      n_harvprio<-  length(sites_harvprio)
      sites_noharvprio <- (1:nSitesrepl)[!(1:nSitesrepl)%in%sites_harvprio] # those not selected above
      n_noharvprio<-  length(sites_noharvprio)
      
    } 
    
    
    
    
    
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
      # UPDATE: prioritise sites for 5 years, just to make sure that there's enough time to conduct all salvage loggings (lower thresholds and dist'*1.5...)
      #siteorderX
      # legacy, randomises siteorders across all simyears. use autogenerated siteorder from nodistrun for now. reorder yos 3 only.
      # siteorderx <- matrix(9999, nrow=nsites, ncol=nyears)
      # for(yearx in c(1:nyears)){
      #   siteorderX[,yearx] <- sample(1:nsites, nsites, replace=F)
      # }
      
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
        
        #print(paste("unique ids in salvlog year", salvlogyear, ":", length(unique(siteorderX[, salvlogyear]))))
        print(paste("salvlogyear loop completed for salvlogyear", salvlogyear))
      }
      
      save(siteorderX, file="data/so_rcrashtest.Rdata")
      
      siteorderX[1:10, 1:10]
      siteorderX[50:120, 3:6]
      
      
      
      
      # 
      # 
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
    
    ## initprebas inputs should be ok
    # next up: get siteorder replication-compatible
    
    
    
    
    #### INITIALISE PREBAS ####
    
    
    # print("nSites:")
    # print(nSites*nrepl)
    # print("dims multiInitVarX:")
    # print(dim(multiInitVarX))
    # print("dims areasx:")
    # print(dim(areasx))
    # print("dims thinmatx:")
    # print(dim(thinmatx))
    # print("dims siteInfoX:")
    # print(dim(siteInfoX))
    # print("dims cutareasX:")
    # print(dim(cutareasX))
    # print("dims siteorderX:")
    # print(dim(siteorderX))
    # 
    
    initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites*nrepl), 
                             #initPrebas=initmultisite2(nYearsMS = rep(nYears, nSites), 
                             #siteInfo=as.matrix(si10), 
                             #multiInitVar=as.array(miv10), 
                             siteInfo=as.matrix(siteInfoX), 
                             multiInitVar=as.array(multiInitVarX),
                             area=areasx,
                             #mortMod = 1.,
                             #multiThin=thinmat, #no disturbances, just init via thinmat
                             #multiThin=thinmat_dists_v0.4_psgf,
                             multiThin=thinmatx, 
                             multiNthin=rep(9, nSites*nrepl),
                             defaultThin = defaultThinx,
                             ClCut = ClCutx, 
                             fixBAinitClearcut = 1.,
                             initCLcutRatio=as.matrix(initCLcutRatio_yos0.10),
                             PAR = par,
                             TAir = tair,
                             VPD = vpd,
                             Precip = precip,
                             CO2 = co2)
    initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.
    print("init done")
    #### RUN PREBAS ####
    if(distx==0){
      pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat_nodist, siteOrder = siteorderX, cutAreas=cutareasX)
      # pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat)
    }
    if(distx==1){
      #pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat, siteOrder = siteorderX)
      #
      print("distrun starts...")
      pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat_dist, siteOrder = siteorderX, cutAreas=cutareasX)
      print("distrun done")
      
    }
    
    # !! first 3 yos set to low harvests to check dist via thin
    
    runname <- paste0("dist", distx, "_pharv", pharvx, "_mgmt.", mgmtx, addinf, "_run", runx)
    
    
    moutxx <- pout$multiOut
    cutareasxx <- pout$cutAreas
    harvlimxx <- pout$HarvLim
    totharvxx <- pout$totHarv
    siteorderxx <-pout$siteOrder
    thinmatxx <-pout$thinning
    
    
    save(moutxx, cutareasxx, harvlimxx, totharvxx, siteorderxx, thinmatxx, file=paste0("data/prebasout/pout_", runname, ".Rdata"))
    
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








