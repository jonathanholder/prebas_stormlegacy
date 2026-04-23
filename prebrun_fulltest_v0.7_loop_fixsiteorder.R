.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)


#### ATTENTION ####
# NO CUTAREA LIMITS ACTIVE!! #



library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

#distx <- 1 # disturbance switch 0/1
pharvx <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx <- "reg.none1-3" # mgmt regime:
# "reg.none1-3" = default management starting in yos 4 (i.e. after disturbance)
runs <- 20 # runs, integer vector
addinf <- "_cc.cutarea2"#"_fxba2_nodistrerun"
regrowfact <- 0.5


# LOADING DATA ####
load("data/siteInfo_ps.gapf_v0.1.Rdata") #siteInfoX
load("data/thinningmat_toinit_v0.1.Rdata")# thinmat
#load("data/multiInitVar_gapf.ps_v0.1.Rdata")# multiInitVarX; no species indicated for regrowth layers
load("data/harvlims_v0.1.Rdata") #harvlim_...
load("data/plotareas_v0.1.rData") #areasx
load("data/thinmat_dists_v0.3_psgf.Rdata") #thinmat_dists_v0.3_psgf // version with regrowth!!
load("data/multiInitVar_ps.gf_v0.2.Rdata") #multiInitVarX; v0.2 includes regrowth layer species indication; should work without disturbance as well, then nothing gets introduced in that layer and it stays empty (to check)
load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact", regrowfact, ".Rdata"))#thinmat_dists_v0.4_psgf

load("data/initCLcutRatio_fixba_v0.1.Rdata") # initCLcutRatio_yos0.10, fixBAinitClearcut_1; ba shares: automatically for devclasses >3, devclasses 1,2: based on yos 10 
load("data/cutareasX_v0.1.Rdata") #cutareasX, based on 2015-2020 means of most relevant maakuntas
load("data/cutareasX_plusccarea3.Rdata") # cutareasX_plusccarea3

plot(cutareasX_plusccarea3[,1])
points(cutareasX[,1], col="red", pch=3)
cutareasX <- cutareasX_plusccarea3


#cutareasX[1:40,1] <- cutareasX[1:30,1]*10

# load("data/siteorder139_test.R") # so1, so3, so9
# 
# so1[1:10,5]
# so3[1:10,5]
# so9[1:10,5]
# 

thinmat_dists_v0.4_psgf[2399, ,]





#load("data/prebruns_devclass3init_v0.1.Rdata") # for checking init values

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
# transect weather data (provided manually by francesco)
load("data/weatherTran.rda")
# extract/convert climate data
# values from transect weather data
# there: 20 years *365d, for all 7 transect sites
# for now: identical weather data from site 2
# -> one climID


#### WEATHER DATA ####
transectno <- 2

par_20y_1s <- PARtran[transectno,]
par <- matrix(rep(par_20y_1s, 5), 1, 365*100)
tair_20y_1s <- TAirtran[transectno,]
tair <- matrix(rep(tair_20y_1s, 5), 1, 365*100)
precip_20y_1s <- Preciptran[transectno,]
precip <- matrix(rep(precip_20y_1s, 5), 1, 365*100)
vpd_20y_1s <- VPDtran[transectno,]
vpd <- matrix(rep(vpd_20y_1s, 5), 1, 365*100)
co2_20y_1s <- CO2tran[transectno,]
co2 <- matrix(rep(co2_20y_1s, 5), 1, 365*100)

#### SIMPLE ADD INFO ####
nSites <- nrow(siteInfoX)
maxNlayers <- 6
nYears <- 100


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
if(mgmtx=="none"){
  harvlim_stat<- matrix(harvlim_y1.98_noharvprior01_plateau14*1000, ncol=1, nrow=100)
  harvlim_stat[1:3,1] <- 100
  defaultThinx <- 0.
  ClCutx <- 0.
}



# trun$HarvLim
# trun$totHarv
# harvlim_stat2 <- harvlim_stat
# harvlim_stat2[1:5,1] <- 100
# harvlim_nomgmt <- harvlim_stat2
# harvlim_nomgmt[,1] <- 100

#### PREBAS LOOP RUNS ####
thinmat_dists_v0.4_psgf[2399,,]

distxs <- 0:1
for(runx in runs){
  print(paste("run:", runx))
  
  for(distx in distxs){
    print(paste("dist", distx))
    if(distx==1){
      thinmatx<- thinmat_dists_v0.4_psgf
      thinmatx[,,"pHarvTrees"] <- pharvx
    }
    # disturbance switch off: untampered thinning matrix (just init)
    if(distx==0) thinmatx <- thinmat
    
  
  #### INITIALISE PREBAS ####
  initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), 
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
                           multiNthin=rep(9, nSites),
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
  
  #### RUN PREBAS ####
  if(distx==0){
    pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat, cutAreas=cutareasX)
   # pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat)
  }
  if(distx==1){
    #pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat, siteOrder = siteorderX)
     pout<- regionPrebas(initPrebas, HarvLim=harvlim_stat, siteOrder = siteorderX, cutAreas=cutareasX)
  }
  
  # !! first 3 yos set to low harvests to check dist via thin

  runname <- paste0("dist", distx, "_pharv", pharvx, "_mgmt.", mgmtx, addinf, "_run", runx)
  
  
  moutxx <- pout$multiOut
  cutareasxx <- pout$cutAreas
  harvlimxx <- pout$HarvLim
  totharvxx <- pout$totHarv
  sitorderxx <-pout$siteOrder
  
  
  save(moutxx, cutareasxx, harvlimxx, totharvxx, sitorderxx, file=paste0("data/prebasout/pout_", runname, ".Rdata"))

  print(paste("Run", runname, "saved. SiteOrder: ", pout$siteOrder[42, 42], "..." ))
  
  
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








