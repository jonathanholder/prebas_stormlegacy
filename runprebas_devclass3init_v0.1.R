# SINGLE-SITE PREBAS WITH MANUAL MGMT DEMO FOR MIKKO
# jh, 4/23
# based on eddy covariance runs provided by Ritika (weather data)
.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

library(Rprebasso)

x<- TransectRun()
x$siteInfo

# 
# # 
# library(devtools)
# CSCrun=T
# ###load packages in CSC project folder
# # if(CSCrun){
# if(CSCrun){
#   .libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths()))
#   libpath <- .libPaths()[1]
# }
# ###choose PREBAS version
# vPREBAS <- "master"  #### choose PREBAS version to run the model "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS)
# 
# # 

stX=3
specX=1.
#init2<- init0
init0 <- (array(NA, dim=c(7,7,1) , dimnames = list(site=1:7,vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0[,"spec",] <- specX
init0[,"age",] <-0
init0[,"h",] <-0
init0[,"dbh",] <- 0
init0[,"ba",] <-0#  (dbh/100/2)^2*pi*targetN
init0




# init2 <- (array(NA, dim=c(7,7, 1) , dimnames = list(site=1:7, vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
# init2[,"spec",] <- 1
# init2[,"age",] <- 10
# init2[,"h",] <- 1.35
# init2[,"dbh",] <- 0.5
# 
# targetN <- 2200
# dbh <- 0.5
# init2["ba",] <-  (dbh/100/2)^2*pi*targetN
# init2


stX=3
specX=1.
#init2<- init0
init0 <- (array(NA, dim=c(7,7,1) , dimnames = list(site=1:7,vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0[,"spec",] <- specX
init0[,"age",] <-0
init0[,"h",] <-0
init0[,"dbh",] <- 0
init0[,"ba",] <-0#  (dbh/100/2)^2*pi*targetN
init0

# looping through specs and sitetypes
for(specX in c(1:3)){
  init0[,"spec",] <- specX
  for(stX in c(1:5)){
    trunX<- TransectRun(defaultThin = 0, ClCut = 0, SiteType=stX, initVar = init0)
    moutX <- data.table(trunX$multiOut[3,,,1,1])
    if(stX==1 & specX==1){
      mout_all <- moutX}
    else{
      mout_all <- rbind(mout_all, moutX)}
  }
}

mout_all

plot(mout_all[sitetype==1 & spec==2, D])
points(mout_all[sitetype==5 & spec==2, D], col="red")
points(mout_all[sitetype==3 & spec==2, D], col="orange")



save(mout_all, file="data/prebruns_devclass3init_v0.1.Rdata")





















testxy<- TransectRun(defaultThin = 0, ClCut = 0, SiteType=stX, initVar = init0)
#testxy<- TransectRun(defaultThin = 0, ClCut = 0,  SiteType=stX) #3layers

#testxy<- TransectRun(defaultThin = 0, ClCut = 0,  species=1, SiteType=stX) #3layers

testxy$multiOut[1,,"V",1,1]
 testxy$multiOut[1,,"N",1,1]
 testxy$multiOut[1,,"H",1,1]
plot( testxy$multiOut[1,,"D",1,1]~testxy$multiOut[1,,"H",1,1])
 

?TransectRun


nYears = 100

datpath <- "/scratch/project_2000994/funpotential/prebas_neighbourrisk"


# read inputs
siteInfo <- read.csv(paste0(datpath, '/singlesite.prebas.test/siteInfo.csv'),header = T)
#initVar <- read.csv('singlesite.prebas.test/initVar.csv',header = T, row.names = 1)
weather <- read.csv(paste0(datpath, '/singlesite.prebas.test/weather.csv'),header = T)
#let_flux <- read.csv('singlesite.prebas.test/lettosuo_fluxes.csv',header = T)
#obsData <- read.csv("singlesite.prebas.test/obsData.csv",header = T)
# PAR = c(weather$PAR,weather$PAR,weather$PAR)
# TAir = c(weather$TAir,weather$TAir,weather$TAir)
# Precip = c(weather$Precip,weather$Precip,weather$Precip)
# VPD = c(weather$VPD,weather$VPD,weather$VPD)
# CO2 = c(weather$CO2,weather$CO2,weather$CO2)
# DOY = c(weather$DOY,weather$DOY,weather$DOY)

# 6 years of data, repeat
PAR = rep(weather$PAR, 17)
TAir = rep(weather$TAir, 17)
Precip = rep(weather$Precip, 17)
VPD = rep(weather$VPD, 17)
CO2 = rep(weather$CO2, 17)
DOY = rep(weather$DOY, 17)


## get siteinfo for all sitetypes form transect runs
# note: site 3 (closest to AOI), check if this is ok
for(stx in 1:5){
  si<- data.table(TransectRun(SiteType = stx)$siteInfo[3,])
if(stx==1&specX){
  si_all<- si}
else{
  si_all <- rbind(si_all, si)}}

si_all


for(stx in 1:5)

  init0 <- (array(NA, dim=c(7, 1) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0["spec",] <- 1
init0["age",] <- 0
init0["h",] <- 0
init0["dbh",] <- 0

targetN <- 2200
dbh <- 0.5
init0["ba",] <-0#  (dbh/100/2)^2*pi*targetN
init0

  ?prebas
  
    PREBASout <- prebas(
    nYears=nYears,
    pCROBAS = pCROB,
    pPRELES = pPREL,
    siteInfo = as.numeric(siteInfo),
    thinning = NA,
    PAR=PAR,TAir=TAir,VPD=VPD,Precip=Precip,CO2=CO2,
    P0=NA,
    initVar = as.matrix(init0),
    defaultThin = 0.,
    ClCut = 0.,
    inDclct = NA,
    inAclct = NA,
    GVrun = 0.,
    mortMod = 1)

out_pine <- data.table(PREBASout$output[,,1,1])
out_pine[, V]# PINE
out_pine[, N]# PINE




init0 <- (array(NA, dim=c(7, 1) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0["spec",] <- 1
init0["age",] <- 10
init0["h",] <- 1.35
init0["dbh",] <- 0.5

targetN <- 2200
dbh <- 0.5
init0["ba",] <-  (dbh/100/2)^2*pi*targetN
init0
init0 <- (array(NA, dim=c(7, 1) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0["spec",] <- 1
init0["age",] <- 10
init0["h",] <- 1.35
init0["dbh",] <- 0.5

targetN <- 2200
dbh <- 0.5
init0["ba",] <-  (dbh/100/2)^2*pi*targetN
init0

PREBASout <- prebas(
  nYears=nYears,
  pCROBAS = pCROB,
  pPRELES = pPREL,
  siteInfo = as.numeric(siteInfo),
  thinning = NA,
  PAR=PAR,TAir=TAir,VPD=VPD,Precip=Precip,CO2=CO2,
  P0=NA,
  initVar = as.matrix(init0),
  defaultThin = 0.,
  ClCut = 1.,
  inDclct = NA,
  inAclct = NA,
  GVrun = 0.,
  mortMod = 1.)

out_pine <- PREBASout$output




# SPRUCE
init0 <- (array(NA, dim=c(7, 1) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0["spec",] <- 2
init0["age",] <- 10
init0["h",] <- 1.35
init0["dbh",] <- 0.5

targetN <- 2200
dbh <- 0.5
init0["ba",] <-  (dbh/100/2)^2*pi*targetN
init0

PREBASout <- prebas(
  nYears=nYears,
  pCROBAS = pCROB,
  pPRELES = pPREL,
  siteInfo = as.numeric(siteInfo),
  thinning = NA,
  PAR=PAR,TAir=TAir,VPD=VPD,Precip=Precip,CO2=CO2,
  P0=NA,
  initVar = as.matrix(init0),
  defaultThin = 0.,
  ClCut = 1.,
  inDclct = NA,
  inAclct = NA,
  GVrun = 0,
  mortMod = 1)

out_spruce <- PREBASout$output

# BIRCH
init0 <- (array(NA, dim=c(7, 1) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=1)))
init0["spec",] <- 3
init0["age",] <- 10
init0["h",] <- 1.35
init0["dbh",] <- 0.5

targetN <- 2200
dbh <- 0.5
init0["ba",] <-  (dbh/100/2)^2*pi*targetN
init0
?regionPrebas
PREBASout <- prebas(
  nYears=nYears,
  pCROBAS = pCROB,
  pPRELES = pPREL,
  siteInfo = as.numeric(siteInfo),
  thinning = NA,
  PAR=PAR,TAir=TAir,VPD=VPD,Precip=Precip,CO2=CO2,
  P0=NA,
  initVar = as.matrix(init0),
  defaultThin = 0.,
  ClCut = 1.,
  inDclct = NA,
  inAclct = NA,
  GVrun = 0,
  mortMod = 1)

out_birch <- PREBASout$output



# PINE
init0 <- (array(NA, dim=c(7, 3) , dimnames = list(vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c("pine", "spruce", "birch"))))
init0["spec",] <- c(1:3)
init0["age",] <- 10
init0["h",] <- 1.35
init0["dbh",] <- 0.5

targetN <- 2200
dbh <- 0.5
init0["ba",] <-  (dbh/100/2)^2*pi*targetN/3
init0

PREBASout <- prebas(
  nYears=nYears,
  pCROBAS = pCROB,
  pPRELES = pPREL,
  siteInfo = as.numeric(siteInfo),
  thinning = NA,
  PAR=PAR,TAir=TAir,VPD=VPD,Precip=Precip,CO2=CO2,
  P0=NA,
  initVar = as.matrix(init0),
  defaultThin = 0.,
  ClCut = 1.,
  inDclct = NA,
  inAclct = NA,
  GVrun = 0,
  mortMod = 1)

out_mix <- PREBASout$output

pine_mono<- data.table(out_pine[,,1,1])
spruce_mono<- data.table(out_spruce[,,1,1])
birch_mono<- data.table(out_birch[,,1,1])

pine_mix<- data.table(out_mix[,,1,1])
spruce_mix<- data.table(out_mix[,,2,1])
birch_mix<- data.table(out_mix[,,3,1])

totals_mix<- data.table(out_mix[,,,1])


class(pine_mono)

var <- "H"
p_h<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:100, y=H, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:100, y=H, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:100, y=H, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:100, y=H, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:100, y=H, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:100, y=H, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,16)+
  ggtitle("H")

p_h

p_d<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:100, y=D, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:100, y=D, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:100, y=D, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:100, y=D, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:100, y=D, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:100, y=D, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,20)+
  ggtitle("D")

p_d


p_ba<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:100, y=BA, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:100, y=BA, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:100, y=BA, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:100, y=BA, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:100, y=BA, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:100, y=BA, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,100)+
  ggtitle("BA")

p_ba



p_v<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:100, y=V, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:100, y=V, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:100, y=V, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:100, y=V, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:100, y=V, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:100, y=V, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,700)+
  ggtitle("V")

p_v

p_n<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:100, y=N, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:100, y=N, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:100, y=N, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:100, y=N, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:100, y=N, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:100, y=N, col="birch", lty="mix"))+
  # xlim(1, 100)+
  ggtitle("N")

p_n

# same,but only first 40 years

pine_mono<- data.table(out_pine[1:40,,1,1])
spruce_mono<- data.table(out_spruce[1:40,,1,1])
birch_mono<- data.table(out_birch[1:40,,1,1])

pine_mix<- data.table(out_mix[1:40,,1,1])
spruce_mix<- data.table(out_mix[1:40,,2,1])
birch_mix<- data.table(out_mix[1:40,,3,1])


class(pine_mono)

var <- "H"
p_h<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:40, y=H, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:40, y=H, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:40, y=H, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:40, y=H, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:40, y=H, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:40, y=H, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,16)+
  ggtitle("H")

p_h

p_d<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:40, y=D, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:40, y=D, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:40, y=D, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:40, y=D, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:40, y=D, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:40, y=D, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,20)+
  ggtitle("D")

p_d


p_ba<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:40, y=BA, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:40, y=BA, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:40, y=BA, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:40, y=BA, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:40, y=BA, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:40, y=BA, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,100)+
  ggtitle("BA")

p_ba



p_v<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:40, y=V, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:40, y=V, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:40, y=V, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:40, y=V, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:40, y=V, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:40, y=V, col="birch", lty="mix"))+
  # xlim(1, 100)+
  # ylim(0,700)+
  ggtitle("V")

p_v

p_n<- ggplot()+
  geom_line(data=pine_mono, aes(x=1:40, y=N, col="pine", lty="mono"))+
  geom_line(data=spruce_mono, aes(x=1:40, y=N, col="spruce", lty="mono"))+
  geom_line(data=birch_mono, aes(x=1:40, y=N, col="birch", lty="mono"))+
  geom_line(data=pine_mix, aes(x=1:40, y=N, col="pine", lty="mix"))+
  geom_line(data=spruce_mix, aes(x=1:40, y=N, col="spruce", lty="mix"))+
  geom_line(data=birch_mix, aes(x=1:40, y=N, col="birch", lty="mix"))+
  # xlim(1, 100)+
  ggtitle("N")

p_n


library(ggpubr)

p_prebas_seedling.init <- ggarrange(p_h, p_d, p_ba, p_v, ncol=2, nrow=2, common.legend = T)
ggsave(p_prebas_seedling.init, file="plots/p_prebas_seedling.init_st2.pdf", width=16, height=9)


pine_mono[, D]
birch_mono[, D]


