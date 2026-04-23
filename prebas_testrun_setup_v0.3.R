.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

source("r/functions.R")

# multiInitVar constructed in nfi.to.init_v0.1R
source("r/nfi.to.init_v0.1.R")
# siteInfo constructed in siteinfo_from.transrun_v0.1R

source("r/siteinfo_from.transrun_v0.1.R")


# transect weather data (manually from francesco)
load("data/weatherTran.rda")
dim(TAirtran)

# get rid of NAs where they shouldn't be
multiInitVar[which(is.na(multiInitVar))] <- 0



# extract/convert climate data
# values from transect weather data
# there: 20 years *365d, for all 7 transect sites
# for now: identical weather data from site 2
# -> one climID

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


siteInfo[,2] <- 1 #! looks like climID == row in weather data? (and these need to match, i.e. no unused climIDs? --doesn't matter for now)


nYears=100
nSites=1717
initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteInfo), multiInitVar=multiInitVar, mortMod = 2,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)

# harvests extremely high in first year without harvlim
# set preliminary one here (4m3/ha/y) (1ha/plot)
harvlim<- matrix(rep(7000,100), ncol=1, nrow=100)
trun_1cid <- regionPrebas(initPrebas, HarvLim=harvlim)


# run model
mout_f<- trun_1cid$multiOut

# check total harvests
 harvests <- data.table(yos=1:100, harvests=0)
 for(yearx in 1:100){
   harvests[yearx, 2] <- sum(mout_f[,yearx,37,,1], na.rm=T)
 }
 harvests
 
# site 3: 3spec 
 demo<- plot_site(5)
demo

 ggsave(demo, file="plots/demo_s5_mm2_p.pdf", height=9, width=16)








###########################################
# 
#  
# sitex=3
# 
# trun_1cid$areas
# 
# 
# mout_f[sitex,1,"species",,1]
# mout_f[sitex,,"V",,1]
# mout_f[sitex,,"D",,1]
# mout_f[sitex,,"H",,1]
# mout_f[sitex,,"N",,1]
# 
# sum(mout_f[3,1,37,,1], na.rm=T)
# mout_f[3,1,37,,1]
# 
# plot_site(5)
# 
# trun_1cid$multiInitVar[3,,]
# 
# str(trun_1cid$multiInitVar)
# 
# 
# sum(mout_f[2,40,37,,1])
# 



 