.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)



# multiInitVar constructed in nfi.to.init_v0.1R
source("r/nfi.to.init_v0.1.R")
# siteInfo constructed in siteinfo_from.transrun_v0.1R

source("r/siteinfo_from.transrun_v0.1.R")


# transect weather data (manually from francesco)
load("data/weatherTran.rda")
dim(TAirtran)
TAirtran[1,]

#range(multiInitVar[,6,]-multiInitVar[,3,])
#multiInitVar[,6,][which(is.na(multiInitVar[,6,]))] <- 0
#multiInitVar[,3,][which(is.na(multiInitVar[,3,]))] <- 0
# replace nas with zeroes
multiInitVar[which(is.na(multiInitVar))] <- 0




# extract/convert climate data
# values from transect weather data
# there: 20 years *365d, for all 7 transect sites
# for now: identical weather data from site 2
# all variables need to be provided for each site (even if all identical, climID seems to be in use only prior to this)

transectno <- 2


par_20y_1s <- PARtran[transectno,]
par <- matrix(rep(par_20y_1s, 5*nSites), nSites, 365*100)
tair_20y_1s <- TAirtran[transectno,]
tair <- matrix(rep(tair_20y_1s, 5*nSites), nSites, 365*100)
precip_20y_1s <- Preciptran[transectno,]
precip <- matrix(rep(precip_20y_1s, 5*nSites), nSites, 365*100)
vpd_20y_1s <- VPDtran[transectno,]
vpd <- matrix(rep(vpd_20y_1s, 5*nSites), nSites, 365*100)

co2_20y_1s <- CO2tran[transectno,]
co2 <- matrix(rep(co2_20y_1s, 5*nSites), nSites, 365*100)


siteInfo[,2] <- 1:1717 #!!! climID == row in weather data?? (and these need to match??)

multiInitVar[which(is.na(multiInitVar))] <- 0


nYears=10
nSites=1717

#siteInfo[,"Sinit"] <- 20

initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteInfo), multiInitVar=multiInitVar, 
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)






str(initPrebas)
initPrebas$multiInitVar[1,,]
initPrebas$multiInitVar[3,,]

testrun <- multiPrebas(initPrebas)



mout <- testrun$multiOut
miv<- testrun$multiInitVar
miv[2,,]

mout[1:10,1,"species",,1] #! a lot of first-year harvests
mout[1,1,c("species", "BA"),,1] #! a lot of first-year harvests


sitex=4
mout[sitex,1,c("species", "BA"),,1] #! a lot of first-year harvests


mout[4,,"species",,1] #! a lot of first-year harvests


mout[3,,4,,1] #! a lot of first-year harvests




mout[,1,37,1,1] #! a lot of first-year harvests
mout[6,,30,1,1] #! a lot of first-year harvests




# --> set harvest limit or switch off harvests


str(testrun)
testrun$

testrun$multiInitVar
yearx=2
harvests <- data.table(yos=1:100, harvests=0)
for(yearx in 1:10){
  harvests[yearx, 2] <- sum(mout[,yearx,37,,1], na.rm=T)
}
harvests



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


siteInfo[,2] <- 1 #!!! climID == row in weather data?? (and these need to match??)


initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteInfo), multiInitVar=multiInitVar, 
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)

trun_1cid <- regionPrebas(initPrebas, HarvLim = )

?regionPrebas

mout_f<- trun_1cid$multiOut

sitex=3
mout_f[sitex,,"species",,1]


sitex=3
pin[id==sitex, spec]


sitex=10
mout_f[sitex,1,"species",,1]
mout_f[sitex,,"V",,1]
mout_f[sitex,,"D",,1]
mout_f[sitex,,"H",,1]
mout_f[sitex,,"N",,1]








initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=siteInfo, multiInitVar=multiInitVar, 
                         PAR = do.call(cbind, replicate(nRep, PARtran, simplify = FALSE)),
                         TAir = do.call(cbind, replicate(nRep, TAirtran, simplify = FALSE)),
                         VPD = do.call(cbind, replicate(nRep, VPDtran, simplify = FALSE)),
                         Precip = do.call(cbind, replicate(nRep, Preciptran, simplify = FALSE)),
                         CO2 = do.call(cbind, replicate(nRep, CO2tran, simplify = FALSE)))


PAR = do.call(cbind, replicate(nRep, PARtran, simplify = FALSE))
dim(PAR)
dim(PARtran)


TAir = do.call(cbind, replicate(nRep, TAirtran, simplify = FALSE
testrun <- multiPrebas(initPrebas)

testrun$multiOut[2,,c(11,12,17,30),1,1]

