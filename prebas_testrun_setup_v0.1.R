.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)




multiInitVar[which(is.na(multiInitVar))] <- 0

?TransectRun

test<- TransectRun()
# sample from transectrun siteinfo 
siteInfoTest <- test$siteInfo[sample(1:7,1717,replace=T),]
dim(siteInfoTest)

siteInfoTest[,1] <- 1:1717


siteinfo2 <-matrix(NA, 1717, 12)

siteinfo2[,1:7] <- siteInfoTest[,1:7]
siteinfo2[,10:12] <- siteInfoTest[,8:10]
siteinfo2[,8:9] <- 6


siteinfo2[999,]
colnames(siteInfoTest)


st_nfi <- dat[, mean(sitetype), by=id]
st_nfi[V1==7, V1:=5 ]
hist(st_nfi$V1)

test$siteInfo







load("data/weatherTran.rda")



?prebas
# 
# nRep = 5
# 
# 




#range(multiInitVar[,6,]-multiInitVar[,3,])
#multiInitVar[,6,][which(is.na(multiInitVar[,6,]))] <- 0
#multiInitVar[,3,][which(is.na(multiInitVar[,3,]))] <- 0
# replace nas with zeroes
multiInitVar[which(is.na(multiInitVar))] <- 0


# no growth for pine in pine/birch/sprcue mixture on site 3
# change site type of site 3 (1)

siteinfo2[3,]

nYears=10
nSites=1717
nRep=5

initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteinfo2), multiInitVar=multiInitVar, 
                         PAR = do.call(cbind, replicate(nRep, PARtran, simplify = FALSE)),
                         TAir = do.call(cbind, replicate(nRep, TAirtran, simplify = FALSE)),
                         VPD = do.call(cbind, replicate(nRep, VPDtran, simplify = FALSE)),
                         Precip = do.call(cbind, replicate(nRep, Preciptran, simplify = FALSE)),
                         CO2 = do.call(cbind, replicate(nRep, CO2tran, simplify = FALSE)))




testrun <- multiPrebas(initPrebas)

testrun$multiOut[1,,c(11,12,17,30),1,1]

