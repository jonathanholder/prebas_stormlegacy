
initPrebas200=InitMultiSite(nYearsMS = rep(nYears, 200), 
                         #initPrebas=initmultisite2(nYearsMS = rep(nYears, nSites), 
                         #siteInfo=as.matrix(si10), 
                         #multiInitVar=as.array(miv10), 
                         siteInfo=as.matrix(siteInfoX[c(1:100, 2001:2100), ]), 
                         multiInitVar=as.array(multiInitVarX[c(1:100, 2001:2100),, ]),
                         area=areasx[1:200],
                         #mortMod = 1.,
                         #multiThin=thinmat,
                         multiThin=thinmat_dists_v0.1[c(1:100, 2001:2100),,],
                         multiNthin=rep(9, 200),
                         defaultThin = 1.,
                         fixBAinitClarcut=0.,
                         PAR = par,
                         TAir = tair,
                         VPD = vpd,
                         Precip = precip,
                         CO2 = co2)
harvlim_stat2_200 <- harvlim_stat2*200/nSites
initPrebas200$thinning[103,2:3,] <- 0
# 
# 
# trun <- regionPrebas(initPrebas200, HarvLim=harvlim_stat2_200)# !! first 5 yos set to low harvests to check dist via thin
# #save(initPrebas200, harvlim_stat2_200, file="data/prebinit_initviathin_noreinit_demo200.Rdata")
# 
# mout <- trun$multiOut
# 
# plot_site(103)
# 
# mout[103, , "V",1:3, 1]
# 
# trun$thinning[102,,]
# trun$thinning[103,,]
# trun$multiInitVar[103,,]
# initPrebas200$fixBAinitClarcut <- 0
# 
# initPrebas200$initCLcutRatio <- 0
# 
# 
# trun$thinning[102,,]
# 
# initPrebas200$thinning[103,2:3,] <- 0
# 
# 
# 
# initPrebas200$fixBAinitClarcut <- rep(0,initPrebas200$nSites)
# site0init <- which(rowSums(initPrebas200$multiInitVar[,5,])==0)
# initPrebas200$fixBAinitClarcut[site0init] <- 1
# 
# 
# trun <- regionPrebas(initPrebas200, HarvLim=harvlim_stat2_200)
# 
# 
