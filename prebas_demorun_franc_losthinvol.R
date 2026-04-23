.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
# library(devtools)
# vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
# install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)

library(Rprebasso)
load("data/franc_testrun_lostthinvol.Rdata")


initPrebast$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.

# manipulate site 1, layer 1 so it starts mature for clearcut
initPrebast$multiInitVar
initPrebast$multiInitVar[1,,1] <- c(1, 100, 25, 30, 30, 11.8, 0.04)
initPrebast$multiInitVar[1,,2:6] <- c(1,0,0,0,0,0, 0)
initPrebast$multiInitVar[1,,]

# set thinning to 0 (for iterations)
initPrebast$thinning[1,,]
initPrebast$thinning[1,1,] <- c(0,0,0,0,0,0,0,0,-999, -999, 0)

#fix siteorder to control when site 1 is harvested
sox <- matrix(as.integer(rep(c(3,2,1)), 100), nrow=3, ncol=100) 



# RUN WITHOUT MANUAL THINNING
pout<- regionPrebas(initPrebast, HarvLim=matrix(c(1,rep(1000,99)),nrow=100, ncol=1), siteOrder = as.matrix(sox))# supress mgmt in site 1 in year 1

pout$multiOut[1, 1:3, "V", 1,1] # growing stock
pout$multiOut[1, 1:3, "V", 1,2] # vol of killed trees (cc in year 2)
pout$multiOut[1, 1:3, "VroundWood", 1,1] # harvested vol (-10% harvest residues)
pout$multiOut[1, 1:3, "DeadWoodVolume", 1,1] # no deadwood

# RUN WITH MANUAL THINNING IN YEAR 2

initPrebast$thinning[1,1,] <- c(2,1,1,1,1,0.5,1,1,-999,-999,1) # 50% thinned in yos 2

pout<- regionPrebas(initPrebast, HarvLim=matrix(c(1,rep(1000,99)),nrow=100, ncol=1), siteOrder = as.matrix(sox))
pout$multiOut[1, 1:3, "V", 1,1] # growing stock
pout$multiOut[1, 1:3, "V", 1,2] # vol of killed trees: -50%
pout$multiOut[1, 1:3, "VroundWood", 1,1] # harvested vol (-10% harvest residues): -50%
pout$multiOut[1, 1:3, "DeadWoodVolume", 1,1] # thinning didn't get allocated to deadwood

pout$multiOut[1:3, 1:3, "V", 1,1] # growing stock
pout$multiOut[1:3, 1:3, 37, 1,1] # growing stock

