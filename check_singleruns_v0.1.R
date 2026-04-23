# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_mgmtfull_7repl5runs"



#pout_dist1_pharv0_mgmt.reg.updt.full_mgmtfull_7repl5runs_run5.Rdata



 runx<- 1
  
  runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
  load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

  harv
  
  
  
  pout_regr <- pout
  tmat<- thinning  
mout <- moutxx
source("r/functions.R")
library(ggpubr)
plot_site(2399)



plot(pout$totHarv)
thinregr_sites<- tmat[,7,2]
thinregr_sites <-   thinregr_sites[thinregr_sites>0]
tmat[1681:1781,7,]


# scen1
scen1name <- "dist_regrowth"
distx1 <- 0 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- ""

runx<- 1

runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout_nodist <- pout


mnodist<- pout_nodist$multiOut
mregr<- pout_regr$multiOut

mnodist[2399,,"V",1,1]
mregr[2399,,"V",1,1]

plot(mnodist[2399,,"V",1,1]~mregr[2399,,"V",1,1])
mregr[2399,,"V",,1]


# scen1
scen1name <- "dist_regrowth"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- ""

runx<- 3

runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout_noregr <- pout

mnoregr<- pout_noregr$multiOut

plot_site(2399)

mnoregr[2399,,"V",1,1]
mregr[2399,,"V",1,1]



plot(mnoregr[2399,1:15,"V",1,1]~mregr[2399,1:15,"V",1,1])
abline(0,1)
plot(mnoregr[2399,1:15,"V",2,1]~mregr[2399,1:15,"V",2,1])
abline(0,1)

mnoregr[2399,1:15,"V",2,1]
mregr[2399,1:15,"V",2,1]

mnoregr[38,1:15,"V",1,1]
mregr[38,1:15,"V",1,1]


mnoregr[38,1:15,"V",2,1]



mnoregr[38,,"V",1,1]
mregr[38,,"V",1,1]




sx <- 38
plot(mnoregr[sx,,"V",1,1])
points(mregr[sx,,"V",1,1], col="green", pch=3)
abline(0,1)

sx <- 38
plot(mnoregr[sx,,"V",1,1])
points(mregr[sx,,"V",1,1], col="green", pch=3)
abline(0,1)

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

distsites_ps<- av_ps[V_killedstorm>20, unique(id)]
distsites_ps
#  38  200  203  229  295  300  306  340  404  409  410  411  579  690  808  857  891  900  957  980  990  992 1074 1102 1173 1282
sx <- 38
plot(mnoregr[sx,,"V",1,1])
points(mregr[sx,,"V",1,1], col="green", pch=3)
points(mregr[sx,,"V",2,1], col="orange", pch=3)
points(mregr[sx,,"V",3,1], col="blue", pch=3)
points(mregr[sx,,"V",4,1], col="red", pch=5)

mnoregr[sx,,"V",,1]
mregr[sx,,"V",,1]








mnoregr[sx,,"V",,1]
mregr[sx,,"V",,1]

plot(mnoregr[sx,1:15,"V",2,1]~mregr[sx,1:15,"V",2,1])
abline(0,1)




abline(0,1)
mregr[2399,,"V",,1]

