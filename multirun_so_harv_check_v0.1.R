#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# use run for site number
runs <- 1 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf1 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
#addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
addinf1 <- "_d1_salvT_rcp"

dist_x_1.5 <- F
harvprio.thresh <- 10

# runx <- 14
# runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# 
# totharvxx[3]-harvlimxx[3]
# 
# 
# plot(totharvxx)
# lines(harvlimxx, col="blue")


addinfx <- "_d1_salvT_rcp"

# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx2 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
mgmtx2 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
#addinf2 <- "_salvlogyos3-5_ccarea.25y*1.6"
#addinf2 <- "_nosalv_ccarea.25y*1.6" #leave empty "" or use leading _
addinf2 <- "_d1_salvT_rcp"

runx <- 1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
so_dist<- siteorderxx
totharv_dist <- totharvxx

runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
so_nodist <- siteorderxx
totharv_nodist <- totharvxx


so_dist[1:10,50]
so_nodist[1:10,50]

so_dist[2000:2010,50]
so_nodist[2000:2010,50]



plot(totharv_dist~totharv_nodist)
plot(totharv_dist~c(1991:2090))
points(totharv_nodist~c(1991:2090), pch=3, col="red")


mean(totharv_dist)
mean(totharv_nodist)
