scen2name <- "dist" 
distx2 <- 1 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- "_cutareas1"


runx=1
runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout1 <- pout

runx=3
runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout3 <- pout

runx=9
runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout9 <- pout


so1<- pout1$siteOrder
so3<- pout3$siteOrder
so9<- pout9$siteOrder

save(so1, so3, so9, file="data/siteorder139_test.R")








