# checking single run, preparation of initCLcutRatio
# for (partially) manual definition of init ba shares accross layers after clearcut
# motivation: previously used fixBAinitClearcut=1 (use ba ratios in year before clear cut) partially defunct when introducing regrowth layers initiated by disturbance via thinning matrix
# (re-init uses N=2200 with coirresponding BA for EACH layer)
# (as the devclass 1 and 2 -originating stands don't have any values or ba shares in multiinitvar, fixbainitclearcut=0 alone (i.e. picking ba shares from fist yos) doesn't work directly, need to manually pick something for these)
# --> devclass 1 and 2 based on yos 10 ba shares (only for those where these are also the max devclass, otherwise, it's left as is, i.e. the cc regeneration is based on e.g. shelterwood species)


.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

runs <- 1:10 # runs, integer vector; need to be present in both scenarios

# scen1
scen1name <- "dist_regrowth4"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_fxba2_rerun" #leave empty "" or use leading _
# scen2
## checking single run / individual site
runx=1
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

mout<- pout$multiOut
sx <- 38
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]

sx <- 200
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]


sx <- 300
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]


sx <- 2399
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]

# hm. regrowth under canopy hevily suppressed, these won't contribute a lot to resilience.
# what does increase growth is the fact that seemingly all sites that are disturbed after clearcut get initiated with all previously non-empty layers (i.e. including layer 1/4) with 2200 trees EACH (!)
# bug. needs to be discussed with francesco.

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

hist(av_ps[V_killedstorm>10, sum(ba), by=id]$V1)
qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[,sum(ba), by=id]$V1)
qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[h>0,mean(h), by=id]$V1)
qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[d>0,mean(d), by=id]$V1)
qplot(y=av_ps[layer==1, V_killedstorm], x=av_ps[d>0,mean(d), by=id]$V1)

# little growth of regrowth: understandable, disturbances rather in denser stands
# anyway, need to get reinitiation after clearcut right.








# use manual init values/layer shares after all?

#fixBAinitClearcut = 1., ###if 1, when clearcut occur the species inital biomass is fixed at replanting using the values in initCLcutRatio else at replanting the replanting follows species relative basal area at last year 
#initCLcutRatio = NA, ###BA ratio per each species/layer (default is the ba ratio at the begginning of the simulations)


pout$fixBAinitClearcut # extract, set to 1
fixBAinitClearcut_1 <- pout$fixBAinitClearcut
fixBAinitClearcut_1 <- rep(1, length(fixBAinitClearcut_1))
# check values of clcutratio

clcratio<- pout$initCLcutRatio
clcratio


av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

av_ps[layer==1, sitetype]


#pin[devclass==1 & sitetype == 1 & layer==1, spec:=2]
# pin[devclass==1 & sitetype == 2 & layer==1, spec:=2]
# pin[devclass==1 & sitetype == 3 & layer==1, spec:=sample(c(1,2,3), length(h), prob=c(0.51, 0.42, 0.07), replace=T)]
# pin[devclass==1 & sitetype > 3 & layer==1, spec:=sample(c(1,2, 3), length(h), prob=c(0.95, 0.02, 0.03), replace=T)]
# 


# target: regenerate 
table(av_ps[sitetype<3 & costat==1, any(spec==2), by=id]$V1)
av_ps[sitetype<3 & costat==1, any(spec==2), by=id]







dim(clcratio)
table(rowSums(clcratio)) # 148 'empty' stands, rest correctly 1
which(rowSums(clcratio)==0) # all ids >1681, i.e. gapfilling

# should be devclass 1 & 2, these are empty at the start
dc1ids<- av_gf[devclass==1, unique(id)]
pout$initCLcutRatio[dc1ids,] #yes, except for those that have shelter/seed trees; these need to be considered later, clearcut removes all as it is now

dc1max<- av_gf[maxdevclass==1, unique(id)] #without anything above
dc1max
av_gf[id==1692, ] #nothing to base regeneartion on, take procedure that is used in thinmat init (sample single stand based on )
mout[dc1max, 10, "BA", , 1]
# ha, ok, easy. layer1 = 100%

clcratio[dc1max, 1] <- 1



dc2max<- av_gf[maxdevclass==2, unique(id)] #without anything above

mout[dc2max, 10, "BA", , 1]

initcc_dc2<- data.table(mout[dc2max, 10, "BA", , 1])
initcc_dc2[,4:6] <- NULL
names(initcc_dc2) <- c("l1","l2","l3")


initcc_dc2[, ba_sum:=l1+l2+l3]
initcc_dc2[, l1r:=l1/ba_sum]
initcc_dc2[, l2r:=l2/ba_sum]
initcc_dc2[, l3r:=l3/ba_sum]
initcc_dc2[, id:=dc2max]

initcc_dc2[ba_sum==0, l1r:=1]
initcc_dc2[is.na(l2r), l2r:=0]
initcc_dc2[is.na(l3r), l3r:=0]


range(initcc_dc2[,sum(l1r,l2r,l3r), by=id]$V1)


dim(clcratio[dc2max, 1:3]) 
dim(as.matrix(initcc_dc2[, .(l1r, l2r, l3r)]))
clcratio[dc2max, 1:3] <- as.matrix(initcc_dc2[, .(l1r, l2r, l3r)])


dim(clcratio)
clcratio[1722:1800,]
initCLcutRatio_yos0.10 <- clcratio
save(initCLcutRatio_yos0.10, fixBAinitClearcut_1, file="data/initCLcutRatio_fixba_v0.1.Rdata")
