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
scen1name <- "dist_regr_fxba"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_fxba2_pharvfix_rgrf0.5" #leave empty "" or use leading _

# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- "nodist_fxba1_v0.1"




# summaries (means) of some variables of interest ####
# for all 






nruns <- length(runs)
sumdt <- data.table(year=rep(1998:2097, 2*nruns), scen=c(rep(scen1name, 100*nruns), rep(scen2name, 100*nruns)), run=rep(runs, each=100, 2))

for(runx in runs){
#  runx<- 1
  
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
mout <- pout$multiOut
sumdt[scen==scen1name & run==runx, v:=apply(mout[,,"V",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen1name & run==runx, deadw:=apply(mout[,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen1name & run==runx, soilc:=apply(mout[,,"soilC",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen1name & run==runx, grossgrowth:=apply(mout[,,"grossGrowth",,1], 2, sum, na.rm=T)/dim(mout)[1]]

runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
mout <- pout$multiOut
sumdt[scen==scen2name & run==runx, v:=apply(mout[,,"V",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen2name & run==runx, deadw:=apply(mout[,,"DeadWoodVolume",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen2name & run==runx, soilc:=apply(mout[,,"soilC",,1], 2, sum, na.rm=T)/dim(mout)[1]]
sumdt[scen==scen2name & run==runx, grossgrowth:=apply(mout[,,"grossGrowth",,1], 2, sum, na.rm=T)/dim(mout)[1]]

print(paste("Sums for run", runx, "completed."))
}

#fwrite(sumdt, file="data/multirunchecking/sums_regmgmt_dist0v1_v0.5_bothfxba.csv") #takes some time to complete...
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.1.csv")
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.2_addregrowth.csv")
#sumdt <- fread("data/multirunchecking/sums_regmgmt_dist0v1_v0.5_bothfxba.csv") #takes some time to complete...

# plotting means of corresponding runs of the two scenarios

ggplot(data=sumdt, aes(x=year, y=v, col=as.factor(run), lty=as.factor(scen)))+
  geom_line()+
  ggtitle("V")
ggplot(data=sumdt, aes(x=year, y=deadw, col=as.factor(run), lty=as.factor(scen)))+
  geom_line()+
  ggtitle("deadwood")
ggplot(data=sumdt, aes(x=year, y=grossgrowth, col=as.factor(run), lty=as.factor(scen)))+
  geom_line()+
  ggtitle("grossgrowth")


# calculate difference between scenarios 
# scen 2 as baseline
diffdt <- data.table(year=rep(1998:2097, nruns), run=rep(runs, each=100))

for(runx in runs){
  diffdt[run==runx, v:=sumdt[scen==paste(scen1name) & run==runx, v]-sumdt[scen==paste(scen2name) & run==runx, v]]
  diffdt[run==runx, deadw:=sumdt[scen==paste(scen1name) & run==runx, deadw]-sumdt[scen==paste(scen2name) & run==runx, deadw]]
 # diffdt[run==runx, soilc:=sumdt[scen==paste(scen1name) & run==runx, soilc]-sumdt[scen==paste(scen2name) & run==runx, soilc]]
  diffdt[run==runx, grossgrowth:=sumdt[scen==paste(scen1name) & run==runx, grossgrowth]-sumdt[scen==paste(scen2name) & run==runx, grossgrowth]]
}


diffdt
ggplot()+
  geom_line(data=diffdt, aes(x=year, y=v, col=as.factor(run)))+
  ggtitle(paste("Difference in mean Volume\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))
  
ggplot()+
  geom_line(data=diffdt, aes(x=year, y=deadw, col=as.factor(run)))+
  ggtitle(paste("Difference in mean deadwood Volume\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))

ggplot()+
  geom_line(data=diffdt, aes(x=year, y=grossgrowth, col=as.factor(run)))+
  ggtitle(paste("Difference in mean gross growth\n  baseline:", scen2name, "\n  deviating scenario:", scen1name))




p_dv<- ggplot()+
  geom_smooth(data=diffdt[year>1999], aes(x=year, y=v), col="darkgreen")+ 
  geom_line(data=diffdt, aes(x=year, y=v, col=as.factor(run)))+
  ggtitle("mean volume")

p_ddw <- ggplot()+
  geom_smooth(data=diffdt[year>1999], aes(x=year, y=deadw), col="darkgreen")+ 
  geom_line(data=diffdt, aes(x=year, y=deadw, col=as.factor(run)))+
  ggtitle("mean deadwood volume")

p_dgg <- ggplot()+
  geom_smooth(data=diffdt[year>1999], aes(x=year, y=grossgrowth), col="darkgreen")+ 
  geom_line(data=diffdt, aes(x=year, y=grossgrowth, col=as.factor(run)))+
  ggtitle("mean gross growth")

p_dall<- ggarrange(p_dv, p_ddw, p_dgg, nrow=2, ncol=2, common.legend = T, legend="bottom")
p_dall<- annotate_figure(p_dall, top =paste0("Difference between scenarios \nbaseline: ", scen2name, ", deviating scenario: ", scen1name))


p_dall


ggsave(p_dall, file="plots/scendiff_nodist.vs.dist_v0.5_fxbaboth_rgrf0.5_disttodeadw.pdf", width=16, height=9)














?ggarrange


## checking single run / individual site
runx=5
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

mout<- pout$multiOut
sx <- 38
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]
mout[sx,,37,,1]
# ok, distthin is harvested!

# total dist removals:
sum(mout[, 3, 37,,1])*pout$areas[1]/0.9/1e6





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


sx <- 123
plot_site(sx)

# cutAreas cols: target(1) simuation(2);tending target(3), sim(4);firstThin targ(5) sim(6)
pout_regrfxba <- pout
pout$cutAreas

# vast majority clearcuts, what about non-dist runs?


scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- ""

runx=5
runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
pout_nodist <- pout

pout_nodist$cutAreas
pout_regrfxba$cutAreas


plot(pout_nodist$cutAreas[,2])
points(pout_regrfxba$cutAreas[,2], col="red")
# ok, very similar, that's not it

mout_nod<- pout_nodist$multiOut
mout_dist<- pout_regrfxba$multiOut

mout_nodist[]













?regionPrebas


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

dc1max<- av_gf[maxdevclass==1, unique(id)] #without anything above
dc2max<- av_gf[maxdevclass==2, unique(id)] #without anything above

sxx <- 2
mout[dc1max[sxx],,"V", ,1 ]
mout[dc2max[sxx],,"V", ,1 ]



