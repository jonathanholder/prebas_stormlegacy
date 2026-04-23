.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths()))
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
library(tidyr)
library(vegan)
library(DescTools)

# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

nrepl <- 1
runs <- 1 # runs, integer vector; need to be present in both scenarios


# scen="NDNM"
# distx1 <- 0 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
# #mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
# addinf1 <- "_ndistnomgmt_resonate"
# runx1=1

# scen="BAU_nodist"
# distx1 <- 0 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# #mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
# mgmtx1 <- "reg.updt.none1-2" # mgmt regime options: "reg.none1-3", "none"
# addinf1 <- "_d1_salvT_fixso"
# runx1=2


scen="dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
#mgmtx1 <- "none" # mgmt regime options: "reg.none1-3", "none"
mgmtx1 <- "reg.updt.full" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_gvon_energycutsx2_1r1r"
runx=1




# checking if corresponding prebas out exists
runxx <- 1
trunname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runxx)
file.exists(paste0("data/prebasout/pout_", trunname, ".Rdata"))



##### SINGLE RUN CHECKING ####
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

startyear=1991
distyear=1994
nsites <- dim(moutxx)[1]
nyears <- dim(moutxx)[2]
nrepl<- nsites/2616

sites <- 1:nsites

years <- startyear:(startyear+nyears-1)



load("data/plotareas_v0.1.rData") #areasx
plotarea<- areasx[1]/nrepl

disttab <- fread("data/disttab_v0.1.csv")



#vmean=apply(moutxx[,,"V",,1], 2, sum, na.rm=T)/dim(moutxx)[1]

# v<- data.table(apply(moutxx[,,"V",,1], 1:2, sum, na.rm=T))
# colnames(v) <- paste(startyear:(startyear+nyears-1))
# 
# vlong<- data.table(gather(v, key=year, vol, 1:nyears, factor_key=FALSE))
# setkey(vlong, siteid, year)

# testsite <- 8776
# vlong[siteid==testsite, plot(vol~year)


#######################################
#######################################
#######################################

# AGB: above-ground stemwood dryweight
biomass_dt<- data.table(apply(moutxx[,,"Wstem",,1], 1:2, sum, na.rm=T))
colnames(biomass_dt) <- paste(startyear:(startyear+nyears-1))
biomass_dt[, siteid:=1:nsites]
biomass_dt_l<- data.table(gather(biomass_dt, key=year, value=AGB, 1:nyears, factor_key=FALSE))
biomass_dt_l[, AGB:=AGB*2/1000] #convert to dry weight
setkey(biomass_dt_l, siteid, year)

out <- biomass_dt_l
out[, year:=as.numeric(year)]
# AGB_rem: above-ground stemwood dryweight of removed trees (including harvest residues)
harv_dt<- data.table(apply(moutxx[,,"Wstem",,2], 1:2, sum, na.rm=T))
colnames(harv_dt) <- paste(startyear:(startyear+nyears-1))
harv_dt[, siteid:=1:nsites]
harv_dt_l<- data.table(gather(harv_dt, key=year, value=AGB_rem, 1:nyears, factor_key=FALSE))
harv_dt_l[, AGB_rem:=AGB_rem*2/1000] #convert to dry weight & tons/ha
setkey(harv_dt_l, siteid, year)

out[, AGB_rem:=harv_dt_l[, AGB_rem]]

# PH: Percent Harvested (percentage)
out[, PH:=ifelse(AGB_rem>0 & AGB>0, AGB_rem/(AGB+AGB_rem), 0)] # thinning: if there are removals and still something standing
out[, PH:=ifelse(AGB_rem>0 & AGB==0, 1, PH)] # cc: if there are removals on nothing remaining, harv_share=1

# plot(out[siteid==99, AGB])
# out[siteid==99, PH]
# points(out[siteid==99, AGB_rem], col="red")
# points(out[siteid==99, TP], col="green")
# 


# ACS: above-ground stemwood C stock
x_dt<- data.table(apply(moutxx[,,"Wstem",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, ACS:=x_dt_l[, xvar/1000]] # tons/ha


# GS: growing stock (stemwood, m3/ha)
x_dt<- data.table(apply(moutxx[,,"V",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, GS:=x_dt_l[, xvar]] # tons/ha

# TP: timber production (harvests in t/ha dry weight)
x_dt<- data.table(apply(moutxx[,,"WroundWood",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, TP:=x_dt_l[, xvar*2/1000]] # tons/ha


# FP: forest productivity / gross growth (m3/ha/y)
x_dt<- data.table(apply(moutxx[,,"grossGrowth",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, FP:=x_dt_l[, xvar]] # tons/ha


# DW: deadwood (m3/ha)
x_dt<- data.table(apply(moutxx[,,"DeadWoodVolume",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, DW:=x_dt_l[, xvar]] # tons/ha

# FC: forest cover (%) -- well...
out[, FC:=100] # tons/ha


# TSI: tree species identity, here: number of tree species present
# NOTE: instructions: Tree species identity (number of individuals/species) -- this is not a single variable, though.
tsitab<- data.table(siteid=rep(1:nsites, nyears*6), year=rep(years, 6, each=nsites)) # data table with slot for each site, layer, year 
tsitab[, spec:=c(moutxx[,,"species", ,1])] # add species
tsitab[, n:=c(moutxx[,,"N", ,1])] # add N
tsitab2<- tsitab[, sum(n), by=.(spec, year, siteid)] # sum up for site & spec
# resulting dt has no entries for non-present species
# tsitab2[siteid==2399 &year==1991, ]

# create dt with n=0
tsitab0 <- data.table(siteid=rep(1:nsites, nyears*3), year=rep(years, 3, each=nsites), spec=rep(1:3, each=nsites*nyears), n0=0)
setkey(tsitab0, siteid, year, spec)
setkey(tsitab2, siteid, year, spec)

tsitab3 <- tsitab2[tsitab0, ] # merge, so there's slot for each spec at each site
tsitab3[, n:=ifelse(is.na(V1), 0, V1)]

# create out vars per species
out[, TSI_pine:=tsitab3[spec==1, n]]
out[, TSI_spruce:=tsitab3[spec==2, n]]
out[, TSI_decid:=tsitab3[spec==3, n]]





#checking
# 
# tsitab3
# 
# plot(tsitab3[siteid==38 & spec==1, n], ylim=c(0,2500))
# points(tsitab3[siteid==38 & spec==2, n], ylim=c(0,2500), col="red")
# points(tsitab3[siteid==38 & spec==3, n], ylim=c(0,2500), col="blue")
# 
# moutxx[38,1,"N", ,1]
# tsitab3[siteid==38 & year==1991, n]
# 
# mout[2399, 1, c("species", "N"), ,1]
# 
# tsitab3[spec==1, n]
# 

# 
# moutxx[2399,1,"species", , 1]
# plot(moutxx[2399,,"N", 1, 1])
# points(moutxx[2399,,"N", 2, 1], col="red")
# points(out[siteid==2399, TSI_spruce], pch=3)
# points(out[siteid==2399, TSI_pine], pch=3, col="red")
# #ok!
# 
# 
# 


# TR: Tree richness / Shannon index
# based on species N

out[, TR:=diversity(c(TSI_pine, TSI_spruce, TSI_decid), index="shannon"), by = 1:nrow(out)]



# SDT: Structural diversity of trees
# = Gini indey of [TBD]

library(DescTools)

dbh <- c(1, 26,27,28)
n <- c(100, 500, 100, 100)
Gini(pi * (dbh/200)^2, n, unbiased=FALSE)

# use tsitab from above
tsitab[, dbh:=c(moutxx[,,"D", ,1])] # add N
tsitab[, h:=c(moutxx[,,"H", ,1])] # add N
tsitab[, v:=c(moutxx[,,"V", ,1])] # add N
tsitab[, age:=c(moutxx[,,"age", ,1])] # add N


ginitab_treeba<- tsitab[, Gini(pi*(dbh/200)^2, n, unbiased=FALSE), by=.(siteid, year)] # used by Björn
ginitab_dbh<- tsitab[, Gini(dbh, n, unbiased=FALSE), by=.(siteid, year)] 
ginitab_h<- tsitab[, Gini(h, n, unbiased=FALSE), by=.(siteid, year)]
tsitab[, vtree:=v/n]
ginitab_vtree<- tsitab[, Gini(vtree, n, unbiased=FALSE), by=.(siteid, year)]


# 
# ginitab_treeba[siteid==333, plot(V1, ylim=c(0,1))]
# ginitab_h[siteid==333, lines(V1, col="red", pch=3)]
# ginitab_dbh[siteid==333, lines(V1, col="blue", pch=7)]
# ginitab_vtree[siteid==333, lines(V1, col="orange", pch=7)]
# 

# PLOTTING / CHECKING GINI

tsitab[siteid==444 & year==1991,]
sx <- 444
ggplot()+
  geom_line(aes(x=1991:2090, y=ginitab_treeba[siteid==sx, V1], col="tree BA"))+
  geom_line(aes(x=1991:2090, y=ginitab_vtree[siteid==sx, V1], col="tree V"))+
  geom_line(aes(x=1991:2090, y=ginitab_h[siteid==sx, V1], col="H"))+
  geom_line(aes(x=1991:2090, y=ginitab_dbh[siteid==sx, V1], col="DBH"))+
  ylim(c(0,1))+
  labs(col="Gini based on")
plot_site(444, moutxx)


sx <- 333
ggplot()+
  geom_line(aes(x=1991:2090, y=ginitab_treeba[siteid==sx, V1], col="tree BA"))+
  geom_line(aes(x=1991:2090, y=ginitab_vtree[siteid==sx, V1], col="tree V"))+
  geom_line(aes(x=1991:2090, y=ginitab_h[siteid==sx, V1], col="H"))+
  geom_line(aes(x=1991:2090, y=ginitab_dbh[siteid==sx, V1], col="DBH"))+
  ylim(c(0,1))+
  labs(col="Gini based on")
plot_site(sx, moutxx)


sx <- 444
ggplot()+
  geom_line(aes(x=1991:2090, y=ginitab_treeba[siteid==sx, V1], col="tree BA"))+
  geom_line(aes(x=1991:2090, y=ginitab_vtree[siteid==sx, V1], col="tree V"))+
  geom_line(aes(x=1991:2090, y=ginitab_h[siteid==sx, V1], col="H"))+
  geom_line(aes(x=1991:2090, y=ginitab_dbh[siteid==sx, V1], col="DBH"))+
  ylim(c(0,1))+
  labs(col="Gini based on")

plot_site(sx, moutxx)



# --> WAIT FOR MIKKO/ANNIKKI FEEDBACK


#### GS_DISTSHARE
# share of volume disturbed
setkey(disttab, id)
disttab[, id]
out[year==1994, disttab]


outx<- data.table(siteid=1:(nsites*2))


# END 11/12/23
# Puhti seems shot, endless lag & the following yields one number identical to the input


nrepl
dtabx <- data.table(siteid=disttab[, site_exprepl(id)], DV=disttab[, rep(distv, each=nrepl)])

outx
setkey(out, siteid, year)
dtabx[, year:=1994]
setkey(dtabx, siteid, year)

out <- dtabx[out,]
out[is.na(DV), DV:=0]
hist(out[year==1994 & DV > 0, DV], breaks=30)


out[year==1994, RDV:=pmin(out[year==1994, DV]/out[year==1993, GS],1)] # needs pre-dist V -in year of dist, its effects are already there (e.g. cc)
range(out$RDV, na.rm=T)












#### PUKKALA RECREATION & BEAUTY SCORES

# vars:
# dg: ba-weighted mean dbh // dbh
# N: N, 5000 below 1.3m
# age: ba-weighted mean
# vpine
# vdec
# D: 1 if dominant h > 10




# tsitab<- data.table(siteid=rep(1:nsites, nyears*6), year=rep(years, 6, each=nsites)) # data table with slot for each site, layer, year 
# tsitab[, spec:=c(moutxx[,,"species", ,1])] # add species
# tsitab[, n:=c(moutxx[,,"N", ,1])] # add N

tsitab[siteid==333 & year==1991, ]


# age & dbh tree-ba weighted averages
tsitab[, treeba:=pi*(dbh/200)^2] # tree ba

tsitab[, totba:=sum(treeba*n), by=.(siteid, year)]
# sum(moutxx[333, 1, "BA", ,1]) # ok
tsitab[, age_wmean:=sum(age*treeba*n)/totba, by=.(siteid, year)] 
tsitab[, dbh_wmean:=sum(dbh*treeba*n)/totba, by=.(siteid, year)]
tsitab[, h_dom:=max(h), by=.(siteid, year)]

tsitab[siteid==333 & year==1991,]



setkey(out, siteid, year)
rectab <- tsitab
setkey(rectab, siteid, year)

out[, age_wmean:=tsitab[, mean(age_wmean), by=.(siteid, year)]$V1]
out[, dbh_wmean:=tsitab[, mean(dbh_wmean), by=.(siteid, year)]$V1]
out[, nstems:=tsitab[, sum(n), by=.(siteid, year)]$V1]
out[, h_dom:=tsitab[, mean(h_dom), by=.(siteid, year)]$V1]


####
vtab1<- tsitab[, sum(v), by=.(spec, year, siteid)] # sum up for site & spec
# resulting dt has no entries for non-present species
# tsitab2[siteid==2399 &year==1991, ]

# create dt with n=0
vtab0 <- data.table(siteid=rep(1:nsites, nyears*3), year=rep(years, 3, each=nsites), spec=rep(1:3, each=nsites*nyears), n0=0)
setkey(vtab0, siteid, year, spec)
setkey(vtab1, siteid, year, spec)

vtab2 <- vtab1[vtab0, ] # merge, so there's slot for each spec at each site
 vtab2[, v:=ifelse(is.na(V1), 0, V1)]


# create out v per species
out[, vpine:=vtab2[spec==1, v]]
out[, vspruce:=vtab2[spec==2, v]]
out[, vdecid:=vtab2[spec==3, v]]
out[siteid==333 & year==1991,]













1*(1>10)

tsitab[siteid==333 & year==1991,]
out[siteid==333 & year==1991,]


out[, nstems:=ifelse(h_dom==0, 5000, nstems)]
out[is.na(age_wmean), age_wmean:=0]
out[is.na(dbh_wmean), dbh_wmean:=0]
out[, beauty:=4.471+0.06450*dbh_wmean-0.0001745*nstems+0.006439*vpine*(h_dom>10) + 0.005733*vdecid*(h_dom>10)]
out[, recreation:=3.551+0.02988*age_wmean-0.0001712*nstems+0.006600*vpine*(h_dom>10) + 0.003783*vdecid*(h_dom>10)]



out[siteid==333 & year==(1991+17),]
out[siteid==333, beauty]

out[siteid==333, plot(beauty, type="l", col="darkgreen")]
out[siteid==333, lines(recreation, col="orange")]


plot(out[, mean(beauty), by=year], ylim=c(0,10), type="l", col="darkgreen")
lines(out[, mean(recreation), by=year], col="orange")

hist(out[year==1991, beauty])
hist(out[year==2090, beauty])

pi*(20/200)^2*800




pi*(c(19.166708,19.261219,0,7.984383,0,0)/200)^2

 tsitab2<- tsitab[, sum(n), by=.(spec, year, siteid)] # sum up for site & spec
# # resulting dt has no entries for non-present species
# # tsitab2[siteid==2399 &year==1991, ]

# create dt with n=0
tsitab0 <- data.table(siteid=rep(1:nsites, nyears*3), year=rep(years, 3, each=nsites), spec=rep(1:3, each=nsites*nyears), n0=0)
setkey(tsitab0, siteid, year, spec)
setkey(tsitab2, siteid, year, spec)

tsitab3 <- tsitab2[tsitab0, ] # merge, so there's slot for each spec at each site
tsitab3[, n:=ifelse(is.na(V1), 0, V1)]

# create out vars per species
out[, TSI_pine:=tsitab3[spec==1, n]]
out[, TSI_spruce:=tsitab3[spec==2, n]]
out[, TSI_decid:=tsitab3[spec==3, n]]







out[siteid==300,]


range(out[, RDV], na.rm=T)


hist(out[year==1994, GS])


nrow(outy)
nrow(out)
outy[year==1994, ]
out<- out[dtabx,]
dtabx[outx,]
out[]

site_exprepl()

for(sx in 1:nsites){
  out[year==1994 & ]
}








# STUDY AREA LEVEL VARS

#### WEATHER DATA ####
load("data/weather_aoimeans_91-2090_r26_canesm.Rdata")
source("r/functions.R")

# resamples weather, but with set.seed(25), i.e. reproducible. 25 based on mean of resampled data as close as possible to original mean
nwet<- weather_resample_yos30.100(tair, par, precip, vpd, co2)
# R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
tair <- nwet$tair
precip <- nwet$precip

tair2 <- data.table(t=tair, year=rep(1991:2090, each=365))
precip2 <- data.table(p=precip, year=rep(1991:2090, each=365))

#### AAT = average annual tamperature, calculated from dealy means here #### 

out_studlvl <- tair2[, mean(t), by=year]
setnames(out_studlvl, "V1", "AAT")

####  AAP = avg annual precipitation #### 
out_studlvl[, AAP:=precip2[, sum(p), by=year]$V1]



####  FDW: forest damage by windstorms (ha/year) #### 
# three classes: <4 (no mgmt reaction), 4-20 (potentially salvalge logged (only)), <20m3 disturbed (salvage logging + extended mgmt reaction)



distv_low_ids<- disttab[distv<4, id]
distv_mid_ids<- disttab[distv>=4 & distv<20, id]
distv_high_ids<- disttab[distv>=20, id]

out_studlvl[, FDW_nomgmt:=ifelse(year==1994, length(distv_low_ids)*areasx[1], 0)]
out_studlvl[, FDW_salvlog:=ifelse(year==1994, length(distv_mid_ids)*areasx[1], 0)]
out_studlvl[, FDW_extmgmtreact:=ifelse(year==1994, length(distv_high_ids)*areasx[1], 0)]

####  BIODIVERSITY INDICATORS #### 
# share of suitable habitat sites for six indicator species (5 birds + flying squirrel)
str(bioindxx)
dim(bioindxx)

hsithreshfun <- function(x, thresh=0.5){sum(x>=thresh)} # set threshold here; returns n of plots over theshold

out_studlvl[, HSI_caper:=apply(bioindxx$HSIcaper, 2, hsithreshfun)/nsites] #share of suitable sites
out_studlvl[, HSI_hg:=apply(bioindxx$HSIhg, 2, hsithreshfun)/nsites]
out_studlvl[, HSI_ttwo:=apply(bioindxx$HSIttwo, 2, hsithreshfun)/nsites]
out_studlvl[, HSI_lswo:=apply(bioindxx$HSIlswo, 2, hsithreshfun)/nsites]
out_studlvl[, HSI_ltt:=apply(bioindxx$HSIltt, 2, hsithreshfun)/nsites]
out_studlvl[, HSI_sfs:=apply(bioindxx$HSIfs, 2, hsithreshfun)/nsites]













sx <- 444
ginitab_treeba[siteid==sx, plot(V1, ylim=c(0,1), type="l")]
ginitab_h[siteid==sx, lines(V1, col="red", pch=3)]
ginitab_dbh[siteid==sx, lines(V1, col="blue", pch=7)]
ginitab_vtree[siteid==sx, lines(V1, col="orange", pch=7)]
plot_site(444, moutxx)






ginitab_treeba[siteid==1, plot(V1, ylim=c(0,1))]
ginitab_h[siteid==1, points(V1, col="red", pch=3)]


setnames(ginitab, "V1", "gini")
ginitab[siteid==999,]

Gini(c(20,21,0,3,0,0), c(500,500,0,300,0,0), unbiased=F)

tsitab[year==1991 & siteid==333,]
ginitab[year==1991 & siteid==333,]


tsitab[siteid==333 & year==1991,]





batree<- pi*(c(19.166708,19.261219,0,7.984383,0,0)/200)^2
n <- c(761.8275,84.6475,0,203.5580,0,0)
Gini(batree, n, unbiased=F)




tsitab[siteid==99,]





tsitab[siteid==999,]

ginitab[siteid==900,]



#x[, value := mapply(func.text, f1, f2)]

?diversity(50.77396   418.7543  52.34429)

out[siteid==38,]





mout[1,1,4,,1]






# # TR: Tree richness 
# # deactivated for now, takes ~1.5h for a run
# library(vegan)
# # not sure if this shoul consider layers or sum up layer ns by species.
# 
# # sx=1111
# #   #719
# # moutxx[sx,3,"V",,1]
# # moutxx[sx,3,"species",,1]
# # 
# collect <- c()
# start <- Sys.time()
# for(sx in 1:nsites){
# #for(sx in 1:180){
# print(sx)
#   for(yx in 1:100){
#     s1 <- Sys.time()
#     
# dx <- data.table(spec=moutxx[sx,3,"species",,1], n=moutxx[sx,yx,"N",,1])
# 
# # print(paste(Sys.time()-s1))
# # s2 <- Sys.time()
# #diversity(c(100,100,200), index="shannon")
# #out[siteid == sx & year == yx, TR:=diversity(dx[, sum(n), by=spec]$V1, index="shannon")] # takes hours
# collect <- c(collect, diversity(dx[, sum(n), by=spec]$V1, index="shannon"))# a lot quicker, assigning to site & year after calculation
# 
# #print(paste(Sys.time()-s2))
# 
#  }
# }
# print(paste(Sys.time()-start))
# save(collect, file="data/shannoncollecttest.Rdata")
# ## 
# 
# length(collect)
# 
# out$TR <- collect
# 
# plot(out[, mean(TR), by=year]$V1)
# 
# BELOW: Shannon based on layer level values
# # i.e. 2 layers of the same species, but in different cohorts/sizes are considered as separate populations.
# # makes sense from a diversity perspective, but is of course not strictly speaking tree species richness.
# library(vegan)
# shanfun <- function(x) {diversity(x, index="shannon")}
# x_dt<- data.table(apply(moutxx[,,"N",,1], 1:2, shanfun))
# colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
# x_dt[, siteid:=1:nsites]
# x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
# setkey(x_dt_l, siteid, year)
# out[, TR_layer:=x_dt_l[, xvar]] # tons/ha
# 
# 
# shanfun <- function(x) {diversity(x, index="shannon")}
# x_dt<- data.table(apply(moutxx[,,"BA",,1], 1:2, shanfun))
# colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
# x_dt[, siteid:=1:nsites]
# x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
# setkey(x_dt_l, siteid, year)
# out[, TR_layer_ba:=x_dt_l[, xvar]] # tons/ha
# 
# 

# 
# 
# #plot(out[siteid==2398, TR])
# sx <- 2399
# plot(out[siteid==sx, TR_layer], ylim=c(0,1))
# points(out[siteid==sx, TR_layer_ba], col="red", pch = 3)
# 


####################
# to be discussed! #
####################






# WFP: wood fuel production (tons drywheight/ha)
# NOTE: harvest residues/energy wood now collected in all stands with mgmt, i.e. rather potential than real harvests.

x_dt<- data.table(apply(menergyxx[,,,2], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)

out[, WFP:=x_dt_l[, xvar]*2/1000] # tons/ha


plot(out[, mean(WFP, na.rm=T), by=year])






















sx <- 2399
moutxx[sx, 1:20, 37, 1,1]
menergyxx[sx, 1:20,,]

table(menergyxx[, 56,1,1])

dim(menergyxx)



out[siteid==1 & year>2080, ]



moutxx[99,1:10, "V", , 1]
moutxx[99,1:10, "D", , 1]
moutxx[99,1:10, "N", , 1]
plot(out[siteid==99, TRba])
points(out[siteid==99, AGB_rem], col="red")
points(out[siteid==99, TP], col="green")


range(moutxx[,100,"D",,1])

out[, mean(TRba), by=year]




x_dt<- data.table(apply(moutxx[,,"DeadWoodVolume",,1], 1:2, sum, na.rm=T))
colnames(x_dt) <- paste(startyear:(startyear+nyears-1))
x_dt[, siteid:=1:nsites]
x_dt_l<- data.table(gather(x_dt, key=year, value=xvar, 1:nyears, factor_key=FALSE))
setkey(x_dt_l, siteid, year)
out[, DW:=x_dt_l[, xvar]] # tons/ha








###################################






plot(out[siteid==99, TSI])
out[, hist(TSI)]


plot(out[siteid==99, AGB])
points(out[siteid==99, AGB_rem], col="red")
points(out[siteid==99, TP], col="green")









out[siteid==99, ]    






# AGB_rem: above-ground stemwood dryweight of removed trees (including harvest residues)
vol_dt<- data.table(apply(moutxx[,,"Wstem",,2], 1:2, sum, na.rm=T))
colnames(vol_dt) <- paste(startyear:(startyear+nyears-1))
vol_dt[, siteid:=1:nsites]
vol_dt_l<- data.table(gather(vol_dt, key=year, value=GS, 1:nyears, factor_key=FALSE))
vol_dt_l[, AGB_vol:=AGB_vol*2/1000] #convert to dry weight
setkey(vol_dt_l, siteid, year)

out[, AGB_vol:=vol_dt_l[, AGB_vol]]






harv_dt_l[AGB_rem>0, hist(AGB_rem)]


dt_out<- biomass_dt_l[harv_dt_l,]
dt_out[, range(AGB_rem)]

dt_out[, harv_share:=ifelse(AGB_rem>0 & AGB>0, AGB_rem/(AGB+AGB_rem), 0)] # thinning: if there are removals and still something standing
dt_out[, harv_share:=ifelse(AGB_rem>0 & AGB==0, 1, harv_share)] # cc: if there are removals on nothing remaining, harv_share=1

#ok, so now to the disturbance

av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
av_gf[, vkilled_tot:=max(vkilled_tot), by=id]

killedv <- c(av_ps[layer==1, V_killedstorm], av_gf[layer==1, vkilled_tot])
# killedv[38]
# av_ps[layer==1 & id==38, V_killedstorm]
# 
# rep(killedv, each=nrepl)
# dt_out
# 

dt_out[year==distyear, dist_vol:=rep(killedv, each=nrepl)]

# need v to get share (just biomasses)
vol_dt<- data.table(apply(moutxx[,,"V",,1], 1:2, sum, na.rm=T))
colnames(vol_dt) <- paste(startyear:(startyear+nyears-1))
vol_dt[, siteid:=1:nsites]
vol_dt_l<- data.table(gather(vol_dt, key=year, value=vol, 1:nyears, factor_key=FALSE))
setkey(vol_dt_l, siteid, year)

remvol_dt<- data.table(apply(moutxx[,,"V",,2], 1:2, sum, na.rm=T))
colnames(remvol_dt) <- paste(startyear:(startyear+nyears-1))
remvol_dt[, siteid:=1:nsites]
remvol_dt_l<- data.table(gather(remvol_dt, key=year, value=remvol, 1:nyears, factor_key=FALSE))
setkey(remvol_dt_l, siteid, year)


dt_out1<- dt_out[vol_dt_l,]

dt_out2<- dt_out1[remvol_dt_l,]

dt_out2[year==distyear, dist_share:=pmin(dist_vol/(vol+remvol), 1)]




dt_out2[, biomass_abg:=AGB*2/1000]

dt_out2[, year:=as.numeric(year)]
out_f<- dt_out2[, .(year, siteid, dist_share, harv_share, biomass_abg)]
str(out_f)
hist(out_f[, dist_share])
out_ff <- out_f[year<=2020, ]

out_ff[siteid==4,]


if(scen=="BAU_nodist" | scen== "NDNM"){
  out_ff[, dist_share:=0]
}

out_ff[, sum(biomass_abg), by=year]

fwrite(out_ff, file=paste0("data/outforresonate/AGB_output_", scen, "_FI.csv"))




# 
# dt_out2[year==1994, ][1:100,]
# 
# 
# sxx<- site_exprepl(38)
# dt_out2[year==1994 & siteid%in%sxx,]
# 
# plot_site(265)
# 
# mout[265,,"V",1,1]
# mout[265,,"V",1,2]
# ## cc in year 1??
# 
# siteorderxx[265,]
# siteorderxx[264,]
# ## --265 AFTER 264 in yos1, but 265 gets harvested, while 264 doesn't?? shouldn't be possible with identical values....
# 
# 
# dt_out[, range(harv_share)]
# dt_out[harv_share>0, hist(harv_share)]
# 
# testsite=999
# plot(dt_out[siteid==testsite, AGB]~c(1:100))
# points(dt_out[siteid==testsite, AGB_rem]~c(1:100), col="red")
# 
# 
# dt_out[harv_share>0,]
# dt_out[, range(harv_share)]
# 
# mout[1,,31,1,2]
# 
# mout[1,, "Wstem",1,1]
# mout[1,, "Wstem",1,2]
# # 
# #  testsite <- 4322
# #  biomass_dt_l[siteid==testsite, plot(AGB~year)]
# # 
# #  
# #  
#  
#  
#  
#  
# 
# 
# range(v)
# st <- Sys.time()
# for(sitex in sites){
# 
#   cdt[siteid==sitex, stemvol:=]
# 
# }
# Sys.time()-st
# 
# 
# 
# cdt[year==yearx & siteid==sitex,]
# 
# 
# 
# mout[]
# vmeans <- data.table(year=1998:2097, vmean=apply(moutxx[,,"V",,1], 2, sum, na.rm=T)/dim(moutxx)[1])
# 
# 
# 
# 
# 
# mout[]
#   
# length(startyear:(startyear+nyears))
#   
#   #
# # #
# # # any(is.na(moutxx[,, "V", , 1]))
# # #sites_dist
# #
# # # totharvxx[3]-harvlimxx[3]
# # #
# # #15   18   20   27   32   38   45   57   62   70   74   80   82   88  108  130  150  154  157  158  159  160  161  165  170  175  187  196  198
# # #[30]  199  200  201  202  203  204  205  206  207  208  209  210  213  214  215  216  217  219  221  222  224  225  226  227  228  229  230  232  234
# # #[59]  237  247  251  252  256  267  286  288  289  291  292  294  295  296  297  298  299  300
# # plot(totharvxx)
# # lines(harvlimxx, col="red")
# # cutareasxx[1:10,]
# #
# # source("r/functions.R")
# #
# # mout <- moutxx
# # x<- site_exprepl(38)
# # x
# # plot_site(x[1])
# # plot_site(x[2])
# # plot_site(x[3])
# # plot_site(x[4])
# # plot_site(x[5])
# #
# # mout[x[1], 3, 37,,1]
# # mout[x[1], 3, 30,,2]
# # mout[x[1], 2, 30,,1]
# # mout[x[1], 3, 8,,1]
# # mout[x[1], , 8,,1]
# #
# #
# #
# #
# # y<- site_exprepl(18) # low intens dist
# # y
# # mout[y[1], 3, 37,,1]
# # mout[y[1], 3, 30,,2]
# # mout[y[1], 2, 30,,1]
# # mout[y[1], 3, 30,,1]
# # mout[y[1], ,8,,1]
# #
# # #?? cc in yos?
# # regrowfact=0.5
# # load(paste0("data/thinmat_dists_v0.4_psgf_rgrfact", regrowfact, ".Rdata"))#thinmat_dists_v0.4_psgf
# #
# # thinmat_dists_v0.4_psgf[18,,]
# #
# #
# 
# 
# 
# #
# # plot_site(300, moutxx)
# # plot_site(2399, moutxx)
# #
# 
# 
# #
# #
# 
# 
# #### END SINGLE RUN CHECKING ###
# #### continuing... ####