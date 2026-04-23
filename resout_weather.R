
#### STUDY AREA LEVEL DATA ####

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

# AAT = average annual tamperature, calculated from dealy means here

out_studlvl <- tair2[, mean(t), by=year]
setnames(out_studlvl, "V1", "AAT")

# AAP = avg annual precipitation
out_studlvl[, AAP:=precip2[, sum(p), by=year]$V1]



# FDW: forest damage by windstorms (ha/year)
# three classes: <4, 4-20, <20m3
disttab <- fread("data/disttab_v0.1.csv")
areasx[1]



distv_low_ids<- disttab[distv<4, id]
distv_mid_ids<- disttab[distv>=4 & distv<20, id]
distv_high_ids<- disttab[distv>=20, id]




out_studlvl[, FDW_nomgmt:=ifelse(year==1994, length(distv_low_ids)*areasx[1], 0)]
out_studlvl[, FDW_salvlog:=ifelse(year==1994, length(distv_mid_ids)*areasx[1], 0)]
out_studlvl[, FDW_extmgmtreact:=ifelse(year==1994, length(distv_high_ids)*areasx[1], 0)]











plot(out_studlvl$AAP)



out_studlvl <- t[, mean(t), by=year]




out_studlvl

plot(ta$V1~ta$year)
load("/scratch/project_2000994/RCP/CurrClim.rdata")
dat[tair, year=1980:(nrow(dat)/365+1980)]
nrow(dat)/365
str(dat)
 

out_slvl <- data.table(year:=years, 