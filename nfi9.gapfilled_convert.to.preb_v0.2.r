# CONVERTING GAPFILLED NFI9 PLOTS TO PREBAS INPUT FORMAT
# higher development classes clear, but devclasses 1:3 need some attention

library(data.table)
library(ggplot2)
library(stringr)
library(randomForest)
source("r/functions.R")

#### READING DATA ####
# 100 runs of gapfilling procedure, select the one with killed V closest to the mean (run 17)
n <- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/gapfillingloop/n9/n9_gapfilled_run17_846.csv")
n


nr <- nrow(n)


ps <- fread("data/poststorminv_addvars_n=1681_v0.1.csv")

# prebas runs for devclass 3 etc
# TODO: rerun once climate data is available (currently from transectruns)
load("data/prebruns_devclass3init_v0.1.Rdata")


# create empty prebas input file
pin <- data.table(kaid=rep(n$kaid, each=6))
pin
pin[, gapfilled:=1]
pin[, layer:=rep(1:6, nrow(n))]
setkey(pin, kaid, layer)

#### FILLNG PREBAS INPUT ####
# SITETYPE ####
pin[, sitetype:=rep(n$kaspai, each=6)] 
#range(pin$sitetype)
#table(n9x$kaspai)
pin[, sitetype:=ifelse(sitetype>5, 5, sitetype)] #sitetype: 1:7, prebas needs 1:5, assign 5 (lowest fert) to those 
#range(pin$sitetype)


# PEAT ####
pin[, paatyy:=rep(n$paatyy, each=6)] # 


table(pin$paatyy)


# cohort status
pin[layer<4, costat:=1] # focus cohort (i.e. the one mgmt focuses on) 
pin[layer>3, costat:=2] # secondary cohort (e.g. seed trees, regeneration under canopy)


# COORDINATES ####
# note: "|" here means "empty string OR empty string", \\ as breakout 
#as.numeric(n[, strsplit(geometry, split="\\|")][2])
pin[, latitude:=rep(as.numeric(n[, strsplit(geometry, split="\\|")][2]), each=6)]
pin[, longitude:=rep(as.numeric(n[, strsplit(geometry, split="\\|")][1,]), each=6)]

# AGE ####
pin[costat==1, age:=rep(n$d13ika+n$ikalis, each=3)] # height at dbh + seedling growth
pin[costat==2, age:=rep(n$j2d13ika+n$j2ikalis, each=3)]




# Prebas initial age (when breast height is reached)
# get ets
ets_mean <- mout_all[, mean(ETS)]

pin[, preb_initage:=round(max((6 + sitetype - 0.005*ets_mean + 2.25),2)), by=kaid]
pin$preb_initage
# SPECIES ####
pin[layer==1, spec:=n$paaplaji]
pin[layer==2, spec:=n$sivplaji1]
pin[layer==3, spec:=n$sivplaji2]
pin[layer==4, spec:=n$j2paaplaji]
pin[layer==5, spec:=n$j2sivplaji1]
pin[layer==6, spec:=n$j2sivplaji2]


#pin[, spec:=as.factor(spec)]


## Simplify species (form Mikko's pre-processing)
pin[spec %in% c(3:10, paste("B", 0:9, sep="")), spec:=3]
pin[spec %in% c("A1", "A2", "A3", "A8"), spec:=1]
pin[spec %in% c("A4", "A5", "A6", "A7", "A9", "A0"), spec:=2]
pin[, spec:=as.numeric(spec)]

# checking spec alloc
# pin[costat==2 & !is.na(age), ]
# pin[kaid=="2_016_054_06", ]
# n[kaid=="2_016_054_06", .(paaplaji,sivplaji1, sivplaji2 ,j2paaplaji,j2sivplaji1, j2sivplaji2)] #ok, cleaning and 'shifting' of layers at the end
# table(pin$spec)

# DEVELOPMENT CLASS ####

pin[costat==1, devclass:=rep(n$kehluo, each=3)] # by cohort status (focus vs secondary)
pin[costat==2, devclass:=rep(n$j2kehluo, each=3)]

pin[costat==1, table(devclass)/3]
pin[costat==2, table(devclass)/3]

pin[, maxdevclass:=max(devclass, na.rm=T), by=kaid]

# DBH ####
pin[costat==1, dbh:=rep(n$keskilpm, each=3)]
pin[costat==2, dbh:=rep(n$j2keskilpm, each=3)]

# STAND BA ####
pin[, ba_total:=rep(n$kuvppa, each=6)]

# N ####
# note: take with a big pinch of salt, n of sample trees in 50m2 plot (if that's veven the correct size)
# just for cmparison
pin[, n_approx:=rep(n$rlkok*10000/50, each=6)]
#pin[devclass==3, hist(n_approx, breaks=20)]



# LANDCLASS ####
pin[, landclass:=rep(n$maaluo, each=6)]

# Height #####
# only directly available for devclasses 2+3 (seedling stands, <1.3m<)
n$keskipit <- as.numeric(n$keskipit) #decimeter as integers...
n$j2keskipit <- as.numeric(n$j2keskipit)
pin[costat==1, h:=rep(n$keskipit/10, each=3)]
pin[costat==2, h:=rep(n$j2keskipit/10, each=3)]

#pin[kaid=="2_016_054_06", ]
#pin[, hist(h)]


# checking H in seedling stands
# plot(pin$h~pin$devclass)# H only available in devclasses 2&3 (seedling stands)
# pin[devclass%in%c(2,3), sum(is.na(h))]# but then without exception
# pin[devclass==2, range(h)] # 0-1.3m
# pin[devclass==3, range(h)] # 1.4-8.6m
# # rest needs to be modelled:

# mikkos random forest height model
load("/projappl/project_2000994/snow-wind-reanalysis/data/height.model.rf.RData")
# inputs required:
# pit.rf = randomForest(H ~ D + log(D+1) + kuv_maaluo + kuv_paatyy +
#                        kuv_kaspai + y + kuv_kuvppa + Species, data = vmi2)

# maaluo: land class
# paatyy: peat classification
# kaspai: site type

# y: range(nfi9$pkoonim)

# ppa: BA (possibly with a reduction, see above) 


# NOTE: produces H even for spec=0 layers (likely corresponding to NA, CHECK THIS!)
pin[spec==0, spec:=NA]


# testing
# out <- data.table(D=seq(0,38,2), kuv_maaluo=rep(1,20), kuv_paatyy=rep(1,20), kuv_kaspai=rep(1,20), y=rep(6632250,20), kuv_kuvppa=rep(23,20), Species=rep(2,20))
# out
#predstest = predict(pit.rf, newdata=out, type="response")
#plot(out$D, preds, col=factor(out$Species))


# 
rf_h_input <- pin[, .(D=as.numeric(dbh), kuv_maaluo=as.numeric(landclass), kuv_paatyy=as.numeric(paatyy), kuv_kaspai=as.numeric(sitetype), y=as.numeric(latitude), kuv_kuvppa=as.numeric(ba_total), Species=as.numeric(spec))]
# str(out)
# str(rf_h_input)


## Predict heigths with RF
preds = predict(pit.rf, newdata=rf_h_input, type="response")
#range(preds, na.rm=T)
#hist(preds)
pin[, h_mod:=preds]


#pin[, mean(h_mod, na.rm=T), by=devclass]

# no direct comparison btw modelled and recorded heights, as there's no dbh for devclasses 2&3, and no heights for other devclasses...
# pin[, qplot(dbh, h_mod,  col=as.factor(spec), ylim=c(0,30), alpha=0.5)]
# pin[, qplot(dbh, h_mod,  col=as.factor(sitetype), ylim=c(0,30), alpha=0.5)]
# pin[, qplot(dbh, h_mod,  col=as.factor(paatyy), ylim=c(0,30), alpha=0.5)]
#
# # all layers with spec and dbh have modelled H now
# pin[!is.na(dbh), sum(is.na(h_mod))]
# pin[!is.na(dbh) & !is.na(spec), sum(is.na(h_mod))]
# 
# # so merge

pin[devclass>3, h:=h_mod]

# BA + SPECIES PROPORTIONS ####
# from Mikko's pre-processing: 
# PROP = c(kuv_paaplajios/10, kuv_sivplaji1os/10, (10-kuv_sivplaji1os-kuv_paaplajios)/10, # From volume
#          kuv_j2paaplajios/10, kuv_j2sivplaji1os/10, (10-kuv_j2paaplajios-kuv_j2sivplaji1os)/10),
# PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
#         rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory

#n[, .(paaplajios/10, sivplaji1os/10, (10-sivplaji1os-paaplajios)/10, j2paaplajios/10, j2sivplaji1os/10, (10-j2paaplajios-j2sivplaji1os)/10)]
pin[layer==1, specshare:=n[, paaplajios/10]]
pin[layer==2, specshare:=n[, sivplaji1os/10]]
pin[layer==3, specshare:=n[, (10-sivplaji1os-paaplajios)/10]]
pin[layer==4, specshare:=n[, j2paaplajios/10]]
pin[layer==5, specshare:=n[, j2sivplaji1os/10]]
pin[layer==6, specshare:=n[,  (10-j2paaplajios-j2sivplaji1os)/10]]

pin[layer<4, ba_cohort:=rep(n[, kuvppa-ifelse(is.na(j2ppa), 0, j2ppa)], each=3)]
pin[layer>3, ba_cohort:=rep(n[, ifelse(is.na(j2ppa), 0, j2ppa)], each=3)]

# specshare doesn't always add upp to 0/1 at cohort level
pin[, specsharesum:=sum(specshare, na.rm=T), by=.(kaid, costat)]
pin[, table(specsharesum)]

nrow(pin[!specsharesum%in%c(0,1), ])
length(unique(pin[!specsharesum%in%c(0,1), kaid])) #35 plots
pin[!specsharesum%in%c(0,1), maxspecshare:=max(specshare, na.rm=T), by=.(kaid, costat)]

pin[!specsharesum%in%c(0,1) & maxspecshare==specshare, specshare:=1] # 35 plots where max specshare = total specshare, so these can all be set to 1
pin[, specsharesum:=sum(specshare, na.rm=T), by=.(kaid, costat)]
pin[, table(specsharesum)]# ok now

pin$specsharesum <- NULL
pin$maxspecshare <- NULL






# # checking multi-cohort stands
# pin[layer>3 & ba_cohort>0, ]
# pin[kaid%in%c("1_048_038_02", "2_048_036_04"),]
# 
# n[kaid=="2_048_036_04", .(paaplajios/10, sivplaji1os/10, (10-sivplaji1os-paaplajios)/10, j2paaplajios/10, j2sivplaji1os/10, (10-j2paaplajios-j2sivplaji1os)/10)]
# n[kaid=="2_048_036_04", .(paaplaji, sivplaji1, sivplaji2, j2paaplaji, j2sivplaji1, j2sivplaji2)]
# #n[kaid=="2_048_036_04", .(paaplajios/10, sivplaji1os/10, (10-sivplaji1os-paaplajios)/10, j2paaplajios/10, j2sivplaji1os/10, (10-j2paaplajios-j2sivplaji1os)/10)]
# n[kaid=="2_048_036_04", .(paaplajios, sivplaji1os, j2paaplajios, j2sivplaji1os)]
# # hm. here, the secondary cohort has just one species, and that has a spec share of 0.8 -> some of the BA would be 'lost'
# 
# n[kaid=="2_048_036_04", .(kuvppa, j2ppa)]
# n[kaid=="2_048_036_04", ]
# 
# check.cohortbas<- pin[, sum(specshare, na.rm=T), by=.(kaid, costat)]
# table(check.cohortbas$V1)

# mostly ok, but 25 cohorts have total shares <1 (and not 0, which is ok as well)
#TODO --> take this up with Mikko!!

# ...continuing with BA distribution




####################n 

pin[, ba:=ba_cohort*specshare]



# # CHECKING: SPECIES = 0??
# # quite a few instances of some BA allocated to species 0
# n[devclass==4, paaplaji]
# # paaplaji: all valid (except devclass 1, but that's temporarily unstocked...)
# 
# n[devclass==4, .(sivplaji1, sivplaji1os)][1:100,]
# n[sivplaji1==0, sivplaji1os]
# # if non-dominant spec = 0, its share is NA --> consider as non existent? sometimes empty as well.
# 
# 
# 
# 
# table(n$sivplaji1)
# 
# table(n$paaplaji, useNA = "ifany")
# table(n$sivplaji1, useNA = "ifany")
# table(n$sivplaji2, useNA = "ifany")
# 
# 
# 
# table(n$j2paaplaji, useNA = "ifany")
# table(n$j2sivplaji1, useNA = "ifany")
# table(n$j2sivplaji2, useNA = "ifany")
# table(n$sivplaji2)
# table(n$j2sivplaji2)
# 
# # mikko's model calculates heights when species=0, confusing. UPDATE: changed above now.
# pin[is.na(spec), h_mod]


#### WINDTHROW DAMAGES ####
# first step: allocate gapf_vkilled to maxdevclass cohort

pin[devclass==maxdevclass & maxdevclass>3, vkilled_tot:=rep(n[maxdevclass>3, gapf_vkilled], each=3)] # one plot with two cohorts of devclass 3 mess up the matching (unequal n), but no damages below devclass 4 anyway...

# unique(pin[vkilled_tot>25, kaid]) #... checking
# n[gapf_vkilled>25, kaid] #... ok.

pin[is.na(vkilled_tot), vkilled_tot:=0]

pin[, sum(vkilled_tot)/3] # checking...
n[, sum(gapf_vkilled)] # ...ok

# ok, damages allocated to maxdevclass cohort.
# now damaged volume needs to be related to ba reduction, as that is what Prebas can use in thinning matrix to kill trees
# simplest way: run prebas without management until disturbance, then use vkilled/vol ratio to reduce ba

#HEEERE 8/6/23


n[, table(year)]

n[, median(year)]


#### INIT FOR UNSTOCKED AND SEEDLING STANDS ####

# # age available for the vast majority of seedling stands:
# pin[devclass==2, age]
# pin[devclass==3, age]
# 
# # ba only rarely in devclass 2:
# pin[devclass==2, table(ba, useNA="ifany")]
# 
# # more often in devclass 3, but still often missing
# pin[devclass==3 & !is.na(spec) & spec>0, table(ba, useNA="ifany")]
# pin[devclass==3 & !is.na(spec), hist(ba, breaks=20)]
# 
# pin[devclass==2 & !is.na(spec) & spec!=0, .(na=sum(is.na(ba)), zero=sum(ba==0, na.rm=T), valid=sum(ba>0, na.rm=T))]
# pin[devclass==3 & !is.na(spec) & spec!=0, .(na=sum(is.na(ba)), zero=sum(ba==0, na.rm=T), valid=sum(ba>0, na.rm=T))]
# pin[devclass==3, age]
# pin[devclass==2, age]
# 
# pin[devclass==2 & !is.na(spec) & spec>0, .(spec, specshare, kaid)][1:100,]
# 
# 
# n[, rlkok] #likely number of tally trees on plot, mikko used this *10000/50 (plot area in devclasses 2+3)
# 
# n[, mean(rlkok*10000/50, na.rm=T), by=devclass] # perfect, how often is this available?
# 
# qplot(n[devclass==2, rlkok*10000/50], binwidth=500, xlab="Number of trees", ylab="count", main="Devclass 2, h<1.3", fill=n[devclass==2, paaplaji], xlim=c(0,10000))
# qplot(n[devclass==3, rlkok*10000/50], binwidth=500, xlab="Number of trees", ylab="count", main="Devclass 3, h>1.3", fill=n[devclass==3, paaplaji], xlim=c(0,10000))
# 
# 
# n[devclass==2, rlkok*10000/50] 
# hist(n[devclass==2, rlkok*10000/50]) #
# n[devclass==3, rlkok*10000/50] 
# 
# qplot(n[devclass==3, rlkok*10000/50], binwidth=200)
# qplot(n[devclass==2 & maxdevclass!=devclass, rlkok*10000/50]) # should be under canopy
# hist(n[devclass==2 & maxdevclass==devclass, rlkok*10000/50]) # nothing above
# median(n[devclass==2, rlkok*10000/50])
# 
# 
# 
# 
# hist(n[devclass==3, rlkok*10000/50])
# hist(n[devclass==3 & maxdevclass!=devclass, rlkok*10000/50]) # should be under canopy
# hist(n[devclass==3 & maxdevclass==devclass, rlkok*10000/50]) # nothing above
# 
# 
# 
# 
# 
# 
# # dbh: all NAs
# pin[devclass==2 & !is.na(spec), dbh]
# pin[devclass==3 & !is.na(spec), dbh]
# 
# # h: all there
# pin[devclass==2 & !is.na(spec), h]
# pin[devclass==3 & !is.na(spec), h]
# 
# 
# # --> in summary: h for all stands, age for almost all
# pin[devclass%in%c(2,3) & h<1.3, age]
# pin[devclass%in%c(2,3) & h<1.3, age]
# 
# 
# 
# pin[devclass==2, qplot(age, h, col=as.factor(spec), alpha=0.5)]
# pin[devclass==2, qplot(age, h, col=as.factor(sitetype), alpha=0.5)]
# 
# pin[devclass==3, qplot(age, h, col=as.factor(spec), alpha=0.5)]
# pin[devclass==3, qplot(age, h, col=as.factor(sitetype), alpha=0.5)]
# 
# # a lot of birch!
# table(pin$spec)
# 
# pin[spec==3, sum(ba, na.rm=T)]
# pin[spec==2, sum(ba, na.rm=T)]
# pin[spec==1, sum(ba, na.rm=T)]
# 
# # birch occurs often, but contributes less to BA. should be overrepresented esp. in seedling stands (nat regeneration after clearcuts)
# 
# pin[devclass==2, table(spec, useNA = "ifany")]
# nrow(pin[devclass==2,])/3
# pin[devclass==2, ]
# pin[devclass==2, .(spec, specshare)]
# pin[devclass==2 & !is.na(spec) & spec!=0 & is.na(specshare), .(spec, specshare)]
# 
# pin[devclass==3 & !is.na(spec) & spec!=0 & is.na(specshare), .(spec, specshare)][1:100, ]
# 
# # --> all valid species with specshare NAs are birches, probably existent, but not deemed a considerable part of the future stand (specshare<0.1)
# 
# 
# pin[devclass==3, table(spec, useNA = "ifany")]
# pin[devclass==4, table(spec, useNA = "ifany")]
# pin[devclass==5, table(spec, useNA = "ifany")]
# 
# # hm. birch omnipresent in devclasses 2+3 
# pin[devclass==4, table(spec)]
# 
# table(pin[devclass==2, any(spec==3), by=kaid]$V1, useNA = "ifany")
# table(pin[devclass==3, any(spec==3), by=kaid]$V1, useNA = "ifany")
# 
# pin[devclass==2 & spec==3, hist(specshare, breaks=10)]
# pin[devclass==2 & spec==3, table(specshare, useNA="ifany")]
# 
# pin[devclass==3 & spec==1, hist(specshare, breaks=10)]
# pin[devclass==3 & spec==2, hist(specshare, breaks=10)]
# pin[devclass==3 & spec==3, hist(specshare, breaks=10)]
# 
# pin[devclass==3 & spec==3, table(specshare, useNA="ifany")]
# 
# 
# 
# pin[devclass==1, spec]
# # sample(c(1,2,3), .N, prob=c(0.51, 0.42, 0.07))
# sample(c(1,2,3), 2, prob=c(0.51, 0.42, 0.07))
# 
# pin[devclass==2 & !is.na(spec) & spec!=0 & is.na(specshare), .(spec, specshare)]
# 
# ## HERE 2/5/23 ##
# 
# # a lot of birch in regeneration which traditionally get removed
# # if we use them as is, they'll be overrepresented in the 'future' 
# 
# 
# # check frequency of spec=something & specshare=nothing, these would probably get deleted 
# 



#### DEVCLASS 3 INITIALISATION ####
# H exists consistently, no fbh, BA = 0 for 10%
# --> to get prebas-compatible/reasonable BA/D combinations for initialisation: run prebas from stand initiation (all sitetypes, single-species), pick ba & dbh by species, sitetype, and h
# distribute dominant species' ba according to species shares

pin3 <- pin[devclass==3, ]
#pin3[kaid=="1_046_028_05", ]
# 
# pin3[!is.na(spec) & spec>0, ]
# table(n[devclass==3, kuvppa])
# table(pin3$ba_total)/3


# library(stats)
# approx()
# # in practice interpolation
# a=c(1,2,4,8,10, 13, 16, 18,20, 21)
# round(approx(a, n=100)$x, 1)


## PREBAS RUNS ####
# external in:
# runpre




#prebruns_devclass3init_v0.1.R
# transect runs, site 3 (closest to AOI), default weather input
# species 1:3, sitetype 1:5.

# now loaded earlier to get ETS
#load("data/prebruns_devclass3init_v0.1.Rdata")

# procedure: interpolate to 2000 steps in order to cover all 10cm steps in height to match...
setnames(mout_all, "species", "spec")
# mout_all[, spec:=as.factor(spec)]
setkey(mout_all, spec, sitetype)
mout_interp<- mout_all[, approx(H, n=2000), by=.(spec, sitetype)]
setnames(mout_interp, c("x","y"), c("age", "h"))
mout_interp$dbh <- mout_all[, approx(D, n=2000), by=.(spec, sitetype)]$y
mout_interp$ba <- mout_all[, approx(BA, n=2000), by=.(spec, sitetype)]$y

# ... then round h to 10cm steps ...
mout_interp[, h:=round(h, 1)]

# ... and take mean of other variables by decimeter height steps
mout_i_href<- mout_interp[, mean(age), by=.(spec, sitetype, h)]
setnames(mout_i_href, "V1", "age_preb")
mout_i_href$dbh_preb <- mout_interp[, mean(dbh), by=.(spec, sitetype, h)]$V1
mout_i_href$ba_preb <- mout_interp[, mean(ba), by=.(spec, sitetype, h)]$V1

# check h/ba relationship
# [shouldn't be too different, as dominant spec ba might be partially distributed to cospecies that couldn't reach this ba at the given height]
# stx=5
# ggplot(mout_i_href[sitetype==stx], aes(x=h, y=ba_preb, col=as.factor(spec)))+
#   geom_line()
# # pine & spruce ba virtually identical in given height range, birch lower, so that might be favoured somewhat


# MERGE
setkey(mout_i_href, spec, sitetype, h)
setkey(pin3, spec, sitetype, h)
pin3_preb<- mout_i_href[pin3]

setkey(pin3_preb, kaid, layer)

# distributing BA
# take dominant (ba) layer's prebas ba, distribute that according to specshare
pin3_preb[, maxspecshare:=max(specshare, na.rm=T), by=kaid] # max share
#pin3_preb[, .(kaid, spec, specshare, maxspecshare)]
pin3_preb[, domlayer:=ifelse(specshare==maxspecshare, 1, 0)] # =dominant 

table(pin3_preb[domlayer==1, sum(spec>0), by=kaid]$V1) # multiple layers with identical spec shares?
# yes, in 12 stands
pin3_preb[domlayer==1, ndomlayer:=sum(spec>0), by=kaid] # get n of domlayers by plot
#pin3_preb[ndomlayer==2,]
# randomly pick one of them to be dominant
pin3_preb[ndomlayer==2, domlayer2:=sample(c(0,1),2, replace=F), by=kaid]
pin3_preb[ndomlayer==2, .(kaid, domlayer, domlayer2)] #checking
pin3_preb[ndomlayer==2, sum(domlayer2), by=kaid]#checking
pin3_preb[!is.na(domlayer2), domlayer:=domlayer2]# replace original domlayer indicator
pin3_preb$domlayer2 <- NULL
pin3_preb$maxspecshare <- NULL
pin3_preb$ndomlayer <- NULL

pin3_preb[, ba_preb_dom:=ba_preb*domlayer]# get plotwise dom spec ba from prebas runs
pin3_preb[, ba_preb_dom:=max(ba_preb_dom, na.rm=T), by=kaid]# copy that to non-dominant layers in the plot
pin3_preb[, ba_preb_dist:=specshare*ba_preb_dom] # and multiply by specshare
pin3_preb[kaid=="1_046_028_05"& layer==1, ba_preb_dist:=ba_preb] #special case: 2 devclass 3 cohorts, which makes processing unnecessarily complicated.
pin3_preb[kaid=="1_046_028_05"& layer==4, ba_preb_dist:=3]




pin3_preb[kaid=="1_046_028_05"]
#pin_gapf[id==10176, kaid]
## CHECKING 
pin3_preb[1:20,]
pin3_preb[1:3,]

pin3_preb[, qplot(x=dbh_preb, y=h, col=as.factor(spec))]
pin3_preb[, qplot(x=ba_preb_dom, y=h, col=as.factor(spec), alpha=0.1)] #second curve: birch-dominanted
pin3_preb[, qplot(x=age_preb, y=ba_preb_dom, col=as.factor(sitetype), shape=as.factor(spec), alpha=0.1)] 
pin3_preb[, qplot(x=specshare, y=ba_preb_dist, col=as.factor(spec), alpha=0.1)] 

ggplot(data=pin3_preb, aes(x=age, y=age_preb, col=as.factor(spec), alpha=0.1))+
  geom_point()+
  geom_smooth(method="glm")+
  geom_abline(intercept=0, slope=1)


pin3_preb[, qplot(x=h, y=age, col=as.factor(spec))]
pin3_preb[, qplot(x=h, y=age_preb, col=as.factor(spec))]
# age deviation exlplained by wide age/h relationship in data...
pin3_preb[kaid=="1_046_028_05",]
pin3_preb[domlayer==1, qplot(x=ba, y=ba_preb_dom, col=as.factor(spec))]
ggplot(data=pin3_preb[domlayer==1], aes(x=ba_total, y=ba_preb_dom, col=as.factor(spec), alpha=0.1, label=n_approx))+
  geom_point()+
  geom_smooth(method="glm")+
  geom_abline(intercept=0, slope=1)








pin3_preb[, range(dbh_preb, na.rm=T)]
ggplot(pin3_preb, aes(x=dbh_preb, y=h, col=as.factor(spec)))+
  geom_point()
ggplot(pin3_preb, aes(x=dbh_preb, y=h, col=as.factor(sitetype)))+
  geom_point()

# h/d relationship virtually identical across sitetypes, but that might be ok

ggplot(pin3_preb, aes(x=age_preb, y=h, col=as.factor(sitetype)))+
  geom_point()
ggplot(pin3_preb, aes(x=age_preb, y=h, col=as.factor(spec)))+
  geom_point()
# ok, matching procedure should be fine

ggplot(pin3_preb, aes(x=age, y=age_preb, col=as.factor(spec)))+
  geom_point()+
  geom_smooth(method="glm")

ggplot(pin3_preb, aes(x=ba_total, y=ba_preb_dom, col=as.factor(spec)))+
  geom_point()+
  geom_smooth(method="glm")

# quite some deviation btw total bas, but that can be expected: dense natural regeneration not depicted in prebas; sparser gaps or understocked stands neither.


ggplot(pin3_preb, aes(x=ba_total, y=ba_preb_dom, col=as.factor(sitetype)))+
  geom_point()+
  geom_smooth(method="glm")


# yes, clear influence of sitetype, fertile ones with dense, infertile ones sparse...
# in reality, this will be evened out by precommercial thinnings/seedling stand tending

### HERE 09/05 ####
# devclass 3 should be ok now
pin3_preb$dbh <- NULL # integer NAs force prebas dbh into integerm, delete

pin3_preb[devclass==3, dbh:=dbh_preb]
pin3_preb$dbh
#### DEVCLASS 2 INITIALISATION ####

pin2 <- pin[devclass==2, ]
pin2[, hist(age)]

# age when breast height is reached, from prebas.r, line 303:
# Ainit = max((6 + 2*siteInfo[3] - 0.005*(sum(ETS[1:xx])/xx) + 2.25 +2),2)


ets_mean <- mout_all[, mean(ETS)]
sitetype=1

max((6 + sitetype - 0.005*ets_mean + 2.25 +2),2)
pin2[, preb_initage:=round(max((6 + sitetype - 0.005*ets_mean + 2.25),2)), by=kaid]

pin2[, hist(preb_initage, breaks=10)]
pin2[, hist(age, breaks=15)]

pin2[, qplot(age, h)]
jitter(seq(0.1,1.3, 0.1), 0.05)


ggplot(pin2[!is.na(spec),], aes(x=age, y=jitter(h, 1), col=as.factor(spec), alpha=0.3))+
  geom_point()+
  geom_smooth(method="glm")

ggplot(pin2[!is.na(spec),], aes(x=age, y=jitter(h, 1), col=as.factor(sitetype), alpha=0.3))+
  geom_point()+
  geom_smooth(method="glm")


ggplot(pin2[!is.na(spec),], aes(x=age, y=preb_initage, col=as.factor(sitetype), alpha=0.3))+
  geom_boxplot()


# only age significant predictor for h in data:
h_lm<- lm(data=pin2, h~age + spec + sitetype)
summary(h_lm)

h_lm2<- lm(data=pin2, h~age + as.factor(spec) + as.factor(sitetype))
summary(h_lm2)


h_lm0<- lm(data=pin2, h~age)
summary(h_lm0)

h_lm_icpt <- h_lm0$coefficients[1]
h_lm0$coefficients[2]

summary(h_lm)
summary(h_lm2)
summary(h_lm0)



icpt <- h_lm0$coefficients[1]
ageest<- h_lm0$coefficients[2]


age=c(1:15)
h=icpt+ageest*age

h



# predicting age from h + sitetype
age_lm<- lm(data=pin2, age~h + sitetype) # uses sitetype as continuous predictor, even though it's a ranked one...
summary(age_lm)
age_lm2<- lm(data=pin2, age~h) # uses sitetype as continuous predictor, even though it's a ranked one...
summary(age_lm2)


agelm_intcpt <- age_lm$coefficients[1]
agelm_h.est <- age_lm$coefficients[2]
agelm_st.est <- age_lm$coefficients[3]

pin2[, age_mod:=round(agelm_intcpt+agelm_h.est*h+agelm_st.est*sitetype)]

pin2[, plot(age_mod, age)]
abline(0,1)


summary(h_lm0)


pin2[, pseudohg:=h/age]

hist(pin2$pseudohg)

pin2[, years_until_bh:=round((1.35-h)/(h/age))] # plot specific mean annual height increment
pin2[, years_until_bh2:=round((1.35-h)/0.088835)] #from h~age lm
pin2[, years_until_bh3:=round((1.35-h)/0.1099628)] #from mean plot specific mean annual height increment
#pin2[, years_until_bh4:=round((1.35-h)/(1.35/age_mod))] #from h~age + sitetype lm
#pin2[, years_until_bh4:=round((1.35-h)/(h/age_mod))] #from h~age + sitetype lm
pin2[, years_until_bh4:=round((1.35-h)/(1.35/preb_initage))] #from h~age + sitetype lm

mout_i_href[h==1.4, 1.4/age_preb, by=.(spec, sitetype)]

mout_i_href[h==1.4, ]




hist(pin2$age_mod)
plot(pin2$h~pin2$age_mod)




pin3[, hist(h)]

mean(pin2$pseudohg, na.rm=T)
median(pin2$pseudohg, na.rm=T)



p1<- pin2[, hist(years_until_bh, main="plot specific mean annual height increment")]
p2<- pin2[, hist(years_until_bh2, main="annual height increment from h~age lm, 8.9cm/a")]
p3<- pin2[, hist(years_until_bh3, main="mean of plot specific mean annual height increments, 11cm/a")]
p4<- pin2[, hist(years_until_bh4, main="Prebas mean annual height increment until breast height is reached")]
p_h <- pin2[, hist(h)]


p1<- ggplot(data=pin2, aes(x=years_until_bh))+
  geom_histogram(binwidth=1,  fill="steelblue")+
  ggtitle("plot specific mean annual height increment")+
  xlab("years until h reaches 1.35m")

p2<- ggplot(data=pin2, aes(x=years_until_bh2))+
  geom_histogram(binwidth=1,  fill="steelblue")+
  ggtitle("annual height increment from h~age lm, 8.9cm/a")+
  xlab("years until h reaches 1.35m")



p3<- ggplot(data=pin2, aes(x=years_until_bh3))+
  geom_histogram(binwidth=1,  fill="steelblue")+
  ggtitle("mean of plot specific mean annual height increments, 11cm/a")+
  xlab("years until h reaches 1.35m")


p4<- ggplot(data=pin2, aes(x=years_until_bh4))+
  geom_histogram(binwidth=1,  fill="steelblue")+
  ggtitle("Prebas mean annual height increment until breast height is reached")+
  xlab("years until h reaches 1.35m")




ph2<- ggplot(data=pin2, aes(x=h))+
  geom_histogram(binwidth=0.1,  fill="orange")+
  ggtitle("height distribution in devclass 2")+
  xlab("h")

ph3<- ggplot(data=pin3, aes(x=h))+
  geom_histogram(binwidth=0.1,  fill="orange")+
  ggtitle("height distribution in devclass 3")+
  xlab("h")


library(ggpubr)
hists <- ggarrange(p1,p2,p3,p4,ph2,ph3, ncol=3, nrow=2)
hists
ggsave(hists, file="plots/devclass2_yearsuntil1.3_hists_v1.pdf", width=21, height=9)

# discussed with annikki, go for option 4 / use prebas mean height increment to keep the stand initialisation periods somewhat in line what prebas does/will do on its own regarding stand initiation
# clearcuts within the first YOS would e.g. reach breast heoight prior to half of the devclass 3 seedlings with lm approach/option 2 above...



setnames(pin2, "years_until_bh4", "yrs_til_bh")
pin2$years_until_bh4 <- NULL
pin2$years_until_bh3 <- NULL
pin2$years_until_bh2 <- NULL
pin2$years_until_bh <- NULL
pin2$pseudohg <- NULL
pin2$age_mod <- NULL
table(pin2$yrs_til_bh)


pin2[1:18,]

## UPDATE: use prebas stand init ba distributed by specshare
# not advisable to have very understocked or overstocked seedling stands in prebas
# -- understocked: no natural regeneration that would appear in reality
# -- overstocked: mortality in seedlings not very active...

range(pin2[, ba], na.rm=T)

# initSeedling.def <- c(1.31,0.5,0.0431969,0.2,NA)

## 


pin2[kaid=="2_048_046_11", ]
setkey(pin2, kaid, spec, )



pin2[, ba:=specshare*0.0431969]
range(pin2[, sum(ba, na.rm=T), by=kaid]$V1)



# ok, that should conclude devclass 2 for now
# need to put together thinning matrix inits for this (based specshares), but postpone this until the technical procedure has been discussed with Francesco

# EEEEND 16/5/23 #

#### DEVCLASS 1 INITIALISATION ####
# specshares as in mikko's khlk stuff or let prebas take care of it, and just see how these can be distributed across 2-3 years?


pin[devclass==1, table(sitetype)/3]
pin[devclass==1 & sitetype == 3 & layer==1, length(h)]

pin[devclass==1 & sitetype == 1 & layer==1, spec:=2]
pin[devclass==1 & sitetype == 2 & layer==1, spec:=2]
pin[devclass==1 & sitetype == 3 & layer==1, spec:=sample(c(1,2,3), length(h), prob=c(0.51, 0.42, 0.07), replace=T)]
pin[devclass==1 & sitetype > 3 & layer==1, spec:=sample(c(1,2, 3), length(h), prob=c(0.95, 0.02, 0.03), replace=T)]
pin[devclass==1 & layer==1, specshare:=1]
pin[devclass==1, table(spec, sitetype)]

pin[devclass==1,]
pin[kaid=="2_020_042_10",]


# NOTE: if these are introduced/initiated by the thinning matrix as well, $preb_initage can directly be used as ofset, possibly with randomly assigned delay of 1-2 years...

pin[devclass==1, preb_initage]

#### MERGING DEVCLASSES ####

pin3x <- pin3_preb # keep dataset with additional variables to be able to check, and use a copy to simplify and then merge with pin
pin3x[, ba:=ba_preb_dist]
pin3x[, age:=age_preb]
pin3x[, ba:=ba_preb_dist]

pin3x[, c("ba_preb_dist",  "age_preb"   ,  "dbh_preb"     ,"ba_preb",  "domlayer"   ,
          "ba_preb_dom"  ):=NULL]

pin[, yrs_til_bh:=NA] 
pin3x[, yrs_til_bh:=NA]

#pin2[, plot(yrs_til_bh~h)]
#harmonize col order, then rbind pin, pin2, pin3x

pin_colord<- names(pin)
setcolorder(pin2, pin_colord)
setcolorder(pin3x, pin_colord)

pin_f<- rbind(pin[!devclass%in%c(2,3), ], pin2, pin3x)

setkey(pin_f, kaid, layer)

pin_f[devclass==3, h]
#### CLEANING: SPECSHARE=0 ####
pin_f[is.na(specshare), specshare:=0]
pin_f[devclass>2 & specshare==0, spec:=0]
pin_f[devclass>2 & specshare==0, d:=0]
pin_f[devclass>2 & specshare==0, h:=0]
pin_f[devclass>2 & specshare==0, ba:=0]


#### MERGING DUPLICATED DECIDUOUS LAYERS ####
# all deciduous specs subsumed as birch, so multiple layers with identical dimensions (besides ba) present. These lead to differences in competition in prebas, so merge.

###### FOR GAPFILLED PLOTS ####

# if H is identical within id and spec, then [combine, i.e. add ba to lower layer # and delete higher one]

pin_f[spec==3,][1:100]
pin_f[, hsumdummy:=sum(h, na.rm=T), by=.(kaid, spec, costat)] # sum up heights by spec, if they are dividable by integers > 1, there are duplicates

#pin_f[hsumdummy/h==2, .(id, spec, h, d, ba, layer, age)]
#pin_f[hsumdummy/h==3, .(id, spec, h, d, ba, layer, age)]
# 2 & 3 dimensionwise identical layers present
pin_f[hsumdummy/h==2, kaid]
pin_f[hsumdummy/h==3, kaid]

pin_f[kaid=="2_022_044_03",]

pin_f[hsumdummy/h<2.0001 & hsumdummy/h>1.9999, doublelayerrank:=c(1:2), by=.(kaid, costat)] # rank dimension-wise identical layers (duplicates)
pin_f[hsumdummy/h<3.0001 & hsumdummy/h>2.9999, doublelayerrank:=c(1:3), by=.(kaid, costat)] # triplets // one rounding error...
pin_f[!is.na(doublelayerrank), doublelayer:=T, by=.(kaid, costat)] # set flag



pin_f[doublelayerrank==1, ba_new:=999]
pin_f[(2158-1681)*6,]
pin_f[kaid=="2_018_048_08",]
pin_f[kaid=="2_018_048_08",]

# NOTE: intermediate error due to two birch layers in each cohort in one plot (non-matching lengths), including costat in by= solved this
pin_f[doublelayerrank==1, ]$ba_new <- pin_f[doublelayer==T, sum(ba), by=.(kaid, costat)]$V1 # sum ba of identical layers by plot, allocate to first ranked layer

pin_f[doublelayerrank%in%c(2:3), ba_new:=0] # empty the lower ranks

#pin_f[doublelayer==T, .(kaid, spec, ba, ba_new)][1:100] #checking

# empty the lower ranks, cont
pin_f[doublelayerrank>1, spec:=0]
pin_f[doublelayerrank>1, ba:=0]
pin_f[doublelayerrank>1, h:=0]
pin_f[doublelayerrank>1, dbh:=0]


## NOTE: this doesn't work for devclass 2, where layer relations are basically only considering specshare

pin_f[devclass==2 & spec==3, dc2_doublelayer:=length(specshare>0), by=kaid]
pin_f[dc2_doublelayer==2, doublelayerrank:=1:2, by=kaid]
pin_f[dc2_doublelayer==3, doublelayerrank:=1:3, by=kaid]
pin_f[dc2_doublelayer>1, dc2_doubletotspecshare:=sum(specshare), by=kaid]


pin_f[devclass==2 & !is.na(ba_new), ba:=ba_new]




pin_f[dc2_doublelayer>1 & doublelayerrank==1, specshare:=dc2_doubletotspecshare]
pin_f[dc2_doublelayer>1 & doublelayerrank>1, specshare:=0]
pin_f$dc2_doubletotspecshare <- NULL
pin_f$dc2_doublelayer <- NULL
### checking

###### FOR PS PLOTS ####
# cohort status
ps[layer<4, costat:=1] # focus cohort (i.e. the one mgmt focuses on) 
ps[layer>3, costat:=2] # secondary cohort (e.g. seed trees, regeneration under canopy)

# if H is identical within id and spec, then [combine, i.e. add ba to lower layer # and delete higher one]

ps[spec==3,][1:100]
ps[, hsumdummy:=sum(h, na.rm=T), by=.(kaid, spec, costat)] # sum up heights by spec, if they are dividable by integers > 1, there are duplicates



#ps[hsumdummy/h==2, .(id, spec, h, d, ba, layer, age)]
#ps[hsumdummy/h==3, .(id, spec, h, d, ba, layer, age)]
# 2 & 3 dimensionwise identical layers present
ps[hsumdummy/h==2, kaid]
ps[hsumdummy/h==3, kaid]



ps[hsumdummy/h==2, doublelayerrank:=c(1:2), by=.(kaid, costat)] # rank dimension-wise identical layers (duplicates)
ps[hsumdummy/h==3, doublelayerrank:=c(1:3), by=.(kaid, costat)] # triplets
ps[!is.na(doublelayerrank), doublelayer:=T, by=.(kaid, costat)] # set flag
ps[doublelayerrank==1, ba_new:=999]


# NOTE: intermediate error due to two birch layers in each cohort in one plot (non-matching lengths), including costat in by= solved this
ps[doublelayerrank==1, ]$ba_new <- ps[doublelayer==T, sum(ba), by=.(kaid, costat)]$V1 # sum ba of identical layers by plot, allocate to first ranked layer

ps[doublelayerrank%in%c(2:3), ba_new:=0] # empty the lower ranks

#ps[doublelayer==T, .(kaid, spec, ba, ba_new)][1:100] #checking

# empty the lower ranks, cont
ps[doublelayerrank>1, spec:=0]
ps[doublelayerrank>1, ba:=0]
ps[doublelayerrank>1, h:=0]
ps[doublelayerrank>1, dbh:=0]

#ps[id==747]



#### CLEANING: SPEC==0 ####

pin_f[devclass>2 & is.na(spec), spec:=0]
pin_f[devclass>2 & spec==0, ba:=0]
pin_f[devclass>2 & spec==0, h:=0]
pin_f[devclass>2 & spec==0, dbh:=0]

pin_f[ba==0, age:=0]

pin_f[, id:=rep(((1:(nrow(pin_f)/6))+1681), each=6)]

pin_f[1:100,]



#### ATTENTION: set devclass 2 to 0 ######
# as prebas can't handle h<1.3
#

pin_f_devclass2kept <- pin_f # backup

pin_f[devclass==2, h:=0]
pin_f[devclass==2, dbh:=0]
# pin_f[devclass==2, ba:=0] # UPDATE: 'let through' specshare*default prebas init ba

pin_f[, range(h)]

# these then don't get initiated automatically, but via the thinning matrix.
# based on yrs_til_bh & specshare


setkey(pin_f, kaid, layer)

# #### SITEINFO ####
# # get from transect runs:
# 
# source("r/nfi.to.siteinfo_v0.2_gapfilledplots.R")
# 
# siteInfoX
# 
# 
# siteInfoX_gapf[1:20,3]
# pin_f[, sitetype][1:20]
# 
# source("r/nfi.to.siteinfo_v0.2.R")
# 
# siteInfoX_ps[1:20,3]
# ps[, sitetype][1:20]
# 
# 
# 
# 


#### MERGE GAPFILLED AND PSTORM DATASETS####


pin_f[devclass==1, spec]

# CLEANING ####
# reduce to prebas input, check that on its own for a start
pin_gapf <- pin_f
pin_f[id==10176,]

pin_f[devclass==3, sum(is.na(h))]
pin_f[devclass==3, sum(is.na(dbh))]
pin_f[devclass==3, sum(is.na(h))]


pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), h:=0]
pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), ba:=0]
pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), dbh:=0]
pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), age:=0]
pin_gapf[is.na(age), age:=0]

pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), ba:=0]
pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), dbh:=0]
pin_gapf[is.na(h) | is.na(dbh) | is.na(ba), age:=0]


# MERGE COHORTS WITH IDENTICAL DEVCLASS (1 SITE) ####
table(pin_gapf[devclass==maxdevclass, length(layer), by=kaid]$V1)
# one plot with two cohorts of the same devclass
which(pin_gapf[devclass==maxdevclass, length(layer), by=kaid]$V1==6)
pin_gapf[id==10176]


setkey(pin_gapf, NULL)
key(pin_gapf)
# emptylayer3<- pin_gapf[id==10176 & layer==3]
# emptylayer5<- pin_gapf[id==10176 & layer==5]
# setkey(pin_gapf, id, layer)
# # NOTE: somehow, the order of the site subset of pin_gapf gets mixed up, do the whole reordering manually and awkwardly
# pin_gapf[id==10176 & layer==2]<- pin_gapf[id==10176 & layer==4]
# pin_gapf[id==10176, .(layer, spec, dbh)]
# complete mess below, but does what it's supposed to, just leave as is

pin_gapf[id==10176, layer]
pin_gapf[id==10176, layer:=c(1,4,2,3,5,6)]
pin_gapf[id==10176,]
setkey(pin_gapf, id, layer)

pin_gapf[id==10176 & layer>3, devclass:=0]


pin_gapf[id==10176, .(layer, spec, dbh)]


pin_gapf[id==10176][3,] <- emptylayer3
pin_gapf[id==10176][3,] <- emptylayer3

pin_gapf[id==10176][4,] <- emptylayer5
pin_gapf[id==10176][5,] <- emptylayer5
pin_gapf[id==10176][6,] <- emptylayer5


pin_gapf[id==10176, layer:=1:6]
pin_gapf[id==10176,]
pin_gapf[id==10176, ba_cohort:=c(3,3,3,0,0,0)]
pin_gapf[id==10176 & layer>3, devclass:=0]



#### saving ####

pin_addvars_gapf <- pin_gapf# gap-filled NFI9 plots, 6layers, with addinfo
pin_addvars_gapf[devclass==3, dbh]
# make sure order is ok (based on kaid, id, ordering should be identical)
pin_addvars_gapf[, .(kaid, id)][1:60]
pin_addvars_gapf[, .(kaid, id)][(935*6-60):(935*6)]

setkey(pin_addvars_gapf, id, layer)

pin_addvars_gapf[id==2218, ]

 pin_addvars_gapf[devclass==1 & layer==1, ba]
 pin_addvars_gapf[devclass==2, ba]

 
 pin_addvars_gapf[devclass==2 & is.na(spec), spec:=0]
 
 pin_addvars_gapf[devclass==1 & layer==1, spec]
 pin_addvars_gapf[devclass==2, spec, by=id]
 pin_addvars_gapf[devclass==2, ba]
 pin_addvars_gapf[devclass==2, sum(ba), by=id]$V1
 pin_addvars_gapf[devclass==2, sum(specshare), by=id]$V1
 
 range(pin_addvars_gapf[devclass==2, sum(ba), by=id]$V1)
# problem with not fully stocked devclass 2 sites (ba) solved, conflict btw double layer and specshare-to-ba processing...
 
 
 
  
pin_addvars_gapf[id==2610,] 
 
 
 
 
##### HERE 24/11/23
 # check ba & spec for devclasses 1 & 2, there's still something wrong here
 # next step: thinmat init for both devclasses (spec instead of sitid...)
 
 
 
 
  
pin

pin_addvars_gapf[devclass==3, h]
fwrite(pin_addvars_gapf, file="data/prebin_addvars_gapf_v0.1.csv")

ps
key(ps)
ps$id
fwrite(ps, file="data/prebin_addvars_ps_v0.1.csv")


pin_addvars_gapf[, range(id)]


# # rest moved to ps.gapf_to_prebinit_v0.1.R
# # 
# # 
# # 
# # 
# # #pin_addvars_ps <- ps # post-storm plots, 6layers, with addinfo
# # 
# # names(pin_addvars_gapf)
# # names(pin_addvars_ps)
# # nrow(pin_addvars_ps)/6
# # nrow(pin_addvars_gapf)/6
# # 
# # #######
# # # 19/6/23: quickndirty combination of the two
# # 
# # 
# # 
# # nSites_ps <- pin_addvars_ps[, length(unique(id))]
# # nSites_gapf<- pin_addvars_gapf[, length(unique(id))]
# # 
# # nSites <- nSites_ps+nSites_gapf
# # maxNlayers <- 6
# # 
# # 
# # 
# # multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))
# # 
# # 
# # 
# # 
# # for(sitex in 1:nSites_gapf){
# #   print(sitex)
# #   multiInitVarX[sitex,1,] <- pin_addvars_gapf[id==sitex+10000, spec]
# #   multiInitVarX[sitex,2,] <- pin_addvars_gapf[id==sitex+10000, age]
# #   multiInitVarX[sitex,3,] <- pin_addvars_gapf[id==sitex+10000, h]
# #   multiInitVarX[sitex,4,] <- pin_addvars_gapf[id==sitex+10000, dbh]
# #   multiInitVarX[sitex,5,] <- pin_addvars_gapf[id==sitex+10000, ba]
# # }
# # 
# # 
# # range(pin_addvars_ps$id)
# # length(unique(pin_addvars_ps$id))
# # 
# # 
# # # attention: IDs from 1:1717, the original n of plots, including the archipelago ones we excluded. might be misleading in the future, so reassign id
# # 
# # setkey(pin_addvars_ps, kaid, layer) #ordering
# # pin_addvars_ps[1:40, .(kaid, layer)] #checkinhg
# # pin_addvars_ps[, id:=rep(1:nSites_ps, each=6)]
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # for(sitex in 1:nSites_ps){
# #  
# #   sitex2 <- sitex+nSites_gapf
# #   
# #   print(sitex2)
# #   
# #   multiInitVarX[sitex2,1,] <- pin_addvars_ps[id==sitex, spec]
# #   multiInitVarX[sitex2,2,] <- pin_addvars_ps[id==sitex, age]
# #   multiInitVarX[sitex2,3,] <- pin_addvars_ps[id==sitex, h]
# #   multiInitVarX[sitex2,4,] <- pin_addvars_ps[id==sitex, d]
# #   multiInitVarX[sitex2,5,] <- pin_addvars_ps[id==sitex, ba]
# # }
# # 
# # 
# # 
# # 
# # # checking allocation
# # mean(multiInitVarX[1:935,3,1])
# # mean(pin_addvars_gapf[layer==1, h])
# # 
# # multiInitVarX[900:920,3,1]
# # pin_addvars_gapf[layer==1 & id%in%c(10900:10920), h]
# # 
# # mean(multiInitVarX[936:nSites,3,1])
# # mean(pin_addvars_ps[layer==1, h])
# # 
# # multiInitVarX[2000:2020,3,1]
# # pin_addvars_ps[layer==1 & id%in%c((2000-935):(2020-935)), h]
# # 
# # # ok, corresponding.
# # 
# # fwrite(pin_addvars_ps, file="data/prebin_addvars_ps_v0.1.csv")
# # save(multiInitVarX, file="data/multiInitVar_gapf.ps_v0.1.Rdata")
# # 
# # 
# # 
# 
# 
# 
# 
# 
# 
# 
# hist(multiInitVarX[1:935,3,])
# 
# hist(multiInitVarX[936:nSites,3,])
# 
# ## 
# 
# 
# 
# #### RUND UNTIL HERE FOR THINNING INIT TESTING ####
# 
# #### CONVERT TO PREBAS multiInitVar ARRAY ####
# 
# nSites <- pin_gapf[, length(unique(id))]
# maxNlayers <- 6
# 
# 
# multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))
# 
# 
# dim(multiInitVarX)
# 
# for(sitex in 1:nSites){
#   print(sitex)
#   
#   multiInitVarX[sitex,1,] <- pin_gapf[id==sitex+10000, spec]
#   multiInitVarX[sitex,2,] <- pin_gapf[id==sitex+10000, age]
#   multiInitVarX[sitex,3,] <- pin_gapf[id==sitex+10000, h]
#   multiInitVarX[sitex,4,] <- pin_gapf[id==sitex+10000, dbh]
#   multiInitVarX[sitex,5,] <- pin_gapf[id==sitex+10000, ba]
# }
# 
# 
# multiInitVarX[22, ,]
# 
# 
# multiInitVarX[,2,]
# 
# #### THINNING MATRIX FOR STAND INITIATION ####
# 
# nSites <- pin_f[, length(unique(id))]
# maxNlayers <- 6
# 
# # include 9 slots for 'thinnings'; 3 for stand initiation (one cohort x 3 spec), 6 for disturbance (2 cohorts x 3 specs )
# thingapf <- array(0, dim=c(nSites, 9, 10), dimnames = list(site=c(1:nSites), thinningnum=c(1:9), vars=c("yos", "siteID", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac"))
# )
# 
# thingapf[,,c("dens_postthin", "Ac")]  <- NA
# 
# # help for thinning matrix:
# # A matrix with thinnig inputs. Rows correspond to a thinning event. Column 1 year from the start of the simulation; column 2 is siteID; column 3 layer where thinnings are carried out; column 4 to 7 stand variables (H, D, B, Hc); column 8 parameter that indicates if the stand variables (column 4:7) are provided as fraction of the actual model outputs (value=1 means that fraction is used); column 9 is the stand density after thinning if its value is not -999; colum 10 is Sapwood area of average tree at crown base (m2) if its value is not -999 (see examples).
# 
# 
# for(siteX in 1:nSites){
#   #pin_f[id==10022, ] 
#   #siteX <- 18 # 18: one full cohort of devclass 2
#   #siteX <- 22 # 22: dclass2 spruce & pine below pine shelter
#   
#   siteidX <- pin_gapf$id[siteX*6]
#   thingapf[siteX,,"siteID"] <- siteidX
#   
#   
#   # from prebas' parameters.r file:
#   ###default initial state at plantation
#   #  initSeedling.def <- c(1.31,0.5,0.0431969,0.2,NA)
#   # names(initSeedling.def) <- c("H","dbh","BA","hc","Ac")
#   
#   
#   if(pin_f[id==siteidX, any(devclass==2, na.rm=T)]){ 
#     ##### ATTENTION!!! ###
#     # species need to be introduced in multiinitvar
#     #pin_f[id==siteidX & devclass==2, spec]
#     # using specshare to not initiate layers that are empty
#     
#     thingapf[siteX,1:3,"yos"] <- pin_f[id==siteidX & devclass==2, ifelse(specshare>0, yrs_til_bh, 0)] 
#     thingapf[siteX,1:3,"layer"] <- pin_f[id==siteidX & devclass==2, layer] * pin_f[id==siteidX & devclass==2, specshare>0] # could be either 1:3 or 4:6
#     thingapf[siteX,1:3,"h"] <- 1.31 * pin_f[id==siteidX & devclass==2, specshare>0] 
#     thingapf[siteX,1:3,"dbh"] <- 0.5 * pin_f[id==siteidX & devclass==2, specshare>0] 
#     thingapf[siteX,1:3,"ba"] <- 0.0431969 * pin_f[id==siteidX & devclass==2, specshare] 
#     thingapf[siteX,1:3,"hc"] <- 0.2 * pin_f[id==siteidX & devclass==2, specshare>0]
#   }
#   
#   if(pin_f[id==siteidX, any(devclass==1, na.rm=T)]){
#     ##### ATTENTION!!! ###
#     # species need to be introduced in multiinitvar
#     #pin_f[id==siteidX & devclass==2, spec]
#     
#     # unstocked, so no need to consider any other layers
#     # initiate as monocultures, so all in layer 1
#     thingapf[siteX,1,"yos"] <- pin_f[id==siteidX, mean(preb_initage)] 
#     thingapf[siteX,1,"layer"] <- 1
#     thingapf[siteX,1,"h"] <- 1.31 
#     thingapf[siteX,1,"dbh"] <- 0.5 
#     thingapf[siteX,1,"ba"] <- 0.0431969
#     thingapf[siteX,1,"hc"] <- 0.2
#   }
#   print(paste("Site", siteX, "done"))
# }
# 
# 
# 
# 
# 
# 
# 
# 
# #### RUN PREBAS ####
# 
# 
# 
# # transect weather data (provided manually by francesco)
# load("data/weatherTran.rda")
# # extract/convert climate data
# # values from transect weather data
# # there: 20 years *365d, for all 7 transect sites
# # for now: identical weather data from site 2
# # -> one climID
# 
# transectno <- 2
# 
# par_20y_1s <- PARtran[transectno,]
# par <- matrix(rep(par_20y_1s, 5), 1, 365*100)
# tair_20y_1s <- TAirtran[transectno,]
# tair <- matrix(rep(tair_20y_1s, 5), 1, 365*100)
# precip_20y_1s <- Preciptran[transectno,]
# precip <- matrix(rep(precip_20y_1s, 5), 1, 365*100)
# vpd_20y_1s <- VPDtran[transectno,]
# vpd <- matrix(rep(vpd_20y_1s, 5), 1, 365*100)
# co2_20y_1s <- CO2tran[transectno,]
# co2 <- matrix(rep(co2_20y_1s, 5), 1, 365*100)
# 
# 
# 
# #siteInfoX[5:6,"siteType"] <- 2 # testing
# 
# # multiInitVarX[,1,3]
# # initPrebas$multiInitVar[,1,3]
# # initPrebas$multiInitVar[,2,6]
# # mout[1,,"age",3,1]
# 
# 
# 
# nYears=100
# initPrebas=InitMultiSite(nYearsMS = rep(nYears, nSites), siteInfo=as.matrix(siteInfoX), multiInitVar=multiInitVarX, mortMod = 1,
#                          PAR = par,
#                          TAir = tair,
#                          VPD = vpd,
#                          Precip = precip,
#                          CO2 = co2)
# 
# 
# #?InitMultiSite
# # harvests extremely high in first year without harvlim / everything considered mature is harvested straight away
# # set preliminary one here (~4m3/ha/y) (1ha/plot)
# harvlim<- matrix(rep(3000,100), ncol=1, nrow=100)
# 
# 
# initPrebas$siteInfo[1,2] <- 1 # first climID changed to 2, for whatever reason.
# # which(is.na(initPrebas$multiInitVar), arr.ind = T)
# # initPrebas$multiInitVar[which(is.na(initPrebas$multiInitVar), arr.ind = T)] <- 15
# # 
# # 
# # str(initPrebas$multiInitVar)
# 
# # run model
# trun <- regionPrebas(initPrebas, HarvLim=harvlim)
# 
# sum(is.na(initPrebas$multiInitVar[,1,]))
# sum(is.na(initPrebas$multiInitVar[,2,]))#42
# sum(is.na(initPrebas$multiInitVar[,3,]))
# sum(is.na(initPrebas$multiInitVar[,4,]))
# sum(is.na(initPrebas$multiInitVar[,5,]))
# sum(is.na(initPrebas$multiInitVar[,6,]))
# sum(is.na(initPrebas$multiInitVar[,7,]))
# 
# 
# 
# 
# 
# mout<- trun$multiOut
# 
# 
# plot_site(8)
# 
# 
# 
# 
# 
# 
# 
# 
# #############
# ###HERE 6/6/23
# # problem: bare land stands do not get initiated.
# # try to get running with a very simple setup
# # all NAs in these stands lets prebas crash
# 
# names(pin)
# 
# # check total harvests
# harvests <- data.table(yos=1:100, harvests=0)
# for(yearx in 1:100){
#   harvests[yearx, 2] <- sum(mout[,yearx,37,,1], na.rm=T)
# }
# harvests
# trun$totHarv #hrrrrm.
# 
# 
# mout<- trun$multiOut
# 
# dim(mout)
# 
# 
# 
# 
# # runs, applies mgmt, empty stands do not get initiated
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# #### LEGACY #####
# 
# qplot(dbh, h_mod,  col=as.factor(spec), ylim=c(0,30), alpha=0.5)
# pin[devclass==3, table(spec, useNA="ifany")]
# pin[devclass==3, table(spec, useNA="ifany")]
# 
# 
# 
# 
# 
# 
# n$sivplaji1
# 
# 
# pin[spec>0|!is.na(spec), age]
# 
# pin[devclass==1, spec]
# 
# 
# 
# 
# n$j2siv
# table(pin[, sum(ba, na.rm=T)==ba_total, by=kaid][,2])
# ba_sums1 <- pin[, sum(ba, na.rm=T), by=kaid]
# ba_sums <- ba_sums$V1 
# ba_stand <- pin[layer==1, ba_total]
# 
# plot(ba_sums~ba_stand)
# 
# 
# ba_sums==ba_stand
# 
# 
# # looks ok
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# length(preds)
# nrow(pin)
# 
# pin[, h]
# 
# out[, Hpredicted_rf:=preds]
# out[Layer == 1, plot(out$H, preds, col=factor(out$Species))]
# 
# ## RF model overestimates at zero, return to prebas defaults
# plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
# out[D<0.5, Hpredicted_rf:=1.5]
# plot(out$D, out$Hpredicted_rf, col=factor(out$Species), xlim=c(0,4), ylim=c(0,7))
# out[D == 0, Hpredicted_rf:=0]
# 
# 
# # seems to work.
# 
# 
# 
# 
# 
# 
# 
# 
# n$kehluo
# n$j2kehluo
# 
# Species=c(kuv_paaplaji, kuv_sivplaji1, kuv_sivplaji2,
#           kuv_j2paaplaji, kuv_j2sivplaji1, kuv_j2sivplaji2),
# H = as.double(c(kuv_keskipit, kuv_keskipit, kuv_keskipit,
#                 kuv_j2keskipit, kuv_j2keskipit, kuv_j2keskipit)),
# D = as.double(c(kuv_keskilpm, kuv_keskilpm, kuv_keskilpm, 
#                 kuv_j2keskilpm, kuv_j2keskilpm, kuv_j2keskilpm)),
# PROP = c(kuv_paaplajios/10, kuv_sivplaji1os/10, (10-kuv_sivplaji1os-kuv_paaplajios)/10, # From volume
#          kuv_j2paaplajios/10, kuv_j2sivplaji1os/10, (10-kuv_j2paaplajios-kuv_j2sivplaji1os)/10),
# PPA = c(rep(kuvppa-ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3), 
#         rep(ifelse(is.na(kuv_j2ppa), 0, kuv_j2ppa), 3)), # In previous inventory
# n9x$paaplaji
