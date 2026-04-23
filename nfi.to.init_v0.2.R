# CREATING PREBAS INIT ARRAY FROM NFI

.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
library(stringr)

dat <- fread("data/resonate-case-inputs-and-storm.txt")


# CREATE PLOT ID
# check nrows etc.
dat[, dummyid:=paste(x, y)]
nrow(dat)/dat[, length(unique(dummyid))]
# 1717 plots with 6 layers each
dat[, id:=rep(1:(nrow(dat)/6), each=6)]


# year
dat[, year:=as.numeric(str_sub(pvm, -2, -1))+1900]
dat[, table(year)]
dat[, median(year)]


## EASY-TO-USE VAR NAMES 
setnames(dat, c("Species", "Hpredicted_rf", "D", "BA", "Layer", "Age"), c("spec", "h", "d", "ba", "layer", "age"))

## if original names need to be kept
# dat[, spec:=Species]
# dat[, h:=Hpredicted_rf]
# dat[, d:=D]
# dat[, ba:=BA]
# dat[, layer:=Layer]
# dat[, age:=Age]

# COHORTS: layers 1:3 & 4:6
# not necessarily size-dependent, primary = in the focus of mgmt
dat[, layerstat:=ifelse(layer<4, "primary", "secondary")]

# REMOVE NAs
# init doesn't accept species NAs
dat[is.na(h), h:=0]
dat[is.na(d), d:=0]
dat[is.na(ba), ba:=0]
dat[is.na(spec), spec:=0]
dat[spec==0, age:=0]

# COMBINE 'SPLIT' LAYERS
## combine size- and species-wise identical layers (difference only in ba)
# stem from dec --> birch conversion

# checking
# dat[, length(unique(spec))<length(spec>0), by=.(layerstat, id)]
# dat[id==2, .(spec, d, h, ba)]
# dat[id%in%(c(1:3)), length(unique(spec))<length(spec>0), by=.(layerstat, id)]

# if H is identical within id and spec, then [combine, i.e. add ba to lower layer # and delete higher one]
dat[, hsumdummy:=sum(h), by=.(id, spec)]

#dat[hsumdummy/h==2, .(id, spec, h, d, ba, layer, age)]
#dat[hsumdummy/h==3, .(id, spec, h, d, ba, layer, age)]
# 2 & 3 dimensionwise identical layers present

dat[hsumdummy/h==2, doublelayerrank:=c(1:2), by=id] # rank dimension-wise identical layers (duplicates)
dat[hsumdummy/h==3, doublelayerrank:=c(1:3), by=id] # triplets
dat[!is.na(doublelayerrank), doublelayer:=T, by=id] # set flag
dat[doublelayerrank==1, ba_new:=999]
dat[doublelayerrank==1, ]$ba_new <- dat[doublelayer==T, sum(ba), by=id]$V1 # sum ba of identical layers by plot, allocate to first ranked layer
dat[doublelayerrank%in%c(2:3), ba_new:=0] # empty the lower ranks

## checking
# dat[doublelayer==T, .(ba, ba_new, d, h, spec)][1:20,]
# dat[doublelayer==T, sum(ba)]
# dat[doublelayer==T, sum(ba_new)]
# seems consistent.

# ## check if other variables differ between the layers to be merged (esp. storm damage!)
# dat[, .(ba, ba_new, d, h, spec)][1:20,]
# dat[id==5 & layer%in%c(1,3)]
# 
# # check manually, it's not that many...
# dat[doublelayer==T, .(id, N_killedstorm, V_killedstorm, Storm_inv_severity, BA_layer_rightbeforestorm)][1:100]
# dat[doublelayer==T, .(id, N_killedstorm, V_killedstorm, Storm_inv_severity, BA_layer_rightbeforestorm)][101:200]
# dat[doublelayer==T, .(id, N_killedstorm, V_killedstorm, Storm_inv_severity, BA_layer_rightbeforestorm)][201:250]
# # ok, all layers with identical disturbance (probably stand level)
# dat[V_killedstorm>0, .(id, N_killedstorm, V_killedstorm, spec, d, h, ba)][1:30]
# # yes, stand-level stuff, so nullifying lower-ranked double layeers should be fine.

# set lower-ranked multiple layers to 0
dat[doublelayerrank>1, spec:=0]
dat[doublelayerrank>1, ba:=0]
dat[doublelayerrank>1, h:=0]
dat[doublelayerrank>1, d:=0]

# overwrite ba with combined ba for first-ranked double layers
dat[doublelayerrank==1, ba:=ba_new]

# # final check with raw data
# dat[, sum(ba)]
# dat_original <- fread("data/resonate-case-inputs-and-storm.txt")
# dat_original[, id:=rep(1:(nrow(dat_original)/6), each=6)]
# dat_original[, sum(BA)]
# qplot(dat[, sum(ba), by=id]$V1, dat_original[, sum(BA), by=id]$V1)
# # all good.




# BA = 0 LAYERS
# won't be considered in Prebas - either remove or give some seed value
length(dat[spec>0 & ba==0, id])
length(dat[spec>0 & ba==0 & d==0, id]) # 100 without any dimensions
length(dat[spec>0 & ba==0 & d>0 & h>0, id]) # 89 with d & h


dat[spec>0 & ba==0 & d==0, ]

# does this have to do with BA_layer_rightbeforestorm? -- No.
dat[spec>0 & ba==0 & d==0, BA_layer_rightbeforestorm] # quite a few with ba_layer_rightbeforestorm > 0
dat[spec>0 & ba==0, id]
dat[id%in%c(9,14,22,28,29),] # ba_layer_rightbeforestorm seems to be stand level?! (same across all layers)
dat[BA_layer_rightbeforestorm>0, .(id, spec, d, h, ba, BA_layer_rightbeforestorm)][1:100,] #yes
# --> check with mikko what this actually is


# set species of layers without any dimensions to zero
dat[spec>0 & ba==0 & d==0, spec:=0] 

# # check those with dimensions
# dat[spec>0 & ba==0 & d>0, hist(d)] 
# dat[spec>0 & ba==0 & d>0, hist(h)]
# # exclusively young stands.
# # just set ba to some small initial value?
# # check to what Ns this leads
# dx <- 0.5
# bax <- 0.1
# bax/((dx/2/100)^2*pi)
# # d=5 --> N=50; d=0.5 --> N=5000. High, see how prebas handles this, does mortality reduce this?
# 
# # set ba of layers with d (and h) but no BA to 0.1
dat[spec>0 & ba==0 & d>0, ba:=0.1] 



# AGE NAs
#dat[ba>0 & is.na(age), .(id, spec, d, h, ba)]
# also just in young stands
# initial idea: use h*3 as a not completely off guess, but actually prebas does pretty exactly the same automatically, so leave as is.
# UPDATE: for some reason, prebas fails when there are NAs in initial age now.

dat[ba>0 & is.na(age), age:=round(h*3, 0)]

dat[ba==0, age:=0]# just to be on the safe side



dat


# REDUCE TO PREBAS INPUT
# reduce to prebas input, check that on its own for a start
pin <- dat[, .(id, spec, h, d, ba, layer, age)]



# # quick check
# pin
# pin[, plot(h~d)]
# pin[, plot(h~age)]
# 
# sum(is.na(pin$d))
# sum(is.na(pin$h))
# sum(is.na(pin$ba))
# sum(is.na(pin$spec))
# sum(is.na(pin$age))
# sum(is.na(pin$age))
# # all ok



#### CONVERT TO PREBAS multiInitVar ARRAY

nSites <- pin[, length(unique(id))]
maxNlayers <- 6


multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))

dim(multiInitVarX)


for(sitex in 1:nSites){
  print(sitex)
  multiInitVarX[sitex,1,] <- pin[id==sitex, spec]
  multiInitVarX[sitex,2,] <- pin[id==sitex, age]
  multiInitVarX[sitex,3,] <- pin[id==sitex, h]
  multiInitVarX[sitex,4,] <- pin[id==sitex, d]
  multiInitVarX[sitex,5,] <- pin[id==sitex, ba]
}

# check consistency

# sitex=7
# multiInitVarX[sitex,,]
# pin[id==sitex,]
# 
multiInitVarX[1:10,,]

