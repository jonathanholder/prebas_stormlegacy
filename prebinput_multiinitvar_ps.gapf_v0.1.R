# CREATING MULTINITVAR FOR COMPLETE DATASET
# i.e. post-storm inventory + gapfilled plots


pin_addvars_ps <- fread("data/prebin_addvars_ps_v0.1.csv")
pin_addvars_gapf <- fread("data/prebin_addvars_gapf_v0.1.csv")

pin_addvars_gapf[devclass==3, ]

pin_addvars_gapf[devclass==3, dbh]




range(pin_addvars_ps$id)

#pin_addvars_ps <- ps # post-storm plots, 6layers, with addinfo

names(pin_addvars_gapf)
names(pin_addvars_ps)
nrow(pin_addvars_ps)/6
nrow(pin_addvars_gapf)/6

nSites_ps <- pin_addvars_ps[, length(unique(id))]
nSites_gapf<- pin_addvars_gapf[, length(unique(id))]

# setting key/order to be on the safe side
setkey(pin_addvars_ps, id, layer) #ordering
setkey(pin_addvars_gapf, id, layer) #ordering
pin_addvars_ps[1:40, .(kaid, layer)] #checking
pin_addvars_ps[, id:=rep(1:nSites_ps, each=6)]

nSites_ps <- pin_addvars_ps[, length(unique(id))]
nSites_gapf<- pin_addvars_gapf[, length(unique(id))]

nSites <- nSites_ps+nSites_gapf
maxNlayers <- 6

multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))


# note: first ps plots, then gapf plots. ps plots have id 1:nSites_ps, gapf plots have id 1:nSites_gapf + 10000 #//CHANGED id to running numbering, i.e. gapfilled = 1682:2616
for(sitex in 1:nSites_ps){
  

  print(sitex)
  
  multiInitVarX[sitex,1,] <- pin_addvars_ps[id==sitex, spec]
  multiInitVarX[sitex,2,] <- pin_addvars_ps[id==sitex, age]
  multiInitVarX[sitex,3,] <- pin_addvars_ps[id==sitex, h]
  multiInitVarX[sitex,4,] <- pin_addvars_ps[id==sitex, d]
  multiInitVarX[sitex,5,] <- pin_addvars_ps[id==sitex, ba]
  for(layerX in 1:6){
    if(multiInitVarX[sitex,3,layerX]==0) multiInitVarX[sitex,6,layerX] <- 0 #setting Hc to 0 if H=0, otherwise Hc initialisation in inotmultisite fails (negative Lc). NA if h>1.3 exists, so Hc gets calculated for these.
    if(multiInitVarX[sitex,3,layerX]==0) multiInitVarX[sitex,2,layerX] <- 1 # if H is 0, set age to 1
    if(is.na(multiInitVarX[sitex,2,layerX])) multiInitVarX[sitex,2,layerX] <- multiInitVarX[sitex,3,layerX]*2.5# if age is na, calculate it from h (0.4m annual height growth, shouldn't be too far off) 
    
    
  }
}

pin_addvars_gapf_dc2ba <-pin_addvars_gapf
pin_addvars_gapf[devclass==2, ba:=0]


pin_addvars_gapf[, table(spec, useNA = "ifany")]
pin_addvars_gapf[is.na(spec), spec:=0] #no NAs allowed
pin_addvars_ps[, table(spec, useNA = "ifany")]

for(sitex in (1:nSites_gapf)+nSites_ps){
  print(sitex)
  multiInitVarX[sitex,1,] <- pin_addvars_gapf[id==sitex, spec]
  multiInitVarX[sitex,2,] <- pin_addvars_gapf[id==sitex, age]
  multiInitVarX[sitex,3,] <- pin_addvars_gapf[id==sitex, h]
  multiInitVarX[sitex,4,] <- pin_addvars_gapf[id==sitex, dbh]
  multiInitVarX[sitex,5,] <- pin_addvars_gapf[id==sitex, ba]
  for(layerX in 1:6){
    if(multiInitVarX[sitex,3,layerX]==0) multiInitVarX[sitex,6,layerX] <- 0 #setting Hc to 0 if H=0, otherwise Hc initialisation in inotmultisite fails (negative Lc). NA if h>1.3 exists, so Hc gets calculated for these.
    if(multiInitVarX[sitex,3,layerX]==0) multiInitVarX[sitex,2,layerX] <- 1 # if H is 0, set age to 1
    if(is.na(multiInitVarX[sitex,2,layerX])) multiInitVarX[sitex,2,layerX] <- multiInitVarX[sitex,3,layerX]*2.5# if age is na, calculate it from h (0.4m annual height growth, shouldn't be too far off) 
  }
}
# pin_addvars_gapf[id==1718, spec]
# 
# pin_addvars_gapf[devclass==2, id]
# multiInitVarX[1718,,]
# pin_addvars_gapf[id==1718,]
# multiInitVarX[1,,]


# checking allocation
mean(multiInitVarX[1:1681,3,1])
mean(pin_addvars_ps[layer==1, h])

multiInitVarX[(1681+900):(1681+920),3,1]
pin_addvars_gapf[layer==1 & id%in%c((1681+900):(1681+920)), h]

# ok, corresponding.

multiInitVarX[1681+149,,]



save(multiInitVarX, file="data/multiInitVar_gapf.ps_v0.1.Rdata")


multiInitVarX[]


pin_addvars_gapf[devclass==2, ]
pin_addvars_gapf[id==2607,]
multiInitVarX[2607,,]
multiInitVarX[1780,,]

