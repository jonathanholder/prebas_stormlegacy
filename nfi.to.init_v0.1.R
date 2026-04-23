.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)

dat <- fread("data/resonate-case-inputs-and-storm.txt")


# create plot ID
# check nrows etc.
dat[, dummyid:=paste(x, y)]
nrow(dat)/dat[, length(unique(dummyid))]
# 1717 plots with 6 layers each
dat[, id:=rep(1:1717, each=6)]

# easy-to-use var names (additional)
#dat[, Species:=ifelse(is.na(Species), 0, Species)]

dat[, spec:=Species]
dat[, h:=Hpredicted_rf]
dat[, d:=D]
dat[, ba:=BA]
dat[, layer:=Layer]
dat[, age:=Age]


dat[, layerstat:=ifelse(Layer<4, "dominant", "understorey")]

dat[is.na(Species), Species:=0]
dat[is.na(h), h:=0]
dat[is.na(d), d:=0]
dat[is.na(ba), ba:=0]
dat[is.na(spec), spec:=0]
dat[spec==0, age:=0]





## combine size- and species-wise identical layers (difference only in ba)
# stem from dec-->birch conversion


dat[, length(unique(spec))<length(spec>0), by=.(layerstat, id)]
#dat[length(unique(spec))<length(spec>0), doublespeclayer:=T, by=.(layerstat, id)]
#dat[doublespeclayer==T, ]


dat[id==2, .(spec, d, h, ba)]

dat[id%in%(c(1:3)), length(unique(spec))<length(spec>0), by=.(layerstat, id)]

# if H is identical within id and spec, then [combine, i.e. add ba to lower layer # and delete higher one]
dat[, hsumdummy:=sum(h), by=.(id, spec)]
dat[hsumdummy/h==2, .(id, spec, h, d, ba, layer, age)]

### HEEERE ending 16-2-23 ####


# reduce to prebas input, check that on its own for a start
pin <- dat[, .(id, spec, h, d, ba, layer, age)]
pin
pin

pin[, 6-sum(is.na(age))-sum(d>0), by=id]




#
nSites <- pin[, length(unique(id))]
maxNlayers <- 6


#multiInitVarX <- array(NA,dim=c(nSites,7,maxNlayers))



multiInitVarX <- (array(NA, dim=c(nSites, 7, maxNlayers) , dimnames = list(site=c(1:nSites), vars=c("spec", "age", "h", "dbh", "ba", "hc", "Ac"), layer=c(1:maxNlayers))))

dim(multiInitVarX)
str(multiInitVarX[,1,])

pin[spec>0 & d>0 & ba==0, ba:=0.1] # note: some small-sized layers with ba 0 // might cause troubles, set to 0.1
pin[spec>0 & d>0 & ba==0,]

for(sitex in 1:nSites){
print(sitex)
multiInitVarX[sitex,1,] <- pin[id==sitex, spec]
multiInitVarX[sitex,2,] <- pin[id==sitex, age]
multiInitVarX[sitex,3,] <- pin[id==sitex, h]
multiInitVarX[sitex,4,] <- pin[id==sitex, d]
multiInitVarX[sitex,5,] <- pin[id==sitex, ba]
}

sitex=424
multiInitVarX[sitex,,]
pin[id==sitex,]


sitex=3
multiInitVarX[sitex,,]

