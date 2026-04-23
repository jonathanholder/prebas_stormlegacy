.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(devtools)
vPREBAS <- "master"   #### choose PREBAS version to run the model  "master" "v0.2.x"
install_github("ForModLabUHel/Rprebasso", ref=vPREBAS, force = TRUE)

library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)


ciao <- TransectRun()

thinX <- ciao$thinning
multiNthin <- rep(0,7)
multiNthin[2] <- 2
thinX[2,,1] <- c(20,40) # yos
thinX[2,,2] <- 2 # siteID
thinX[2,,3] <- 1 # layer
thinX[2,,4] <- 1.1# h
thinX[2,,5] <- 1.1# d 
thinX[2,,6] <- 0.7# b
thinX[2,,7] <- NA #hc
thinX[2,,8] <- 1 #hc
thinX[2,,11] <- 1 # new harvest residue share parameter
thinX[2,,]
ciao2x <- TransectRun(multiThin = thinX,multiNthin =multiNthin,defaultThin = 0,ClCut = 0)
## ciao2: two thinnings in yos 20+40, [,,1]=1
thinX[2,,11] <- 0.3
ciao3x <- TransectRun(multiThin = thinX,multiNthin =multiNthin,defaultThin = 0,ClCut = 0)
## ciao3: two thinnings in yos 20+40, [,,1]=0.3

#
thinX[2,,11] <- 0

ciao4x <- TransectRun(multiThin = thinX,multiNthin =multiNthin,defaultThin = 0,ClCut = 0)

mout_ph1 <- ciao2x$multiOut
mout_ph0.3 <- ciao3x$multiOut
mout_ph0 <- ciao4x$multiOut


varx="V"
ggplot()+
  geom_point(aes(x=1:100, y=mout_ph1[2,, varx,1,1], col="pharv=1"))+
  geom_point(aes(x=1:100, y=mout_ph0.3[2,, varx,1,1], col="pharv=0.3"), shape=2)+
  geom_point(aes(x=1:100, y=mout_ph0[2,, varx,1,1], col="pharv=0"), shape=3)+
  ggtitle(paste0(varx))

varx="VroundWood"
ggplot()+
  geom_point(aes(x=1:100, y=mout_ph1[2,, varx,1,1], col="pharv=1"))+
  geom_point(aes(x=1:100, y=mout_ph0.3[2,, varx,1,1], col="pharv=0.3"), shape=2)+
  geom_point(aes(x=1:100, y=mout_ph0[2,, varx,1,1], col="pharv=0"), shape=3)+
  ggtitle(paste0(varx))

varx="Litter_cWoody"
ggplot()+
  geom_point(aes(x=1:100, y=mout_ph1[2,, varx,1,1], col="pharv=1"))+
  geom_point(aes(x=1:100, y=mout_ph0.3[2,, varx,1,1], col="pharv=0.3"), shape=2)+
  geom_point(aes(x=1:100, y=mout_ph0[2,, varx,1,1], col="pharv=0"), shape=3)+
  ggtitle(paste0(varx))


varx="Litter_fWoody"
ggplot()+
  geom_point(aes(x=1:100, y=mout_ph1[2,, varx,1,1], col="pharv=1"))+
  geom_point(aes(x=1:100, y=mout_ph0.3[2,, varx,1,1], col="pharv=0.3"), shape=2)+
  geom_point(aes(x=1:100, y=mout_ph0[2,, varx,1,1], col="pharv=0"), shape=3)+
  ggtitle(paste0(varx))


# comparing ph=0 (all residues) and ph=1 (all harvested)

# stem weight identical:
mout_ph0[2,19:21,"Wstem",1,1]
mout_ph1[2,19:21,"Wstem",1,1]

mout_ph0[2,19:21,"W_croot",1,1]
mout_ph0[2,19:21,"W_croot",1,1]


# total killed coarse wood
cwred_ph0<- mout_ph0[2,19,"Wstem",1,1]+mout_ph0[2,19,"W_croot",1,1]*0.17-mout_ph0[2,20,"Wstem",1,1]+mout_ph0[2,20,"W_croot",1,1]*0.17
cwred_ph1<- mout_ph1[2,19,"Wstem",1,1]+mout_ph1[2,19,"W_croot",1,1]*0.17-mout_ph1[2,20,"Wstem",1,1]+mout_ph1[2,20,"W_croot",1,1]*0.17
# identical.

# should roughly correspond to cwoody litter in the year of thinning for ph=0

cwred_ph0 #cw reduction
mout_ph0[2,20,"Litter_cWoody",1,1] # litter if left
mout_ph1[2,20,"Litter_cWoody",1,1] # litter if collected

cwred_ph0- #cw reduction
mout_ph0[2,20,"Litter_cWoody",1,1] # litter if left
mout_ph1[2,20,"Litter_cWoody",1,1] # litter if collected


# seems reasonable.





mout_ph0[2,19:21,"Litter_cWoody",1,1]# all residues: 7700 (kgC/ha) of cwoody litter 
mout_ph1[2,19:21,"Litter_cWoody",1,1]# all collected: 450 (kgC/ha) of cwoody litter




?Rprebasso
?prebas


mout_ph1
  

