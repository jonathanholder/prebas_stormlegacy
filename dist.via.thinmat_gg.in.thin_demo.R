
if(F){
  RprebassoFolder = "/projappl/project_2000994/Rpackages/Rprebasso_master"
  .libPaths(c(RprebassoFolder,
              "/projappl/project_2000994/Rpackages/project_rpackages",
              .libPaths()))
}

library(Rprebasso) #checked, latest master version

# create thinning matrix/array
nsites <- 7
nthin <- 3
thinmat <- array(0, dim=c(nsites, nthin, 11), dimnames = list(site=c(1:nsites), thinningnum=c(1:nthin), vars=c("yos", "species", "layer", "h", "dbh", "ba", "hc", "fractionswitch", "dens_postthin", "Ac", "pharvtrees"))
)
thinmat[,,c("dens_postthin", "Ac", "hc")]  <- NA

# insert demo thinning: single thinning with 10% of layer 2 removed
sx = 1 # site
tx = 1 # thinning no
thinmat[sx, tx, ]

thinmat[sx, tx, ]
thinmat[sx, tx, "yos"] <- 20 # year of simulation
thinmat[sx, tx, "layer"] <- 2
thinmat[sx, tx, "species"] <- 2
thinmat[sx, tx, "fractionswitch"] <- 1 # 1 = dimensions relative to pre-thinning values; 0 = absolute values
thinmat[sx, tx, "h"] <- 1
thinmat[sx, tx, "dbh"] <- 1
thinmat[sx, tx, "ba"] <- 0.9
thinmat[sx, tx, "pharvtrees"] <- 1 # share of killed trees that are harvested (remainder left in stand)
thinmat[sx, tx, "dens_postthin"] <- -999. # share of killed trees that are harvested (remainder left in stand)

thinmat[sx, tx, ]

pout <- TransectRun(species="Mixed",   multiThin = thinmat, multiNthin = rep(nthin, nsites), defaultThin = F)
moutxx <- pout$multiOut
plot(moutxx[1,,"V",2,1], col="red")

# issue: killed V higher than given thinning intensity indicates


moutxx[1,18:22,"V",,1] 
moutxx[1,18:22,"Vmort",2,1] 
moutxx[1,18:22,37,2,1] 


#### start demo here ####
moutxx[1,20,"V",2,2] # V killed by thinning
(moutxx[1,19,"V",2,1] + moutxx[1,20,43,2,1])*0.1 # what should be killed (to my understanding)
moutxx[1,19,"V",2,1]-moutxx[1,20,"V",2,1] # difference in V pre- and post-thinning (unsure how this comes about)
moutxx[1,20,43,2,1] # gross growth in year of thinning

moutxx[1,18:22,31,,2] 
moutxx[1,18:22,31,,2]/pCROB[2,2]



# what seems to be happening:
moutxx[1,19,"V",2,1]- # pre-thinning V
  moutxx[1,20,"V",2,1]+ # post-thinning V
  moutxx[1,20,43,2,1]== # gross growth in year of thinning
  moutxx[1,20,"V",2,2] # V killed by thinning
# --> growing stock reduction approximately ok (though how exactly it is estimated remains unclear), but all gross growth of year of thinning added to thinning 




# annikki's calculations: 

# V(n+1) = G(n) + V(n) -H(n+1) # volume this year is volume last year + gg – harvest (or mort as in wind dist)

moutxx[1,20,"V",2,1] # V(n+1)
moutxx[1,20,43,2,1]+ #G(n) # shouldn't his be G(n+1)? seems to be the case...
moutxx[1,19,"V",2,1]- # V(n)
moutxx[1,20,"V",2,2] #H(n+1)


# H(n+1) = V(n) + G(n) – V(n+1)

moutxx[1,20,"V",2,2] #H(n+1)
moutxx[1,19,"V",2,1]+ # V(n)
  moutxx[1,,2,1]- #G(n)
  
  
