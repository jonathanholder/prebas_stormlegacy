# NOTE: gapfilled sites' id now changed to 1681:2616, makes processing easier.
# should be changed consistently in other processing steps as well
# ~line 40
# 

# damvol_to_thinmat_v0.1.R:
# --> fixed species-specific order of thinningnum:
# 4 = pine, 5 = spruce, 6 = birch
# layers indicated in thinmat, not neccesarily 'in order'
# seems to cause problems in thinning execution

library(data.table)
#load("data/mout_nomgmt.yos1-3.Rdata") #mout_littlemgmt1.3 # something wrong with gapfilled plots here
load("data/mout_nomgmt_v0.2.Rdata")
#load("data/thinningmat_toinit_v0.1.Rdata")#thinmat
gf<- fread("data/prebin_addvars_gapf_v0.1.csv")
ps<- fread("data/prebin_addvars_ps_v0.1.csv")
load("data/plotareas_v0.1.rData") #areasx
load("data/thinmat_dists_v0.3.ps.Rdata")
load("data/multiInitVar_ps_v0.2.Rdata")



mout <- mout_nomgmt_v0.2
mout[1682, 1, 1, 1, 1]
# update siteIDs for gapfilled plots (running number instead of 10xxx)
for(sitex in 1682:2616){
  mout[sitex,,1,,] <- sitex
}
#mout[1:1681, ]
nsites_gf <- length(unique(gf$kaid))
nsites_ps <- length(unique(ps$kaid))
# get max devclass layers for each site
gf[, maxdevclass]
nrow(gf[maxdevclass==devclass, layer, by=kaid])/nsites_gf #maxdevclass applies to three layers in all sites
table(gf[devclass==maxdevclass, length(layer), by=kaid]$V1)
# one plot with two cohorts of the same devclass
which(gf[devclass==maxdevclass, length(layer), by=kaid]$V1==6)


#gf[, id:=rep(1:nsites_gf+nsites_ps, each=6)]


table(gf[maxdevclass==devclass, layer, by=id]$layer)

gf[maxdevclass==devclass, distcohort:=T]
gf[maxdevclass!=devclass, distcohort:=F]
gf[, table(distcohort, useNA = "ifany")]
gf[is.na(distcohort), distcohort:=F]
gf[devclass<4, distcohort:=F]
gf[id==2399,]
distlayerindex<- gf[maxdevclass==devclass, layer, by=id]



for(sitex in gf[, unique(id)]){
  for(layerx in distlayerindex[id==sitex, layer]){
    #sitex=2399
    # layerx=1
    gf[id==sitex & layer==layerx, predistvol:=mout[sitex, 3, "V", layerx, 1]]
    gf[id==sitex & layer==layerx, predistba:=mout[sitex, 3, "BA", layerx, 1]]
  }
}
mout[2399, , "V",1,1]



gf[id==2399, vkilled_tot]
gf[id==2399,]




### HERE 25/7/23 ##
# for some reason the disturbed gapfilled plots have no volume in which the distribution of disturbances could be based: something wrong with the allocation/order/prebusruns?



##
#gf$reldamvol <- NULL
gf[distcohort==T, predistvol_cohort:=sum(predistvol, na.rm=T), by=id] #combined vol of disturbed cohort
#gf[distcohort==T, range(predistvol_cohort)] #ok
#gf[distcohort==T, range(V_killedstorm)] #ok
gf[distcohort==T & predistvol_cohort>0, reldamvol:=pmin(vkilled_tot/predistvol_cohort, 1)] #relative damaged vol (cohort). limit to 1
# gf[, range(reldamvol, na.rm=T)] #ok
gf[distcohort==T, predistba_cohort:=sum(predistba, na.rm=T), by=id] #combined ba of disturbed cohort
# gf[, range(predistba_cohort, na.rm=T)] #ok
gf[, damba_cohort:=reldamvol*predistba_cohort]
# gf[, range(damba_cohort, na.rm=T)] #ok
# gf[, hist(damba_cohort, na.rm=T)] #ok

gf[id==2399,]
# dummy values for species shares of disturbed vol
distratio_b <- 0.1
distratio_p <- 0.4
distratio_s <- 0.5


# # #data taken from site 3
# # bvol <- 19
# # svol <- 164
# # pvol <-  0
# # 
# # bba <- 1.9
# # sba <- 16.9
# # pba <- 0
# 
# # note: relative ba damage needs to somehow consider the actual ba/vol relationship at species/layer level!
# 
# # 20m3 killed
# distvol <- 20
# 
# # 'potential' damage, i.e. apply external damage ratio/probability (later to be calclulated with wind model) to vol
# # if there were three layers with identical volumes, the ratios would be directly applied
# potb<- bvol*distratio_b
# pots<- svol*distratio_s
# potp<- pvol*distratio_p
# 
# # calculate ratio of disturbed volume based on the presence and volume of other layers
# vdamratiob<- potb/(potb + pots + potp)
# vdamratios <- pots/(potb + pots + potp)
# vdamratiop <- potp/(potb + pots + potp)
# 
# # distribute the given damaged volume according to these ratios
# distvol_b <- distvol*vdamratiob
# distvol_s <- distvol*vdamratios
# distvol_p <- distvol*vdamratiop
# 
# # convert disturbed volume to disturbed ba, considering the different relationshigf btw standing ba and v  
# distba_b <- ifelse(bvol>0, distvol_b*bba/bvol, 0)
# distba_s <- ifelse(svol>0, distvol_s*sba/svol, 0)
# distba_p <- ifelse(pvol>0, distvol_p*pba/pvol, 0)
# 
# # --> absolute ba reduction.
# # check damaged volume from this
# distba_b/bba*bvol+distba_s/sba*svol# +distba_p/pba*pvol div by 0 here...
# 

## outcomment above, get into loop

###### LOOP FOR DAMAGED VOL DISTRIBUTION ####
thinmat_dists_v0.3.ps[3,4,9] <- NA



for(sitex in gf[, unique(id)]){
  #sitex=3
  #data taken from site 3
  #sitex=2399
  
  pvol <- gf[id==sitex & distcohort==T & spec==1, predistvol]
  svol <- gf[id==sitex & distcohort==T & spec==2, predistvol]
  bvol <- gf[id==sitex & distcohort==T & spec==3, predistvol]
  gf[id==sitex & distcohort==T & spec==3]
  if(length(pvol)==0) pvol <- 0 
  if(length(svol)==0) svol <- 0 
  if(length(bvol)==0) bvol <- 0 
  
  pba <- gf[id==sitex & distcohort==T & spec==1, predistba]
  sba <- gf[id==sitex & distcohort==T & spec==2, predistba]
  bba <- gf[id==sitex & distcohort==T & spec==3, predistba]
  
  if(length(pba)==0) pba <- 0 
  if(length(sba)==0) sba <- 0 
  if(length(bba)==0) bba <- 0 
  
  player <- gf[id==sitex & distcohort==T & spec==1, layer]
  slayer <- gf[id==sitex & distcohort==T & spec==2, layer]
  blayer <- gf[id==sitex & distcohort==T & spec==3, layer]
  
  
  
  
  
  # note: relative ba damage needs to somehow consider the actual ba/vol relationship at species/layer level!
  
  # 20m3 killed
  distvol <- gf[id==sitex & distcohort==T, vkilled_tot][1] # any layer will do
  #distvol=20
  # 'potential' damage, i.e. apply external damage ratio/probability (later to be calclulated with wind model) to vol
  # if there were three layers with identical volumes, the ratios would be directly applied
  potb<- bvol*distratio_b
  pots<- svol*distratio_s
  potp<- pvol*distratio_p
  
  # calculate ratio of disturbed volume based on the presence and volume of other layers
  vdamratiob<- potb/(potb + pots + potp)
  vdamratios <- pots/(potb + pots + potp)
  vdamratiop <- potp/(potb + pots + potp)
  
  # distribute the given damaged volume according to these ratios
  distvol_b <- distvol*vdamratiob
  distvol_s <- distvol*vdamratios
  distvol_p <- distvol*vdamratiop
  
  
  gf[, distvol_pine:=distvol_p]
  gf[, distvol_spruce:=distvol_s]
  gf[, distvol_birch:=distvol_b]
  
  
  # convert disturbed volume to disturbed ba, considering the different relationships btw standing ba and v  
  distba_b <- ifelse(bvol>0, distvol_b*bba/bvol, 0)
  distba_s <- ifelse(svol>0, distvol_s*sba/svol, 0)
  distba_p <- ifelse(pvol>0, distvol_p*pba/pvol, 0)
  
  
  gf[, distba_pine:=distba_p]
  gf[, distba_spruce:=distba_s]
  gf[, distba_birch:=distba_b]
  
  # --> absolute ba reduction.
  #str(thinmat_dists_v0.3.ps)
  thinmat_dists_v0.3.ps[sitex, 4, "ba"] <- ifelse(distba_p>0, 1-distba_p/pba, 99)
  thinmat_dists_v0.3.ps[sitex, 5, "ba"] <- ifelse(distba_s>0, 1-distba_s/sba, 99)
  thinmat_dists_v0.3.ps[sitex, 6, "ba"] <- ifelse(distba_b>0, 1-distba_b/bba, 99)
  

  
  thinmat_dists_v0.3.ps[sitex,,]
  thinmat_dists_v0.3.ps[sitex, 4, "layer"] <- ifelse(length(player)>0, player, 0)
  thinmat_dists_v0.3.ps[sitex, 5, "layer"] <- ifelse(length(slayer)>0, slayer, 0)
  thinmat_dists_v0.3.ps[sitex, 6, "layer"] <- ifelse(length(blayer)>0, blayer, 0)
  
  # additional static variables
  thinmat_dists_v0.3.ps[sitex, 4:6, "siteID"] <- sitex
  thinmat_dists_v0.3.ps[sitex, 4:6, "yos"] <- 3
  thinmat_dists_v0.3.ps[sitex, 4:6, "h"] <- 1
  thinmat_dists_v0.3.ps[sitex, 4:6, "dbh"] <- 1
  thinmat_dists_v0.3.ps[sitex, 4:6, "hc"] <- 1
  thinmat_dists_v0.3.ps[sitex, 4:6, "fractionswitch"] <- 1
  thinmat_dists_v0.3.ps[sitex, 4:6, "pHarvTrees"] <- 1
  
  thinmat_dists_v0.3.ps[sitex,,]
  # setting empty layers to 0
  if (thinmat_dists_v0.3.ps[sitex, 4, "ba"]==99) thinmat_dists_v0.3.ps[sitex, 4, c(1:8,11)] <- 0
  if (thinmat_dists_v0.3.ps[sitex, 5, "ba"]==99) thinmat_dists_v0.3.ps[sitex, 5, c(1:8,11)] <- 0
  if (thinmat_dists_v0.3.ps[sitex, 6, "ba"]==99) thinmat_dists_v0.3.ps[sitex, 6, c(1:8,11)] <- 0
  print(sitex)
  

  #### REGROWTH SANDBOX ####
  # sitex=2399
  # gf[layer==6, table(ba, useNA = "ifany")]
  # ps[layer==6, table(ba, useNA = "ifany")]
  # NOTE: Now using undisturbed cohorts first layer (i.e. 1 or 4); option if that has something growing in it: layer 6, very rarely used.
  
  # gf[, table(preb_initage, useNA = "ifany")]  
  if(gf[id==sitex, any(vkilled_tot>0)]){ # if site is disturbed 
 
   # if(gf[id==sitex & is.na(distcohort), ba][1]==0 | is.na(gf[id==sitex & is.na(distcohort), ba][1])){ #first layer of undisturbed cohort (either 1 or 4) empty
      if(gf[id==sitex & distcohort==F, ba][1]==0){ #first layer of undisturbed cohort (either 1 or 4) empty
        domspec_predist <- gf[id==sitex & distcohort==T, spec][1] # dominant species of disturbed cohort
      regrowth_layer <- gf[id==sitex & distcohort==F, layer][1] # dominant species of disturbed cohort
      relbared_total <- (distba_p+distba_s+distba_b)/(pba+sba+bba) # total relative ba reduction
      
      
      thinmat_dists_v0.3.ps[sitex,7, "siteID"] <- sitex
      #thinmat_dists_v0.3.ps[sitex,7,"yos"] <- 3+gf[id==sitex & layer==1, preb_initage] # take prebas init age (pre-calculated)
      thinmat_dists_v0.3.ps[sitex,7,"yos"] <- 3 #trial-and-error: sometimes, regrowing layer blocks the regeneration after clearcut, seemingly when the regrowing layer is still 'empty', i.e. before it has reached breast height. workaround: have regrowth start at 1.31m in the year of disturbance.
      thinmat_dists_v0.3.ps[sitex,7,"layer"] <- regrowth_layer
      thinmat_dists_v0.3.ps[sitex,7,"h"] <- 1.31
      thinmat_dists_v0.3.ps[sitex,7,"dbh"] <- 0.5
      thinmat_dists_v0.3.ps[sitex,7,"ba"] <- 0.0431969 * relbared_total
      thinmat_dists_v0.3.ps[sitex,7, "fractionswitch"] <- 0 # absolute values for init via thin
      thinmat_dists_v0.3.ps[sitex,7, "pHarvTrees"] <- 1
      multiInitVarX[sitex,1,regrowth_layer] <- domspec_predist
      
      ## ATTENTION! species of regrowth needs to be set in multiInitVar, otherwise everything will be pine (autofilled from 0 in initmultisite)
  
      
    }
  }
  ### // REGROWTH SANDBOX ###
  }


thinmat_dists_v0.3.ps[2399,,]

hist(thinmat_dists_v0.3.ps[1682:2612,7,"ba"])


gf[is.na(ba), ]

gf[id == sitex & is.na(distcohort), ba][1] == 0
thinmat_dists_v0.3.ps[2399,,]

gf[id==2176,]


# 
distsites<- gf[vkilled_tot>20, unique(id)]
# gf[id==2399]
#2189 2399 2507 2541 2542 2543 2555 2564 2572 2581
thinmat_dists_v0.3.ps[2399,,]

thinmat_preorder<- thinmat_dists_v0.3.ps
###### END LOOP
#thinmat_dists_v0.3.ps_dists_v0.1 <- thinmat_dists_v0.3.ps
#save(thinmat_dists_v0.3.ps_dists_v0.1, file="data/thinmat_dists_v0.3.ps_dists_v0.2.Rdata")    

# additional loop: reorder thinningnum 4:6 (disturbance slots) by layer to circumvent bug in thinning execution
for(sitex in 1:length(thinmat_dists_v0.3.ps[,1,1])){
  temp<- data.table(thinmat_dists_v0.3.ps[sitex,4:6,])
  thinmat_dists_v0.3.ps[sitex,4:6,]<- as.matrix(temp[order(layer)])
}
gf[id==2218,]

thinmat_dists_v0.3_psgf<- thinmat_dists_v0.3.ps
thinmat_dists_v0.3_psgf[2399,,]
thinmat_preorder[2541,,]

thinmat_dists_v0.3_psgf


save(thinmat_dists_v0.3_psgf, file="data/thinmat_dists_v0.3_psgf.Rdata")   
save(multiInitVarX, file="data/multiInitVar_ps.gf_v0.2.Rdata")

fwrite(gf, "data/gfdat_laststage_v0.1.csv")

thinmat_dists_v0.3_psgf[38,,]
thinmat_dists_v0.3_psgf[2399,,]
multiInitVarX[38,,]
multiInitVarX[2399,,]




# 
# tmcheck<- thinmat_dists_v0.3_psgf
# distsites_ps<- ps[V_killedstorm>20, unique(id)]
# distsites_gf<- gf[vkilled_tot>20, unique(id)]
# 
# 
# distsites_gf
# distsites_ps
# 
# 
# tmcheck[38,,]
# tmcheck[2399,,]
# 
# 
# 
# distsites
# thinmat[2158,,]
# 
# 
# 
# 
# thinmat[38,,]
# thinmat[900,,]
# 
# 
# 


# 
# thinmat_dists_v0.3.ps[900,,]
# 
# thinmat[38,,]
# 
# 
# # 19/7/23
# gf[V_killedstorm>10, id]
# distsample <- c(20,38,45,200) 
# thinmat[distsample, ,]
# 
# sitexx <- 1280
# # checks ba reduction share (thinmat) and growing stock (prebrun with no mgmt in yos 1-3) against vkilled from pstorm invventory 
# # attention: dist needs to happen in layers 1:3
# txx<- data.table(thinmat[sitexx,,])
# max(txx[layer==1, 1-ba]*mout_littlemgmt1.3[sitexx,3,"V",1,1],0)+
#   max(txx[layer==2, 1-ba]*mout_littlemgmt1.3[sitexx,3,"V",2,1],0)+
#   max(txx[layer==3, 1-ba]*mout_littlemgmt1.3[sitexx,3,"V",3,1], 0)
# 
# gf[id==sitexx, V_killedstorm]
# 
# # seems to be working. end for now 19/7/23. return to prebrun_fulltest_v0.2
# 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 2
# # mout_littlemgmt1.3[38,3,c("BA", "V", "VroundWood", "species"),1:3,1]
# # 
# # thinmat[38,4,"ba"]
# # 
# # 
# # thinmat_dists_v0.1[442,, ]
# # ps[V_killedstorm>10, id]
# # thinmat_dists_v0.1[442,, ]
# # 
# # 
# # ps[id==442, ]
# # 
# # 
# # 
# # 
# # 
# # ps[id==747, ]
# #     
# # thinmat[747,,]
# #     
# # distvol2s <- distba_s*
# # 
# # 
# # 
# # 
# # distvol_b+distvol_s
# # 
# # 
# # mout[3,3,c("species", "V", "BA", "D"), ,1]
# # 
# # 
# # 
# # 
# # s
# # 20/42
# # 
# # 
# # vold <- 20
# # 
# # 
# # 
# # 
# # 
# # 
# # ps[reldamvol==1,]
# # 
# # 
# # ps[distcohort==T & predistvol_cohort==0,]
# # 
# # ps[, range(reldamvol, na.rm=T)]
# # 
# # ps[, hist(reldamvol, na.rm=T)]
# # 2+2
# # ps[reldamvol>1,]
# # 
# # ps[distcohort==T, reldamvol:=V_killedstorm/predistvol_cohort]
# # ps[distcohort==T, reldamvol:=min(reldamvol, 1)]
# # 
# # 
# # 
# # mout[1279, 1:3, 37,1,1]
# # mout[1279, 1:3, 30,1,1]
# # 
# # mout[1279, 1:3, 30,1,1]
# # 
# # 
# # ps[reldamvol>0, hist(reldamvol)]
# # 
# # ps[id<5,]
# # 
# # 
# # 
# # sitex=1
# # layerx=1
# # 
# # 
# # mout[sitex, 3, "V", layerx, 1]
# # 
