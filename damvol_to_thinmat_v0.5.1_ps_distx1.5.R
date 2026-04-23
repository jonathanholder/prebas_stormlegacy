
# regrowfact: 0:1 share of relative ba reduction due to disturbance that gets 'compensated' for by regrowth/ standard init ba for seedling stands.
regrowfact <- 0.5
if(!exists("regrowfact")) regrowfact <- 1 #if not set externally




# damvol_to_thinmat_v0.3.R: add regrowth
# !! processes multinintvar as well
library(data.table)
load("data/thinningmat_toinit_v0.1.Rdata")#thinmat
gf<- fread("data/prebin_addvars_gapf_v0.1.csv")
ps<- fread("data/prebin_addvars_ps_v0.1.csv")
load("data/plotareas_v0.1.rData") #areasx
load("data/multiInitVar_gapf.ps_v0.1.Rdata")
#load("data/mout_nomgmt.yos1-3.Rdata") #mout_littlemgmt1.3
#
#load("data/prebasout/pout_dist0_pharv0_mgmt.none_ndistnomgmt_resonate_run1.Rdata") # deleted, replace by

load("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/pout_dist0_pharv0_mgmt.reg.updt.full_7re10ru_salvconduct0.5_biodiv_climresample_basedist_run5.Rdata")
# prebas run to get pre-dist volume
# no mgmt in dist sites prior to dist
# 7 replications, needs to be reduced to 1 here
mout0<- moutxx
origids<- seq(1, dim(mout0)[1], 7)
mout<- mout0[origids,,,,]
# dim(mout0)
# mout[1682:1700, 1, "D", 1, 1]
# mout[1682:1700, 20, "D", 1, 1]
# mout[2399, 1:100, "D", 1, 1]
# 
# dv20<- gf[vkilled_tot>20,unique(id)]
# mout[dv20, 2, "V", 1, 1]-mout[dv20, 3, "V", 1, 1]




# any(mout[, 1:3, 37, 1, 1]>0)


#mout <- mout_littlemgmt1.3
#mout[1:1681, ]
nsites_ps <- length(unique(ps$kaid))
# get max devclass layers for each site
ps[, devclass:=DevClass]
nrow(ps[maxdevclass==devclass, layer, by=kaid])/nsites_ps #maxdevclass applies to three layers in all sites


table(ps[maxdevclass==devclass, layer, by=id]$layer)
ps[maxdevclass==devclass, distcohort:=T]
ps[maxdevclass!=devclass, distcohort:=F]
distlayerindex<- ps[maxdevclass==devclass, layer, by=id]
ps[is.na(distcohort), distcohort:=F]

ets_mean <- 1248.602

ps[, preb_initage:=round(max((6 + sitetype - 0.005*ets_mean + 2.25),2)), by=id]
ps$preb_initage


for(sitex in 1:nsites_ps){
  for(layerx in distlayerindex[id==sitex, layer]){
    # sitex=1
    # layerx=1
    ps[id==sitex & layer==layerx, predistvol:=mout[sitex, 3, "V", layerx, 1]]
    ps[id==sitex & layer==layerx, predistba:=mout[sitex, 3, "BA", layerx, 1]]
  }
}


#ps$reldamvol <- NULL
ps[distcohort==T, predistvol_cohort:=sum(predistvol, na.rm=T), by=id] #combined vol of disturbed cohort
#ps[distcohort==T, range(predistvol_cohort)] #ok
#ps[distcohort==T, range(V_killedstorm)] #ok
ps[distcohort==T & predistvol_cohort>0, reldamvol:=pmin(V_killedstorm/predistvol_cohort, 1)] #relative damaged vol (cohort). limit to 1
# ps[, range(reldamvol, na.rm=T)] #ok
ps[distcohort==T, predistba_cohort:=sum(predistba, na.rm=T), by=id] #combined ba of disturbed cohort
# ps[, range(predistba_cohort, na.rm=T)] #ok
ps[, damba_cohort:=reldamvol*predistba_cohort]
# ps[, range(damba_cohort, na.rm=T)] #ok
# ps[, hist(damba_cohort, na.rm=T)] #ok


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
# # convert disturbed volume to disturbed ba, considering the different relationships btw standing ba and v  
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
thinmat[3,4,9] <- NA
ps[id==1, spec]
ps[id==1,]




for(sitex in 1:1681){
  #data taken from site 3
  #   sitex=38
  # ps[id==sitex,]
  
  pvol <- ps[id==sitex & distcohort==T & spec==1, predistvol]
  svol <- ps[id==sitex & distcohort==T & spec==2, predistvol]
  bvol <- ps[id==sitex & distcohort==T & spec==3, predistvol]
  
  if(length(pvol)==0) pvol <- 0 
  if(length(svol)==0) svol <- 0 
  if(length(bvol)==0) bvol <- 0 
  
  pba <- ps[id==sitex & distcohort==T & spec==1, predistba]
  sba <- ps[id==sitex & distcohort==T & spec==2, predistba]
  bba <- ps[id==sitex & distcohort==T & spec==3, predistba]
  
  if(length(pba)==0) pba <- 0 
  if(length(sba)==0) sba <- 0 
  if(length(bba)==0) bba <- 0 
  
  player <- ps[id==sitex & distcohort==T & spec==1, layer]
  slayer <- ps[id==sitex & distcohort==T & spec==2, layer]
  blayer <- ps[id==sitex & distcohort==T & spec==3, layer]
  
  
  
  
  
  # note: relative ba damage needs to somehow consider the actual ba/vol relationship at species/layer level!
  
  # 20m3 killed
  distvol <- ps[id==sitex & distcohort==T, V_killedstorm*1.5][1] # any layer will do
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
  
  ps[, distvol_pine:=distvol_p]
  ps[, distvol_spruce:=distvol_s]
  ps[, distvol_birch:=distvol_b]
  
  # convert disturbed volume to disturbed ba, considering the different relationships btw standing ba and v  
  distba_b <- ifelse(bvol>0, distvol_b*bba/bvol, 0)
  distba_s <- ifelse(svol>0, distvol_s*sba/svol, 0)
  distba_p <- ifelse(pvol>0, distvol_p*pba/pvol, 0)
  
  
  ps[, distba_pine:=distba_p]
  ps[, distba_spruce:=distba_s]
  ps[, distba_birch:=distba_b]
  
  
  
  # --> absolute ba reduction.
  #str(thinmat)
  thinmat[sitex, 4, "ba"] <- ifelse(distba_p>0, 1-distba_p/pba, 99)
  thinmat[sitex, 5, "ba"] <- ifelse(distba_s>0, 1-distba_s/sba, 99)
  thinmat[sitex, 6, "ba"] <- ifelse(distba_b>0, 1-distba_b/bba, 99)
  
  
  thinmat[sitex,,]
  thinmat[sitex, 4, "layer"] <- ifelse(length(player)>0, player, 0)
  thinmat[sitex, 5, "layer"] <- ifelse(length(slayer)>0, slayer, 0)
  thinmat[sitex, 6, "layer"] <- ifelse(length(blayer)>0, blayer, 0)
  
  thinmat[sitex, 4, "species"] <- ifelse(length(player)>0, 1, 0)
  thinmat[sitex, 5, "species"] <- ifelse(length(slayer)>0, 2, 0)
  thinmat[sitex, 6, "species"] <- ifelse(length(blayer)>0, 3, 0)
  
  
  # additional static variables
  #thinmat[sitex, 4:6, "species"] <- sitex
  thinmat[sitex, 4:6, "yos"] <- 3
  thinmat[sitex, 4:6, "h"] <- 1
  thinmat[sitex, 4:6, "dbh"] <- 1
  thinmat[sitex, 4:6, "hc"] <- 1
  thinmat[sitex, 4:6, "fractionswitch"] <- 1
  thinmat[sitex, 4:6, "pHarvTrees"] <- 1
  
  thinmat[sitex,,]
  # setting empty layers to 0
  if (thinmat[sitex, 4, "ba"]==99) thinmat[sitex, 4, c(1:8,11)] <- 0
  if (thinmat[sitex, 5, "ba"]==99) thinmat[sitex, 5, c(1:8,11)] <- 0
  if (thinmat[sitex, 6, "ba"]==99) thinmat[sitex, 6, c(1:8,11)] <- 0
  thinmat[sitex,,]
  
  
  #### REGROWTH SANDBOX ####
  #sitex=38
  # gf[layer==6, table(ba, useNA = "ifany")]
  # ps[layer==6, table(ba, useNA = "ifany")]
  # NOTE: Now using undisturbed cohorts first layer (i.e. 1 or 4); option if that has something growing in it: layer 6, very rarely used.
  # gf[, table(preb_initage, useNA = "ifany")]  
  if(ps[id==sitex, any(V_killedstorm>0)]){ # if site is disturbed 
    
    # if(ps[id==sitex & is.na(distcohort), ba][1]==0 | is.na(ps[id==sitex & is.na(distcohort), ba][1])){ #first layer of undisturbed cohort (either 1 or 4) empty
    if(ps[id==sitex & distcohort==F, ba][1]==0){ #first layer of undisturbed cohort (either 1 or 4) empty
      domspec_predist <- ps[id==sitex & distcohort==T, spec][1] # dominant species of disturbed cohort
      regrowth_layer <- ps[id==sitex & distcohort==F, layer][1] # dominant species of disturbed cohort
      relbared_total <- (distba_p+distba_s+distba_b)/(pba+sba+bba) # total relative ba reduction
      
      
      thinmat[sitex,7, "species"] <- domspec_predist #UPDATE 11/23: spec introduced via thinmat
      # thinmat[sitex,7,"yos"] <- 3+ps[id==sitex & layer==1, preb_initage] # take prebas init age (pre-calculated)
      thinmat[sitex,7,"yos"] <- 3 #trial-and-error: sometimes, regrowing layer blocks the regeneration after clearcut, seemingly when the regrowing layer is still 'empty', i.e. before it has reached breast height. workaround: have regrowth start at 1.31m in the year of disturbance.
      thinmat[sitex,7,"layer"] <- regrowth_layer
      thinmat[sitex,7,"h"] <- 1.31
      thinmat[sitex,7,"dbh"] <- 0.5
      thinmat[sitex,7,"ba"] <- 0.0431969 * relbared_total * regrowfact
      thinmat[sitex,7,"hc"] <- 0.2
      thinmat[sitex,7, "fractionswitch"] <- 0 # absolute values for init via thin
      thinmat[sitex,7, "pHarvTrees"] <- 1
      # multiInitVarX[sitex,1,regrowth_layer] <- domspec_predist 
      
      
      ## ATTENTION! species of regrowth needs to be set in multiInitVar, otherwise everything will be pine (autofilled from 0 in initmultisite)
    }
  }
  print(sitex) 
}


thinmat[38,,]
multiInitVarX[38,,]
ps[id==38,]
###### END LOOP
#thinmat_dists_v0.1 <- thinmat
#save(thinmat_dists_v0.1, file="data/thinmat_dists_v0.2.Rdata")    

# additional loop: reorder thinningnum 4:6 (disturbance slots) by layer to circumvent bug in thinning execution
for(sitex in 1:length(thinmat[,1,1])){
  temp<- data.table(thinmat[sitex,4:6,])
  thinmat[sitex,4:6,]<- as.matrix(temp[order(layer)])
}

thinmat[,6,6]
thinmat[38,,]
thinmat[900,,]
ps[id==900,]
thinmat[1781,,]
thinmat[2399,,]
thinmat_dists_v0.5.ps <- thinmat
#save(thinmat_dists_v0.4.ps, file=paste0("data/thinmat_dists_v0.5.1_ps_rgrfact", regrowfact, ".Rdata"))  
save(thinmat_dists_v0.5.ps, file=paste0("data/thinmat_dists_v0.5.1_ps_distvol*1.5.Rdata"))  

fwrite(ps, "data/psdat_laststage_v0.1.csv")

save(multiInitVarX, file="data/multiInitVar_ps_v0.2.Rdata")


thinmat_dists_v0.4.ps[200,,]
thinmat_dists_v0.4.ps[38,,]

