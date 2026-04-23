
#### GAPFILLING LOOP ####
for(clusterx in 1:nrow(cluster_bfd)){
  #for(clusterx in 1:3){
  #clusterx <- 255 # checking devclass3 dist #ghostdist 
  #clusterx <- 213 # checking devclass3 dist #ghostdist 
  setkey(n9, originalorder)
  
  clusteridx<- cluster_bfd[clusterx, ]$clusterid
  #print(paste("starting cluster", clusteridx))
  s <- Sys.time()
  ## post-storm subset of plots within focus cluster's buffer
  psx1<- ps[psinbuf[[clusterx]], ]
  # psx1[kaid=="1_034_050_18", ]
  # ps[kaid=="1_034_050_18", ]
  # ---> troubleshoot: psx1 doesn't include all layers
  #psx1$DevClass
  psx1[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
  #psx1[, kaid]
  
  #ps[kaid=="1_042_048_15",]
  
  #psx1[, .(maxdevclass, kaid)]
  
  
  
  
  psx1[layerstat=="focus", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
  psx1[layerstat=="secondary", cohort_damaffected:=ifelse(DevClass==maxdevclass, T, F)]
  
  
  # share of disturbed plots per spec/devclass
  psx2<- psx1[cohort_damaffected==T, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]# a bit awkward, >=0 is total number, difficult to get otherwise; note: this considers stand-level V_killedstorm in all three layers of the larger devclass cohort, but as it's a ratio, that's fine.
  setnames(psx2, "V1", "gapf_distprob", skip_absent=TRUE)
  
  
  psxx <- psx1[cohort_damaffected==T & V_killedstorm>0, mean(V_killedstorm/BA_layer_tot), by=maxdevclass]
  setkey(psxx, maxdevclass)
  setkey(psx2, maxdevclass)
  
  psx3 <- psxx[psx2]
  setnames(psx3, "V1", "gapf_v_per_ba_dam")
  psx3[is.na(gapf_v_per_ba_dam), gapf_v_per_ba_dam:=0]
  
  
  # note: this now uses the larger cohort (cohort_damaffected==T); all three layers in that, but as it's the same for all layers, that doesn't matter
  
  #UPDATE: switching to total 'layer' ba (layer here indicating cohort/ prebas layers 1:3, i.e. the total ba of the focus cohort the development class refers to)
  
  
  n9_clustx3<- n9[clusterid==clusteridx, ]
  n9_clustx3[, withinclusterorder:=1:nrow(n9_clustx3)]
  
  ####
  ####
  #setnames(psx3, "DevClass", "maxdevclass")
  setkey(n9_clustx3, maxdevclass)
  setkey(psx2, maxdevclass)
  n9_clustx4 <- psx3[n9_clustx3,]
  
  n9_clustx4[, gapf_distsampled:=ifelse(is.na(gapf_distprob), 0, sample(c(0:1), size=1, replace=T, prob=c(1-gapf_distprob, gapf_distprob))), by=kaid] # sample 0/1 (dist/nodist) based on distprob
  
  n9_clustx4[, gapf_vkilled:=gapf_distsampled*maxdevclass.cohort_ba*gapf_v_per_ba_dam] # replacement to use the 'damage-inducing' cohort's ba
  # single variable transfer, didn't find a proper way to merge (and not crash R)
  
  # 
  # nrow(n9[clusterid==clusteridx,])
  # n9[clusterid==clusteridx,]
  # 
  setkey(n9_clustx4, withinclusterorder)
  
  n9[clusterid==clusteridx, gapf_distprob:=n9_clustx4[, gapf_distprob]]
  n9[clusterid==clusteridx, gapf_v_per_ba_dam:=n9_clustx4[, gapf_v_per_ba_dam]]
  n9[clusterid==clusteridx, gapf_distsampled:=n9_clustx4[, gapf_distsampled]]
  n9[clusterid==clusteridx, gapf_vkilled:=n9_clustx4[, gapf_vkilled]]
  
  n9[clusterid==clusteridx, ]
  #print(paste0("cluster ", clusteridx, " done, time elapsed: ",  round(Sys.time()-s,2)))
  
  # n9_clustx4[, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  # n9[clusterid==clusteridx, .(devclass, maxdevclass, gapf_distprob, gapf_v_per_ba_dam, gapf_vkilled, gapf_distsampled, ba_tot, paaplaji)]
  
}

#### CHECKING GAPFILLING RESULTS ####


n9[, hist(gapf_vkilled)]
n9[, sum(is.na(gapf_vkilled))]
n9[, gapf_vkilled]


n9[is.na(gapf_vkilled), gapf_vkilled:=0]
n9[is.na(gapf_distprob), gapf_distprob:=0]

tot_vkilled <- n9[, sum(gapf_vkilled)]



# GAPFILLINGF NFI9 SUMMARY

setkey(n9, maxdevclass)
gapf_by_dclass <- n9[maxdevclass>3, mean(gapf_distprob, na.rm=T), by=maxdevclass]
setnames(gapf_by_dclass, "V1", "gapf_mean_distprob")
setkey(gapf_by_dclass, maxdevclass)

#gapf_by_dclass <- gapf_by_dclass[maxdevclass>3,]

gapf_by_dclass$gapf_n_tot <- n9[maxdevclass>3, sum(gapf_vkilled>=0), by=maxdevclass]$V1
gapf_by_dclass$gapf_n_dist <- n9[maxdevclass>3, sum(gapf_vkilled>0), by=maxdevclass]$V1
gapf_by_dclass[,gapf_sharedistsampled:=gapf_n_dist/gapf_n_tot]

#gapf_by_dclass$gapf_vkilled_mean <- n9[gapf_vkilled>0, mean(gapf_vkilled), by=maxdevclass]$V1

n9temp <- n9[gapf_vkilled>0, .(gapf_vkilled_mean=mean(gapf_vkilled)), by=maxdevclass]
gapf_by_dclass <- n9temp[gapf_by_dclass]
n9temp <- n9[gapf_vkilled>0, .(gapf_vkilled_median=median(gapf_vkilled)), by=maxdevclass]
gapf_by_dclass <- n9temp[gapf_by_dclass]


round(gapf_by_dclass,2)



# PS SUMMARY FOR COMPARISON

ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
setkey(ps, maxdevclass)

ps_by_dclass<- ps[, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]




ps[, maxdevclass:=max(DevClass, na.rm=T), by=kaid]
n9[, gapf_vkilled]
n9[is.na(gapf_vkilled), gapf_vkilled:=0]


ps_by_dclass<- ps[, sum(V_killedstorm>0)/sum(V_killedstorm>=0), by=maxdevclass]
setnames(ps_by_dclass, "V1", "psi_sharedist")
#setkey(ps_by_dclass, maxdevclass)

ps_by_dclass$psi_n_tot<- ps[, sum(V_killedstorm>=0)/6, by=maxdevclass][,2]
ps_by_dclass$psi_n_dist<- ps[, sum(V_killedstorm>0)/6, by=maxdevclass][,2]


#ps_by_dclass[, sum(n_tot)] #checking reference/total number of stands, ok


ps_by_dclass$psi_vkilled_mean<- ps[V_killedstorm>0, mean(V_killedstorm), by=maxdevclass][,2]
ps_by_dclass$psi_vkilled_median<- ps[V_killedstorm>0, median(V_killedstorm), by=maxdevclass][,2]

setkey(ps_by_dclass, maxdevclass)
ps_by_dclass



gapfilling_resoverview_out<- round(ps_by_dclass[gapf_by_dclass],2)
gapfilling_resoverview_out
fwrite(gapfilling_resoverview_out, paste0("data/gapfillingloop/gapfilling_resoverview_out", runX, ".csv"))



