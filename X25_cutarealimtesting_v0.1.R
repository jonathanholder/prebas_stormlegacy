library(ggplot2)
library(data.table)
source("r/functions_brosock.R")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.7_mreactTRUE_run10.Rdata")
# 
# plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5)
# harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
# 
# ggplot(harvtab)+
#   geom_line(aes(x=year, y=target, col="target"))+
#   geom_line(aes(x=year, y=realised, col="realised"))
# 
# 

# 
# 
# 
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_ccarea20k_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinadj_cclim35k_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinadj_cclim60.25k_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thinadj_cclim60.25k_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# 
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thinadj_ccblock_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thindefault_ccblock_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thin+_cclimitertest4_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimitertest4_1re1ru_dharv0.9_mreactFALSE_run1.Rdata")
# load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.8_7re10ru_dharv0.5_mreactTRUE_run1.Rdata")
load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.9_tshoot2_7re10ru_dharv0.4_mreactFALSE_run6.Rdata")
load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter_tshootx3_1re1ru_dharv0.5_mreactFALSE_run1.Rdata")



harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab[, all(target<realised)==T]

ggplot(harvtab)+
  geom_line(aes(x=year, y=target, col="target"))+
  geom_line(aes(x=year, y=realised, col="realised"))

plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=2e5)

plot_ccthin(moutxx)


mdt_d1<- mout_to_dt(c(1,7,11,12,13,14,17,30,37,42,43), moutxx)

load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.9_tshoot2_7re10ru_dharv0.4_mreactFALSE_run6.Rdata")

mdt_d0<- mout_to_dt(c(1,7,11,12,13,14,17,30,37,42,43), moutxx)


setnames(mdt_d0, "grossGrowth/bb BA disturbed", "gg")
setnames(mdt_d1, "grossGrowth/bb BA disturbed", "gg")


hist(mdt_d0[year==1, sum(gg, na.rm=T), by=site]$V1)
hist(mdt_d1[year==1, sum(gg, na.rm=T), by=site]$V1)

mdt_d0[, mgmt:=ifelse(VroundWood>0, T, F)]
mdt_d1[, mgmt:=ifelse(VroundWood>0, T, F)]

mdt_d0[, mort:=ifelse(Vmort>0, T, F)]
mdt_d1[, mort:=ifelse(Vmort>0, T, F)]



yx=1
ggplot()+
  geom_point(data=mdt_d1[year==yx, ], aes(x=gg, y=BA, shape="d1", col=mgmt), alpha=0.2)+
  geom_point(data=mdt_d0[year==yx, ], aes(x=gg, y=BA, shape="d0", col=mgmt), alpha=0.2)
  
ggplot()+
  geom_point(data=mdt_d1[year==yx, ], aes(x=gg, y=BA, shape="d1", col=mort), alpha=0.2)+
  geom_point(data=mdt_d0[year==yx, ], aes(x=gg, y=BA, shape="d0", col=mort), alpha=0.2)



mdt_d0[, dist:=F]
mdt_d1[, dist:=T]

mdt_all <- rbind(mdt_d0, mdt_d1)

mx<- mdt_all[year==1, sum(gg, na.rm=T), by=.(site)]

mdt_all[, range(gg)]
ggplot(mdt_all[, sum(gg)/18312, by=.(year, dist)], aes(x=year, y=V1, col=as.factor(dist)))+
  geom_line()
ggplot(mdt_all[, sum(V)/18312, by=.(year, dist)], aes(x=year, y=V1, col=as.factor(dist)))+
  geom_line()

setkey(mdt_all, year, dist, site, layer)


mdt_all[year<10, sum(gg)/18312, by=.(year, dist)]

mdt_all[year<10, sum(V)/18312, by=.(year, dist)]

ns <- 18312
mdt_all[, sum(VroundWood), by=dist]

plot(mdt_all[dist==1, sum(V)/ns, by=year]$V1-mdt_all[dist==0, sum(V)/ns, by=year]$V1)
plot(mdt_all[dist==1, sum(gg)/ns, by=year]$V1-mdt_all[dist==0, sum(gg)/ns, by=year]$V1)
plot(mdt_all[dist==1, sum(VroundWood)/ns, by=year]$V1-mdt_all[dist==0, sum(VroundWood)/ns, by=year]$V1)


mean(mdt_all[dist==1, sum(VroundWood)/ns, by=year]$V1-mdt_all[dist==0, sum(VroundWood)/ns, by=year]$V1)


mdt_all[dist==1, sum(V)/ns, by=year]
mdt_l1 <- mdt_all[layer==1, ]
mdt_l1[, mgmttype:=ifelse(VroundWood>0 & BA==0, "thin", NA)]
mdt_l1[, mgmttype:=ifelse(VroundWood>0 & BA>0, "cc", mgmttype)]
mtab<- mdt_l1[, table(mgmttype, year, dist)]
mtabdt <- data.table(mtab)

mtabdt[, year:=as.numeric(year)]
ggplot(mtabdt, aes(x=year, y=N, col=mgmttype, linetype = dist))+
  geom_line()

####### HERE 27/2/26 #######
# see obsidian

load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.9_tshoot2_7re10ru_dharv0.4_mreactFALSE_run6.Rdata")

mdt_d1<- mout_to_dt(c(1,7,11,12,13,14,17,30,37,42,43), moutxx)

load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.9_tshoot2_7re10ru_dharv0.4_mreactFALSE_run6.Rdata")

mdt_d0<- mout_to_dt(c(1,7,11,12,13,14,17,30,37,42,43), moutxx)

mdt_all <- rbind(mdt_d0, mdt_d1)

       
names(mdt_all)






ggplot(data=mdt_d0[year==yx, ], aes(x=gg, y=BA))+
  geom_point()



harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab[, all(target<realised)==T]

ggplot(harvtab)+
  geom_line(aes(x=year, y=target, col="target"))+
  geom_line(aes(x=year, y=realised, col="realised"))

plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=2e5)

plot_ccthin(moutxx)







ggplot(mdt[, sum(Vmort)/2616, by=year], aes(x=year, y=V1))+
  geom_line()

cutareasxx



#load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_ccarea35k_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")


## cc cutarea limit: 35000 ha
mx=moutxx
cutareas=cutareasxx
plotarea=1621.909
ylim=1e5
plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909, ylim=1e5)

harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
ggplot(harvtab)+
  geom_line(aes(x=year, y=target, col="target"))+
  geom_line(aes(x=year, y=realised, col="realised"))





###
mxx<- mout_to_dt(c(13,37), moutxx)

mxx[, mgmt:="none"]
mxx[layer==1, mgmt:=ifelse(BA==0 & VroundWood>0, "cc", mgmt)]
mxx[layer==1, mgmt:=ifelse(BA>0 & VroundWood>0, "anythin", mgmt)]

cdt<- data.table(cutareas)
cdt[, c(1,3,5)] <- NULL
cdt[, year:=1:100]
setnames(cdt, c("V2", "V4", "V6"), c("cc", "tend", "fthin"))
cdt$anythin<- mxx[layer==1, sum(mgmt=="anythin")*plotarea, by=year]$V1
cdt[, regthin:=anythin-tend-fthin]

cdt[, mean(anythin)]
cdt[, mean(cc)]


mdt<- mout_to_dt(1:43, moutxx)

yx <- 1
hist(mdt[year==yx, max(H), by=site]$V1, breaks=40)
hist(mdt[year==yx, max(D), by=site]$V1, breaks=40)
hist(mdt[year==yx, sum(V), by=site]$V1, breaks=40)
hist(mdt[year==yx, max(age), by=site]$V1, breaks=100)

hist(mdt[year==yx, max(H), by=site]$V1, breaks=40)


plot(mdt[year==yx, sum(BA), by=site]$V1~mdt[year==yx, max(H), by=site]$V1)


mdt[year==20 & BA>20 & BA <30 & H<22 & H>15, site]


plot_site(1150, moutxx)

totharvxx



hist(mdt[year==20 & H>12 & H<22, sum(BA), by=site]$V1, breaks=50)
hist(mdt[year==40 & H>20 & H<21, sum(BA), by=site]$V1, breaks=50)
     


protectedids<- pareatab[protected==T, id]

sx=2540
sx%in%protectedids
mdt[year==40 & H>20 & H<21, sum(BA), by=site]
plot_site(2540, moutxx)
