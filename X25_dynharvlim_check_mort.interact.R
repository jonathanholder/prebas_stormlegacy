
library(ggplot2)
library(data.table)
plot_mgmtareas <- function(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5){
  # mxx =  prebasout$multiOut, cutareas = prebasout$cutAreas, plotarea = area a plot represents (ha)
  # NOTE: tailored for plot based runs with common plot area, needs to be adapted/generalised
  mxx<- mout_to_dt(c(13,37), mx)
  
  mxx[, mgmt:="none"]
  mxx[layer==1, mgmt:=ifelse(BA==0 & VroundWood>0, "cc", mgmt)]
  mxx[layer==1, mgmt:=ifelse(BA>0 & VroundWood>0, "anythin", mgmt)]
  
  
  #mxx[year==55&layer==1, table(mgmt)]
  
  
  cdt<- data.table(cutareas)
  cdt[, c(1,3,5)] <- NULL
  cdt[, year:=1:100]
  setnames(cdt, c("V2", "V4", "V6"), c("cc", "tend", "fthin"))
  
  
  
  cdt$anythin<- mxx[layer==1, sum(mgmt=="anythin")*plotarea, by=year]$V1
  cdt[, regthin:=anythin-tend-fthin]
  
  p <- ggplot(cdt[year>1])+
    geom_line(aes(x=year, y=cc, col="cc"))+
    geom_line(aes(x=year, y=tend, col="tend"))+
    geom_line(aes(x=year, y=fthin, col="fthin"))+
    geom_line(aes(x=year, y=regthin, col="regthin"))+
    geom_line(aes(x=year, y=anythin, col="allthin"))+
    ylim(0, ylim)+
    ylab("area of mgmt type (ha/a)")+
    ggtitle(paste0("Area of mgmt type (plotarea: ", round(plotarea,0), " ha)"))
  p
}



#load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.4_mreactTRUE_run1.Rdata")
load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_ccarea_unlim_krein1.5_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
moutxx

load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimitertest_1re1ru_dharv0.7_mreactTRUE_run1.Rdata")
moutxx

source("r/functions.R")
source("r/functions_brosock.R")
mx<- mout_to_dt(1:43, moutxx)

disttab <- fread("data/disttab_v0.1.csv")

distids_m<- disttab[distv<20 & distv>4, id]


# disttab[id==968,]
# sitex = 968
# nrepl = 7
 nsites=dim(moutxx)[1]
# sitex2 = sitex*nrepl-5
# ggplot(mx[site==sitex2, ], aes(x=year, y=V, col=as.factor(layer)))+
#          geom_line()
# 
# ggplot(mx[site==sitex2, ], aes(x=year, y=H, col=as.factor(layer)))+
#   geom_line()
# 
# mx[site==sitex2 & layer==1 & year< 10, VroundWood]
# mx[site==sitex2 & layer==1 & year< 10, V]
# mx[site==sitex2 & layer==1 & year< 10, Vmort]
# 
# mx[, sum(VroundWood), by=year]

setnames(mx, "grossGrowth/bb BA disturbed", "grossgrowth")

p_fluxes<- ggplot()+
  geom_line(data=mx[, sum(Vmort)/nsites, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mx[, sum(VroundWood)/nsites, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mx[, sum(grossgrowth)/nsites, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.4, by=year], aes(x=year, y=V1, col="approx dyn harv"))+
  geom_smooth(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.4, by=year], aes(x=year, y=V1, col="approx dyn harv"), se=F)+
  
  ylab("m3/ha/a")+
  ggtitle("fluxes")+
  theme(legend.position = "top", legend.direction = "vertical")
p_fluxes



p_ba <- ggplot()+
  geom_line(data=mx[, sum(BA)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,40)+
  ylab("BA (m2/ha)")+
  ggtitle("BA")
p_ba
p_v <- ggplot()+
  geom_line(data=mx[, sum(V)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,400)+
  ylab("V (m3/ha)")+
  ggtitle("V")

p_v                     

p_all<- ggarrange(p_fluxes, p_v, p_ba, nrow=1)
p_all
ggsave(p_all, file="plots/manual/p_dynharvmortdemo_dh0.7_kreinadjust_nocclim.pdf", width = 16, height=9)





plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909, ylim=1e5)

ggplot(cutareasxx)+NULLggplot(cutareasxx)+
  geom_line(aes(x=year, y=))


### ISSUE: 
# low harvests
# -> V accumulates
# -> mort increases
# -> dynharvlim decreases, as mort is deducted from gg for dynharvlim
# -> feedback loop, increases mortality further...

# for ref: same for 0.8 ( ± current level)




load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.8_mreactTRUE_run1.Rdata")
#moutxx
plot_mgmtareas(mxx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5)

mx<- mout_to_dt(1:43, moutxx)

disttab <- fread("data/disttab_v0.1.csv")

# distids_m<- disttab[distv<20 & distv>4, id]
# 
# 
# disttab[id==968,]
# sitex = 968
# nrepl = 7
# nsites=dim(moutxx)[1]
# sitex2 = sitex*nrepl-5
# ggplot(mx[site==sitex2, ], aes(x=year, y=V, col=as.factor(layer)))+
#   geom_line()
# 
# # ggplot(mx[site==sitex2, ], aes(x=year, y=H, col=as.factor(layer)))+
# #   geom_line()
# 
# mx[site==sitex2 & layer==1 & year< 10, VroundWood]
# mx[site==sitex2 & layer==1 & year< 10, V]
# mx[site==sitex2 & layer==1 & year< 10, Vmort]

mx[, sum(VroundWood), by=year]

setnames(mx, "grossGrowth/bb BA disturbed", "grossgrowth")

p_fluxes<- ggplot()+
  geom_line(data=mx[, sum(Vmort)/nsites, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mx[, sum(VroundWood)/nsites, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mx[, sum(grossgrowth)/nsites, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"))+
  geom_smooth(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"), se=F)+
  
  ylab("m3/ha/a")+
  ggtitle("fluxes")+
  theme(legend.position = "top", legend.direction = "vertical")
p_fluxes



p_ba <- ggplot()+
  geom_line(data=mx[, sum(BA)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,40)+
  ylab("BA (m2/ha)")+
  ggtitle("BA")
p_ba
p_v <- ggplot()+
  geom_line(data=mx[, sum(V)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,400)+
  ylab("V (m3/ha)")+
  ggtitle("V")

p_v                     

p_all<- ggarrange(p_fluxes, p_v, p_ba, nrow=1)
p_all
ggsave(p_all, file="plots/p_dynharvmortdemo_dh0.8.pdf", width = 16, height=9)


load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.9_mreactTRUE_run1.Rdata")
moutxx

source("r/functions.R")
source("r/functions_brosock.R")
mx<- mout_to_dt(1:43, moutxx)

disttab <- fread("data/disttab_v0.1.csv")

# distids_m<- disttab[distv<20 & distv>4, id]
# 
# 
# disttab[id==968,]
# sitex = 968
# nrepl = 7
# nsites=dim(moutxx)[1]
# sitex2 = sitex*nrepl-5
# ggplot(mx[site==sitex2, ], aes(x=year, y=V, col=as.factor(layer)))+
#   geom_line()
# 
# # ggplot(mx[site==sitex2, ], aes(x=year, y=H, col=as.factor(layer)))+
# #   geom_line()
# 
# mx[site==sitex2 & layer==1 & year< 10, VroundWood]
# mx[site==sitex2 & layer==1 & year< 10, V]
# mx[site==sitex2 & layer==1 & year< 10, Vmort]

mx[, sum(VroundWood), by=year]

setnames(mx, "grossGrowth/bb BA disturbed", "grossgrowth")

p_fluxes<- ggplot()+
  geom_line(data=mx[, sum(Vmort)/nsites, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mx[, sum(VroundWood)/nsites, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mx[, sum(grossgrowth)/nsites, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.9, by=year], aes(x=year, y=V1, col="approx dyn harv"))+
  geom_smooth(data=mx[, (sum(grossgrowth)-sum(Vmort))/nsites*0.9, by=year], aes(x=year, y=V1, col="approx dyn harv"), se=F)+
  
  ylab("m3/ha/a")+
  ggtitle("fluxes")+
  theme(legend.position = "top", legend.direction = "vertical")
p_fluxes



p_ba <- ggplot()+
  geom_line(data=mx[, sum(BA)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,40)+
  ylab("BA (m2/ha)")+
  ggtitle("BA")
p_ba
p_v <- ggplot()+
  geom_line(data=mx[, sum(V)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,400)+
  ylab("V (m3/ha)")+
  ggtitle("V")

p_v                     

p_all<- ggarrange(p_fluxes, p_v, p_ba, nrow=1)
p_all
ggsave(p_all, file="plots/p_dynharvmortdemo_dh0.9.pdf", width = 16, height=9)













#### do protected areas matter here? Spoiler: not really.
# reference: dynharvlim 0.8
pareatab<- fread("data/protectedareas_idtab.csv") #protected areas flag #retrieved

prot.ids0<- pareatab[protected==T, id]
prot.ids <- site_exprepl(prot.ids0, repl=nrepl)
n_prot <- length(prot.ids)


p_fluxes_prot<- ggplot()+
  geom_line(data=mx[site%in%prot.ids, sum(Vmort)/n_prot, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mx[site%in%prot.ids, sum(VroundWood)/n_prot, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mx[site%in%prot.ids, sum(grossgrowth)/n_prot, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mx[site%in%prot.ids, (sum(grossgrowth)-sum(Vmort))/n_prot*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"))+
  geom_smooth(data=mx[site%in%prot.ids, (sum(grossgrowth)-sum(Vmort))/n_prot*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"), se=F)+
  
  ylab("m3/ha/a")+
  ggtitle("fluxes")+
  theme(legend.position = "top", legend.direction = "vertical")
p_fluxes_prot

n_mngd <- nsites-n_prot

p_fluxes_mngd<- ggplot()+
  geom_line(data=mx[!site%in%prot.ids, sum(Vmort)/n_mngd, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mx[!site%in%prot.ids, sum(VroundWood)/n_mngd, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mx[!site%in%prot.ids, sum(grossgrowth)/n_mngd, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mx[!site%in%prot.ids, (sum(grossgrowth)-sum(Vmort))/n_mngd*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"))+
  geom_smooth(data=mx[!site%in%prot.ids, (sum(grossgrowth)-sum(Vmort))/n_mngd*0.8, by=year], aes(x=year, y=V1, col="approx dyn harv"), se=F)+
  
  ylab("m3/ha/a")+
  ggtitle("fluxes")+
  theme(legend.position = "top", legend.direction = "vertical")
p_fluxes_mngd




p_ba <- ggplot()+
  geom_line(data=mx[, sum(BA)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,40)+
  ylab("BA (m2/ha)")+
  ggtitle("BA")
p_ba
p_v <- ggplot()+
  geom_line(data=mx[, sum(V)/nsites, by=year], aes(x=year, y=V1))+
  ylim(0,400)+
  ylab("V (m3/ha)")+
  ggtitle("V")

p_v                     

p_all<- ggarrange(p_fluxes, p_v, p_ba, nrow=1)
p_all
ggsave(p_all, file="plots/p_dynharvmortdemo_dh0.8.pdf", width = 16, height=9)







load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.4_mreactTRUE_run1.Rdata")

plot_mgmtareas(mxx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5)

load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.9_mreactTRUE_run1.Rdata")
plot_mgmtareas(mxx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5)









