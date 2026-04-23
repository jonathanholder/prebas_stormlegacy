library(data.table)

library(ggplot2)
p.nd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_nodist_plotlevel.csv")
p.bd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_basedist_plotlevel_nomgmtreact.csv")
#p.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel.csv")
p.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel_nomgmtreact.csv")
p.ndnm<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_ndnm_plotlevel_v2.csv")
FI_basedist_studyarealevel_nomgmtreact.csv


p.hd2[, range(siteid)]

p.hd2[, range(run)]





#p.ndnm<- fread("data/aa_resout_ndnm2_plotlevel.csv")

ggplot()+
  geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(GS), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(GS), by=year], aes(x=year, y=V1, col="distx1.5"))+
  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+
  ylim(0,600)

ggplot()+
  geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(GS), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(GS), by=year], aes(x=year, y=V1, col="distx1.5"))+
  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+
  ylim(145,180)



abgb<- ggplot()+
  geom_line(data=p.nd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, no disturbance"))+
  geom_line(data=p.bd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, with disturbance"))+
  geom_line(data=p.hd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, with disturbance + 50%"))+
  geom_line(data=p.ndnm[, mean(AGB), by=year], aes(x=year, y=V1, col="no disturbance, no management"))+
  ylim(0,220)+
  ylab("above-ground biomass (t/ha)")+
  ggtitle("Resonate WP2 CS Finland: above-ground biomass")+
  scale_x_continuous(breaks=seq(1990, 2090, 10))+
  labs(col='scenario') 

abgb_detail<- ggplot()+
  geom_line(data=p.nd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, no disturbance"))+
  geom_line(data=p.bd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, with disturbance"))+
  geom_line(data=p.hd[, mean(AGB), by=year], aes(x=year, y=V1, col="Business as usual, with disturbance + 50%"))+
  geom_line(data=p.ndnm[, mean(AGB), by=year], aes(x=year, y=V1, col="no disturbance, no management"))+
  ylim(56,72)+
  ylab("above-ground biomass (t/ha)")+
  ggtitle("Resonate WP2 CS Finland: above-ground biomass (detail)")+
  scale_x_continuous(breaks=seq(1990, 2090, 10))+
  labs(col='scenario') 


ggsave(abgb, file="plots/plot_resonate_wp2_csfi_agbfull.pdf", width=16*0.7, height=9*0.7)

ggsave(abgb_detail, file="plots/plot_resonate_wp2_csfi_agbdetail.pdf", width=16*0.7, height=9*0.7)




ggsave()









ggplot()+
  geom_line(data=p.hd2[, mean(GS), by=year], aes(x=year, y=V1, col="distx1.5"))+
  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+
  ylim(0,680)




length(unique(p.hd[year==1994, siteid]))
length(unique(p.hd[year==1994, run]))




range(p.bd[, range()])



p.bd[year==1994 & siteid==2399, GS]
p.hd[year==1994 & run==2399, GS]









p.hd[year==1995 & run==38, ]

str(p.hd)

p.hd


load(paste0("data/prebasout/pout_dist0_pharv0_mgmt.none_1repl1run_nomgmt_run1.Rdata"))
dim(moutxx)

# annual means
varx="V"
varsum <- data.table(year=1998:2097, varx=apply(moutxx[,,varx,,1], 2, sum, na.rm=T)/dim(moutxx)[1])


ggplot(varsum, aes(x=year, y=varx))+
  geom_line(col="red")+
  ggtitle(paste(runname))+
  ylim(0, max(varsum$varx))+
  ylab(paste0(varx))

a-put FI_ndnm_studyarealevel_v2.csv -o FI_ndnm_studyarealevel_v2.csv -b jholder
a-put FI_ndnm_plotlevel_v2.csv -o FI_ndnm_plotlevel_v2.csv -b jholder
a-put FI_distx1.5_plotlevel_v2.csv -o FI_distx1.5_plotlevel_v2.csv -b jholder


load("data/harvlims_v2_91.2090.2100.Rdata") # harvlim_1991.2090, harvlim_1991.2100; based on recorded harvest 1991-2022; disaggregated from regional harvest data (1991-2014: metsäkeskus, 2015-22: maakunta)

harvlim_1991.2090


harvdt <- data.table(year=c(1991:2090), harvlim=harvlim_1991.2090/100)

ggplot(data=harvdt, aes(x=year, y=harvlim))+
    geom_line()+
  ylim(0, 250)



ggplot()+
  geom_line(data=harvdt, aes(x=year, y=harvlim, col="harvlim_100k.m3.a"))+
  geom_line(data=p.bd[, mean(GS), by=year], aes(x=year, y=V1, col="basedist_gs"))+
  ylim(0, 250)


FI_NDNM_plotlevel.csv



  
  
load("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/prebasout/pout_dist1_pharv0_mgmt.none_NDNM_final_run1.Rdata")
plot(moutxx[1,,"V", 1, 1])
table(moutxx[,,"VroundWood",,1]>0)

moutxx[1]

table(moutxx[,5,"VroundWood",,1]>0)
plot(moutxx[2399,,"V", 1, 1])

plot(harvlimxx[,1])


p