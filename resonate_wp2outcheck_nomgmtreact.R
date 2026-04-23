library(data.table)

library(ggplot2)
#p.nd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_nodist_plotlevel.csv")
p.bd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_basedist_nomgmtreact_plvl.csv")
p.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_distx1.5_nomgmtreact_plvl.csv")


p.hd[, DV:=DV*1.5]

p.hd[year==1994, RDV:=pmin(p.hd[year==1994, DV]/p.hd[year==1993, GS],1)] # needs pre-dist V -in year of dist, its effects are 
p.hd[year==1994 & siteid==38*7, RDV]
p.bd[year==1994 & siteid==38*7, RDV]


fwrite(p.hd, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_distx1.5_nomgmtreact_plvl_dvcorr.csv")

s.bd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_basedist_nomgmtreact_salvl.csv")
s.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_distx1.5_nomgmtreact_salvl.csv")

s.bd[, FDW_nomgmt]
s.hd[, FDW_nomgmt]

s.bd[year==2034,]

s.bd[, run:=rep(1:10, each=100)]
s.hd[, run:=rep(1:10, each=100)]

fwrite(s.bd, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_basedist_nomgmtreact_salvl_runcorr.csv")
fwrite(s.hd, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/aa_resout_distx1.5_nomgmtreact_salvl_runcorr.csv")


setkey(s.bd, )
s.bd[]






# 
# 
# 
# 
# p.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel.csv")
# p.hd2<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel_v2.csv")
# p.ndnm<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_ndnm_plotlevel_v2.csv")
# 
# p.bd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_basedist_plotlevel.csv")
# p.hd<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel.csv")
# p.hd2<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_plotlevel_v2.csv")
# p.ndnm<- fread("/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_ndnm_plotlevel_v2.csv")
# 
# aa_resout_basedist_nomgmtreact_salvl.csv

p.hd[, range(siteid)]

p.hd[, range(run)]



#p.ndnm<- fread("data/aa_resout_ndnm2_plotlevel.csv")

ggplot()+
#  geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(GS), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(GS), by=year], aes(x=year, y=V1, col="distx1.5"))+
  #geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+
  ylim(0,600)

ggplot()+
  #geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(GS), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(GS), by=year], aes(x=year, y=V1, col="distx1.5"))+
#  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+
  ylim(0,180)

ggplot()+
  #geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(DW), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(DW), by=year], aes(x=year, y=V1, col="distx1.5"))
  #  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+



ggplot()+
  #geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[, mean(DV), by=year], aes(x=year, y=V1, col="basedist"))+
  geom_line(data=p.hd[, mean(DV), by=year], aes(x=year, y=V1, col="distx1.5"))
#  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+

p.hd[siteid==38*7 & run==1, ]
p.bd[siteid==38*7 & run==1, ]

sitex <- 38*7
runx=2
var="GS"
ggplot()+
  #geom_line(data=p.nd[, mean(GS), by=year], aes(x=year, y=V1, col="nodist"))+
  geom_line(data=p.bd[siteid==sitex & run==runx, GS, by=year], aes(x=year, y=GS, col="basedist"))+
  geom_line(data=p.hd[siteid==sitex & run==runx, GS, by=year], aes(x=year, y=GS, col="distx1.5"))
#  geom_line(data=p.ndnm[, mean(GS), by=year], aes(x=year, y=V1, col="ndnm"))+


p.bd[siteid==2399*7 & run==1 & year<1995, GS]
p.hd[siteid==2399*7 & run==1 & year<1995, GS]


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