.libPaths(c("/projappl/project_2000994/project_rpackages", .libPaths())) 
libpath <- .libPaths()[1]
library(Rprebasso)
library(ggplot2)
library(data.table)
library(readxl)
library(ggpubr)
# plotting and summary functions
source("r/functions.R")

#### SETTINGS ####

#pout_dist0_pharv0_mgmt.reg.none1-3_cc.cutarea2_run20.Rdata
# use run for site number
#runs <- 1:2 # runs, integer vector; need to be present in both scenarios
#runs <- c(2,4,5,7:9)
# scen1
# scen1name <- "dist"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"


# 
# addinf1 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _

addinf1 <-  "_nosalv_ccarea.25y*1.6"
# 
# addinf2 <- addinf1
# addinf3 <- addinf1

 addinf2 <- "_salvlogyos3-5_ccarea.25y*1.6" #leave empty "" or use leading _
 addinf3 <- "_nomgmt.v0.ibfra" #leave empty "" or use leading _




av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")
av_gf[, vkilled_tot:=max(vkilled_tot), by=id]
all <- c(av_gf[, unique(id)], av_ps[,unique(id)])
dist0<- c(av_gf[vkilled_tot==0, unique(id)], av_ps[V_killedstorm==0, unique(id)])
dist_all<- c(av_gf[vkilled_tot>0, unique(id)], av_ps[V_killedstorm>0, unique(id)])
dist5<- c(av_gf[vkilled_tot>0 & vkilled_tot<=5, unique(id)], av_ps[V_killedstorm>0 & V_killedstorm<=5, unique(id)])
dist10<- c(av_gf[vkilled_tot>5 & vkilled_tot<=10, unique(id)], av_ps[V_killedstorm>5 & V_killedstorm<=10, unique(id)])
dist20<- c(av_gf[vkilled_tot>10 & vkilled_tot<=20, unique(id)], av_ps[V_killedstorm>10 & V_killedstorm<=20, unique(id)])
dist20plus<- c(av_gf[vkilled_tot>20, unique(id)], av_ps[V_killedstorm>20, unique(id)])









  

subsets <- c("all", "dist_0", "dist_all", "dist_low", "dist_high")
#for(subsetx in subsets){}
subsetx="all"
load(paste0("plots/plotobjs_", addinf1, "_", subsetx, ".Rdata"))
diffdt_1 <- diffdt
# p_dv1<- p_dv
# p_dvrem1<- p_dvrem
load(paste0("plots/plotobjs_", addinf2, "_", subsetx, ".Rdata"))
diffdt_2 <- diffdt
# p_dv2<- p_dv
# p_dvrem2<- p_dvrem
load(paste0("plots/plotobjs_", addinf3, "_", subsetx, ".Rdata"))
diffdt_3 <- diffdt
# 
# p_dv3<- p_dv
# p_dvrem3<- p_dvrem
######


diffdtx1 <- diffdt_1[subset==paste(subsetx), ]
diffdtx2 <- diffdt_2[subset==paste(subsetx), ]
diffdtx3 <- diffdt_3[subset==paste(subsetx), ]
nx <-  length(eval(parse(text =subsetx)))

#eval(parse(text =subsetx))
p_dv1<- ggplot()+
  geom_line(data=diffdtx1, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx1[year>1999], aes(x=year, y=v), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean volume (m3/ha)")

p_dvrem1<- ggplot()+
  geom_line(data=diffdtx1, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx1[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean harvested roundwood volume (m3/ha/a)")+
#geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
# annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 
#eval(parse(text =subsetx))



p_dv2<- ggplot()+
  geom_line(data=diffdtx2, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx2[year>1999], aes(x=year, y=v), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean volume (m3/ha)")

p_dvrem2<- ggplot()+
  geom_line(data=diffdtx2, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx2[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean harvested roundwood volume (m3/ha/a)")+
#geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
# annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 


p_dv3<- ggplot()+
  geom_line(data=diffdtx3, aes(x=year, y=v, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx3[year>1999], aes(x=year, y=v), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean volume (m3/ha)")

p_dvrem3<- ggplot()+
  geom_line(data=diffdtx3, aes(x=year, y=vrem, col=as.factor(run)), alpha=0.5)+
  geom_smooth(data=diffdtx3[year>2000], aes(x=year, y=vrem), col="darkgreen")+ 
  geom_hline(yintercept=0, col="red", lty=2)#+
#ggtitle("mean harvested roundwood volume (m3/ha/a)")+
#geom_label(x = 2050, y = 20, label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3)))
# annotate("label", x = 2070, y = 0.8*max(diffdtx$vrem), label = paste0("mean dif/a across\nall runs: ", round(diffdtx[year>2000, mean(vrem)],3))) 







ggarrange(p_dv1, p_dv2, p_dv3, p_dvrem1, p_dvrem2, p_dvrem3, ncol=3, nrow=2, common.legend = T)





