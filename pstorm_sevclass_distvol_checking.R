# NFI SEVERITY CLASSES & DAMAGED VOLUME
# checking connection btw nfi severity classes and directly disturbed volume
# to be used for impact modelling of wind disturbance module
# 29-11-23

library(data.table)
library(ggplot2)
av_ps<- fread("data/psdat_laststage_v0.1.csv") # post-storm invemtory processed data
setnames(av_ps, c("Storm_inv_severity", "V_killedstorm"), c("sevclass", "distvol"))

# subset vars of interest
# spec here dominant species of focus cohort
distintens <- av_ps[layer==1, .(id, spec, sevclass, distvol)]

# get initial volumes (stand-level) from some prebas run
# vols<- data.table(id=c(1:2616), initvol=apply(moutxx[,1,"V",,1], 1, sum, na.rm=T))
# fwrite(vols, file="data/standlvl_initvolumes_231129.csv") # save...
vols<- fread("data/standlvl_initvolumes_231129.csv") # ... and reload

setkey(vols, id)
setkey(distintens, id)
distintens <- distintens[vols[id<1682],]

distintens[, reldamvol:=distvol/initvol] #share of volume disturbed

# PLOTTING

# absolute distvol: boxplot
p_dvol_bp<- ggplot(data=distintens, aes(x=as.factor(sevclass), group=as.factor(sevclass), y=distvol))+
  geom_boxplot()+
  xlab("NFI severity class")+
  ylab("damaged volume (m3)")+
  ggtitle("Damaged volume (absolute values)")

# absolute distvol: density plot
p_dvol_dp<-ggplot(data=distintens[sevclass>0,], aes(fill=as.factor(sevclass), group=as.factor(sevclass), x=distvol))+
  geom_density(alpha=0.5)+
  ylab("density")+
  xlab("damaged volume (m3)")+
  theme(legend.position = "none")

# share of disturbed vol: boxplot
p_reldvol_bp <- ggplot(data=distintens, aes(x=as.factor(sevclass), group=as.factor(sevclass), y=reldamvol))+
  geom_boxplot()+
  ylab("NFI severity class")+
  xlab("share of damaged volume")+
  ggtitle("Share of volume damaged")


# share of disturbed vol: density plot
p_reldvol_dp <- ggplot(data=distintens[sevclass>0,], aes(fill=as.factor(sevclass), group=as.factor(sevclass), x=reldamvol))+
  geom_density(alpha=0.5)+  
  ylab("density")+
  xlab("share of damaged volume")+
  theme(legend.position = "none")

library(ggpubr)
p_all<- ggarrange(p_dvol_bp, p_reldvol_bp, p_dvol_dp, p_reldvol_dp, common.legend = T, legend = "bottom")

ggsave(p_all, file="plots/pstorm_sevclass_dvoloverview.pdf", width=16*0.7, height=9*0.7)


# summary table

setkey(distintens, sevclass) # for ordering

distvol_mean <- distintens[,mean(distvol), by=sevclass]$V1
distvol_median <- distintens[,median(distvol), by=sevclass]$V1
distvol_min <- distintens[,range(distvol)[1], by=sevclass]$V1
distvol_max <- distintens[,range(distvol)[2], by=sevclass]$V1

reldamvol_mean <- distintens[,mean(reldamvol), by=sevclass]$V1
reldamvol_median <- distintens[,median(reldamvol), by=sevclass]$V1
reldamvol_min <- distintens[,range(reldamvol)[1], by=sevclass]$V1
reldamvol_max <- distintens[,range(reldamvol)[2], by=sevclass]$V1


dintens_summary <- data.table(sevclass=0:3, distvol_mean=round(distvol_mean,1), distvol_median=round(distvol_median), distvol_min=distvol_min, distvol_max=distvol_max, reldamvol_mean=round(reldamvol_mean,3), reldamvol_median=round(reldamvol_median,3), reldamvol_min=round(reldamvol_min,3), reldamvol_max=round(reldamvol_max,2))


dintens_summary[, totdamvol_share:=round(distintens[, sum(distvol), by=sevclass]$V1/distintens[, sum(distvol)],2)]
dintens_summary[, plot_n:=distintens[, table(sevclass)]]
dintens_summary[, plot_share:=distintens[, round(table(sevclass)/nrow(distintens),3)]]

fwrite(dintens_summary, file="data/pstorm_sevclass_dvol_tab.csv")


distintens[, round(table(sevclass)/nrow(distintens),3)]

distintens[,mean(reldamvol), by=sevclass]
distintens[,median(reldamvol), by=sevclass]
#distintens[,sd(reldamvol), by=sevclass]
distintens[,range(reldamvol)[1], by=sevclass]
distintens[,range(reldamvol)[2], by=sevclass]




