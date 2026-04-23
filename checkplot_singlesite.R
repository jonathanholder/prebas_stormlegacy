library(data.table)
library(ggplot2)
library(ggpubr)
#distx <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-2" # mgmt regime:
# "reg.none1-3" = default management starting in yos 4 (i.e. after disturbance)
#runs <- 19:20 # runs, integer vector
addinf1 <- "_salvlog.v1.1"#"_fxba2_nodistrerun"
regrowfact <- 0.5
distx1=1






#
runx=2
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

siteorderxx[1:100,3]%in%sites_harvprio_10m3


moutxx[sites_harvprio_10m3, 2:3, 30, 1, 1]
sum(moutxx[sites_harvprio_10m3, 3, 30, 1, 1]==0)



length(sites_harvprio_10m3)


mout<- moutxx
nSites <- dim(mout)[1]
trun <- pout


mout[2399,1:5, "V", , 1]

mout[2399, 1:5, "D", ,1]
mout[2399, 1:5, "H", ,1]
mout[2399, 1:5, "age", ,1]


which(siteorderxx[,1]==2399)




mout_avg <- data.table(year=rep(1:100, 4), spec=rep(c("total","pine", "spruce", "birch"), each=100))
for(y in 1:100){
  # Volume
  mout_avg[year==y & spec=="total", v:=sum(mout[,y,"V",,1], na.rm=T)/nSites]
  pine<- which(mout[,1,"species",,1]==1 & mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  mout_avg[year==y & spec=="pine", v:=sum(mout[,y,"V",,1][pine])/nSites]
  spruce<- which(mout[,1,"species",,1]==2 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="spruce", v:=sum(mout[,y,"V",,1][spruce])/nSites]
  birch<- which(mout[,1,"species",,1]==3 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
  mout_avg[year==y & spec=="birch", v:=sum(mout[,y,"V",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", gg:=sum(mout[,y,"grossGrowth",,1], na.rm=T)/nSites]
  mout_avg[year==y & spec=="pine", gg:=sum(mout[,y,"grossGrowth",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", gg:=sum(mout[,y,"grossGrowth",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", gg:=sum(mout[,y,"grossGrowth",,1][birch])/nSites]
  
  # gross growth  
  mout_avg[year==y & spec=="total", mort:=sum(mout[,y,"Vmort",,1], na.rm=T)/nSites]
  mout_avg[year==y & spec=="pine", mort:=sum(mout[,y,"Vmort",,1][pine])/nSites]
  mout_avg[year==y & spec=="spruce", mort:=sum(mout[,y,"Vmort",,1][spruce])/nSites]
  mout_avg[year==y & spec=="birch", mort:=sum(mout[,y,"Vmort",,1][birch])/nSites]
  
  # age (take with a pinch of salt!)
  balarger0<- which(mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
  
  mout_avg[year==y & spec=="total", age:=mean(mout[,y,"age",,1][balarger0], na.rm=T)]
  mout_avg[year==y & spec=="pine", age:=mean(mout[,y,"age",,1][pine])]
  mout_avg[year==y & spec=="spruce", age:=mean(mout[,y,"age",,1][spruce])]
  mout_avg[year==y & spec=="birch", age:=mean(mout[,y,"age",,1][birch])]
  
  mout_avg[year==y & spec=="total", remv:=sum(mout[,y,"VroundWood",,1][balarger0], na.rm=T)]
  mout_avg[year==y & spec=="pine", remv:=sum(mout[,y,"VroundWood",,1][pine])]
  mout_avg[year==y & spec=="spruce", remv:=sum(mout[,y,"VroundWood",,1][spruce])]
  mout_avg[year==y & spec=="birch", remv:=sum(mout[,y,"VroundWood",,1][birch])]
  
}





#varNames
#mout_avg

#mout_avg <- mout_avg_noharv_norescollect


pv <- ggplot(data=mout_avg, aes(x=year, y=v, col=spec))+
  geom_line()+
  ggtitle("Volume")+
  ylim(0, 500)

pmort <- ggplot(data=mout_avg, aes(x=year, y=mort, col=spec))+
  geom_line()+
  ggtitle("Mortality")

pgg <- ggplot(data=mout_avg, aes(x=year, y=gg, col=spec))+
  geom_line()+
  ggtitle("Gross growth")#+
#ylim(0,7)

page <- ggplot(data=mout_avg, aes(x=year, y=age, col=spec))+
  geom_line()+
  ggtitle("age")+
  ylim(0, 80)

prem1 <- ggplot(data=mout_avg, aes(x=year, y=remv, col=spec))+
  geom_line()+
  ggtitle("removals")

prem2 <- ggplot(data=mout_avg, aes(x=year, y=remv, col=spec))+
  geom_smooth()+ 
  geom_line()+
  ggtitle("removals")


pharv <- ggplot()+
  geom_line(data=data.table(trun$HarvLim), aes(x=1998:2097, y=V1, col="harvest limit"))+
  geom_line(data=data.table(trun$totHarv), aes(x=1998:2097, y=V1, col="realised harvests"))+
  ggtitle("total harvests")



pall<- ggarrange(pv, pmort, pgg, page, prem2, pharv, ncol=3, nrow=2, common.legend = T)
pall

av_ps[V_killedstorm>30, id]
plot_site(980)

#ggsave(pall, file="plots/prebrun_nomgmt_nodist_demo.pdf", width=16, height=9)
ggsave(pall, file="plots/prebrun_fxso_dist0_run1_overv.pdf", width=16, height=9)
