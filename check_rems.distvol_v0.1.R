av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

runx=5
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

## checking single run / individual site
runx=5
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))

mout<- pout$multiOut
sx <- 38
plot_site(sx)
mout[sx,,"V",,1]
mout[sx,,"N",,1]
mout[sx,,37,,1]
# ok, distthin is harvested!

# total dist removals:
sum(mout[, 3, 37,,1])*pout$areas[1]/0.9/1e6

nSites <- dim(mout)[1]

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
mout_avg[year==3 & spec=="total", remv]
mout_avg[year==3, .(spec, remv*pout$areas[1]/1e6)]
mout_avg[year==3 & spec=="pine", remv]/mout_avg[year==3 & spec=="total", remv]
mout_avg[year==3 & spec=="spruce", remv]/mout_avg[year==3 & spec=="total", remv]
mout_avg[year==3 & spec=="birch", remv]/mout_avg[year==3 & spec=="total", remv]

# susanne: 
80/202 #pine
111/202 # spruce
11/202 # birch


pout$thinning[2399,,]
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
  geom_line(data=data.table(pout$HarvLim), aes(x=1998:2097, y=V1, col="harvest limit"))+
  geom_line(data=data.table(pout$totHarv), aes(x=1998:2097, y=V1, col="realised harvests"))+
  ggtitle("total harvests")



pall<- ggarrange(pv, pmort, pgg, page, prem2, pharv, ncol=3, nrow=2, common.legend = T)
pall

av_ps[V_killedstorm>30, id]
plot_site(980)

#ggsave(pall, file="plots/prebrun_nomgmt_nodist_demo.pdf", width=16, height=9)
ggsave(pall, file="plots/prebrun_nomgmt_dist_norescollect_demo.pdf", width=16, height=9)
