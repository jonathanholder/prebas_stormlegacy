

source("r/functions.R")
source("r/functions_brosock.R")
load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_dynharv.runcoupletest_1re1ru_dharv0.9_mreactFALSE_run1.Rdata")
harvlimxx_d1 <- harvlimxx
moutxx_d1 <- moutxx
totharvxx_d1 <- totharvxx


# mdt_brosockinit<- mout_to_dt(1:44,moutxx_d1)
# 
# mdt_brosockinit[year==1, maxba:=max(BA), by=site]
# mdt_brosockinit[year==1, domlayer:=ifelse(BA==maxba & maxba>0, 1, 0)]
# mdt_brosockinit[year==1, domspec:=domlayer*species]
# mdt_brosockinit[year==1 & domspec!=0, hist(domspec)]
# 
# mdt_brosockinit[year==1, domspec:=max(domspec), by=site]
# 
# 
# 
# mdt_brosockinit[year==1, table(domspec)/6]/sum(mdt_brosockinit[year==1, table(domspec)/6][2:4])
# 
# 
# 
# 
# mdt_brosockinit[year==1, table(domspec)]
# mdt_brosockinit[year==1, specpresent_tf:=ifelse(BA>0, 1, 0)]
# mdt_brosockinit[year==1, specpresent:=specpresent_tf*species]
# 
# mdt_brosockinit[year==1 & BA>0, table(specpresent, domspec)]
# 
# mdt_brosockinit[year==1, specpresent]
# 
# mdt_brosockinit[year==1, sum(BA)]
# mdt_brosockinit[year==1 & domlayer==1, sum(BA)]
# 
# mdt_brosockinit[year==1 & site==42, ]
# 
# 





load("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_dynharv.runcoupletest_1re1ru_dharv0.9_mreactFALSE_run1.Rdata")
harvlimxx_d0 <- harvlimxx
moutxx_d0 <- moutxx
totharvxx_d0 <- totharvxx


plot(totharvxx_d0, col="blue", pch=3)
points(totharvxx_d1, col="red", pch=1)
lines(harvlimxx_d0[,1], col="blue")
lines(harvlimxx_d1[,1], col="red", lty=2)
#points(pout$totHarv, col="blue", pch=3)
#points(harvlim_1991.2090[8:100]*1000, col="red", pch=5)




mdt_x1<- mout_to_dt(1:44,pout$multiOut)



mdt_x1<- mout_to_dt(1:44,pout$multiOut)
setnames(mdt_x1, "grossGrowth/bb BA disturbed", "gg")
names(mdt_x1)
mout<- pout$multiOut



## HARVEST LIMIT, REALISED HARVESTS ETC

plot(pout$totHarv, col="blue", pch=3)
lines(pout$HarvLim[,1])
#points(pout$totHarv, col="blue", pch=3)
points(harvlim_1991.2090[8:100]*1000, col="red", pch=5)

harvareas <- data.table(area=c(pout$cutAreas[,2], pout$cutAreas[,4], pout$cutAreas[,6]), year=rep(1:100,3), mgmt=c(rep(c("cc", "tending", "firstthin"), each=100)))
harvareas
ggplot(harvareas, aes(x=year, y=area, col=mgmt))+
  geom_line()

harvlim_1991.2090[8:100]/1000
pout$totHarv/1e6
pout$HarvLim[,1]/1e6




### OVERVIEW

plot(mdt_x1[, sum(V)/2616, by=year], main="V")
plot(mdt_x1[, sum(VroundWood)/2616, by=year], main="Vroundwood")
plot(mdt_x1[, sum(BA)/2616, by=year], main="BA")

## weather/ets/p0
plot(mdt_x1[, sum(ETS)/2616/6, by=year], main="ETS")
plot(mdt_x1[, sum(P0)/2616/6, by=year], main="P0")
plot(mdt_x1[layer==1, mean(P0), by=year], main="P0")
plot(mdt_x1[site==1 & layer==1, P0], main="P0 plotlevel")
plot(pout$P0y[2,,1], main="P0 ($P0y, smoothed)")
plot(pout$P0y[2,,2], main="P0 ($P0y, smoothed)")

p0<- data.table(p0=c(pout$P0y[1,,1], pout$P0y[1,,2]), year=rep(1:100, 2), type=rep(c("raw", "smoothed"), each=100))
ggplot(p0, aes(x=year, y=p0, col=type))+
  geom_point()+
  geom_smooth()


plot(mdt_x1[, sum(Vmort)/2616, by=year])
plot(mdt_x1[, sum(gg)/2616, by=year])





dim(pout$P0y)
plot(pout$P0y[2,,1])
lines(pout$P0y[2,,2],col=2)
points(mdt_x1[site==1 & layer==1, P0], col="blue", pch=3)








mdt_x1[site==1700, P0]


plot(mdt_x1[site==1, sum(ETS)/6, by=year])
plot(mdt_x1[site==1, sum(P0)/6, by=year])



mdt_x1[site==1701, sum(ETS), by=.(layer, year)][1:100]
mdt_x1[year==1 &site==1, sum(P0), by=.(layer, year)]


ggplot(mdt_x1[year<21, sum(gg), by=.(site, year)], aes( x=V1))+
  geom_histogram()+
  facet_wrap(~year)
mdt_x1[, any(ETS==0)]



plot(mdt_x1[, sum(VroundWood)/2616, by=year]$V1/mdt_x1[, sum(gg)/2616, by=year]$V1)
plot(mdt_x1[, sum(VroundWood)/2616, by=year]$V1/(mdt_x1[, sum(gg)/2616, by=year]$V1-mdt_x1[, sum(Vmort)/2616, by=year]$V1))
plot(mdt_x1[, sum(VroundWood)/2616, by=year]$V1)

plot(pout$totHarv, col="blue", pch=3)
lines(pout$HarvLim[,1])
points(pout$totHarv, col="blue", pch=3)
points(harvlim_1991.2090[8:100]*1000, col="red", pch=5)

harvlim_1991.2090[8:100]/1000
pout$totHarv/1e6
pout$HarvLim[,1]/1e6






tair <- nwet$tair
par <- nwet$par
precip <- nwet$precip
vpd <- nwet$vpd
co2 <- nwet$co2



plot(pout$cutAreas[,2])


harvcheck<- mdt_x1[, sum(VroundWood)/2616, by=year]
setnames(harvcheck, "V1", "harv")
harvcheck[, gg:=mdt_x1[, sum(gg)/2616, by=year]$V1]
harvcheck[, mort:=mdt_x1[, sum(Vmort)/2616, by=year]$V1]

ggplot(data=harvcheck)+
  geom_line(aes(x=year, y=gg, col="gross growth"))+
  geom_line(aes(x=year, y=harv, col="harvests"))+
  geom_line(aes(x=year, y=mort, col="mortality"))





?prebas
pout$HarvLim


#pout_run1<- pout

fun(c(1,5,7,9))

fun <- function(x){
  
  res<- sum(pmax(x-5,0))
  return(res)
}

plot(pout$weather[1,1,,wvarx])

plot(apply(pout$weather[1,,,wvarx], 1, fun))


points(mdt_x1[layer==1&site==1, ETS], col="blue", pch=3)
#dim(pout$ETSy)
points(pout$ETSy[1,], col="red", pch=2)
points(pout$ETSy[2,], col="green", pch=7)



dim(pout$weather)
wvarx <- 2
plot(apply(pout$weather[1,,,wvarx], 1, mean))
points(apply(pout_run1$weather[1,,,wvarx], 1, mean), col="blue", pch=3)

mean(pout$weather[1,,,wvarx])
mean(pout_run1$weather[1,,,wvarx])



ggplot(data=data.table(year=1:100, tair=apply(pout$weather[1,,,wvarx], 1, mean)), aes(x=year, y=tair))+
  geom_smooth(method="lm")




plot(pout$weather[1,1,,wvarx])
points(pout$weather[1,20,,wvarx], col="green")
points(pout$weather[1,40,,wvarx], col="red")
plot(pout$weather[1,22,,wvarx])



dim(pout$fAPAR)
apply(pout$fAPAR[,], 1, mean)[22]

plot(colSums(pout$fAPAR)/2616)
apply(pout$weather[1,,,wvarx], 1, mean)[22]

initPrebas
harvlimx <-  harvlim_stat_dist
pout_dynharv<- regionPrebas(initPrebas, HarvLim=harvlimx)

save(initPrebas, harvlimx, file="init_dynharvdemo_v1.Rdata")
object.size(initPrebas)/1e6


pout_dynharv$HarvLim/1e6

harvlim_1991.2090/1000

plot(pout_dynharv$HarvLim[,1]/1e6, ylim=c(0,20))
plot(pout_dynharv$HarvLim[,1]/1e6)
plot(pout_dynharv$HarvLim[,1]/1e6)
plot(pout_dynharv$totHarv/1e6/2616*1200)




str(pout)
pout$HarvLim
plot(mdt_x1[, sum(VroundWood)/2616, by=year]$V1/mdt_x1[, sum(gg)/2616, by=year]$V1)
plot(mdt_x1[, sum(VroundWood)/2616, by=year]$V1/(mdt_x1[, sum(gg)/2616, by=year]$V1-mdt_x1[, sum(Vmort)/2616, by=year]$V1))
pout$HarvLim
library(ggplot2)
mort<- mdt_x1[, sum(Vmort), by=.(year, site)]

ggplot(data=mort[year<51], aes(x=V1))+
  geom_histogram()+
  facet_wrap(~year)


gg<- mdt_x1[, sum(gg), by=.(year, site)]

ggplot(data=gg[year<81], aes(x=V1))+
  geom_histogram()+
  facet_wrap(~year)


ggplot()+
  geom_line(data=mdt_x1[, sum(gg)/2616, by=year], aes(x=year, y=V1, col="grossgrowth"))+
  geom_line(data=mdt_x1[, sum(Vmort)/2616, by=year], aes(x=year, y=V1, col="mortality"))+
  geom_line(data=mdt_x1[, sum(VroundWood)/2616, by=year], aes(x=year, y=V1, col="harvests"))+
  geom_line(data=mdt_x1[, sum(VroundWood, Vmort)/2616, by=year], aes(x=year, y=V1, col="mort+harv"))



#pout_d1<- pout
pout_d0<- pout
