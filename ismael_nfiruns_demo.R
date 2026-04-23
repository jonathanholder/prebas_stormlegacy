rm(list = ls())
library(Rprebasso)
library(ggplot2)
library(dplyr)
library(data.table)
library(ggpubr)

#### Select NFI file, and data of height to run PREBAS
dataHeight <- read.csv('GaliciaNFI432-DominantSpecie.csv')
dataHeight<-dataHeight[,-1]
#Select dominant specie
#dominantSpecieH <- 21#Psylvestris
#dominantSpecieH <- 22#PUncinata
#dominantSpecieH <- 23#Ppinea
#dominantSpecieH <- 24#Phalepensis
#dominantSpecieH <- 25#Pnigra
#dominantSpecieH <- 26#Ppinaster
#dominantSpecieH <- 28#Pradiata
#dominantSpecieH <-71 #Fagus sylvatica
#dominantSpecieH <-45 #Quercus iles
#dominantSpecieH <-46 #Querqus suber
#dominantSpecieH <- c(45,46)#Qilex + Qsuber
#dominantSpecieH <- c(22,23,24,25,26,28)#several Pinus
dominantSpecieH <- 61 #Eucalyptus globulus


sP <- 6 # pisy=1, silver birch=3, fasy=4, pipi=5, eugl=6, , 11= Q.ilex Spain  #colnames(pCROB)
varpPRELES<-pPRELESeugl
plotpath<-'./outputs/Euc12yearGood/'
dir.create(plotpath)
###########
###########  Selectin subsets of data
###########
#dataHeight$Sp

inData <- subset(dataHeight,Sp == dominantSpecieH) ## Select the Spp
inData2 <- subset(dataHeight,Sp == dominantSpecieH) 

#Select the data for the subsets
inData$criterium1 <- inData$NFI3Ht - inData$NFI2Ht
inData$criterium2 <- inData$NFI3Dn - inData$NFI2Dn
inData$criterium3 <- inData$NFI3G - inData$NFI2G
inData <- subset(inData, criterium1 > 0)
inData <- subset(inData, criterium2 > 0)
inData2$criterium1 <- inData2$Ht - inData2$NFI3Ht
inData2$criterium2 <- inData2$Dn - inData2$NFI3Dn
inData2$criterium3 <- inData2$G - inData2$NFI3G

inData2 <- subset(inData2, criterium1 > 0)
inData2 <- subset(inData2, criterium2 > 0)
nSites <- nrow(inData)
nSites2 <- nrow(inData2)

##########

x<-read.csv(paste("./Weather_PRELES_CO2/",inData$ClimID[1],'.csv',sep = ''))
nyr<-floor(nrow(x)/365)
colnnum=nrow(x)
rm(x)
PARentire=matrix(0,nSites,colnnum)
TAirentire=matrix(0,nSites,colnnum)
Precipentire=matrix(0,nSites,colnnum)
VPDentire=matrix(0,nSites,colnnum)
CO2entire=matrix(0,nSites,colnnum)

for (i in 1:nSites) { #weather inputs for the selected plot_id in the filtering above
  weather<-read.csv(paste("./Weather_PRELES_CO2/",inData$ClimID[i],'.csv',sep = ''))
  P<-matrix(weather$PAR,nrow = 1)
  T<-matrix(weather$TAir,nrow = 1)
  Pr<-matrix(weather$Precip,nrow=1)
  V<-matrix(weather$VPD,nrow = 1)
  C<-matrix(weather$CO2,nrow=1)
  PARentire[i,]=P
  TAirentire[i,]=T
  Precipentire[i,]=Pr
  VPDentire[i,]=V
  CO2entire[i,]=C
  rm(weather,P,T,Pr,V,C)
}
rm(i,colnnum)

nyr <- 12
nyrNFI3 <- 10 #years between NFI2 and 3
nyrFinal <- nyrNFI3+nyr

PAR<-PARentire[,1:(365*nyr)]
TAir<-TAirentire[,1:(365*nyr)]
VPD<-VPDentire[,1:(365*nyr)]
Precip<-Precipentire[,1:(365*nyr)]
CO2<-CO2entire[,1:(365*nyr)]

PAR2<-PARentire[,(365*nyrNFI3):(365*nyrFinal)]#years for the third inventory (10*365)
TAir2<-TAirentire[,(365*nyrNFI3):(365*nyrFinal)]
VPD2<-VPDentire[,(365*nyrNFI3):(365*nyrFinal)]
Precip2<-Precipentire[,(365*nyrNFI3):(365*nyrFinal)]
CO22<-CO2entire[,(365*nyrNFI3):(365*nyrFinal)]

ClimetID<-c(1:length(inData$ClimID))
ClimetID2<-c(1:length(inData2$ClimID))

PAR<-PAR[ClimetID,]
TAir<-TAir[ClimetID,]
VPD<-VPD[ClimetID,]
Precip<-Precip[ClimetID,]
CO2<-CO2[ClimetID,]

PAR2<-PAR2[ClimetID,]
TAir2<-TAir2[ClimetID,]
VPD2<-VPD2[ClimetID,]
Precip2<-Precip2[ClimetID,]
CO22<-CO22[ClimetID,]

rm(PARentire,TAirentire,VPDentire,Precipentire,CO2entire)

siteInfo<- data.frame(siteID=c(1:nrow(inData)),
                      climID=1:nSites,
                      siteType=sample(c(1,3,5),nSites,replace = TRUE), 
                      SWinit=rep(200,nSites), 
                      CWinit=rep(0,nSites),
                      SOGinit=rep(0,nSites),
                      Sinit =rep(10,nSites),
                      nLayers =rep(1,nSites),
                      nSpecies=rep(1,nSites),
                      Dsoil=rep(413,nSites),
                      FC=rep(0.450,nSites),
                      WP=rep(0.118,nSites)
)

densityOption<-inData$NFI2Density

maxNlayers<-1
multiInitVar <- array(0,dim=c(nSites,7,maxNlayers))
multiInitVar[,1,1]<-  sP
multiInitVar[,2,1]<-  10#c(5,7,10) #Age
multiInitVar[,3,1]<-  inData$NFI2Ht#c(1.5,1.5,1.5 )#H
multiInitVar[,4,1]<-  inData$NFI2Dn#c(0.5,0.5,0.5)#DBH
multiInitVar[,5,1]<-  inData$NFI2G#BA
multiInitVar[,6,1]<-  NA#c(0.2,0.2,0.2)#Hbc
#multiInitVar[,6,1]<-  12
multiInitVar[,7,1]<-  NA#c(0.01,0.01,0.01) 

#pCROB1<-pCROB
#pCROB1['kRein',5]<-700 #this is about mortality is related to stand density index SDI.
nyears<-floor(ncol(PAR)/365)
initPrebas <- InitMultiSite(nYearsMS = rep(nyears,nSites),
                            siteInfo=as.matrix(siteInfo),
                            pCROBAS = pCROB,  #to change to pCROB1 if I made changes in kRein or other
                            pPRELES = varpPRELES,
                            defaultThin=0.,
                            ClCut = 0.,
                            multiInitVar = multiInitVar,
                            PAR = PAR,
                            TAir= TAir,
                            VPD= VPD,
                            Precip= Precip,
                            CO2= CO2)

output<- multiPrebas(initPrebas)$multiOut
pldata<-data.table(
  siteID=rep(siteInfo[,1],each=nyears),
  A=as.vector(t(output[,,7,1,1])),
  H=as.vector(t(output[,,11,1,1])),
  D=as.vector(t(output[,,12,1,1])),
  B=as.vector(t(output[,,13,1,1])),
  V=as.vector(t(output[,,30,1,1])),
  N=as.vector(t(output[,,17,1,1]))
)                              

pldata$siteID<-as.factor(pldata$siteID)

###from here data from NFI3

siteInfo2<- data.frame(siteID=c(1:nrow(inData)),
                       climID=1:nSites,
                       siteType=sample(c(1,3,5),nSites,replace = TRUE), 
                       SWinit=rep(200,nSites), 
                       CWinit=rep(0,nSites),
                       SOGinit=rep(0,nSites),
                       Sinit =rep(10,nSites),
                       nLayers =rep(1,nSites),
                       nSpecies=rep(1,nSites),
                       Dsoil=rep(413,nSites),
                       FC=rep(0.450,nSites),
                       WP=rep(0.118,nSites)
)
densityOption2<-inData$NFI3Density
maxNlayers<-1
multiInitVar2 <- array(0,dim=c(nSites,7,maxNlayers))
multiInitVar2[,1,1]<-  sP#4#c(2,2,2) #species fasy, 1=pisy
multiInitVar2[,2,1]<-  10#c(5,7,10) #Age
multiInitVar2[,3,1]<-  inData$NFI3Ht#c(1.5,1.5,1.5 )#H
multiInitVar2[,4,1]<-  inData$NFI3Dn#c(0.5,0.5,0.5)#DBH
multiInitVar2[,5,1]<-  inData$NFI3G#BA
multiInitVar2[,6,1]<-  NA#c(0.2,0.2,0.2)#Hbc
multiInitVar2[,7,1]<-  NA#c(0.01,0.01,0.01) 

nyears2<-floor(ncol(PAR2)/365)
initPrebas2 <- InitMultiSite(nYearsMS = rep(nyears2,nSites),
                             siteInfo=as.matrix(siteInfo2),
                             pCROBAS = pCROB, #to change to pCROB1 if I made changes in kRein or other
                             pPRELES = varpPRELES,
                             defaultThin=0.,
                             ClCut = 0.,
                             multiInitVar = multiInitVar2,
                             PAR = PAR2,
                             TAir= TAir2,
                             VPD= VPD2,
                             Precip= Precip2,
                             CO2= CO22)

output2<- multiPrebas(initPrebas2)$multiOut
pldata2<-data.table(
  siteID=rep(siteInfo[,1],each=nyears2),
  A=as.vector(t(output2[,,7,1,1])),
  H=as.vector(t(output2[,,11,1,1])),
  D=as.vector(t(output2[,,12,1,1])),
  B=as.vector(t(output2[,,13,1,1])),
  V=as.vector(t(output2[,,30,1,1])),
  N=as.vector(t(output2[,,17,1,1]))
)                              
pldata2$siteID<-as.factor(pldata2$siteID)

###### Plot data
#Initial year is 1989 (NFI2) +11 years NFI3 + 14 years NFI4
#items<-c("NFI3" = "black", "NFI4" = "red")
#BA check
a=1
#b=1
BAmodel<-0
BAmeas<-0
#BAmodelb<-0
#BAmeasb<-0
numyear<-c(21)#,34)
for (i in 1:nrow(inData)) {
  BAmodel[a]<-pldata$B[which(pldata$siteID==i&pldata$A==numyear[1])]
  BAmeas[a]<-inData$NFI3G[i]
  a=a+1
  #BAmodelb[b]<-pldata$B[which(pldata$siteID==i&pldata$A==numyear[2])]
  #BAmeasb[b]<-inData$G[i]
  #b=b+1
}
intercept<-0
mod_intercept_1 <- lm(I(BAmodel - intercept) ~ 0 + BAmeas)
summary(mod_intercept_1)
plotplotBA<-data.frame(
  measured = BAmeas,
  modeled = BAmodel#,
  #measuredb = BAmeasb,
  #modeledb = BAmodelb
)

plotBA<-ggplot(plotplotBA)+
  geom_point(aes(x=measured ,y=modeled,color="B"))+
  #geom_point(aes(x=measuredb ,y=modeledb,color='NFI4'))+
  geom_abline(intercept=0, slope=1)+
  theme(legend.position=c(.92, .7))+
  labs(color = "B") +
  scale_color_manual(label = "B", values = "green")


#Ht Check
a=1
#b=1
Htmodel<-0
Htmeas<-0
#Htmodelb<-0
#Htmeasb<-0
numyear<-c(21)#,34)
for (i in 1:nrow(inData)) {
  Htmodel[a]<-pldata$H[which(pldata$siteID==i&pldata$A==numyear[1])]
  Htmeas[a]<-inData$NFI3Ht[i]
  a=a+1
  #Htmodelb[b]<-pldata$H[which(pldata$siteID==i&pldata$A==numyear[2])]
  #Htmeasb[b]<-inData$Ht[i]
  #b=b+1
}
intercept<-0
mod_intercept_1 <- lm(I(Htmodel - intercept) ~ 0 + Htmeas)
summary(mod_intercept_1)
plotplotHt<-data.frame(
  measured = Htmeas,
  modeled = Htmodel#,
  #measuredb = Htmeasb,
  #modeledb = Htmodelb
)
plotHt<-ggplot(plotplotHt)+
  geom_point(aes(x=measured ,y=modeled,color='H'))+
  #geom_point(aes(x=measuredb ,y=modeledb,color='NFI4'))+
  geom_abline(intercept=0, slope=1)+
  theme(legend.position=c(.92, .7))+
  labs(color = "H") +
  scale_color_manual(label ="H", values = "black")

#D check
a=1
#b=1
Dmodel<-0
Dmeas<-0
#Dmodelb<-0
#Dmeasb<-0
numyear<-c(21)#,34)
for (i in 1:nrow(inData)) {
  Dmodel[a]<-pldata$D[which(pldata$siteID==i&pldata$A==numyear[1])]
  Dmeas[a]<-inData$NFI3Dn[i]
  a=a+1
  #Dmodelb[b]<-pldata$D[which(pldata$siteID==i&pldata$A==numyear[2])]
  #Dmeasb[b]<-inData$Dn[i]
  #b=b+1
}
intercept<-0
mod_intercept_1 <- lm(I(Dmodel - intercept) ~ 0 + Dmeas)
summary(mod_intercept_1)
plotplotDn<-data.frame(
  measured = Dmeas,
  modeled = Dmodel#,
  #measuredb = Dmeasb,
  #modeledb = Dmodelb
)
plotDN<-ggplot(plotplotDn)+
  geom_point(aes(x=measured ,y=modeled,color='D'))+
  #geom_point(aes(x=measuredb ,y=modeledb,color='NFI4'))+
  #theme(legend.position="none")+
  geom_abline(intercept=0, slope=1)+
  theme(legend.position=c(.92, .7))+
  labs(color = "D") +
  scale_color_manual(label = "D", values = 'blue')

pH<-ggplot()+
  geom_line(data = pldata,aes(x=A,y=H,color=siteID))+
  theme(legend.position="none")
pB<-ggplot()+
  geom_line(data = pldata,aes(x=A,y=B,color=siteID))+
  theme(legend.position="none")
pD<-ggplot()+
  geom_line(data = pldata,aes(x=A,y=D,color=siteID))+
  theme(legend.position="none")
pN<-ggplot()+
  geom_line(data = pldata,aes(x=A,y=N,color=siteID))+
  theme(legend.position="none")
All<-ggarrange(pH,pB,pD,pN,legend = NULL,common.legend = F)+ theme(legend.position="none")
###Now we have plots for the first simulation 
#below the second simulation

###### Plot data second simulation
#Initial year is 1989 (NFI2) +11 years NFI3 + 14 years NFI4

#BA check
a=1
BAmodel2<-0
BAmeas2<-0
numyear<-c(22)
for (i in 1:nrow(inData)) {
  BAmodel2[a]<-pldata2$B[which(pldata2$siteID==i&pldata2$A==numyear[1])]
  BAmeas2[a]<-inData$G[i]
  a=a+1
}
intercept<-0
mod_intercept_1 <- lm(I(BAmodel2 - intercept) ~ 0 + BAmeas2)
summary(mod_intercept_1)
plotplotBA2<-data.frame(
  measured2 = BAmeas2,
  modeled2 = BAmodel2
)
plotBA2<-ggplot()+
  geom_point(data = plotplotBA2,aes(x=measured2 ,y=modeled2),color='black')+
  theme(legend.position="none")+
  geom_abline(intercept=0, slope=1)

# Ht Check
b=1
Htmodel2<-0
Htmeas2<-0
numyear<-c(22)
for (i in 1:nrow(inData)) {
  Htmodel2[b]<-pldata2$H[which(pldata2$siteID==i&pldata2$A==numyear[1])]
  Htmeas2[b]<-inData$Ht[i]
  b=b+1
}
intercept<-0
mod_intercept_1 <- lm(I(Htmodel2 - intercept) ~ 0 + Htmeas2)
summary(mod_intercept_1)
plotplotHt2<-data.frame(
  measured2 = Htmeas2,
  modeled2 = Htmodel2
)
plotHt2<-ggplot()+
  geom_point(data = plotplotHt2,aes(x=measured2 ,y=modeled2),color='black')+
  theme(legend.position="none")+
  geom_abline(intercept=0, slope=1)

#D check
c=1
Dmodel2<-0
Dmeas2<-0
numyear<-c(22)
for (i in 1:nrow(inData)) {
  Dmodel2[c]<-pldata2$D[which(pldata2$siteID==i&pldata2$A==numyear[1])]
  Dmeas2[c]<-inData$Dn[i]
  c=c+1
}
intercept<-0
mod_intercept_1 <- lm(I(Dmodel2 - intercept) ~ 0 + Dmeas2)
summary(mod_intercept_1)
plotplotDn2<-data.frame(
  measured2 = Dmeas,
  modeled2 = Dmodel2
)
plotDN2<-ggplot()+
  geom_point(data = plotplotDn2,aes(x=measured2 ,y=modeled2),color='black')+
  theme(legend.position="none")+
  geom_abline(intercept=0, slope=1)



pH2<-ggplot()+
  geom_line(data = pldata2,aes(x=A,y=H,color=siteID))+
  theme(legend.position="none")
pB2<-ggplot()+
  geom_line(data = pldata2,aes(x=A,y=B,color=siteID))+
  theme(legend.position="none")
pD2<-ggplot()+
  geom_line(data = pldata2,aes(x=A,y=D,color=siteID))+
  theme(legend.position="none")
pN2<-ggplot()+
  geom_line(data = pldata2,aes(x=A,y=N,color=siteID))+
  theme(legend.position="none")
All2<-ggarrange(pH2,pB2,pD2,pN2,legend = NULL,common.legend = F)+ theme(legend.position="none")

#Gmodelled<-ggarrange(plotHt,plotDN,plotBA, legend="bottom", common.legend = TRUE)+ 
#          theme(legend.position="bottom")+
#          labs(color = "Legend")+
#          scale_color_manual(labels = c('H','D','G'), values = c('black','blue','green'))

H <- get_legend(plotHt)
D <- get_legend(plotDN)
B <- get_legend(plotBA)
legends <- ggarrange(H, D, B,nrow=3)

sumplot <- ggarrange(plotHt,plotDN,plotBA, nrow = 2, ncol = 2,legend="none", common.legend = TRUE)
Gmodelled <- ggarrange(sumplot, legends,legend="bottom", widths = c(0.95, 0.05))#+theme(legend.position="bottom")


H2 <- get_legend(plotHt2)
D2 <- get_legend(plotDN2)
B2 <- get_legend(plotBA2)
legends2 <- ggarrange(H2, D2, B2,nrow=3)

sumplot2 <- ggarrange(plotHt2,plotDN2,plotBA2, nrow = 2, ncol = 2,legend="none", common.legend = TRUE)
Gmodelled2 <- ggarrange(sumplot2, legends2,legend="bottom", widths = c(0.95, 0.05))#+theme(legend.position="bottom")


plotHt
plotDN
plotBA
All
Gmodelled

plotHt2
plotDN2
plotBA2
All2
Gmodelled2


#Save the new all  plots
ggsave(filename = 'NFI3-NFI2-voer0.png',
       plot=Gmodelled,
       path = plotpath )
#width = 30,
#height = 30,
#dpi=800,
#units = 'cm')

ggsave(filename = 'NFI4-NFI3-voer0.png',
       plot=Gmodelled2,
       path = plotpath )
#width = 30,
#height = 30,
#dpi=800,
#units = 'cm')


### Save data and plots

var1 <- Htmeas#c(Htmeas,Htmeasb)#
var2 <- Htmodel#c(Htmodel,Htmodelb)#
var3 <- Dmeas#c(Dmeas,Dmeasb)#
var4 <- Dmodel#c(Dmodel,Dmodelb)#
var5 <- BAmeas#c(BAmeas,BAmeasb)#
var6 <- BAmodel#c(BAmodel,BAmodelb)#

datostocheck<-data.frame(
  Htmeasured = var1,
  Htmodeled = var2,
  Dnmeasured = var3,
  Dnmodeled = var4,
  BAmeasured = var5,
  BAmodeled = var6
)
datostocheck2<-data.frame(
  Htmeasured2 = Htmeas2,
  Htmodeled2 = Htmodel2,
  Dnmeasured2 = Dmeas2,
  Dnmodeled2 = Dmodel2,
  BAmeasured2 = BAmeas2,
  BAmodeled2 = BAmodel2
)

write.csv(pldata,paste(plotpath,'pldata.csv',sep = ''))
write.csv(datostocheck,paste(plotpath,'measvsmodel.csv',sep = ''))
write.csv(pldata2,paste(plotpath,'pldata2.csv',sep = ''))
write.csv(datostocheck2,paste(plotpath,'measvsmodel2.csv',sep = ''))
ggsave(filename = 'OutputPREBAS.png',
       plot=All,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)
ggsave(filename = 'OutputPREBAS2.png',
       plot=All2,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)

ggsave(filename = 'Height.png',
       plot=plotHt,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)
ggsave(filename = 'Diameter.png',
       plot=plotDN,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)
ggsave(filename = 'BA.png',
       plot=plotBA,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)

ggsave(filename = 'Height2.png',
       plot=plotHt2,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)
ggsave(filename = 'Diameter2.png',
       plot=plotDN2,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)
ggsave(filename = 'BA2.png',
       plot=plotBA2,
       path = plotpath,
       width = 30,
       height = 30,
       dpi=800,
       units = 'cm'
)

#### Checking function hist() can be very helpfull

pValues <- c(-1.067271, -0.017684, 0.07708, -0.619978, 0.045046)
HcNFI2 <- inData$NFI2Ht*exp(pValues[1]+pValues[2]*inData$NFI2Density/1000+ pValues[3]*log(inData$NFI2G)+pValues[4]*inData$NFI2Dn/inData$NFI2Ht +pValues[5]*inData$NFI2Ht)
#HcNFI3 <- H*exp(pValues[1]+pValues[2]*N_tot/1000+ pValues[3]*log(BA_tot)+pValues[4]*D/H +pValues[5]*H)
#HcNFI4 <- H*exp(pValues[1]+pValues[2]*N_tot/1000+ pValues[3]*log(BA_tot)+pValues[4]*D/H +pValues[5]*H)

min(HcNFI2)
max(HcNFI2)
median(HcNFI2)

prueba <- inData$NFI2Ht-HcNFI2
min(prueba)
max(prueba)
median(prueba)

hist(prueba,xlab = "Ht-Hc",main = "NFI2")
hist(inData$NFI2Ht)
hist(inData$Ht)
hist(inData$NFI3Ht)
#######
Hc<-min(H*exp(...),H*x)
x=0.9-0.95


A <- multiInitVar[,3,] - multiInitVar[,6,]
multiInitVar[,3,1] - multiInitVar[,6,1]

plot(inData$NFI2Dn,inData$NFI2Ht, xlab = expression('NFI'[2]~'D'), ylab = expression('NFI'[2]~'H'))
