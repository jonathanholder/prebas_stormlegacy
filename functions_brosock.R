# setwd("/scratch/project_2000994/jholder/resonate_wp4")
# library(Rprebasso)
library(ggplot2)
library(data.table)
library(reshape2)
# library(readxl)
library(ggpubr)
library(plyr)

#source("r/functions.R") # plotting and summary functions

# mix <- 0.3
# load(paste0("data/prebasout/pout_full_dist0_pharv0_mgmt.reg.updt.full__bau_hist.rsmpl_salv.medium_admixtest3_",mix,"_run1.Rdata"))
# 
# 
# 
# 
# moutxy <- pout$multiOut
# sum(moutxy[,55,26:29,,1], na.rm=T)/2616/1000
# mout_nomortlit <- litter_from_mort_exclude(moutxy)
# sum(moutxy[,55,26:29,,1], na.rm=T)/2616/1000
# sum(mout_nomortlit[,55,26:29,,1], na.rm=T)/2616/1000
# 
# 
# mout_mortlit <- litter_from_mort(moutxy)
# sum(mout_mortlit[,55,26:29,,1], na.rm=T)/2616/1000
# sum(mout_mortlit[,55,26:29,,1], na.rm=T)/2616/1000 + sum(mout_nomortlit[,55,26:29,,1], na.rm=T)/2616/1000
# sum(moutxy[,55,26:29,,1], na.rm=T)/2616/1000
# 
# # checking
# 
# sum(moutxy[,55,26:29,,1], na.rm=T)/2616/1000
# mout_bfrootsx2 <- scale_birchfroots(moutxy)
# sum(moutxy[,55,26:29,,1], na.rm=T)/2616/1000
# sum(mout_bfrootsx2[,55,26:29,,1], na.rm=T)/2616/1000
# 
# sum(moutxy[,55,26,,1], na.rm=T)/2616/1000
# sum(mout_bfrootsx2[,55,26,,1], na.rm=T)/2616/1000
# sum(moutxy[,55,27,,1], na.rm=T)/2616/1000
# sum(mout_bfrootsx2[,55,27,,1], na.rm=T)/2616/1000
# 


# # site 3: birch layer with constant fol litter, tracing back to constand Lc and Ac --> forwarded to annikki
# moutxy[3,1,4,,1]
# 
# moutxy[3,,27,,1]
# moutxy[3,,33,,1]
# mout_bfrootsx2[3,40:50,27,,1]
# plot_site(3,moutxy)
# 
# 
# moutxy[3,,"D",,1]
# moutxy[3,1,"species",,1]
# moutxy[3,1,"sitetype",,1]
# 
# moutxy[3,,33,,1]
# moutxy[3,,"V",,1]
# 
# mout3<- moutxy[3,,,,]
# mout3[20:30,,2,1]
# moutxy
# 
# mout3[,"H",,1] - mout3[,"Hc_base",,1]
# save(mout3, file="multiOut_constant_Acdemo_annikki.Rdata")
# 

# 
# 
# 
# 
# 
# 
# 
# dim(mout_nomortlit)
# 
# sum(mout_nomortlit[,55,39,,1], na.rm=T)/2616/1000
# sum(moutxy[,55,"soilC",,1], na.rm=T)/2616/1000
# 
# 


litter_from_mort_exclude <- function(mout){
  # removes litter from mortality from prebsOutput$multiOut object's litter values
  # use to replace $multiOut in prebas output object, which can be used to run yasso to calculate non-mortality-derived soilC
  
  # #! attention: NaN if there's no remaining volume, i.e. harvest residues are lost in CCs, hence the ifelse
  #                       if vol is 0       keep litter (cc)   otherwise: reduce by share of mortality of growing stock
  mout[,,26,,1] <- ifelse(mout[,,30,,1]==0, mout[,,26,,1], mout[,,26,,1]-(mout[,,42,,1]/mout[,,30,,1])*mout[,,33,,1]) # foliage
  mout[,,27,,1] <- ifelse(mout[,,30,,1]==0, mout[,,27,,1], mout[,,27,,1]-(mout[,,42,,1]/mout[,,30,,1])*mout[,,25,,1]) # fine roots
  mout[,,28,,1]<- ifelse(mout[,,30,,1]==0, mout[,,28,,1], mout[,,28,,1]-(mout[,,42,,1]/mout[,,30,,1])*(mout[,,24,,1] + mout[,,32,,1]*0.83)) #fine woody litter (branches + 83% of coarse roots)
  mout[,,29,,1]<- ifelse(mout[,,30,,1]==0, mout[,,29,,1], mout[,,29,,1]-(mout[,,42,,1]/mout[,,30,,1])*(mout[,,31,,1] + mout[,,32,,1]*0.17)) #coarse woody litter (stem + 17% of coarse roots)
  #return(mout)
  mout2<- mout
  return(mout2)
}

litter_from_mort <- function(mout){
  # litter from mortality from prebsOutput$multiOut object
  # use to replace $multiOut in prebas output object, which can be used to run yasso to calculate mortality-derived soilC
  # #! attention: NaN if there's no remaining volume, i.e. harvest residues are lost in CCs, hence the ifelse
  mout[,,26,,1] <- ifelse(mout[,,30,,1]==0, 0, (mout[,,42,,1]/mout[,,30,,1])*mout[,,33,,1]) # foliage
  mout[,,27,,1] <- ifelse(mout[,,30,,1]==0, 0, (mout[,,42,,1]/mout[,,30,,1])*mout[,,25,,1]) # fine roots
  mout[,,28,,1]<- ifelse(mout[,,30,,1]==0, 0, (mout[,,42,,1]/mout[,,30,,1])*(mout[,,24,,1] + mout[,,32,,1]*0.83)) #fine woody litter (branches + 83% of coarse roots)
  mout[,,29,,1]<- ifelse(mout[,,30,,1]==0, 0, (mout[,,42,,1]/mout[,,30,,1])*(mout[,,31,,1] + mout[,,32,,1]*0.17)) #coarse woody litter (stem + 17% of coarse roots)
  return(mout)
}


scale_birchfroots <- function(mout, birchfinerootscaler=2){
  # multiplies birch fine root litter by birchfinerootscaler
  t <- setDT(adply(mout[,1,4,,1], c(1,2) ) )
  #t[site==2,]
  setnames(t, "layer 1", "spec")
  levels(t$layer) <- as.numeric(c(1:6))
  
  for(sitex in 1:dim(mout)[1]){
    # sitex=22
    # print(sitex)
    layerx <- t[site==sitex & spec==3, layer]
    mout[sitex, ,27,layerx, 1] <- mout[sitex, ,27,layerx, 1]*birchfinerootscaler
  }
  return(mout)
}


mout_to_dt <- function(vars, moutxx=mout){ #function to convert $multiOut to data.table at layer level. species included by default, all other vars need to be indicated either numerically or by varName code
  dtx <- setDT(melt(moutxx[,,"species",,1]))
  setnames(dtx, "value", "species")
  setkey(dtx, site, year, layer)
  for(varx in vars){
    #varx=30
    dtt<- setDT(melt(moutxx[,,varx,,1]))
    setkey(dtt, site, year, layer)
    dtx <- dtt[dtx,]
    
    if(is.numeric(varx)) setnames(dtx, "value",   names(moutxx[1,1,,1,1])[varx]) # name var by varnames if varx defined numerically
    if(is.character(varx)) setnames(dtx, "value", varx) # if var is defined by character, use that directly
  }
  dtx[, layer:=as.factor(substr(layer, 7,8))]
  return(dtx)
}

outdist_to_dt <- function(outdist=outdistxx){
  outd0<- setDT(melt(outdist[,,]))
  dout<- setDT(dcast(outd0, site + year ~ variable, value.var = "value"))
  return(dout)
}


mew_to_dt <- function(mewxx=mewx){ #function to convert $multiOut to data.table at layer level. species included by default, all other vars need to be indicated either numerically or by varName code
  dtx <- setDT(melt(mewxx[,,,"v_harvested",]))
  
  setnames(dtx, "value", "v_harvested")
  setkey(dtx, site, year, layer, assortmentclass)
  for(varx in 2:17){
    #varx=30
    dtt<- setDT(melt(mewxx[,,,varx,]))
    setkey(dtt, site, year, layer, assortmentclass)
    dtx <- dtt[dtx,]
    
    setnames(dtx, "value",   names(mewxx[1,1,1,,1])[varx]) # name var by varnames if varx defined numerically
  }
  dtx[, layer:=as.factor(substr(layer, 7,8))]
  
  return(dtx)
}

# 
# mewdt<- mew_to_dt(pout$multiEnergyWood)
# 
# # 
# 
# ggplot()+
#   geom_line(data=mewdt[assortmentclass=="realised", sum(pulpwood, na.rm=T), by=year], aes(x=year, y=V1, col="pulpwood"))+
#   geom_line(data=mewdt[assortmentclass=="realised", sum(sawnwood, na.rm=T), by=year], aes(x=year, y=V1, col="sawnwood"))
# 
# 
# # 
# 






# 
# 
# moutxy[mout]
# which(moutxy[,1,4,,1]==3, arr.ind = T)
# 
# moutxy
# 
# 
# setDT(adply(multiInitVarX, c(1,3) ) )
# 
# moutxy <- pout$multiOut
# mout_orig <- pout$multiOut
# mout_bfrootsx2 <- scale_birchfroots(moutxy,2)
# 
# sx = 99
# yx = 5
# mout_orig[sx,yx,c(4,27),,1]
# mout_bfrootsx2[sx,yx,c(4,27),,1]
# 
# 
# sum(mout_bfrootsx2[,100,26:29,,1])/sum(mout[,77,26:29,,1])
# 
# mout = moutxy
# 
# 
# mout
# 
# 
# mout = moutxy
# 
# t <- setDT(adply(mout[,1,4,,1], c(1,2) ) )
# #t[site==2,]
# setnames(t, "layer 1", "spec")
# levels(t$layer) <- as.numeric(c(1:6))
# 
# for(sitex in 1:dim(mout)[1]){
#   sitex=5
#   print(sitex)
#   layerx <- t[site==sitex & spec==3, layer]
#   mout[sitex, ,27,layerx, 1] <- mout[sitex, ,27,layerx, 1]*birchfinerootscaler
# }
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# 
# mout[sitex, ,"Litter_fr",layerx, 1]
# 
# #convert multiinitvar to data.table
# miv <- setDT(adply(multiInitVarX, c(1,3) ) )
# # add sitetype to miv
# sitetypeid <- data.table(site=as.numeric(siteInfoX[,1]), sitetype=as.numeric(siteInfoX[,3]))
# setkey(sitetypeid, site)
# setkey(miv, site, layer)
# miv[, site:=as.numeric(site)]
# miv[, layer:=as.numeric(layer)]
# miv2<- sitetypeid[miv,]
# 
# ##############
# # just use the dominant species at initialisation and add a birch layer in sitetypes 1-3 if there isn't already one?
# # would also eliinate bias due to changing dominant species
# 
# pout$multiInitVar[2,,]
# 
# 
# miv2[, birch_exists:=any(spec==3), by=site]
# miv2[, birchlayer:=ifelse(spec==3, layer, NA)]
# 
# miv2[spec==0, lowest0layer:=min(layer), by=site] # first empty layer
# miv2[spec>0, lowest0layer:=0, by=site]
# miv2[, lowest0layer:=max(lowest0layer), by=site]
# 
# # indicating layer where deciduous are added
# miv2[birch_exists==F, addmixlayer:=lowest0layer, by=site] # no birch: first empty layer
# miv2[birch_exists==T, addmixlayer:=min(birchlayer, na.rm=T), by=site] # birch exists: first birch layer
# 
# # birch dominant?
# miv2[layer==1 & spec==3, birchdom:=T]
# miv2[, birchdom:=ifelse(any(birchdom==T, na.rm=T), T, F), by=site]
# 
# ### introduce birch in lowest empty layer if there isn't any
# miv2[birch_exists==F & addmixlayer==layer, spec:=3, by=site]
# 
# ### create new initclcutratio
# # 
# # load("data/initCLcutRatio_fixba_v0.1.Rdata") # initCLcutRatio_yos0.10, fixBAinitClearcut_1; ba shares: automatically for devclasses >3, devclasses 1,2: based on yos 10 
# 
# initCLcutRatio_admix <- initCLcutRatio_yos0.10
# 
# initCLcutRatio_admix[,] <- 0
# 
# # loop through sites, add birch where necessary
# for(sitex in 1:nSites){
#   if(miv2[site==sitex & layer==1, spec==3] | miv2[site==sitex & layer==1, sitetype>3]){ # if birch-dominated or infertile
#     initCLcutRatio_admix[sitex, 1] <- 1 # pure birch / no admixture
#   }else if(miv2[site==sitex & layer==1, spec!=3] | miv2[site==sitex & layer==1, sitetype<=3]){ # if not birch dominated & (somewhat) fertile
#     initCLcutRatio_admix[sitex, 1] <- 1-decid_admixshare # adjust dominant spec share
#     admixlayerx <-  miv2[site==sitex & layer==1, addmixlayer] # get admixture layer (birch)
#     initCLcutRatio_admix[sitex,admixlayerx] <- decid_admixshare # add birch share
#   }
# }   
# 
# 
# 
# 
# 



plot_site2 <- function(sitex, moutx=moutxx, outdistx=outdistxx){
  
  
  nlayers <- dim(moutx)[4]
  dimnames(moutx) <- list(year=NULL, site=NULL, var=varNames, layer=NULL, status=NULL)
  
  vars <-setDT( melt(data.table(moutx[sitex,,"species",,1]), measure.vars=c(1:nlayers) ))
  vars[, year:=rep(1:100, nlayers)]
  names(vars) <- c("layer", "spec", "year")
  vars$v <- melt(data.table(moutx[sitex,,"V",,1]), measure.vars=c(1:nlayers) )$value
  vars$d <- melt(data.table(moutx[sitex,,"D",,1]), measure.vars=c(1:nlayers) )$value
  vars$h <- melt(data.table(moutx[sitex,,"H",,1]), measure.vars=c(1:nlayers) )$value
  vars$n <- melt(data.table(moutx[sitex,,"N",,1]), measure.vars=c(1:nlayers) )$value
  vars$ba <- melt(data.table(moutx[sitex,,"BA",,1]), measure.vars=c(1:nlayers) )$value
  vars$v_harv <- melt(data.table(moutx[sitex,,37,,1]), measure.vars=c(1:nlayers) )$value
  vars$v_mort <- melt(data.table(moutx[sitex,,"Vmort",,1]), measure.vars=c(1:nlayers) )$value
  vars$hc <- melt(data.table(moutx[sitex,,"Hc_base",,1]), measure.vars=c(1:nlayers) )$value
  vars[, lc:=h-hc]
  
  setkey(vars,year, layer)
  # 
  #     outd0<- setDT(reshape2::melt(outdist[,,]))
  #     dout<- setDT(dcast(outd0, site + year ~ variable, value.var = "value"))
  #     setkey(dout, site, year)
  
  vars[layer=="V1", wrisk:=outdistx[sitex, ,"wrisk"]]
  vars[layer=="V1", distvol:=outdistx[sitex, ,"damvol"]]
  
  
  pv<- ggplot(data=vars, aes(x=year, y=v, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("Volume")
  pd<- ggplot(data=vars, aes(x=year, y=d, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("DBH")
  ph<- ggplot(data=vars, aes(x=year, y=h, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("H")
  pba<- ggplot(data=vars, aes(x=year, y=ba, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("BA")
  pvm<- ggplot(data=vars, aes(x=year, y=v_mort, col=as.factor(spec), shape=layer))+
    geom_point()+
    ggtitle("Mortality")
  pvh<- ggplot(data=vars, aes(x=year, y=v_harv, col=as.factor(spec), shape=layer))+
    geom_point()+
    ggtitle("Harvests")
  pn<- ggplot(data=vars, aes(x=year, y=n, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("N")
  phc<- ggplot(data=vars, aes(x=year, y=hc, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("Hc")
  plc<- ggplot(data=vars, aes(x=year, y=lc, col=as.factor(spec), shape=layer))+
    geom_line()+
    ggtitle("Lc")
  pwr<- ggplot(data=vars[layer=="V1", ], aes(x=year, y=wrisk))+
    geom_line()+
    ggtitle("Wind risk")
  pdv<- ggplot(data=vars[layer=="V1", ], aes(x=year, y=distvol))+
    geom_point()+
    ggtitle("wind disturbed volume")
  
  ggarrange(pv, pd, ph, pwr, pn, pba, pvh, pdv,  pvm, phc, plc, ncol=4, nrow=3, common.legend = T)
}



plot_mgmtareas <- function(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=1e5){
  # Plotting area of mgmt types 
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
  return(p)
}



plot_mgmt <- function(mx=moutxx, cutareas=cutareasxx, harvlim=harvlimxx, plotarea=1621.909/7){
  # Plotting area of mgmt types 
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
  
  p_area <- ggplot(cdt[year>1])+
    geom_line(aes(x=year, y=cc, col="cc"))+
    geom_line(aes(x=year, y=tend, col="tend"))+
    geom_line(aes(x=year, y=fthin, col="fthin"))+
    geom_line(aes(x=year, y=regthin, col="regthin"))+
    geom_line(aes(x=year, y=anythin, col="allthin"))+
    ylim(0, max(cdt[year!=1,]))+
    ylab("area of mgmt type (ha/a)")+
    ggtitle(paste0("Area of mgmt type (plotarea: ", round(plotarea,0), " ha)"))
  p_area
  
  
  
  harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
  
  p_totharv<- ggplot(harvtab)+
    geom_line(aes(x=year, y=target, col="target"))+
    geom_point(aes(x=year, y=realised, col="realised"), shape=3, size=3)+
    ylab("harvests (m3/a)")+
    ylim(0, max(harvtab))
  
  ggarrange(p_totharv, p_area, nrow=2, ncol=1, heights=c(1,2))
  
  
}


tapiothinlim <- function(hmin=12, hmax=22, p1=0.0136,p2=-0.8275,p3=16.8331,p4=-86.8898){
  # 
  thinlim <- data.table(h=hmin:hmax)
  thinlim[, balim:=p1*h^3+p2*h^2+p3*h+p4]
  return(thinlim)
}

plot_thinlims <- function(ptapio_original, ptapio_adjusted){


p1o <- ptapio_original["sType3", "conifers", "South", "p1BAlimL"]
p2o <- ptapio_original["sType3", "conifers", "South", "p2BAlimL"]
p3o <- ptapio_original["sType3", "conifers", "South", "p3BAlimL"]
p4o <- ptapio_original["sType3", "conifers", "South", "p4BAlimL"]

hlimo <- ptapio_original["sType3", "conifers", "South", "HthinLim"]
hstarto <- ptapio_original["sType3", "conifers", "South", "HthinStart"]

p1x <- ptapio_adjusted["sType3", "conifers", "South", "p1BAlimL"]
p2x <- ptapio_adjusted["sType3", "conifers", "South", "p2BAlimL"]
p3x <- ptapio_adjusted["sType3", "conifers", "South", "p3BAlimL"]
p4x <- ptapio_adjusted["sType3", "conifers", "South", "p4BAlimL"]

hlimx <- ptapio_adjusted["sType3", "conifers", "South", "HthinLim"]
hstartx <- ptapio_adjusted["sType3", "conifers", "South", "HthinStart"]

thinlim_o<- tapiothinlim(hmin=hstarto, hmax=hlimo, p1=p1o,p2=p2o,p3=p3o,p4=p4o)
thinlim_x<- tapiothinlim(hmin=hstartx, hmax=hlimx, p1=p1x,p2=p2x,p3=p3x,p4=p4x)

ggplot()+
  geom_line(data=thinlim_o, aes(x=h, y=balim, col="original"))+
  geom_line(data=thinlim_x, aes(x=h, y=balim, col="adjusted"))

}




plot_ccthin<- function(moutxx){ #plotting n and v of thinnings and clearcuts
  mdt <- mout_to_dt(c(13, 37), moutxx)
  setkey(mdt, year)
  
  # mgmt volumes
  mgmtvols <- data.table(year=0:dim(moutxx)[2])
  setkey(mgmtvols, year)
  
  thinvols<- mdt[BA!=0 & VroundWood>0, sum(VroundWood), by=year]
  setnames(thinvols, "V1", "vthin")
  setkey(thinvols, year)
  
  mgmtvols<- thinvols[mgmtvols,]
  
  ccvols<- mdt[BA==0 & VroundWood>0, sum(VroundWood), by=year]
  setnames(ccvols, "V1", "vcc")
  setkey(ccvols, year)
  
  mgmtvols<- ccvols[mgmtvols,]
  mgmtvols[is.na(vthin), vthin:=0]
  mgmtvols[is.na(vcc), vcc:=0]
  
  p_v <- ggplot(data=mgmtvols)+
    geom_point(aes(x=year, y=vthin, col="thin"))+
    geom_point(aes(x=year, y=vcc, col="cc"))+
    ylab("harvested V")
  
  # mgmt N sites 
  
  mgmtn <- data.table(year=0:100)
  setkey(mgmtn, year)
  
  thinn<- mdt[layer==1 & BA!=0 & VroundWood>0, length(VroundWood), by=year]
  setnames(thinn, "V1", "nthin")
  setkey(thinn, year)
  
  mgmtn<- thinn[mgmtn,]
  
  ccn<- mdt[layer==1 & BA==0 & VroundWood>0, length(VroundWood), by=year]
  setnames(ccn, "V1", "ncc")
  setkey(ccn, year)
  
  mgmtn<- ccn[mgmtn,]
  mgmtn[is.na(nthin), nthin:=0]
  mgmtn[is.na(ncc), ncc:=0]
  
  p_n<- ggplot(data=mgmtn)+
    geom_point(aes(x=year, y=nthin, col="thin"))+
    geom_point(aes(x=year, y=ncc, col="cc"))+
    ylab("n plots")
  
  
  p_x<- ggarrange(p_n, p_v, nrow=1, ncol=2, common.legend = T)
  p_x
  
  return(p_x)
  
  
}




