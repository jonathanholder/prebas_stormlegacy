site_exprepl0 <- function(sitex, repl=nrepl){ #converts original siteID into replicates
    sitex_xpand <- ((sitex-1)*repl+1):((sitex-1)*repl+repl)
  return(sitex_xpand)
}

site_exprepl <- function(sitex, repl=nrepl){ #converts original siteID into replicates
  sitex_xpand <- c(sapply(sitex, site_exprepl0))
  return(sitex_xpand)
}

biothreshfun <- function(value, threshold=bioind.thresh){
  return(sum(value>=threshold))
}


weather_resample_yos30.100 <- function(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2){

  # RESONATE CLIMATE DATA SAMPLING
  # resonate: use historical data until 2020, then sample from hist data
  # to keep variation btw runs low, use one common sampling set
  
    
  set.seed(25)
  y.resample <- data.table(yo=1:100)
  y.resample[, yn:=c(1:30, sample(1:30, 70, replace=T))]
  set.seed(NULL)
  
  # y.resample[yo>30, hist(yn)]
  # y.resample[yo>30, mean(yn)]
  # 
  
 
  
  

  doyf <- function(y){ # converts year of simulation to corresponding days of year
    doy=(((y-1)*365)+1):(y*365)
    return(doy)
  }
  
  tair0<- tair
  par0 <- par
  precip0 <- precip
  vpd0 <- vpd
  co20 <- co2
  
  for(y in 1:100){
    yn=y.resample[yo==y, yn]
    doy_o <- doyf(y)
    doy_n <- doyf(yn)
    tair[doy_o] <- tair0[doy_n]
    par[doy_o] <- par0[doy_n]
    vpd[doy_o] <- vpd0[doy_n]
    precip[doy_o] <- precip0[doy_n]
    # co2[doy_o] <- co2[doy_n] # deactivated, kept constant after 2020 
  }
  
  co2[doyf(31)[1]:36500] <- co2[doyf(30)][365] #constant co2 after 2020
  
  
  #checking
  # y.resample[yo==42,yn]
  # plot(tair[doyf(42)])
  # points(tair0[doyf(16)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(precip[doyf(99)])
  # points(precip0[doyf(12)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(co20)
  # points(co2, pch=3, col="red")
  
  return(list(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2))
}


weather_resample_1998.2097 <- function(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2){
  
  # RESONATE CLIMATE DATA SAMPLING
  # resonate: use historical data until 2020, then sample from hist data
  # to keep variation btw runs low, use one common sampling set
  
  
  #set.seed(99)
  y.resample <- data.table(yo=1:100)
  y.resample[, yn:=c(8:22, sample(8:22, 85, replace=T))]
  set.seed(NULL)
  
  # y.resample[yo>30, hist(yn)]
  # y.resample[yo>30, mean(yn)]
  # 
  
  doyf <- function(y){ # converts year of simulation to corresponding days of year
    doy=(((y-1)*365)+1):(y*365)
    return(doy)
  }
  
  tair0<- tair
  par0 <- par
  precip0 <- precip
  vpd0 <- vpd
  co20 <- co2
  
  for(y in 1:100){
    yn=y.resample[yo==y, yn]
    doy_o <- doyf(y)
    doy_n <- doyf(yn)
    tair[doy_o] <- tair0[doy_n]
    par[doy_o] <- par0[doy_n]
    vpd[doy_o] <- vpd0[doy_n]
    precip[doy_o] <- precip0[doy_n]
    co2[doy_o] <- co2[doy_n] # deactivated, kept constant after 2020 
  }
  
  co2[doyf(22)[1]:36500] <- co2[doyf(22)][365] #constant co2 after 2020
  co2[1:36500] <- mean(co2[doyf(8)[1]:doyf(22)[365]]) #constant average 1998-2020
  
  
  #checking
  # y.resample[yo==42,yn]
  # plot(tair[doyf(42)])
  # points(tair0[doyf(16)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(precip[doyf(99)])
  # points(precip0[doyf(12)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(co20)
  # points(co2, pch=3, col="red")
  
  return(list(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2))
}


weather_fullresample_1998.2097 <- function(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2){
  
  # RESONATE CLIMATE DATA SAMPLING
  # resonate: use historical data until 2020, then sample from hist data
  # to keep variation btw runs low, use one common sampling set
  # UPDATE/THIS VERSION: resampling of most recent within-sim years, full randomisation (i.e. no fixed historical period)
  tair0<- tair
  par0 <- par
  precip0 <- precip
  vpd0 <- vpd
  co20 <- co2
  
  
  doyf <- function(y){ # converts year of simulation to corresponding days of year
    doy=(((y-1)*365)+1):(y*365)
    return(doy)
  }
  
  
  
  
  tmean <- mean(tair0[doyf(8)[1]:doyf(32)[365]])
  pmean <- mean(precip0[doyf(8)[1]:doyf(32)[365]])
  
  
  set.seed(57) #19
  y.resample <- data.table(yo=1:100)
  y.resample[, yn:=sample(8:32, 100, replace=T)]
  set.seed(NULL)

 
  
  for(y in 1:100){
    yn=y.resample[yo==y, yn]
    doy_o <- doyf(y)
    doy_n <- doyf(yn)
    tair[doy_o] <- tair0[doy_n]
    par[doy_o] <- par0[doy_n]
    vpd[doy_o] <- vpd0[doy_n]
    precip[doy_o] <- precip0[doy_n]
    co2[doy_o] <- co2[doy_n] # deactivated, kept constant after 2020 
  }
  
  
  tairtest<- data.table(day=1:(100*365), tair=tair, year=rep(1:100, each=365))
    
  # ggplot(tairtest, aes(x=year, y=tair))+
    #  geom_smooth(method="lm")+
    #   geom_point(alpha=0.2)+
    #   geom_point(data=tairtest[, mean(tair), by=year], aes(x=year, y=V1, col="mean"))
    # 
  ggplot(data=tairtest[, mean(tair), by=year], aes(x=year, y=V1))+
    geom_smooth(method="lm")+
    geom_smooth(col="orange")+
    geom_point()+
    geom_point(data=tairtest[year==1, mean(tair), by=year], aes(x=year, y=V1), col="red", shape=8, size=5)#+
  
  
   
   # 
  
  #co2[doyf(22)[1]:36500] <- co2[doyf(22)][365] #constant co2 after 2020
  co2[1:36500] <- mean(co2[doyf(8)[1]:doyf(22)[365]]) #constant average 1998-2020
  
  
  #checking
  # y.resample[yo==42,yn]
  # plot(tair[doyf(42)])
  # points(tair0[doyf(16)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(precip[doyf(99)])
  # points(precip0[doyf(12)], pch=3, col="red")
  # 
  # y.resample[yo==99,yn]
  # plot(co20)
  # points(co2, pch=3, col="red")
  
  return(list(tair=tair, par=par, precip=precip, vpd=vpd, co2=co2))
}



#moutx=moutxx
#sitex=555
#mout <- prebasoutput$multiOut
plot_site <- function(sitex, moutx=mout){
  library(data.table)
  vars <- data.table(melt(data.table(moutx[sitex,,"species",,1]), measure.vars=c(1:6) ))
  vars[, year:=rep(1:100, 6)]
  names(vars) <- c("layer", "spec", "year")
  vars$v <- melt(data.table(moutx[sitex,,"V",,1]), measure.vars=c(1:6) )$value
  vars$d <- melt(data.table(moutx[sitex,,"D",,1]), measure.vars=c(1:6) )$value
  vars$h <- melt(data.table(moutx[sitex,,"H",,1]), measure.vars=c(1:6) )$value
  vars$n <- melt(data.table(moutx[sitex,,"N",,1]), measure.vars=c(1:6) )$value
  vars$ba <- melt(data.table(moutx[sitex,,"BA",,1]), measure.vars=c(1:6) )$value
  vars$v_harv <- melt(data.table(moutx[sitex,,37,,1]), measure.vars=c(1:6) )$value
  vars$v_mort <- melt(data.table(moutx[sitex,,"Vmort",,1]), measure.vars=c(1:6) )$value
  vars$hc <- melt(data.table(moutx[sitex,,"Hc_base",,1]), measure.vars=c(1:6) )$value
  vars[, lc:=h-hc]
  
  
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
  
  ggarrange(pv, pd, ph, pn, pba, pvh, pvm, phc, plc, ncol=3, nrow=3, common.legend = T)
}


# sumsaverages <- function(mout){
#   mout_avg <- data.table(year=rep(1:100, 4), spec=rep(c("total","pine", "spruce", "birch"), each=100))
#   nSites <- dim(mout1)[1]
#   for(y in 1:100){
#     # Volume
#     mout_avg[year==y & spec=="total", v:=sum(mout[,y,"V",,1], na.rm=T)/nSites]
#     pine<- which(mout[,1,"species",,1]==1 & mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
#     mout_avg[year==y & spec=="pine", v:=sum(mout[,y,"V",,1][pine])/nSites]
#     spruce<- which(mout[,1,"species",,1]==2 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
#     mout_avg[year==y & spec=="spruce", v:=sum(mout[,y,"V",,1][spruce])/nSites]
#     birch<- which(mout[,1,"species",,1]==3 & mout[,1,"BA",,1]>0)# same for others to keep things comparable
#     mout_avg[year==y & spec=="birch", v:=sum(mout[,y,"V",,1][birch])/nSites]
#     
#     # gross growth  
#     mout_avg[year==y & spec=="total", gg:=sum(mout[,y,"grossGrowth",,1], na.rm=T)/nSites]
#     mout_avg[year==y & spec=="pine", gg:=sum(mout[,y,"grossGrowth",,1][pine])/nSites]
#     mout_avg[year==y & spec=="spruce", gg:=sum(mout[,y,"grossGrowth",,1][spruce])/nSites]
#     mout_avg[year==y & spec=="birch", gg:=sum(mout[,y,"grossGrowth",,1][birch])/nSites]
#     
#     # gross growth  
#     mout_avg[year==y & spec=="total", mort:=sum(mout[,y,"Vmort",,1], na.rm=T)/nSites]
#     mout_avg[year==y & spec=="pine", mort:=sum(mout[,y,"Vmort",,1][pine])/nSites]
#     mout_avg[year==y & spec=="spruce", mort:=sum(mout[,y,"Vmort",,1][spruce])/nSites]
#     mout_avg[year==y & spec=="birch", mort:=sum(mout[,y,"Vmort",,1][birch])/nSites]
#     
#     # age (take with a pinch of salt!)
#     balarger0<- which(mout[,1,"BA",,1]>0) #remove empty stands that get automatically assigned pine
#     
#     mout_avg[year==y & spec=="total", age:=mean(mout[,y,"age",,1][balarger0], na.rm=T)]
#     mout_avg[year==y & spec=="pine", age:=mean(mout[,y,"age",,1][pine])]
#     mout_avg[year==y & spec=="spruce", age:=mean(mout[,y,"age",,1][spruce])]
#     mout_avg[year==y & spec=="birch", age:=mean(mout[,y,"age",,1][birch])]
#     
#     mout_avg[year==y & 