load("data/weather_aoimeans_91-2090_r26_canesm.Rdata")
source("r/functions.R")

# original resampling
  nwet<- weather_resample_yos30.100(tair, par, precip, vpd, co2)
  # R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
  tair1 <- nwet$tair
  par1 <- nwet$par
  precip1 <- nwet$precip
  vpd1 <- nwet$vpd
  co21 <- nwet$co2
  


  nwet<- weather_resample_1998.2097(tair, par, precip, vpd, co2)
  # R doesn't allow for multiple return objects in funcitons, so these are returned as a list...
  tair2 <- nwet$tair
  par2 <- nwet$par
  precip2 <- nwet$precip
  vpd2 <- nwet$vpd
  co22 <- nwet$co2

  
  ttest <- data.table(year=rep(1:100, each=365), doy=rep(1:365, 100), t0=tair, t_res=tair1, t_p1=tair2)
  ttest[, mean(t0), by=year]
  
  ttest[, mean(t0)]
  ttest[, mean(t_res)]
  ttest[, mean(t_p1)]
  
  ggplot()+
    geom_point(data=ttest[, mean(t0), by=year], aes(x=year, y=V1, col="rcp26"))+
    geom_smooth(data=ttest[, mean(t0), by=year], aes(x=year, y=V1, col="rcp26"))+
    geom_point(data=ttest[, mean(t_res), by=year], aes(x=year, y=V1, col="reswp2"))+
    geom_smooth(data=ttest[, mean(t_res), by=year], aes(x=year, y=V1, col="reswp2"))+
    geom_point(data=ttest[, mean(t_p1), by=year], aes(x=year, y=V1, col="p1"))+
    geom_smooth(data=ttest[, mean(t_p1), by=year], aes(x=year, y=V1, col="p1"))
  
  ttest[year>7 & year<22, mean(t0)]
  ttest[year<30, mean(t0)]

  ttest[, mean(t0)]
  

  
  
  ptest <- data.table(year=rep(1:100, each=365), doy=rep(1:365, 100), p0=precip, p_res=precip1, p_p1=precip2)
  ptest[, mean(t0), by=year]
  
  ptest[, mean(p0)]
  ptest[, mean(p_res)]
  ptest[, mean(p_p1)]
  
  ggplot()+
    geom_point(data=ptest[, mean(p0), by=year], aes(x=year, y=V1, col="rcp26"))+
    geom_smooth(data=ptest[, mean(p0), by=year], aes(x=year, y=V1, col="rcp26"))+
    geom_point(data=ptest[, mean(p_res), by=year], aes(x=year, y=V1, col="reswp2"))+
    geom_smooth(data=ptest[, mean(p_res), by=year], aes(x=year, y=V1, col="reswp2"))+
    geom_point(data=ptest[, mean(p_p1), by=year], aes(x=year, y=V1, col="p1"))+
    geom_smooth(data=ptest[, mean(p_p1), by=year], aes(x=year, y=V1, col="p1"))
  
  ptest[year>7 & year<22, mean(p0)]
  ptest[year<30, mean(p0)]
  
  ptest[, mean(t0)]
  
  
  
  poutx1<- pout
  plot(poutx1$HarvLim[,1], type="l")
  points(poutx1$totHarv, col="blue")
  
  
  mdt_x1<- mout_to_dt(1:44,poutx1$multiOut)
  setnames(mdt_x1, "grossGrowth/bb BA disturbed", "gg")
  names(mdt_x1)
  mdt_x1[, sum(gg), by=year]
  mdt_x1[, sum(V), by=year]
  plot(mdt_x1[, sum(V)/2616, by=year])
  plot(mdt_x1[, sum(VroundWood)/2616, by=year])
  plot(mdt_x1[, sum(BA)/2616, by=year])
  plot(mdt_x1[, sum(ETS)/2616, by=year])
  plot(mdt_x1[, sum(P0)/2616, by=year])
  plot(mdt_x1[, sum(Vmort)/2616, by=year])
  plot(mdt_x1[, sum(gg)/2616, by=year])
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
  
  
  plot_site(999, pout$multiOut)
  
  
  
  
  
  
  
    
  
  
  
  
  
    
