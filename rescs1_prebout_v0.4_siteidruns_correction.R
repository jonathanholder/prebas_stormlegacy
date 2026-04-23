library(data.table)
scen <- "basedist"
plvl<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))




plot(plvl15[siteid==2399, mean(GS), by=year])
plvl15[siteid==2399 & run==1, by=year]
plvl[siteid==2399 & run==1 & year==1993, GS)

plvl[siteid==2399, GS]






plvl_o <- plvl


plvl[year!=1994, range(run)]
plvl[year!=1994, range(siteid)]

plvl[year!=1994 & siteid==999,]


plvl[year==1994, range(run)]
plvl[year==1994, range(siteid)]



plvl[year==1994, siteid_real:=run]
plvl[year==1994, run_real:=siteid]

plvl[year==1994, siteid:=siteid_real]
plvl[year==1994, run:=run_real]


plvl[, range(siteid)]
plvl[, range(run)]
plvl[, table(run)]


fwrite(plvl, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_basedist_plotlevel.csv")



scen="nodist"
plvlnod<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))

plvlnod[year!=1994, range(run)]
plvlnod[year!=1994, range(siteid)]

plvlnod[year!=1994 & siteid==999,]


plvlnod[, mean(GS), by=year]



plvlnod[year==1994, range(run)]
plvlnod[year==1994, range(siteid)]



plvlnod[year==1994, siteid_real:=run]
plvlnod[year==1994, run_real:=siteid]

plvlnod[year==1994, siteid:=siteid_real]
plvlnod[year==1994, run:=run_real]


plvlnod[, range(siteid)]
plvlnod[, range(run)]
plvlnod[, table(run)]

plvlnod[, DV:=0]
plvlnod[, RDV:=0]

setkey(plvlnod, run, siteid, year)

fwrite(plvlnod, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_nodist_plotlevel.csv")



####

load("data/prebasout/pout_dist0_pharv0_mgmt.none_NDNM_final_run1.Rdata")
dim(moutxx)



################



scen <- "distx1.5"
plvl15<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))


#load("data/prebasout/pout_dist0_pharv0_mgmt.none_NDNM_final_run1.Rdata")


plvl15[year!=1994, range(run)]
plvl15[year!=1994, range(siteid)]

plvl15[year!=1994 & siteid==999,]


plvl15[, mean(GS), by=year]



plvl15[year==1994, range(run)]
plvl15[year==1994, range(siteid)]



plvl15[year==1994, siteid_real:=run]
plvl15[year==1994, run_real:=siteid]

plvl15[year==1994, siteid:=siteid_real]
plvl15[year==1994, run:=run_real]

setkey(plvl15, run, siteid, year)
plvl15[, range(siteid)]
plvl15[, range(run)]
plvl15[, table(run)]



plvl15[siteid==2399 & run==3, GS]
plvl15[siteid==2399 & run==3, DV]
plvl15[siteid==2 & run==3, GS]
plvl15[year==1994, range(DV)]
plvl15[year==1994, range(RDV)]

#plvl15[, DV:=NULL]


plvl15[, siteid_real:=NULL]
plvl15[, run_real:=NULL]

fwrite(plvl15, file="/scratch/project_2000994/jholder/resonate_cs1/prebastest/data/outforresonate/FI_distx1.5_2_plotlevel.csv")



library(data.table)
scen <- "basedist"
plvl<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))



CA_AGB_Dis




plot(plvl[run==1 & siteid==765, GS])


setkey(plvl, run, siteid, year)
plot(plvl[run==1 & siteid==2399, .(year, GS)])
plvl[, range(run)]

plvl[siteid==1, ]
plvl[siteid==200, ]
plvl[siteid==10, range(run)]

plvl[siteid]

plvl[year==1994, siteid2:=run]
plvl[year==1994, run2:=siteid]

plvl2 <- plvl
plvl2[, siteid:=siteid2]
plvl2[, run:=run2]

nrow(plvl)
nrow(plvl2)
plvl2[, table(run)]

plvl[siteid==1812,]

plvl[year==1993, range(siteid)]



plvl2[siteid==1, GS, by=.(year, run)]



plvl2[siteid==200, ]

plvl[year!=1994, range(run)]
plvl[year==1994, range(siteid)]

plvl[year==1994, range(siteid)]

plvl[year==1994, range(siteid2)]
plvl[year==1994, range(run2)]


scen <- "distx1.5"
plvl15<- fread(paste0("data/aa_resout_", scen, "_plvl.csv"))

plvl15[, range(runs)]


 nrow(plvl)/18312/100/10

plvl[siteid==1, run]





res<- fread(paste0("data/aa_resout_", scen, "_salvl.csv"))

gs<- rep[, mean(GS), by=.(run, year)]
ggplot(data=gs, aes(y=V1, x=year, col=as.factor(run)))+
  geom_line()
gs[year==1994, ]
gs<- rep[, mean(GS, na.rm=T), by=.(run, year)]
gs[, run:=as.factor(run)]
ggplot(data=gs, aes(y=V1, x=year, col=(run)))+
  geom_line()
gs[run==1, ]



rep[run==2, mean(GS), by=year]

rep[year==1993, mean(GS)]
rep[year==1994, mean(GS)]
rep[year==1995, mean(GS)]

rep[, run]

rep[1:100,]


rep[, range(siteid)]
rep[, range(year)]



