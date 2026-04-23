library(data.table)
library(ggplot2)
runx <- 3 # runs, integer vector; need to be present in both scenarios
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_salvlog_ccarea.25y*1.6" #leave empty "" or use leading _
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
realharv_d1 <- totharvxx
cuta_d1<- cutareasxx


# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-2" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- "_salvlog_ccarea.25y*1.6"


runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
harvlim <- harvlimxx
realharv_d0 <- totharvxx
cuta_d0<- cutareasxx

cuta_d1


harvcheck<- data.table(year=rep(1998:2097, 4), var=rep(c("harvlim", "realharv"),each=100, 2), dist=rep(c(0,1), each=200))

harvcheck[var=="harvlim" & dist==0, vol:=harvlim]
harvcheck[var=="realharv" & dist==1, vol:=realharv_d1]
harvcheck[var=="realharv" & dist==0, vol:=realharv_d0]

ggplot(data=harvcheck, aes(x=year, y=vol, col=as.factor(dist), lty=var))+
  geom_line()



# 
# 
# harvcheck[year<2007,]
# 
# 
# 
# # 
# # (harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol])
# # 
# # load("data/cutareasX_v0.1.Rdata") #cutareasX, based on 2015-2020 means of most relevant maakuntas
# # cutareasX[,1]/pmin(1,(harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol]))
# # 
# # 
# # cutareasX[,1]<- cutareasX[,1]*pmin(1,(harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol]))
# # cutareasX_plusccarea1 <- cutareasX
# # 
# # save(cutareasX_plusccarea1, file="data/cutareasX_plusccarea1.Rdata")
# # 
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
# harvcheck[var=="realharv" & dist==1, sum(vol)/100/1e6]
# harvcheck[var=="realharv" & dist==0, sum(vol)/100/1e6]
# harvcheck[var=="harvlim" & dist==0, sum(vol)/100/1e6]
# 
# 
# 
# 
# pout_d1$totHarv
# pout_d1$HarvLim
# pout_d0$totHarv
# pout_d0$HarvLim
# ggplot()+
#   geom_line(data=pout_d1)
# 
# 
# 
# runx <- 1 # runs, integer vector; need to be present in both scenarios
# 
# # scen1
# scen1name <- "dist"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
# addinf1 <- "_fix.so.auto_cutareax1.2" #leave empty "" or use leading _
# runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# pout_d1 <- pout
# 
# # scen2
# # ~ baseline scenario
# scen2name <- "nodist" 
# distx2 <- 0 # disturbance switch 0/1
# pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
# addinf2 <- "_fix.so.auto_cutareax1.2"
# 
# 
# 
# runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# pout_d0 <- pout
# 
# harvcheck<- data.table(year=rep(1998:2097, 4), var=rep(c("harvlim", "realharv"),each=100, 2), dist=rep(c(0,1), each=200))
# 
# harvcheck[var=="harvlim" & dist==0, vol:=pout_d1$HarvLim]
# harvcheck[var=="realharv" & dist==1, vol:=pout_d1$totHarv]
# harvcheck[var=="realharv" & dist==0, vol:=pout_d0$totHarv]
# 
# ggplot(data=harvcheck, aes(x=year, y=vol, col=as.factor(dist), lty=var))+
#   geom_line()
# 
# harvcheck[var=="realharv" & dist==1, sum(vol)/100/1e6]
# harvcheck[var=="realharv" & dist==0, sum(vol)/100/1e6]
# harvcheck[var=="harvlim" & dist==0, sum(vol)/100/1e6]
# 
# 
# 
# 
# pout_d1$totHarv
# pout_d1$HarvLim
# pout_d0$totHarv
# pout_d0$HarvLim
# ggplot()+
#   geom_line(data=pout_d1)
# 
# 
# 
# 
# 
# runx <- 1 # runs, integer vector; need to be present in both scenarios
# 
# # scen1
# scen1name <- "dist"
# distx1 <- 1 # disturbance switch 0/1
# pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
# addinf1 <- "_fix.so.auto_cutareax1.5" #leave empty "" or use leading _
# runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# pout_d1 <- pout
# 
# # scen2
# # ~ baseline scenario
# scen2name <- "nodist" 
# distx2 <- 0 # disturbance switch 0/1
# pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
# mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
# addinf2 <- "_fix.so.auto_cutareax1.5"
# 
# 
# 
# runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
# load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
# pout_d0 <- pout
# 
# harvcheck<- data.table(year=rep(1998:2097, 4), var=rep(c("harvlim", "realharv"),each=100, 2), dist=rep(c(0,1), each=200))
# 
# harvcheck[var=="harvlim" & dist==0, vol:=pout_d1$HarvLim]
# harvcheck[var=="realharv" & dist==1, vol:=pout_d1$totHarv]
# harvcheck[var=="realharv" & dist==0, vol:=pout_d0$totHarv]
# 
# ggplot(data=harvcheck, aes(x=year, y=vol, col=as.factor(dist), lty=var))+
#   geom_line()
# 
# harvcheck[var=="realharv" & dist==1, sum(vol)/100/1e6]
# harvcheck[var=="realharv" & dist==0, sum(vol)/100/1e6]
# harvcheck[var=="harvlim" & dist==0, sum(vol)/100/1e6]
# 
# 
# 
# 
# pout_d1$totHarv
# pout_d1$HarvLim
# pout_d0$totHarv
# pout_d0$HarvLim
# ggplot()+
#   geom_line(data=pout_d1)
# 
# 
# 
# 
