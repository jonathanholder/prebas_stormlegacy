library(data.table)
library(ggplot2)
runx <- 4 # runs, integer vector; need to be present in both scenarios
# scen1
scen1name <- "dist"
distx1 <- 1 # disturbance switch 0/1
pharvx1 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx1 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf1 <- "_psregrcorrected" #leave empty "" or use leading _
runname <- paste0("dist", distx1, "_pharv", pharvx1, "_mgmt.", mgmtx1, addinf1, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
harvlim_d1 <- harvlimxx
totharv_d1 <- totharvxx

# scen2
# ~ baseline scenario
scen2name <- "nodist" 
distx2 <- 0 # disturbance switch 0/1
pharvx2 <- 0 # pharvtrees for disturbance via thinning (0-1). 0: all damaged wood left in stand, 1: all collected/harvested
mgmtx2 <- "reg.none1-3" # mgmt regime options: "reg.none1-3", "none"
addinf2 <- "_psregrcorrected"



runname <- paste0("dist", distx2, "_pharv", pharvx2, "_mgmt.", mgmtx2, addinf2, "_run", runx)
load(file=paste0("data/prebasout/pout_", runname, ".Rdata"))
harvlim_d0 <- harvlimxx
totharv_d0 <- totharvxx
harvcheck<- data.table(year=rep(1998:2097, 4), var=rep(c("harvlim", "realharv"),each=100, 2), dist=rep(c(0,1), each=200))

harvcheck[var=="harvlim" & dist==0, vol:=harvlim_d0]
harvcheck[var=="realharv" & dist==1, vol:=totharv_d1]
harvcheck[var=="realharv" & dist==0, vol:=totharv_d0]

ggplot(data=harvcheck, aes(x=year, y=vol, col=as.factor(dist), lty=var))+
  geom_line()
# problem: harvested areas for clearcuts from 2015-2020 statistics lead to harvest targets not being met in the first ~20 years of simulations. As the roundwood limits are ±real ficgures from statistics, these should be met; however, these removals seem to come overproportionally from clearcuts (area limits exceeded twofold).
# solutin: increase allowed cc area by the ratio the total harvests fall short.

(harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol])

load("data/cutareasX_v0.1.Rdata") #cutareasX, based on 2015-2020 means of most relevant maakuntas

cutareasX[,1]

cutareasX[,1]/pmin(1,(harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol]))

undershoot<- pmin(1,(harvcheck[var=="realharv" & dist==0, vol]/harvcheck[var=="harvlim" & dist==0, vol]))
undershoot[undershoot<1] <- undershoot[undershoot<1]*0.7


cutareasX[,1]<- cutareasX[,1]/undershoot
cutareasX_plusccarea3 <- cutareasX
cutareasX_plusccarea3[7,1]<- cutareasX_plusccarea3[8,1]*2
save(cutareasX_plusccarea3, file="data/cutareasX_plusccarea3.Rdata")


cutareasX_plusccarea3[1:10,1]
cutareasX[1:10,1]


