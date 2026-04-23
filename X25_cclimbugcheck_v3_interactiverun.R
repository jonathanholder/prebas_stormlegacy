source("r/functions_brosock.R")
source("r/functions.R")

#load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter_tshootx3_1re1ru_dharv0.5_mreactFALSE_run1.Rdata")

runname <- "thin+_cclimiter0.8_tshoot_ftest_1re1ru_dharv0.7_mreactFALSE_run1"
load(paste0("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_", runname, ".Rdata"))
nrepl=1


harvtab_d0<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab_d0[, all(target<realised)==T]
so_d0 <- siteorderxx
mo_d0 <- moutxx
od_d0 <- outdistxx
th_d0 <- totharvxx
hl_d0 <- harvlimxx
mo_d0 <- moutxx

p_mareas_d0<- plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/nrepl, ylim=1e5)
p_ccthin_d0<- plot_ccthin(moutxx)


load(paste0("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_", runname, ".Rdata"))

harvtab_d1<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab_d1[, all(target<realised)==T]
so_d1 <- siteorderxx
mo_d1 <- moutxx
od_d1 <- outdistxx
th_d1 <- totharvxx
hl_d1 <- harvlimxx
mo_d1 <- moutxx


p_mareas_d1<- plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/nrepl, ylim=1e5)
p_ccthin_d1<- plot_ccthin(moutxx)




harvtab_d0$target == harvtab_d1$target


ggplot()+
  geom_line(data=harvtab_d0, aes(x=year, y=target, col="dist0", linetype="target"), alpha=0.5)+
  geom_line(data=harvtab_d0, aes(x=year, y=realised, col="dist0", linetype="realised"), alpha=0.5)+
  geom_line(data=harvtab_d1, aes(x=year, y=target, col="dist1", linetype="target"), alpha=0.5)+
  geom_line(data=harvtab_d1, aes(x=year, y=realised, col="dist1", linetype="realised"), alpha=0.5)

plot(harvtab_d0[, realised]-harvtab_d1$realised)
mean(harvtab_d0[, realised]-harvtab_d1$realised)
mean(harvtab_d0[, realised]-harvtab_d1$realised)/harvtab_d0[year==1, realised]




ggarrange(p_mareas_d1, p_mareas_d0, nrow=2)
ggarrange(p_ccthin_d1, p_ccthin_d0, nrow=2)

















outdistxx
outdistxx[2600,,]
table(outdistxx[,100,4])
table(outdistxx[,,1])


sx <- 2000

siteorderxx[sx,]
outdistxx[sx,,1]

yx=50
table(outdistxx[,yx,1])
table(outdistxx[,yx,1])






all(so_d0 == so_d1)

yx <- 99
sox <- siteorderxx[,yx]

so_cclim <- data.table(rank=1:length(sox), site=sox)

odx <- data.table(site=1:length(sox), totharv_cc=outdistxx[,yx ,10], ccblock=outdistxx[,yx ,1])

setkey(so_cclim, site)
setkey(odx, site)
so_tharv<- so_cclim[odx, ]
setkey(so_tharv, rank)



px <- ggplot()+
  geom_line(data=so_tharv, aes(x=rank, y=totharv_cc))+
  geom_hline(yintercept = totharvxx[yx], col="green")+
  geom_hline(yintercept = totharvxx[yx]*0.8, col="blue")+
  geom_hline(yintercept = harvlimxx[yx,1], col="red")+
  ggtitle(yx)

px



so_d0[1,1]

cclimiter <- c(rep(1.0,5), rep(0.8, 95))

#####
plotlist <- list()
for(yx in 1:100){
  cclimiterx <- cclimiter[yx]
  sox <- so_d0[,yx]
  
  so_cclim <- data.table(rank=1:length(sox), site=sox)
  
  odx <- data.table(site=1:length(sox), totharv_cc_d1=od_d1[,yx ,10], totharv_cc_d0=od_d0[,yx ,10], ccblock_d1=od_d1[,yx ,1], ccblock_d0=od_d0[,yx ,1])
  
  setkey(so_cclim, site)
  setkey(odx, site)
  so_tharv<- so_cclim[odx, ]
  setkey(so_tharv, rank)
  
  
  
  px <- ggplot()+
    geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d1, col="d1"))+
    geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d0, col="d0"))+
    geom_hline(yintercept = totharvxx[yx], col="green")+
    geom_hline(yintercept = totharvxx[yx]*cclimiterx, col="blue")+
    geom_hline(yintercept = harvlimxx[yx,1], col="red")+
    ggtitle(yx)
  
  px
  plotlist[[yx]] = px
}
library(gridExtra)
p100<- grid.arrange(grobs = plotlist, ncol = 5) ## display plot
ggsave(p100, file="plots/manual/cclim100_interactive3.pdf", width=5*8, height=20*4.5, limitsize = FALSE)

######

# HERE 27/3/26

so_d1[1:20,1]
so_d0[1:20,1]

all(so_d1[,1]==so_d0[,1])








# ok, there seems to be a discrepancy between the runs' totharv_cc, even though the siteorder should be identical, at least before the disturbance. 

all(so_d0[,1]==so_d1[,1])
all(so_d0[,5]==so_d1[,5])
all(so_d0[,5]==so_d1[,5])

# ??? site order is identical, ok with mgmtreact=F. but prior to disturbance, totharv_cc should be identical across sites...


yx=6
sox <- so_d0[,yx]

so_cclim <- data.table(rank=1:length(sox), site=sox)

odx <- data.table(site=1:length(sox), totharv_cc_d1=od_d1[,yx ,10], totharv_cc_d0=od_d0[,yx ,10], ccblock_d1=od_d1[,yx ,1], ccblock_d0=od_d0[,yx ,1])

setkey(so_cclim, site)
setkey(odx, site)
so_tharv<- so_cclim[odx, ]
setkey(so_tharv, rank)


so_tharv[totharv_cc_d1!=totharv_cc_d0,]
so_tharv[rank>min(so_tharv[ccblock_d1>0, rank]-10) & rank<min(so_tharv[ccblock_d1>0, rank]+10),]


plot_site(1257, moutx = mo_d0)
plot_site(1257, moutx = mo_d1)

disttab[id==1257,]
px <- ggplot()+
  geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d1, col="d1"))+
  geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d0, col="d0"))+
  geom_hline(yintercept = totharvxx[yx], col="green")+
  geom_hline(yintercept = totharvxx[yx]*cclimiterx, col="blue")+
  geom_hline(yintercept = harvlimxx[yx,1], col="red")+
  ggtitle(yx)

px

str(od_d1)
od_d1[1:100, 1,1]
od_d0[1:100, 1,1]

od_d1[1:100, 1,10]-od_d0[1:100, 1,10]
table(od_d1[, 1,10]-od_d0[, 1,10])


od_d0[990:100, 1,1]


plot_site(59, moutx = mo_d0)
plot_site(59, moutx = mo_d1)

# clearcut in yos 1 in d0 run, cc a few years later in d1 run. 

which(so_d1[,1]==59)
which(so_d0[,1]==59)

# siteorder identical, there shouldn't be any difference btw mgmt

od_d0[990:1030, 1,1]
plot(od_d0[990:1030, 1,10])
points(od_d0[990:1030, 1,10], pch=3)


totharvxx

so_tharv[rank>980&rank<1040,]

## ok, cclim triggered ~35 sites earlier in d1 run

14933921/14492112
# 3% higher totharv_cc
# next: check totharv, differences there?


harvtab_d0
harvtab_d1

th_d0
th_d1
hl_d0
hl_d1

harvtab_d0[, dist:=0]
harvtab_d1[, dist:=1]
setkey(harvtab_d1, year)
setkey(harvtab_d0, year)
harvtab_all <- rbind(harvtab_d0, harvtab_d1)


harvtab_all[dist==0, target]==harvtab_all[dist==1, target]
ggplot(data=harvtab_all, aes(x=year, y=realised, col=as.factor(dist)))+
  geom_point()

plot(harvtab_all[dist==0, realised]-harvtab_all[dist==1, realised])
mean(harvtab_all[dist==0, realised]-harvtab_all[dist==1, realised])




so_tharv[, table(ccblock_d1)]
so_tharv[, table(ccblock_d0)]

ggplot(data=so_tharv)+
  geom_line(aes(x=rank, y=totharv_cc_d1, col="d1"))+
  geom_line(aes(x=rank, y=totharv_cc_d0, col="d0"))

px <- ggplot()+
  geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d1, col="d1"))+
  geom_line(data=so_tharv, aes(x=rank, y=totharv_cc_d0, col="d0"))+
  geom_hline(yintercept = totharvxx[yx], col="green")+
  geom_hline(yintercept = totharvxx[yx]*cclimiterx, col="blue")+
  geom_hline(yintercept = harvlimxx[yx,1], col="red")+
  ggtitle(yx)

px

# ok, so apparently, d0 run has pretty consistently lower totharv_cc when harvesting stops:
dim(od_d1)
apply(od_d1[,,10], 2, max)
apply(od_d0[,,10], 2, max)

plot(apply(od_d1[,,10], 2, max)~apply(od_d0[,,10], 2, max))
abline(1,1)
mean(apply(od_d1[,,10], 2, max)-apply(od_d0[,,10], 2, max))

so_tharv[, table(ccblock_d1)]
so_tharv[, table(ccblock_d0)]

# hm. 361 is actually marker for harvlim stopping -- is harvesting never blocked due to totharv_cc being met??
# still, why are there any differences anyway btw d0/1 runs prior to disturbance???




table(od_d1[,,1])
table(od_d0[,,1])

# ok, totharv_cc does limit clearcuts in some instances, but the frequency differs a lot across d0/1 runs
# note: could be that the initial cclimiter = 0.9 setting is never triggered, but harvlim met prior to cc stopping...
table(od_d1[,1:6,1])
table(od_d0[,1:6,1])

# yes, not triggered in first 6 years 
cclimiter
# oops, not active anyway. 

# ok, so it boils down to different harvesting across runs, even while cclim=1. cclim routines could cause this anyway, even if theoretically disabled.

# track harvests from ,37 directly? could something be missed when counting towards harvlim?

load("data/plotareas_v0.1.rData") #areasx #retrieved
plotarea = areasx[1]/nrepl




th37_d0<- apply(mo_d0[,,37,,1], 2, sum)*plotarea
th37_d0==th_d0
plot(th37_d0~th_d0)
abline(1,1)
plot(th37_d0-th_d0)
# ok, just rounding errors

# wait, this is just d0

th37_d1<- apply(mo_d1[,,37,,1], 2, sum)*plotarea
th37_d1==th_d1
plot(th37_d1~th_d1)
abline(1,1)
plot(th37_d1-th_d1)

# ok as well.

# so totharv accounting is ok.


so_tharv[rank>985 & rank<1050,]
th_d0[1]
th_d1[1]
# plot_site(17729, mo_d0)
# plot_site(17729, mo_d1)
# 
# mo_d1[17729,1, "D", , 1]
# mo_d0[17729,1, "D", , 1]
# 17729: cut in first year in d0, left for 15 in d1

sochecked_ids_d1 <- so_tharv[ccblock_d1==0, site]
sochecked_ids_d0 <- so_tharv[ccblock_d0==0, site]
sum(mo_d1[sochecked_ids_d1, 1, 37, ,1])*plotarea
sum(mo_d0[sochecked_ids_d1, 1, 37, ,1])*plotarea

sum(mo_d0[sochecked_ids_d0, 1, 37, ,1])*plotarea


th_d0[1]

# ok, harvlim is met when 361 kicks in both runs. looks like there are more harvest differences prior to 361 kicking in than is visible in totharv_cc accounting.

# could it be that the tapio parameters are changed in one run, but not the other?

# need to trace harvesting along the siteorder directly via ,37

apply(mo_d0[,1,37,,1], 1, sum) # site-level harvests

harv37<- data.table(site=1:(length(areasx)*nrepl), d0_harv_37=apply(mo_d0[,1,37,,1], 1, sum), d1_harv_37=apply(mo_d1[,1,37,,1], 1, sum))

setkey(harv37, site)
setkey(so_tharv, site)
so_tharv2<- so_tharv[harv37, ]

setkey(so_tharv2, rank)
so_tharv2

so_tharv2[, harvdeviation:=ifelse(d0_harv_37!=d1_harv_37, T, F)]

so_tharv2[, table(harvdeviation)]

hdev_ids<- so_tharv2[harvdeviation==T, site]

x <- 1
sitex <- hdev_ids[x]
plot_site(sitex, mo_d1)
plot_site(sitex, mo_d0)
mo_d1[hdev_ids, 1, "BA", 1, 1]
mo_d0[hdev_ids, 1, "BA", 1, 1]

# looks like this is all caused by thinnings until harvlim is met.
# two sources come to mind: different tapio parameters or different cclimiter values. on second thought: option B doesn't make sense.


# MORE THINNINGS IN D1 RUNS ##
# check H & BA in D0 

plot(mo_d0[hdev_ids, 1, "BA", 1, 1]~mo_d0[hdev_ids, 1, "H", 1, 1])

# difficult to interpret, would need sitetype + domspec


plot(mo_d0[hdev_ids, 1, "BA", 1, 1]~mo_d0[hdev_ids, 1, "H", 1, 1])


hdev_st<- mo_d0[hdev_ids, 1, "sitetype", 1, 1]
hdev_spec1 <- mo_d0[hdev_ids, 1, "species", 1, 1]
hdevtab<- data.table(site=hdev_ids, sitetype=hdev_st, specl1=hdev_spec1)

# awkwardly get thinlim plotting here

RprebassoFolder = "/projappl/project_2000994/Rpackages/rpackages_testing_jh"
.libPaths(c(RprebassoFolder,
            "/projappl/project_2000994/Rpackages/project_rpackages",
            .libPaths()))
library(Rprebasso)

tapiothin_increase_upperHlim <- 2 # increases upper H limit for stands to be considered for thinnings (cutoff); unit: m
tapiothin_reduce_lowerBAlim <- 2 # reduces BA thresholds of tapio thinnings (upper and lower, to keep limPer functional in its original sense); unit: m2



pTapioX <- pTapio
pTapioX[,,,"HthinLim"] <- pTapio[,,,"HthinLim"] + tapiothin_increase_upperHlim
pTapioX[,,,"p4BAlimL"] <- pTapio[,,,"p4BAlimL"] - tapiothin_reduce_lowerBAlim

ptapio_original = pTapio
ptapio_adjusted=pTapioX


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

#### //end of loaned thinlim plotting function

# prepare h, ba from conifers in sitetype 3 (plotting thinlims based on that)

hdev_conif.st3<- hdevtab[sitetype==3 & specl1<3, site]

hdev_h<- mo_d0[hdev_conif.st3, 1, "H", 1, 1]
hdev_ba <- mo_d0[hdev_conif.st3, 1, "BA", 1, 1]
hdevtab_st3<- data.table(site=hdev_conif.st3, ba=hdev_ba, h=hdev_h)


hdev_h_d1<- mo_d1[hdev_conif.st3, 1, "H", 1, 1]
hdev_ba_d1 <- mo_d1[hdev_conif.st3, 1, "BA", 1, 1]
hdevtab_st3_d1<- data.table(site=hdev_conif.st3, ba=hdev_ba_d1, h=hdev_h_d1)



ggplot()+
  geom_line(data=thinlim_o, aes(x=h, y=balim, col="original"))+
  geom_line(data=thinlim_x, aes(x=h, y=balim, col="adjusted"))+
  geom_point(data=hdevtab_st3, aes(x=h, y=ba, col="d0"))+
  geom_point(data=hdevtab_st3_d1, aes(x=h, y=ba, col="d1"), pch=3)



# hm. not very consistent.

#!!! could it be that the ptapio manipulation lead to nonsensical thresholds in early tending/thinnings? 



x <- 1
sitex <- hdev_ids[x]
plot_site(sitex, mo_d1)
plot_site(sitex, mo_d0)
plot(mo_d1[hdev_ids, 1, "BA", 1, 1]~mo_d0[hdev_ids, 1, "BA", 1, 1])
abline(1,1)



so_tharv2[harvdeviation==T, ]
# odd. mostly thinnings in d1 which do not occur in d0, but a few the other way around (prior to harvlim being met in d1)
# maybe check another year? effect of deviant harvesting in yos 1 may be present, but on the other hand there'd be direct pre-thinning info












