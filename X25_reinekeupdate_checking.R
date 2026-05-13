source("r/functions_brosock.R")
source("r/functions.R")

#load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter_tshootx3_1re1ru_dharv0.5_mreactFALSE_run1.Rdata")

runname <- "ccl0.8_rnk.old_1re1ru_dharv0.7_mreactFALSE_run1"
load(paste0("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_", runname, ".Rdata"))
nrepl=1


harvtab_rnk.old<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab_rnk.old[, all(target<realised)==T]
so_rnk.old <- siteorderxx
mo_rnk.old <- moutxx
od_rnk.old <- outdistxx
th_rnk.old <- totharvxx
hl_rnk.old <- harvlimxx
mo_rnk.old <- moutxx

p_mareas_rnk.old<- plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/nrepl, ylim=1e5)
p_ccthin_rnk.old<- plot_ccthin(moutxx)

runname <- "ccl0.8_rnk.new_1re1ru_dharv0.7_mreactFALSE_run1"

load(paste0("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_", runname, ".Rdata"))

harvtab_rnk.new<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab_rnk.new[, all(target<realised)==T]
so_rnk.new <- siteorderxx
mo_rnk.new <- moutxx
od_rnk.new <- outdistxx
th_rnk.new <- totharvxx
hl_rnk.new <- harvlimxx
mo_rnk.new <- moutxx


p_mareas_rnk.new<- plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/nrepl, ylim=1e5)
p_ccthin_rnk.new<- plot_ccthin(moutxx)


## ctrl: control, i.e. use master branch with mortmod=1 / original, untampered
runname <- "ccl0.8_rnk.ctrl_1re1ru_dharv0.7_mreactFALSE_run1"

load(paste0("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_", runname, ".Rdata"))

harvtab_rnk.ctrl<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab_rnk.ctrl[, all(target<realised)==T]
so_rnk.ctrl <- siteorderxx
mo_rnk.ctrl <- moutxx
od_rnk.ctrl <- outdistxx
th_rnk.ctrl <- totharvxx
hl_rnk.ctrl <- harvlimxx
mo_rnk.ctrl <- moutxx








mdt.new<- mout_to_dt(c(11,12,13,17, 30, 42), mo_rnk.new)
mdt.old<- mout_to_dt(c(11,12,13,17, 30, 42), mo_rnk.old)
mdt.ctrl<- mout_to_dt(c(11,12,13,17, 30, 42), mo_rnk.ctrl)

protid<- which(mgmt_switch==0)

x <- 4 #2: no mort with old version??
sx <- protid[x] 

sx <- 111
plot(mdt.new[site==sx, sum(Vmort), by=year]$V1, ylim=c(0,10))
points(mdt.old[site==sx, sum(Vmort), by=year]$V1, pch=3, col="red")
points(mdt.ctrl[site==sx, sum(Vmort), by=year]$V1, pch=4, col="blue")

mean(mdt.new[site==sx, sum(Vmort), by=year]$V1)
mean(mdt.old[site==sx, sum(Vmort), by=year]$V1)

p1 <- plot_site(sx, mo_rnk.new)
p2 <- plot_site(sx, mo_rnk.old)
p1
p2


ggsave(p1, file="plots/manual/rnke.demo_protsite_newV.pdf", width=16, height=9)
ggsave(p2, file="plots/manual/rnke.demo_protsite_oldV.pdf", width=16, height=9)

plot_site(sx, mo_rnk.ctrl)



plot(mdt.new[, sum(Vmort), by=year]$V1/2616, ylim=c(0,3))
points(mdt.old[, sum(Vmort), by=year]$V1/2616, pch=3, col="red")


mdt.new[, sum(Vmort)]/2616/100
mdt.old[, sum(Vmort)]/2616/100


plot(mdt.new[site%in%protid, sum(Vmort), by=year]$V1/length(protid), ylim=c(0,5))
points(mdt.old[site%in%protid, sum(Vmort), by=year]$V1/length(protid), pch=3, col="red")

plot(mdt.new[!(site%in%protid), sum(Vmort), by=year]$V1/(2616-length(protid)), ylim=c(0,3))
points(mdt.old[!(site%in%protid), sum(Vmort), by=year]$V1/(2616-length(protid)), pch=3, col="red")
points(mdt.ctrl[!(site%in%protid), sum(Vmort), by=year]$V1/(2616-length(protid)), pch=4, col="blue")










