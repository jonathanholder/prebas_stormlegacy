
# pout$multiEnergyWood[2399,,1,1 ]
#   
# dim(pout$multiEnergyWood)  
# 
# gv<- GVbyVtypes(pout)
# 
# 
# gv <- GVmodByVegType(pout)
# 
# str(gv)
# dim(gv)
# 
# gv[, 1, 1]
# hist(gv["Wag_gra&her", ,1])
# hist(gv["Wag_mos&lic", ,1])
# hist(gv["Wag_srhb", ,1])
# hist(gv["fAPAR_gra&her", ,1])
# hist(gv["fAPAR_srhb", ,1])
# hist(gv["fAPAR_mos&lic", ,1])
# 
# 
# 
# GVmodByVegType
# #   
# #   
#   moutxx[1108*2,1:5,"age", ,1]
#   
#   
#   
# 
#   d2id<- av_gf[devclass==2, unique(id)]
#   x=17
#   
#   dx <- d2id[x]
#   dx2 <- site_exprepl(d2id[x])[1]
#   
#   moutxx[dx2,1:5,"V", ,1]
#   moutxx[dx2,1:5,"D", ,1]
#   av_gf[id==dx,]
#   
#   
#   
#   d1id<- av_gf[devclass==1, unique(id)]
#   x=12
#   
#   dx <- d1id[x]
#   dx2 <- site_exprepl(d1id[x])[1]
#   
#   moutxx[dx2,1:5,"V", ,1]
#   moutxx[dx2,1:5,"D", ,1]
#   moutxx[dx2,1:5,"species", ,1]
#   av_gf[id==dx,]
#   
#   disttab[distv>10, ]
#   
#   moutxx[2014,4,30,,2]
#   moutxx[2014,4,8,,1]
#   
#   
#   (8.003254 +1.241320)/0.9
#   
#   pharv_salvage
#   totharvxx[4]-harvlimxx[4,]
#   runname <- paste0("dist", distx, "_pharv", pharvx, "_mgmt.", mgmtx, addinf, "_run", runx)
#   #[1] "dist1_pharv0_mgmt.reg.updt.full_thinmatupdt_run1"
#   load(paste0("data/prebasout/pout_", runname, ".Rdata"))
#   
#   plot(harvlim_1991.2090)
#   points(harvlimxx/1000, col="blue", pch=3)
#   points(totharvxx/1000, col="red", pch=3)
#   points(harvlim_stat_nodist/1000, col="darkgreen", pch=3)
#   points(harvlim_stat_dist/1000, col="purple", pch=3)
#   harvlim_stat_nodist
#   harvlim_stat_dist
#   
#   
#   
#   
#   
#   mout[2399,1:6,"V", 1, 1] 
#   
#   
#   
#   av_gf[devclass==2, unique(id)]
#   sx <- 1807
#     thinmat_dist[sx,,]
#    thinmat_nodist[sx,,]
#    thinmat[1807,,]
#    thinmat_dists_v0.4_psgf[1807,,]
#    
#   
#    minit <- pout$multiInitVar
#   
#   thinm <- pout$thinning
#   
#   mout <- pout$multiOut
# 
# 
# 
#     
# #  distids.all<-  disttab[, site_exprepl(id)]
# #   
# #  dim(min)
# #  hist(minit[distids.all,2 ,4])
# # 
# #   multiInitVarX[distids.all,2 ,4]
# #  
# #   multiInitVarX[distids.all[721],,]
# #  mout[distids.all[721],,7,,1]
# # 
# #  hist(multiInitVarX[,2,])
# #  multiInitVarX[,2,]
# #  
# #  
# #  
# #  
# #  hist(mout[,4,7,,1])
# #  hist(minit[,2,])
# #  which(minit[,2,]>=999)
# #  which(minit[,2,4]>=999, arr.ind = T)
# #  
# #  870/2
# #  multiInitVarX[869,,]
# #  minit[869,,]
# #  
# #  multiInitVarX[777,,]
# #  minit[777,,]
# #  dim(multiInitVarX)
# #  dim(minit)
# #  
# #  
# #  
# #  multiInitVarX[1,,]
# #  minit[1,,]
# #  
# #  which(mout[,1,7,,1]>=999)
# #  which(mout[,1,7,,1]>=999, arr.ind=T)
# #  
# #  # check 5170
# #  multiInitVarX
# #  str(multiInitVarX)
# #  multiInitVarX[5170,,]
# #  minit[5170,,]
# #  pout$siteOrder[,1]
# #  
# #  
# #  x1=5170
# #  x2<- which(pout$siteOrder[,1]==x1)
# #  multiInitVarX[x1,,]
# #  pout$multiInitVar[x2,,]
# #  
# #  str(multiInitVarX)
# #  str(minit)
# #  
# #  
# #  
# #    if(doplot){
# # 
# #     source("r/multirun_disteffectplot_v0.9.2_sourceversion.R")
# #   } 
# #   
# #  
# #  moutz<- pout$multiOut
# #  range(moutz[,4,7,,1]) # max 1002 --> yos1=999?
# #  range(moutz[,1,7,,1]) # yes.
# # table(moutz[,1,7,,1]) 
# # 
# # 
# # 
# # 
# # 
# # table(moutz[,12,7,,1]) # attention: doesn't seem to be caused by dist/thinnings; number increases over time.
# # age999sites<- which(moutz[,12,7,,1]>500, arr.ind = T)[,1]
# # length(age999sites)
# # nrow(disttab)
# # table(age999sites%in%disttab[, id])
# # # not only disturbed sites, but mostly.
# # # has to have something to do with the reinit
# # mat999<- which(moutz[,,7,,1]==999, arr.ind = T)
# # table(mat999[,"year"])
# # # i.e. 999 gets only introduced until year 5, and the vast majority in the year of disturbance
# # # what changes in yos 5/6?
# # moutz[765,4,,4,1]
# # 
# # 
# # undist_999<- age999sites[!age999sites%in%disttab[, id]]
# # thinmat[undist_999, 1,]
# # thinmat[thinmat[,1,2]>0]
# # 
# # thinmat[1682:1702,1,]
# # 
# # sx <-   1684 
# # thinmat[sx,,]
# # 
# # moutz[sx,1:20,"age",,1]
# # moutz[sx,1:20,"V",,1]
# # moutz[sx,1:20,"H",,1]
# # 
# # moutz[1,,"age",,1]
# # 
# # thin.intro.sites<- unique(which(thinmat[,1,"yos"]>0))
# # 
# # x <- 154 #154: works like it should, but age = 999
# # print(paste0("yos init: ", thinmat[thin.intro.sites[x],1,1], "; layer: ", thinmat[thin.intro.sites[x],1,3]))
# # moutz[thin.intro.sites[x],1:10, "D",,1] # D=0.5 in yos 5...
# # moutz[thin.intro.sites[x],1:10, "age",,1] #... but age = 999
# # plot_site(thin.intro.sites[x])
# # thinmat[thin.intro.sites[x],,]
# # 
# # x <- 155 #155: same.
# # print(paste0("yos init: ", thinmat[thin.intro.sites[x],1,1], "; layer: ", thinmat[thin.intro.sites[x],1,3]))
# # moutz[thin.intro.sites[x],1:15, "D",,1] # D=0.5 in yos 4...
# # moutz[thin.intro.sites[x],1:15, "age",,1] #... but age = 999
# # plot_site(thin.intro.sites[x])
# # thinmat[thin.intro.sites[x],,]
# # 
# # 
# # x <- 22 # 22:
# # print(paste0("yos init: ", thinmat[thin.intro.sites[x],1,1], "; layer: ", thinmat[thin.intro.sites[x],1,3]))
# # moutz[thin.intro.sites[x],1:20, "D",,1] # D=2 in yos 13, i.e. not starting with given value, and 8 years too late
# # moutz[thin.intro.sites[x],1:20, "age",,1] #... age=1 in yos 2 -????
# # plot_site(thin.intro.sites[x])
# # thinmat[thin.intro.sites[x],,]
# # 
# # # ok, let's try comparing two instances directly
# # 
# # 
# # sd<- thin.intro.sites[22] # site with weird delay of intro (no additional layers)
# # s9 <- thin.intro.sites[155] # site working ok besides age=999 (additional layer)
# # 
# # 
# # #input multiInitVar
# # multiInitVarX[sd,,] # species unspecified!
# # multiInitVarX[s9,,] # species specified
# # 
# # multiInitVarX[1718,,]
# # multiInitVarX[1702,,]
# # 
# # 
# # 
# # 
# # minit[sd,,] #not corresponding at all.
# # minit[s9,,]
# # 
# # sd_soy1<- which(siteorderxx[,1]==sd) # ordered by siteOrder?
# # s9_soy1<- which(siteorderxx[,1]==s9)
# # 
# # sd_soy1<- which(pout$siteOrder[,1]==sd) # ordered by siteOrder?
# # s9_soy1<- which(pout$siteOrder[,1]==s9)
# # 
# # 
# # 
# # #
# # pout$multiInitVar[sd_soy1,,]
# # pout$multiInitVar[s9_soy1,,]
# # 
# # 
# # str(pout$multiInitVar[,,])
# # dimnames(pout$multiInitVar)
# # 
# # 
# # 
# # 
# # x <- 5 # 22:
# # print(paste0("yos init: ", thinmat[thin.intro.sites[x],1,1], "; layer: ", thinmat[thin.intro.sites[x],1,3]))
# # moutz[thin.intro.sites[x],1:20, "D",,1] # D=2 in yos 13, i.e. not starting with given value, and 8 years too late
# # moutz[thin.intro.sites[x],1:20, "age",,1] #... age=1 in yos 2 -????
# # plot_site(thin.intro.sites[x])
# # thinmat[thin.intro.sites[x],,]
# # 
# # x <- 6 # 22:
# # print(paste0("yos init: ", thinmat[thin.intro.sites[x],1,1], "; layer: ", thinmat[thin.intro.sites[x],1,3]))
# # moutz[thin.intro.sites[x],1:20, "D",,1] # D=2 in yos 13, i.e. not starting with given value, and 8 years too late
# # moutz[thin.intro.sites[x],1:20, "age",,1] #... age=1 in yos 2 -????
# # moutz[thin.intro.sites[x],1, "sitetype",1,1] #... age=1 in yos 2 -????
# # plot_site(thin.intro.sites[x])
# # thinmat[thin.intro.sites[x],,]
# # 
# # 
# # ## looks like the introduction works if there's another layer/cohort growing (then with the age = 999 issue)
# # ## and doesn't if the layer to be introduced is the only one
# # 
# # 
# # mout[thin.intro.sites, 10, "age", 4,1][which(mout[thin.intro.sites, 1, "D", 1,1]>0.5)]
# # 
# # mout[thin.intro.sites, 1, "D", 4,1] 
# # 
# # 
# # tooold<- apply(moutz[,10,"age", ,1], 1, max)>500
# # 
# # moutz[tooold,1,1,1,1]
# # moutz[tooold,]
# # multiInitVarX[tooold,,4]
# # 
# # thinmat[,1,1]>0
# # 
# # moutz[18,1:20, "age", , 1]
# # moutz[18,1:20, "D", , 1]
# # 
# # 
# # 
# # 
# # 
# # 
# # #### eeend 7/11/23
# # # seems like the intro via thinmat works only if there's another layer growing, then with age 999. intro in empty stands works with ok ages, but off timing.
# # 
# # 
# # 
# # 
# # 
# # 
# # ########
# # 
# # 
# # # identical, besides yos 
# # thinmat[thin.intro.sites[22],,] # layer = 1
# # thinmat[thin.intro.sites[155],,] # layer = 4
# # 
# # # initclearcut: small difference in ainit
# # pout$initClearcut[thin.intro.sites[22],] #10a
# # pout$initClearcut[thin.intro.sites[155],] #8a 
# # 
# # l4introsites<- c(which(thinmat[thin.intro.sites,1,3]==4))
# # l4introsites2<- thinmat[thin.intro.sites,1,2][which(thinmat[thin.intro.sites,1,3]==4)]
# # moutz[l4introsites, 10,"age", 4, 1]
# # # ok, so nop clear pattern. all seems possible if something is introduced in layer 4
# # 
# # moutz[l4introsites2[7],,"age", , 1]
# # moutz[l4introsites2[7],,"D", , 1]
# # thinmat[l4introsites2[7], ,]# seems like this one is introduced, but in one year early, and with age=999 ---??????
# # multiInitVarX[l4introsites2[7],,]
# # 
# # 
# # moutz[l4introsites2[2],1:20,"age", , 1]
# # moutz[l4introsites2[2],1:20,"D", , 1]
# # thinmat[l4introsites2[2], ,]# this is ok (besides age 999)
# # multiInitVarX[l4introsites2[2],,]
# # 
# # 
# # moutz[l4introsites2[3],1:20,"age", , 1]
# # moutz[l4introsites2[3],1:20,"D", , 1]
# # thinmat[l4introsites2[3], ,]# this is ok (besides age 999)
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # 
# # # clearcut before something could be introduced
# # moutz[l4introsites2[1],1:20,"age", , 1]
# # moutz[l4introsites2[1],1:20,"H", , 1]
# # thinmat[l4introsites2[1], ,]
# # 
# # 
# # 
# # moutxx[thin.intro.sites, 3, "age", 1,1]
# # 
# # 
# # 
# # #hm. no exclusively, but mostly in layer 4 (often regrowth)
# # 
# # dim(initCLcutRatio_yos0.10) # just ba ratios
# # fixBAinitClearcut_1 # all 1
# # moutz[2224,1:10,7,,1]
# # thinm[2224,,]
# # 
# # multiInitVarX[2224,,]
# # 
# # moutz[2224,3:4, ,4,1]
# # 
# # initCLcutRatio_yos0.10[2224,]
# # 
# # 
# # 
# # 
# # 
# # 
# #  
# # # multiinitvar?
# #  miv <- pout$multiInitVar
# #  range(miv[,2,])
# #  table(miv[,2,]) # 4 sites aged 1095 -- not even 999?
# #  
# #  which(miv[,2,]==1095, arr.ind = T) #
# #  
# #  miv[614,,]
# #  
# #  multiInitVarX[614,,]
# # moutz[614, 1:20, 7, ,1]  
# # 
# # age999ids<- unique(which(moutz[,1,7,,1]==999, arr.ind = T)[,1])
# # # all gapfilled site ids
# # 
# # tmat <- pout$thinning
# # dim(tmat)
# # tmat[age999ids[1],,]
# # 
# #   #totharvxx[4]-harvlimxx[4]
# #   #971800.9
# #  
# # initCLcutRatio_yos0.10
# # 
# # range(multiInitVarX[,2,])
# # 
# # range(multiInitVarX[,2,])
# # 
# # 
# # av_gf[maxdevclass==1, id]
# # 
# # plot_site(1682)
# # 
# # moutz[1682, 1:20, 7, , 1]
# # multiInitVarX[1682,,]
# # 
# 2+2
# disttab[distv==8,]
#   
#   
# plot_site(316) # distv = 8
# plot_site(1109) # distv = 8
# 
# 
# disttab[distv>10 & distv<20,]
# 
# plot_site(731) # 18
# plot_site(690) # 65
# plot_site(410) # 100
# 
# 
# 
# gv <- GVmodByVegType(pout)
# ?GVmodByVegType
# 
# gc()
# ### FRANCESCO!
# 
# ## Init via thinnning demo: delay
# dc2ids <- av_gf[maxdevclass==2, unique(id)]
# 
#   sx=22
#   pout$thinning[dc2ids[sx],1,1]
#   pout$multiOut[dc2ids[sx], 1:15, "D", , 1]
#   pout$multiOut[dc2ids[sx], 1:15, "age", , 1]
#   pout$multiOut[dc2ids[sx], 1:15, "BA", , 1]
#   
# multiInitVarX[dc2ids[sx],,]
# pout$thinning[dc2ids[sx],,]
# 
# yofintro<- pout$thinning[dc2ids,1,1]
# yofintro<- pout$thinning[dc2ids,1,1]
# 
# delay <- 9
# for(sxx in dc2ids){
# yx<- pout$thinning[sxx,1,1]
# #print(pout$multiOut[sxx, yx+5, "D", ,1])
# print(any(pout$multiOut[sxx, yx+delay, "D", ,1]>0))
# #pout$multiOut[dc2ids[sx], 1:15, "D", ,1]
# }
# 
# sx <- 3
# plot_site(dc2ids[sx])
# 
# 
# 
# 
# 
# 
# 
# 
# 
# thinmat_dist[1780,,]
# pout$thinning[1780,,]
# pout$thinning[1780,3,1]
# 
# # 3 layers should be introduced with d=0.5, h=1.31 in yos 5
# 
# pout$multiOut[1780, 1:15, "age", , 1] # age in yos 1 = 2, yos 2 = 1 (and counting from then on)
# pout$multiOut[1780, 1:15, "N", , 1] # thinning matrix should introduce same ba in layers 2&3
# pout$multiOut[1780, 1:15, "D", , 1]
# pout$multiOut[1780, 1:15, "H", , 1] # all layers introduced in yos 13, and with higher values than in thinmat
# 
# # trying to follow init values through prebas initialisation procedure:
# multiInitVarX[1780,,]
# pout$multiInitVar[1780,,] # this is completely weird. species across layers are fine (which always seems to be the case). but nothing else matches. species shares off as well.
# pout$multiOut[1780,1,"species",,1]
# pout$multiOut[1780,1,"D",,1] # all zerores in first year (as intended)
# 
# # another try with siteorder
# 
# pout$multiInitVar[which(pout$siteOrder[,1]==1780),,] #not matching at all
# initPrebas$multiInitVar[1780,,] #this is fine again
# 
# # introduction in year 13 instead of 5, and starting with dbh 2 instead of 0.5
# 
# 
# # INIT AGE = 999
# # demo: sites without salvage logging 
# dv4<- disttab[distv<4,id]
# 
# 
# x=2
# pout$multiOut[dv4[x], 1:10, "age", ,1]
# multiInitVarX[dv4[x], ,]
# pout$thinning[dv4[x],,]
# 
# pout$multiOut[dv4[x], 1:10, 4, ,1]
# pout$multiOut[dv4[x],1:10,"age",,1]
# 
# table(pout$multiOut[,4,"age",4,1]==999)
# table(pout$multiOut[,4,"age",1,1]==999)
# table(pout$multiOut[,1,"age",1,1]==999)
# table(pout$multiOut[,5,"age",1,1]==999)
# table(pout$multiOut[,6,"age",1,1]==999)
# table(pout$multiOut[,7,"age",1,1]==999)
# table(pout$multiOut[,88,"age",1,1]==999)
# 
# nrow(disttab)
# #
# max(pout$multiOut[,,"age",,1])
# 
# 
# 
# # devclass 3 (via multiInitVar) is working as intended
# av_gf[maxdevclass==3, id]
# 
# multiInitVarX[1945,,]
# plot_site(1945)
# moutz[1945,1:20,7,,1]
# moutz[1945,1,4,,1]
# thinmat_dist[1945,,]
# 
# 
# 
# #
# ###
# av_gf[maxdevclass==1, id]
# moutz[1682,1:20,"D",,1]
# 
# plot_site(1682)
# 
# 
# 
# pout


