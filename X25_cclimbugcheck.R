source("r/functions_brosock.R")

#load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter_tshootx3_1re1ru_dharv0.5_mreactFALSE_run1.Rdata")

load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter0.8_tshootx4.1_1re1ru_dharv0.5_mreactFALSE_run1.Rdata")
load("data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thin+_cclimiter0.8_tshootx4.2_1re1ru_dharv0.7_mreactFALSE_run1.Rdata")
load("data/prebasout/pout_dist0_pharv0_mgmt.reg.updt.full_thin+_krein1.5_cclim0.8_tshoot6_7re10ru_dharv0.8_mreactFALSE_run8.Rdata")

harvtab<- data.table(year=1:100, target=harvlimxx[,1], realised=totharvxx)
harvtab[, all(target<realised)==T]

ggplot(harvtab)+
  geom_line(aes(x=year, y=target, col="target"))+
  geom_line(aes(x=year, y=realised, col="realised"))

plot_mgmtareas(mx=moutxx, cutareas=cutareasxx, plotarea=1621.909/7, ylim=2e5)

plot_ccthin(moutxx)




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



yx <- 7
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
  geom_hline(yintercept = totharvxx[yx]*0.9, col="blue")+
  geom_hline(yintercept = harvlimxx[yx,1], col="red")
  
px



  
so_tharv[2220:2305, ]
so_tharv[1:100, ]
so_tharv[1000:1010, ]
so_tharv[2000:2110, ]
harvlimxx


