load("/scratch/project_2000994/jholder/reswp2_25/data/prebasout/pout_dist1_pharv0_mgmt.reg.updt.full_thinbug.fxd_7re10ru_dharv0.4_mreactTRUE_run1.Rdata")
moutxx

source("r/functions.R")
source("r/functions_brosock.R")
mx<- mout_to_dt(1:43, moutxx)

disttab <- fread("data/disttab_v0.1.csv")

# checking if the total disturbed volume (from inputs prior to prebas implementation) correspond to the runs with mreact=T

disttab
disttab[, sum(distv)/2616] # total dist:                          1.7   m3/ha
disttab[distv<4, sum(distv)/2616] # below 4m3, left unmanaged:    0.25
disttab[distv>=4 & distv<20, sum(distv)/2616] # just salvlog:     0.63
disttab[distv>=20, sum(distv)/2616] # salvlog + priorisation:     0.76

# direct impact after management (from difftab & plotting in X25_perturbationplotting_v0.2.R): 0.5

1.7-0.9*0.76-0.9*0.63
mx[, length(unique(site))/7]
disttab[distv<4, sum(distv)/2616] # below 4m3, left unmanaged:    0.25
nrow(disttab)
nrow(disttab[distv<4,])
nrow(disttab[distv>=4 & distv<20,])
nrow(disttab[distv>20,])



disttab[, mean(distv)] # total dist:                          1.7   m3/ha
disttab[distv<4, mean(distv)] # below 4m3, left unmanaged:    0.25
disttab[distv>=4 & distv<20, mean(distv)] # just salvlog:     0.63
disttab[distv>=20, mean(distv)] # salvlog + priorisation:     0.76



