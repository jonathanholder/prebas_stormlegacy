load("data/prebasout/pout_dist0_pharv0_mgmt.reg.none1-2_salvlog.v1.1_run6.Rdata")
so_d0<- siteorderxx
toth_d0 <- totharvxx
mout_d0 <- moutxx
tmat_d0<- thinmatxx


load("data/prebasout/pout_dist1_pharv0_mgmt.reg.none1-2_salvlog.v1.1_run6.Rdata")
so_d1<- siteorderxx
toth_d1 <- totharvxx
mout_d1 <- moutxx
tmat_d1<- thinmatxx


so_d0[1:10,3]
so_d1[1:10,3]

so_d0[1:10,5]
so_d1[1:10,5]

so_d0[1:100,3]
so_d1[1:100,3]

mout_d1[1:106, ]

so_d1[1:108,3]%in%sites_harvprio_10m3

mout_d1[sites_harvprio_10m3, 3, 37, 1,1]
# ok, manual thinning/disturbance not counted towards harvlim (many zeroes, even though all have at least 10m3 disturbed)
mout_d1[sites_harvprio_10m3, 2:3, 30, 1,1]
# growing stock reduction is there, though

tmat_d1[sites_harvprio_10m3[1],,]
tmat_d1[sites_harvprio_10m3, 4:6, 7]
