av_gf<- fread("data/gfdat_laststage_v0.1.csv")
av_ps<- fread("data/psdat_laststage_v0.1.csv")

av_gf
av_gf[vkilled_tot>=10, harv_prior:=T]
av_gf[vkilled_tot<10, harv_prior:=F]
av_ps[V_killedstorm>=10, harv_prior:=T]
av_ps[V_killedstorm<10, harv_prior:=F]


sites_harvprio_10m3<- c(av_ps[V_killedstorm>=10, unique(id)], av_gf[vkilled_tot>=10, unique(id)])
sites_noharvprio_10m3<- c(av_ps[V_killedstorm<10, unique(id)], av_gf[vkilled_tot<10, unique(id)])

n_harvprio_10m3 <- length(sites_harvprio_10m3)
n_noharvprio_10m3 <- length(sites_noharvprio_10m3)

#!! double accounting!
table(sites_harvprio_10m3%in%sites_noharvprio_10m3)
# n_noharvprio_10m3+84
# --> 22 non->10m3 ids got in the dataset; again different vkilledtots in gf cohorts/some zeroes --> solved elsewhere, get from trere


load("data/pout_dist1_pharv0_mgmt.reg.none1-3_psregrcorrected_run2.Rdata")
dim(siteorderx)
siteorderx[1:n_harvprio_10m3,3] <- sample(sites_harvprio_10m3, length(sites_harvprio_10m3), replace=F) #
siteorderx[(n_harvprio_10m3+1):(n_harvprio_10m3+n_noharvprio_10m3),3] <- sample(sites_noharvprio_10m3, length(sites_noharvprio_10m3), replace=F) #