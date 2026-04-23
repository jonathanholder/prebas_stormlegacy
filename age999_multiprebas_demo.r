initSeedling.def <- c(1.31,0.5,0.0431969,0.2,NA)

names(initSeedling.def) <- c("H","dbh","BA","hc","Ac")



initClearcut = initSeedling.def

multiInitClearCut<- matrix(initClearcut,nSites,5,byrow = T)


Ainits <- multiInitClearCut[,5]
xx <- min(10,nYearsX)
Ainits <- multiInitClearCut[,5]
for(xd in 1:nSites){
  if(is.na(Ainits[xd])) {
    Ainits[xd] = max(round(6 + 2* siteInfo[xd,3] - 0.005*mean(multiETS[siteInfo[xd,2],1:xx]) + 2.25+2),2)
    multiInitClearCut[xd,5] = 999.
  }
} 