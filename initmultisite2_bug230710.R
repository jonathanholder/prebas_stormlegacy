initmultisite2<- function (nYearsMS, pCROBAS = pCROB, pHcMod = pHcM, pPRELES = pPREL, 
          etmodel = 0, pYASSO = pYAS, pAWEN = parsAWEN, siteInfo = NA, 
          multiInitVar = NA, multiThin = NA, multiNthin = NA, multiInitClearCut = NA, 
          fixBAinitClarcut = 1, initCLcutRatio = NA, areas = NA, PAR, 
          TAir, VPD, Precip, CO2, multiP0 = NA, soilC = NA, weatherYasso = NA, 
          litterSize = litterSizeDef, soilCtot = NA, defaultThin = 1, 
          ClCut = 1, energyCut = 0, inDclct = NA, inAclct = NA, yassoRun = 0, 
          smoothP0 = 1, smoothETS = 1, smoothYear = 5, HcModV = 2) 
{
  nSites <- length(nYearsMS)
  if (all(is.na(areas))) 
    areas <- rep(1, nSites)
  if (all(is.na(siteInfo))) {
    siteInfo = matrix(c(1, 1, 3, 160, 0, 0, 20, 3, 3, 413, 
                        0.45, 0.118), nSites, 12, byrow = T)
    siteInfo[, 1] <- 1:nSites
  }
  colnames(siteInfo) <- c("siteID", "climID", "siteType", "SWinit", 
                          "CWinit", "SOGinit", "Sinit", "nLayers", "nSpecies", 
                          "soildepth", "effective field capacity", "permanent wilting point")
  nLayers <- siteInfo[, 8]
  climIDs <- siteInfo[, 2]
  allSp = max(siteInfo[, 9])
  varNam <- getVarNam()
  nVar <- length(varNam)
  nClimID <- length(unique(climIDs))
  if (!all((1:nClimID) %in% climIDs) | length(climIDs) != nSites) 
    return("check consistency between weather inputs and climIDs")
  if (nClimID == 1) {
    nClimID = 2
    climIDs[1] <- 2
    siteInfo[1, 2] <- 2
    PAR = matrix(PAR, 2, length(PAR), byrow = T)
    TAir = matrix(TAir, 2, length(TAir), byrow = T)
    VPD = matrix(VPD, 2, length(VPD), byrow = T)
    Precip = matrix(Precip, 2, length(Precip), byrow = T)
    CO2 <- matrix(CO2, 2, length(CO2), byrow = T)
  }
  maxYears <- max(nYearsMS)
  maxNlayers <- max(nLayers)
  layerNam <- paste("layer", 1:maxNlayers)
  multiOut <- array(0, dim = c(nSites, (maxYears), nVar, maxNlayers, 
                               2), dimnames = list(site = NULL, year = NULL, variable = varNam, 
                                                   layer = layerNam, status = c("stand", "thinned")))
  multiEnergyWood <- array(0, dim = c(nSites, (maxYears), maxNlayers, 
                                      2), dimnames = list(site = NULL, year = NULL, layer = layerNam, 
                                                          variable = c("volume", "biomass")))
  initClearcut = c(1.5, 0.5, 0.0431969, 0, NA)
  if (all(is.na(multiInitClearCut))) 
    multiInitClearCut <- matrix(initClearcut, nSites, 5, 
                                byrow = T)
  if (all(is.na(soilC))) 
    soilC <- array(0, dim = c(nSites, maxYears, 5, 3, maxNlayers))
  if (all(is.na(soilCtot))) 
    soilCtot <- matrix(0, nSites, maxYears)
  if (all(is.na(weatherYasso))) {
    weatherYasso <- array(0, dim = c(nClimID, maxYears, 3))
    if (nClimID > 1) {
      weatherYasso[, , 1] <- t(apply(TAir[, 1:(maxYears * 
                                                 365)], 1, aTmean, maxYears))
      weatherYasso[, , 3] <- t(apply(TAir[, 1:(maxYears * 
                                                 365)], 1, aTampl, maxYears))
      weatherYasso[, , 2] <- t(apply(Precip[, 1:(maxYears * 
                                                   365)], 1, aPrecip, maxYears))
    }
    else {
      weatherYasso[1, , 1] <- aTmean(TAir[1, 1:(maxYears * 
                                                  365)], maxYears)
      weatherYasso[1, , 3] <- aTampl(TAir[1, 1:(maxYears * 
                                                  365)], maxYears)
      weatherYasso[1, , 2] <- aPrecip(Precip[1, 1:(maxYears * 
                                                     365)], maxYears)
    }
  }
  if (length(defaultThin) == 1) 
    defaultThin = as.double(rep(defaultThin, nSites))
  if (length(ClCut) == 1) 
    ClCut = as.double(rep(ClCut, nSites))
  if (length(energyCut) == 1) 
    energyCut = as.double(rep(energyCut, nSites))
  if (length(inDclct) == 1) 
    inDclct = matrix(inDclct, nSites, allSp)
  if (length(inAclct) == 1) 
    inAclct = matrix(inAclct, nSites, allSp)
  if (length(inDclct) == nSites) 
    inDclct = matrix(inDclct, nSites, allSp)
  if (length(inAclct) == nSites) 
    inAclct = matrix(inAclct, nSites, allSp)
  if (length(yassoRun) == 1) 
    yassoRun = as.double(rep(yassoRun, nSites))
  multiETS <- matrix(NA, nClimID, maxYears)
  for (climID in 1:nClimID) {
    nYearsX <- max(nYearsMS[which(climIDs == climID)])
    Temp <- TAir[climID, 1:(365 * nYearsX)] - 5
    ETS <- pmax(0, Temp, na.rm = T)
    ETS <- matrix(ETS, 365, nYearsX)
    ETS <- colSums(ETS)
    multiETS[climID, (1:nYearsX)] <- ETS
    xx <- min(10, nYearsX)
    Ainit = 6 - 0.005 * mean(ETS[1:xx]) + 2.25
    sitesClimID <- which(climIDs == climID)
    multiInitClearCut[sitesClimID, 5] <- replace(multiInitClearCut[sitesClimID, 
                                                                   5], which(is.na(multiInitClearCut[sitesClimID, 5])), 
                                                 round(Ainit))
  }
  for (xd in 1:nSites) multiInitClearCut[xd, 5] = multiInitClearCut[xd, 
                                                                    5] + 2 * siteInfo[xd, 3]
  ETSthres <- 1000
  ETSmean <- rowMeans(multiETS)
  if (smoothETS == 1 & maxYears > 1) {
    for (i in 2:maxYears) multiETS[, i] <- multiETS[, (i - 
                                                         1)] + (multiETS[, i] - multiETS[, (i - 1)])/min(i, 
                                                                                                         smoothYear)
  }
  multiETS[which(is.na(multiETS))] <- 0
  for (i in 1:nSites) {
    if (ClCut[i] == 1 & all(is.na(inDclct[i, ]))) 
      inDclct[i, ] <- c(ClCutD_Pine(ETSmean[climIDs[i]], 
                                    ETSthres, siteInfo[i, 3]), ClCutD_Spruce(ETSmean[climIDs[i]], 
                                                                             ETSthres, siteInfo[i, 3]), ClCutD_Birch(ETSmean[climIDs[i]], 
                                                                                                                     ETSthres, siteInfo[i, 3]))
    if (ClCut[i] == 1 & all(is.na(inAclct[i, ]))) 
      inAclct[i, ] <- c(ClCutA_Pine(ETSmean[climIDs[i]], 
                                    ETSthres, siteInfo[i, 3]), ClCutA_Spruce(ETSmean[climIDs[i]], 
                                                                             ETSthres, siteInfo[i, 3]), ClCutA_Birch(ETSmean[climIDs[i]], 
                                                                                                                     ETSthres, siteInfo[i, 3]))
    if (any(!is.na(inDclct[i, ]))) 
      inDclct[i, is.na(inDclct[i, ])] <- max(inDclct[i, 
      ], na.rm = T)
    if (all(is.na(inDclct[i, ]))) 
      inDclct[i, ] <- 9999999.99
    if (any(!is.na(inAclct[i, ]))) 
      inAclct[i, is.na(inAclct[i, ])] <- max(inAclct[i, 
      ], na.rm = T)
    if (all(is.na(inAclct[i, ]))) 
      inAclct[i, ] <- 9999999.99
  }
  maxThin <- max(multiNthin)
  if (all(is.na(multiThin))) {
    multiNthin <- rep(0, nSites)
    maxThin <- 2
    multiThin <- array(0, dim = c(nSites, maxThin, 9))
    multiThin[, , 9] <- -999
  }
  multiThin[is.na(multiThin)] <- -999
  multiweather <- array(-999, dim = c(nClimID, maxYears, 365, 
                                      5))
  for (i in 1:nClimID) {
    nYearsX <- max(nYearsMS[which(climIDs == i)])
    weatherPreles <- array(c(PAR[i, 1:(365 * nYearsX)], TAir[i, 
                                                             1:(365 * nYearsX)], VPD[i, 1:(365 * nYearsX)], Precip[i, 
                                                                                                                   1:(365 * nYearsX)], CO2[i, 1:(365 * nYearsX)]), dim = c(365, 
                                                                                                                                                                           nYearsX, 5))
    weatherPreles <- aperm(weatherPreles, c(2, 1, 3))
    multiweather[i, (1:nYearsX), , ] <- weatherPreles
  }
  if (all(is.na(multiP0))) {
    multiP0 <- array(NA, dim = c(nClimID, maxYears, 2))
    for (climID in 1:nClimID) {
      nYearsX <- max(nYearsMS[which(climIDs == climID)])
      P0 <- PRELES(DOY = rep(1:365, nYearsX), PAR = PAR[climID, 
                                                        1:(365 * nYearsX)], TAir = TAir[climID, 1:(365 * 
                                                                                                     nYearsX)], VPD = VPD[climID, 1:(365 * nYearsX)], 
                   Precip = Precip[climID, 1:(365 * nYearsX)], CO2 = rep(380, 
                                                                         (365 * nYearsX)), fAPAR = rep(1, (365 * nYearsX)), 
                   LOGFLAG = 0, p = pPRELES)$GPP
      P0 <- matrix(P0, 365, nYearsX)
      multiP0[climID, (1:nYearsX), 1] <- colSums(P0)
    }
    if (smoothP0 == 1 & maxYears > 1) {
      multiP0[, 1, 2] <- multiP0[, 1, 1]
      for (i in 2:maxYears) multiP0[, i, 2] <- multiP0[, 
                                                       (i - 1), 2] + (multiP0[, i, 1] - multiP0[, (i - 
                                                                                                     1), 2])/min(i, smoothYear)
    }
    else {
      multiP0[, , 2] <- multiP0[, , 1]
    }
  }
  multiP0[which(is.na(multiP0))] <- 0
  if (all(is.na(multiInitVar))) {
    multiInitVar <- array(NA, dim = c(nSites, 7, maxNlayers))
    multiInitVar[, 1, ] <- rep(1:maxNlayers, each = nSites)
    multiInitVar[, 3, ] <- initClearcut[1]
    multiInitVar[, 4, ] <- initClearcut[2]
    multiInitVar[, 5, ] <- initClearcut[3]/maxNlayers
    multiInitVar[, 6, ] <- initClearcut[4]
    multiInitVar[, 2, ] <- matrix(multiInitClearCut[, 5], 
                                  nSites, maxNlayers)
    for (ikj in 1:maxNlayers) {
      p_ksi <- pCROBAS[38, multiInitVar[, 1, ikj]]
      p_rhof <- pCROBAS[15, multiInitVar[, 1, ikj]]
      p_z <- pCROBAS[11, multiInitVar[, 1, ikj]]
      Lc <- multiInitVar[, 3, ikj] - multiInitVar[, 6, 
                                                  ikj]
      A <- as.numeric(p_ksi/p_rhof * Lc^p_z)
      multiInitVar[, 7, ikj] <- A
    }
    multiInitVar[which(is.na(multiInitVar))] <- 0
  }
  else {
    if (maxNlayers == 1) {
      multiInitVar <- array(aaply(multiInitVar, 1, findHcNAs, 
                                  pHcMod, HcModV), dim = c(nSites, 7, 1))
    }
    else {
      multiInitVar <- aaply(multiInitVar, 1, findHcNAs, 
                            pHcMod, HcModV)
    }
    for (ikj in 1:maxNlayers) {
      not0 <- which(multiInitVar[, 3, ikj] > 0)
      p_ksi <- pCROBAS[38, multiInitVar[not0, 1, ikj]]
      p_rhof <- pCROBAS[15, multiInitVar[not0, 1, ikj]]
      p_z <- pCROBAS[11, multiInitVar[not0, 1, ikj]]
      Lc <- multiInitVar[not0, 3, ikj] - multiInitVar[not0, 
                                                      6, ikj]
      A <- as.numeric(p_ksi/p_rhof * Lc^p_z)
      multiInitVar[not0, 7, ikj] <- A
    }
  }
  if (length(fixBAinitClarcut) == 1) 
    fixBAinitClarcut = rep(fixBAinitClarcut, nSites)
  if (all(is.na(initCLcutRatio))) {
    if (maxNlayers == 1) {
      initCLcutRatio <- rep(1, nSites)
    }
    else {
      initCLcutRatio <- multiInitVar[, 5, ]/rowSums(multiInitVar[, 
                                                                 5, ])
    }
  }
  initVarX <- abind(multiInitVar, matrix(siteInfo[, 3], nSites, 
                                         maxNlayers), along = 2)
  biomasses <- array(apply(initVarX, 1, initBiomasses, pCro = pCROBAS), 
                     dim = c(11, maxNlayers, nSites))
  biomasses <- aperm(biomasses, c(3, 1, 2))
  biomasses[which(is.na(biomasses))] <- 0
  multiOut[, 1, c(33, 25, 47:49, 24, 32, 50, 51, 31, 30), , 
           1] <- biomasses
  for (i in 1:maxNlayers) {
    sitex <- which(multiInitVar[, 3, i] == 0)
    multiOut[sitex, , , i, ] <- 0
  }
  multiSiteInit <- list(multiOut = multiOut, multiEnergyWood = multiEnergyWood, 
                        nSites = nSites, nClimID = nClimID, nLayers = nLayers, 
                        maxYears = maxYears, maxThin = maxThin, nYears = nYearsMS, 
                        areas = areas, thinning = multiThin, pCROBAS = pCROBAS, 
                        allSp = allSp, siteInfo = siteInfo, maxNlayers = maxNlayers, 
                        nThinning = multiNthin, fAPAR = matrix(0.7, nSites, maxYears), 
                        initClearcut = multiInitClearCut, fixBAinitClarcut = fixBAinitClarcut, 
                        initCLcutRatio = initCLcutRatio, ETSy = multiETS, P0y = multiP0, 
                        multiInitVar = multiInitVar, weather = multiweather, 
                        DOY = 1:365, pPRELES = pPRELES, etmodel = etmodel, soilC = soilC, 
                        pYASSO = pYASSO, pAWEN = pAWEN, weatherYasso = weatherYasso, 
                        litterSize = litterSize, soilCtot = soilCtot, defaultThin = defaultThin, 
                        ClCut = ClCut, energyCut = energyCut, inDclct = inDclct, 
                        inAclct = inAclct, dailyPRELES = array(-999, dim = c(nSites, 
                                                                             (maxYears * 365), 3)), yassoRun = yassoRun, smoothP0 = smoothP0, 
                        smoothETS = smoothETS)
  return(multiSiteInit)
}
