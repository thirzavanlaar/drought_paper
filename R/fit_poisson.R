

##################
# Questions:
#- Fit per Wuchsgebiet? Or over all data, everything all together?
#- Data split in two (conifer vs broadleaf) -> instead use a dummy variable
#- Can I then see per tree species how much each variable contributes? Or which variable causes the difference?
#- Fit on dwd data and/or historic data and then use that model for the future scenarios?
#- Does it matter that it is timeseries? (not independent) Or how to do this? What does my df with data look like?
#- Age and basal area from weham data or from 4C output!?!?
#- Interaction terms - read documentation in R
#- Input var nfk -> -> isn't this weird since I target var is directly based on this? (nfk<40% is a drought day)

###################
# Original script: figures_conversion/ndh_lbh_diff_droughtdays_newlogmodel.R


# file with for every forest plot its coordinates, etc. this contains the
# reference to which climate data should be used for that plot.
# one row per plot (48503)
# WSTAT: identifier for the climate data files
# id2: used to identifiy in the 4c code
# id: this connects to id column in weham (plot_id)
# wgeb: the wuchsgeboet to which the plot belongs
get_simdat <- function() {
  climsoil<-read.table("data/climsoil_dwd6121_4180_bwi3.txt",header=T,sep=";")
  climsoil<-climsoil[order(climsoil$id2),]
  
  return(climsoil)
}

# for every plot contains the tree species and age, diameter, etc. 
# id: connects to climdat. identifier for plot (plot_id)
# each row in this corresponds to a "representative tree"; there can be many
# such trees in one plot
get_weham <- function() {
  weham <- readRDS("data/WEHAM_KNOW_b23_baeume_plus_vereinigung.rds")
  weham$id <- paste(weham$TNR, weham$ENR, sep = "x")
  
  return(weham)
}

# matrix of (n_years x n_plots) with the corresponding number of drought days
get_dwdall_2022 <- function() {
  # This is the old data! #TODO
  dwd1 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_1_7000.rds")
  dwd2 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_7001_14000.rds")
  dwd3 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_14001_21000.rds")
  dwd4 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_21001_28000.rds")
  dwd5 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_28001_35000.rds")
  dwd6 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_35001_42000.rds")
  dwd7 <- readRDS("data/dwd6122_bwi3/outlist_dwd6122_day40_42001_48503.rds")
  dwdall <- cbind(dwd1, dwd2, dwd3, dwd4, dwd5, dwd6, dwd7)
  
  return(dwdall)
}


# to run locally:
simdat <- get_simdat()
wehamdata <- get_weham()
climDWD <- readRDS("data/dwd6122_star_newvariables_difens.rds")
dwdall <- get_dwdall_2022()

# climDWD: yearly mean values for each of the WSTAT grid cells in the climate datasets.
poisson_dwd <- function(simdat, wehamdata, climDWD, dwdall) {
  
  # these are the WSTAT identifiers
  namcli <- names(climDWD)
  # these are just the WSTAT
  idcli <- as.integer(as.numeric(sapply(namcli, function(x) {
    return(unlist(strsplit(x, "b"))[1])
  })))
  #str(idcli) # -> 60034, 60035, 60041, etc
  # not used anywhere
  # idcli.scen <- seq(1, 340) + 10000
  
  wgebv <- unique(simdat$wgeb)[order(unique(simdat$wgeb))] #these are the Wuchsgebiete I think
  
  wgeblist <- list()
  
  for (i in seq(along = wgebv)) { # for each WG (wuchsgebiet)
    indplot <- which(simdat$wgeb == wgebv[i]) # which plots it contains
    traetmp <- simdat$id[simdat$wgeb == wgebv[i]] # ids of those plots (plot_id)
    
    # every plot has one WSTAT; same WSTAT can belong to many plots.
    # indcli is WSTAT in the WG
    indcli <- which(idcli %in% simdat$WSTAT[simdat$wgeb == wgebv[i]]) 
    # tree data for the WG. Ba3 is tree species
    tmp.weham <- subset(wehamdata, id %in% traetmp & !is.na(Ba3))
    # indices nadel and laub:
    indNB <- which(tmp.weham$Ba3 < 100)
    indLB <- which(tmp.weham$Ba3 >= 100)
    # basal area nadel and laub:
    # these are grouped by plot_id within the WG. one plot can appear in both
    gfNB <- tapply((tmp.weham$Bhd3[indNB]**2 * pi / 4) * tmp.weham$N_ha3[indNB] / 1000000, tmp.weham$id[indNB], sum)
    gfLB <- tapply((tmp.weham$Bhd3[indLB]**2 * pi / 4) * tmp.weham$N_ha3[indLB] / 1000000, tmp.weham$id[indLB], sum)
    # average age nadel and laub:
    alterNB <- tapply(tmp.weham$Al_ba3[indNB], tmp.weham$id[indNB], mean, na.rm = T)
    alterLB <- tapply(tmp.weham$Al_ba3[indLB], tmp.weham$id[indLB], mean, na.rm = T)
    
    # basal area all (?): this does not count plots twice if they appear in both categories
    gfAL <- tapply((tmp.weham$Bhd3**2 * pi / 4) * tmp.weham$N_ha3 / 1000000, tmp.weham$id, sum)
    ##################################################
    # Anteil nadel and laub (?):
    # names(gfNB): names of all plots that contain NB trees.
    # TODO: implement this like a smart person would.
    gfantNB <- mapply(function(x, y) {
      return(x / gfAL[names(gfAL) == y])
    }, x = as.numeric(gfNB), y = names(gfNB))
    gfantLB <- mapply(function(x, y) {
      return(x / gfAL[names(gfAL) == y])
    }, x = as.numeric(gfLB), y = names(gfLB))
    ###################################################
    # categorize plots as nadel or laub:
    # TODO: use needleleaf proportion and all plots instead of splitting in two groups.
    lbhid <- names(gfantLB[gfantLB > 0.5])
    ndhid <- names(gfantNB[gfantNB >= 0.5])
    indLplot <- which(simdat$id %in% lbhid)
    indNplot <- which(simdat$id %in% ndhid)
    
    # if enough plots:
    if (length(indLplot) > 2 & length(indNplot) > 2) {
      # these are plots
      indbwi3N <- which(ndhid %in% simdat$id)
      indbwi3L <- which(lbhid %in% simdat$id)
      
      # dataframe with stand info: one row is a one plot in one year; both tree types
      # TODO: xdf should have one row for each (year x plot) combination, and the 
      # variables that correspond to it. maybe check for plot_id being in simdat,
      # although that might always be the case (by construction).
      xdf <- data.frame(
        bart = as.factor(c(rep("N", length(indbwi3N) * 62), rep("L", length(indbwi3L) * 62))),
        alter = c(rep(alterNB[indbwi3N], each = 62), rep(alterLB[indbwi3L], each = 62)), 
        gf = c(rep(gfNB[indbwi3N], each = 62), rep(gfLB[indbwi3L], each = 62)),
        year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
        trae = c(rep(ndhid[indbwi3N], each = 62), rep(lbhid[indbwi3L], each = 62))
      )
      
      indcliN <- sapply(simdat$WSTAT[indNplot], function(x) {
        return(which(idcli == x))
      })
      indcliL <- sapply(simdat$WSTAT[indLplot], function(x) {
        return(which(idcli == x))
      })
      
      # Dataframe with climate variables
      climxdf <- data.frame(
        year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
        cliid = c(rep(simdat$WSTAT[indNplot], each = 62), rep(simdat$WSTAT[indLplot], each = 62)),
        traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
        MAT = c(as.vector(sapply(climDWD[indcliN], function(x) {
          return(x$MAT)
        })), as.vector(sapply(climDWD[indcliL], function(x) {
          return(x$MAT)
        }))),
        MAP = c(as.vector(sapply(climDWD[indcliN], function(x) {
          return(x$MAP)
        })), as.vector(sapply(climDWD[indcliL], function(x) {
          return(x$MAP)
        }))),
        vegKWB = c(as.vector(sapply(climDWD[indcliN], function(x) {
          return(x$vegKWB)
        })), as.vector(sapply(climDWD[indcliL], function(x) {
          return(x$vegKWB)
        }))),
        gdd5 = c(as.vector(sapply(climDWD[indcliN], function(x) {
          return(x$gdd5)
        })), as.vector(sapply(climDWD[indcliL], function(x) {
          return(x$gdd5)
        })))
      )
      
      # Merge stand and climate variables
      inxdf <- merge(xdf, climxdf, by.x = c("trae", "year"), by.y = c("traid", "year"))
  
      # dataframe with dpaw40 and rootnfk
      drallN <- dwdall[, indNplot]
      drallL <- dwdall[, indLplot]
      
      inydf <- data.frame(
        year = rep(seq(1961, 2022), length(indbwi3N) + length(indbwi3L)),
        traid = c(rep(simdat$id[indNplot], each = 62), rep(simdat$id[indLplot], each = 62)),
        nfk = c(rep(simdat$rootNFK[indNplot], each = 62), rep(simdat$rootNFK[indLplot], each = 62)),
        drall = c(as.vector(drallN), as.vector(drallL))
      )
      
      # merge dataframes
      inalldf <- merge(inxdf, inydf, by.x = c("trae", "year"), by.y = c("traid", "year"))
      
      # Prepare complete dataframe for model fitting
      ina <- apply(inalldf, 1, function(x) {
        return(all(!is.na(x)))
      })
      
      inalldf <- inalldf[ina, ]
      inalldf0 <- inalldf[inalldf$drall > 0, ]
      inmodN <- inalldf0[inalldf0$bart == "N", ]
      inmodL <- inalldf0[inalldf0$bart == "L", ]
      
      # Model prep. models are fitted on a data frame with one row per year per plot.
      modN <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodN)
      modL <- lm(drall ~ alter + gf + MAT + MAP + vegKWB + gdd5 + nfk, data = inmodL)
      
      standvL <- unique(paste(inmodL$nfk, inmodL$alter, inmodL$gf, sep = "X"))
      standvN <- unique(paste(inmodN$nfk, inmodN$alter, inmodN$gf, sep = "X"))
      
      predcollect <- numeric()
      modcollect <- numeric()
      predyear <- integer()
      modyear <- integer()
      
      # I think here a model is fitted on every laubholz stand and then averaged
      for (xx in seq(along = standvL)) {
        nfktmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[1])
        altertmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[2])
        gftmp <- as.numeric(unlist(strsplit(standvL[xx], split = "X"))[3])
        modeldat <- inmodL[abs(1 - inmodL$nfk / nfktmp) < 0.001 & abs(1 - inmodL$alter / altertmp) < 0.001 & abs(1 - inmodL$gf / gftmp) < 0.001, ]
        newdata <- data.frame(
          MAT = apply(sapply(climDWD[indcliL], function(x) {
            return(x$MAT)
          }), 1, mean),
          MAP = apply(sapply(climDWD[indcliL], function(x) {
            return(x$MAP)
          }), 1, mean),
          vegKWB = apply(sapply(climDWD[indcliL], function(x) {
            return(x$vegKWB)
          }), 1, mean),
          gdd5 = apply(sapply(climDWD[indcliL], function(x) {
            return(x$gdd5)
          }), 1, mean),
          nfk = rep(nfktmp, 62), alter = rep(altertmp, 62), gf = rep(gftmp, 62)
        )
        lh.predict <- predict.lm(modL, newdata = newdata, interval = "conf")
        predcollect <- c(predcollect, lh.predict[, 1])
        modcollect <- c(modcollect, modeldat$drall)
        predyear <- c(predyear, 1961:2022)
        modyear <- c(modyear, modeldat$year)
      }
      
      predmean <- tapply(predcollect, predyear, mean, na.rm = T)
      modmean <- rep(NA, length(1961:2022))
      modmeanp <- tapply(modcollect, modyear, mean, na.rm = T)
      modmean[which(seq(1961, 2022) %in% as.integer(names(modmeanp)))] <- modmeanp
      fitmod <- summary(lm(predmean ~ modmean))
      png(paste0("_targets/user/figures/lindwd6122_", wgebv[i], ".png"),
          width = 14, height = 14, units = "cm", res = 300, pointsize = 10
      )
      par(mfrow = c(2, 1), mar = c(3, 5, 5, 0.5))
      plot(as.integer(names(predmean)), predmean,
           type = "n", ylim = c(-50, 300), xlab = "", ylab = expression(paste("", italic(D[paw40]), " [days]")),
           main = "broad-leaf"
      )
      lines(1961:2022, predmean, lty = 2)
      lines(1961:2022, modmean, col = "red")
      text(1961, 250, paste0("R<U+FFFD>= ", round(fitmod$adj.r.squared, digits = 2)), pos = 4)
      legend("topright", c("prediction linear model", "simulation 4C"), lty = c(2, 1), col = c("black", "red"), bty = "n", cex = 0.8)
      
      
      # Here the regression for nadelholz
      predcollect <- numeric()
      modcollect <- numeric()
      predyear <- integer()
      modyear <- integer()
      
      for (xx in seq(along = standvN)) {
        nfktmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[1])
        altertmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[2])
        gftmp <- as.numeric(unlist(strsplit(standvN[xx], split = "X"))[3])
        modeldat <- inmodN[abs(1 - inmodN$nfk / nfktmp) < 0.001 & abs(1 - inmodN$alter / altertmp) < 0.001 & abs(1 - inmodN$gf / gftmp) < 0.001, ]
        newdata <- data.frame(
          MAT = apply(sapply(climDWD[indcliN], function(x) {
            return(x$MAT)
          }), 1, mean),
          MAP = apply(sapply(climDWD[indcliN], function(x) {
            return(x$MAP)
          }), 1, mean),
          vegKWB = apply(sapply(climDWD[indcliN], function(x) {
            return(x$vegKWB)
          }), 1, mean),
          gdd5 = apply(sapply(climDWD[indcliN], function(x) {
            return(x$gdd5)
          }), 1, mean),
          nfk = rep(nfktmp, 62), alter = rep(altertmp, 62), gf = rep(gftmp, 62)
        )
        nh.predict <- predict.lm(modN, newdata = newdata, interval = "conf")
        predcollect <- c(predcollect, nh.predict[, 1])
        modcollect <- c(modcollect, modeldat$drall)
        predyear <- c(predyear, 1961:2022)
        modyear <- c(modyear, modeldat$year)
      }
      predmean <- tapply(predcollect, predyear, mean, na.rm = T)
      modmean <- rep(NA, length(1961:2022))
      modmeanp <- tapply(modcollect, modyear, mean, na.rm = T)
      modmean[which(seq(1961, 2022) %in% as.integer(names(modmeanp)))] <- modmeanp
      fitmod <- summary(lm(predmean[!is.na(modmean)] ~ modmean[!is.na(modmean)]))
      plot(as.integer(names(predmean)), predmean,
           type = "n", ylim = c(-50, 300), xlab = "", ylab = expression(paste("", italic(D[paw40]), " [days]")),
           main = "needle-leaf"
      )
      lines(1961:2022, predmean, lty = 2)
      lines(1961:2022, modmean, col = "red")
      text(1961, 250, paste0("R<U+FFFD>= ", round(fitmod$adj.r.squared, digits = 2)), pos = 4)
      # legend("topright",c("prediction linear model","simulation 4C"),lty=c(2,1),col=c("black","red"))
      dev.off()
      
      
    } else {
      modN <- NA
      modL <- NA
      wgeblist[[i]] <- list(wgeb = wgebv[i], modN = NA, modL = NA)
      next
    }
    
    wgeblist[[i]] <- list(
      wgeb = wgebv[i], modN = modN, sum.modN = summary(modN), modL = modL, sum.modL = summary(modL), gfNB = gfNB, gfLB = gfLB, gfAL = gfAL,
      gfantNB = gfantNB, gfantLB = gfantLB, daframe = inalldf0, newdata = newdata, nh.predict = nh.predict, lh.predict = lh.predict
    )
    
    
    }
    
  return(wgeblist)
  
  
}


