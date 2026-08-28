## Get stats per observation
set.seed(77)

library(ggplot2)
library(reshape)
library(dismo)
library(PresenceAbsence)


### Functions to calculate metrics
calc_accuracy <- function(dat_t) {
  Accuracy <- mean(abs(dat_t$y - dat_t$value))
  return(Accuracy)
}

calc_discrimination <- function(dat_t) {
  
  discrimination <- evaluate(p = as.vector(dat_t[dat_t$y %in% 1, "value"]),
                             a = as.vector(dat_t[dat_t$y %in% 0, "value"]))@auc
  discrimination <- 1 - discrimination
  return(discrimination)
}

calc_precision <- function(dat_t) {
  Precision <- mean(sqrt(dat_t$value * (1 - dat_t$value)))
  return(Precision)
}

calc_calibration <- function(dat_t) {
  dat_bins <- quantile(dat_t[, "value"],  probs = seq(0, 1, 0.1))
  dat_bins[[1]] <- 0
  
  for (i in 1:10) {
    dat_tt <- dat_t[dat_t$value > dat_bins[[i]] &
                      dat_t$value <= dat_bins[[i + 1]], ]
    
    calib_t <- mean(abs(dat_tt$y - dat_tt$value), na.rm = TRUE)
    dat_t[dat_t$value > dat_bins[[i]] &
            dat_t$value <= dat_bins[[i + 1]], "Calibration"] <- calib_t
  }
  
  calibration <- mean(dat_t$Calibration, na.rm = TRUE)
  return(calibration)
}

calc.tjurr2 = function(data.in, pred) {
  
  preds.at.obs1 = data.in[data.in[, "y"] %in% 1, pred]
  preds.at.obs0 = data.in[data.in[, "y"] %in% 0, pred]
  
  tr2 = sum(preds.at.obs1) / length(preds.at.obs1) - sum(preds.at.obs0) /
    length(preds.at.obs0)
  return(tr2)
}


dat_all <- read.csv("../output/results/combined_predictions.csv")
dat_all[dat_all$Site %in% "Black_Sea" &
          !is.na(dat_all$test_fold), "test_fold"] <- "fold_1"

dat_all$KD <- round(dat_all$KD, 1)
dat_all[dat_all$value < 0 &
          !is.na(dat_all$value), ]$value <- NA
dat_all <- dat_all[!is.na(dat_all$test_fold), ]
dat_all <- dat_all[!is.na(dat_all$value), ]

site_habitat <- unique(dat_all[, names(dat_all) %in% c("Site", "Habitat",
                                                       "variable", "Model")])

dat_depth <- dat_seabed_par <- dat_all

for (j in 1:nrow(site_habitat)) {
  site <- site_habitat[j, "Site"]
  habitat <- site_habitat[j, "Habitat"]
  variable <- site_habitat[j, "variable"]
  model <- site_habitat[j, "Model"]
  
  ### Per fold
  folds <- unique(dat_all[dat_all$Site %in% site, ]$test_fold) # paste0("fold_", 1:10)#
  for (i in 1:length(folds)) {
    test_fold <- folds[[i]]
    
    ## Accuracy
    dat_all[dat_all$Site %in% site &
              dat_all$Habitat %in% habitat &
              dat_all$variable %in% variable &
              dat_all$Model %in% model &
              dat_all$test_fold %in% test_fold &
              !is.na(dat_all$value), "Accuracy"] <-
      calc_accuracy(dat_all[dat_all$Site %in% site &
                              dat_all$Habitat %in% habitat &
                              dat_all$variable %in% variable &
                              dat_all$Model %in% model &
                              dat_all$test_fold %in% test_fold &
                              !is.na(dat_all$value), ])
    
    ## Precision
    dat_all[dat_all$Site %in% site &
              dat_all$Habitat %in% habitat &
              dat_all$variable %in% variable &
              dat_all$Model %in% model &
              dat_all$test_fold %in% test_fold &
              !is.na(dat_all$value), "Precision"] <-
      calc_precision(dat_all[dat_all$Site %in% site &
                               dat_all$Habitat %in% habitat &
                               dat_all$variable %in% variable &
                               dat_all$Model %in% model &
                               dat_all$test_fold %in% test_fold &
                               !is.na(dat_all$value), ])
    
    ## Calibration
    dat_all[dat_all$Site %in% site &
              dat_all$Habitat %in% habitat &
              dat_all$variable %in% variable &
              dat_all$Model %in% model &
              dat_all$test_fold %in% test_fold &
              !is.na(dat_all$value), "Calibration"] <-
      calc_calibration(dat_all[dat_all$Site %in% site &
                                 dat_all$Habitat %in% habitat &
                                 dat_all$variable %in% variable &
                                 dat_all$Model %in% model &
                                 dat_all$test_fold %in% test_fold &
                                 !is.na(dat_all$value), ])
    
    ## Discrimination
    # if (nrow(dat_all[dat_all$Site %in% site &
    #                  dat_all$Habitat %in% habitat &
    #                  dat_all$variable %in% variable &
    #                  dat_all$Model %in% model &
    #                  dat_all$test_fold %in% test_fold, ]) > 0) {
      dat_all[dat_all$Site %in% site &
                dat_all$Habitat %in% habitat &
                dat_all$variable %in% variable &
                dat_all$Model %in% model &
                dat_all$test_fold %in% test_fold &
                !is.na(dat_all$value), "Discrimination"] <-
        calc_discrimination(dat_all[dat_all$Site %in% site &
                                      dat_all$Habitat %in% habitat &
                                      dat_all$variable %in% variable &
                                      dat_all$Model %in% model &
                                      dat_all$test_fold %in% test_fold &
                                      !is.na(dat_all$value), ])
    # }
    
    
    ## Tjurr2
    dat_all[dat_all$Site %in% site &
              dat_all$Habitat %in% habitat &
              dat_all$variable %in% variable &
              dat_all$Model %in% model &
              dat_all$test_fold %in% test_fold &
              !is.na(dat_all$value), "Tjurr2"] <-
      calc.tjurr2(dat_all[dat_all$Site %in% site &
                            dat_all$Habitat %in% habitat &
                            dat_all$variable %in% variable &
                            dat_all$Model %in% model &
                            dat_all$test_fold %in% test_fold &
                            !is.na(dat_all$value), ], "value")
    
    
  }
  
  ##### Change per depth
  depth_tab <- table(dat_depth[dat_depth$Site %in% site &
                                 dat_depth$Habitat %in% habitat &
                                 dat_depth$Model %in% model &
                                 dat_depth$variable %in% variable, "Depth"],
                     dat_depth[dat_depth$Site %in% site &
                                 dat_depth$Habitat %in% habitat &
                                 dat_depth$Model %in% model &
                                 dat_depth$variable %in% variable, "y"])
  
  depth_range_full <- sort(as.numeric(unique(rownames(depth_tab))), decreasing = TRUE)
  depth_tab <- depth_tab[rowSums(depth_tab > 0) %in% 2, ]
  depth_range <- sort(as.numeric(unique(rownames(depth_tab))), decreasing = TRUE)
  
  for (k in 1:length(depth_range_full)) {
    Depth <- depth_range_full[[k]]
    depth_range_auc <- Depth %in% depth_range
    
    ## Accuracy
    dat_depth[dat_depth$Site %in% site &
                dat_depth$Habitat %in% habitat &
                dat_depth$variable %in% variable &
                dat_depth$Model %in% model &
                dat_depth$Depth %in% Depth, "Accuracy"] <-
      calc_accuracy(dat_depth[dat_depth$Site %in% site &
                                dat_depth$Habitat %in% habitat &
                                dat_depth$variable %in% variable &
                                dat_depth$Model %in% model &
                                dat_depth$Depth %in% Depth, ])
    
    ## Precision
    dat_depth[dat_depth$Site %in% site &
                dat_depth$Habitat %in% habitat &
                dat_depth$variable %in% variable &
                dat_depth$Model %in% model &
                dat_depth$Depth %in% Depth, "Precision"] <-
      calc_precision(dat_depth[dat_depth$Site %in% site &
                                 dat_depth$Habitat %in% habitat &
                                 dat_depth$variable %in% variable &
                                 dat_depth$Model %in% model &
                                 dat_depth$Depth %in% Depth, ])
    
    ## Calibration
    dat_depth[dat_depth$Site %in% site &
                dat_depth$Habitat %in% habitat &
                dat_depth$variable %in% variable &
                dat_depth$Model %in% model &
                dat_depth$Depth %in% Depth, "Calibration"] <-
      calc_calibration(dat_depth[dat_depth$Site %in% site &
                                   dat_depth$Habitat %in% habitat &
                                   dat_depth$variable %in% variable &
                                   dat_depth$Model %in% model &
                                   dat_depth$Depth %in% Depth, ])
    
    ## Discrimination
    if (depth_range_auc) {
      dat_depth[dat_depth$Site %in% site &
                  dat_depth$Habitat %in% habitat &
                  dat_depth$variable %in% variable &
                  dat_depth$Model %in% model &
                  dat_depth$Depth %in% Depth, "Discrimination"] <-
        calc_discrimination(dat_depth[dat_depth$Site %in% site &
                                        dat_depth$Habitat %in% habitat &
                                        dat_depth$variable %in% variable &
                                        dat_depth$Model %in% model &
                                        dat_depth$Depth %in% Depth, ])
    }
    
  }
  
  ##### Turbidity
  
  # if (!site %in% c("Estonia", "Finland")) {
  dat_seabed_par <- dat_seabed_par[!is.na(dat_seabed_par$KD), ]
  seabed_par_tab <- table(dat_seabed_par[dat_seabed_par$Site %in% site &
                                           dat_seabed_par$Habitat %in% habitat &
                                           dat_seabed_par$variable %in% variable &
                                           dat_seabed_par$Model %in% model &
                                           !is.na(dat_seabed_par$value), "KD"],
                          dat_seabed_par[dat_seabed_par$Site %in% site &
                                           dat_seabed_par$Habitat %in% habitat &
                                           dat_seabed_par$variable %in% variable &
                                           dat_seabed_par$Model %in% model &
                                           !is.na(dat_seabed_par$value), "y"])
  seabed_par_range_full <- sort(as.numeric(unique(rownames(seabed_par_tab))), decreasing = TRUE)
  seabed_par_tab <- seabed_par_tab[rowSums(seabed_par_tab > 0) %in% 2, ]
  seabed_par_range <- sort(as.numeric(unique(rownames(seabed_par_tab))), decreasing = TRUE)
  
  for (l in 1:length(seabed_par_range_full)) {
    KD <- seabed_par_range_full[[l]]
    seabed_par_range_AUC <- KD %in% seabed_par_range
    
    ## Accuracy
    dat_seabed_par[dat_seabed_par$Site %in% site &
                     dat_seabed_par$Habitat %in% habitat &
                     dat_seabed_par$variable %in% variable &
                     dat_seabed_par$Model %in% model &
                     dat_seabed_par$KD %in% KD &
                     !is.na(dat_seabed_par$value), "Accuracy"] <-
      calc_accuracy(dat_seabed_par[dat_seabed_par$Site %in% site &
                                     dat_seabed_par$Habitat %in% habitat &
                                     dat_seabed_par$variable %in% variable &
                                     dat_seabed_par$Model %in% model &
                                     dat_seabed_par$KD %in% KD &
                                     !is.na(dat_seabed_par$value), ])
    
    ## Precision
    dat_seabed_par[dat_seabed_par$Site %in% site &
                     dat_seabed_par$Habitat %in% habitat &
                     dat_seabed_par$variable %in% variable &
                     dat_seabed_par$Model %in% model &
                     dat_seabed_par$KD %in% KD &
                     !is.na(dat_seabed_par$value), "Precision"] <-
      calc_precision(dat_seabed_par[dat_seabed_par$Site %in% site &
                                      dat_seabed_par$Habitat %in% habitat &
                                      dat_seabed_par$variable %in% variable &
                                      dat_seabed_par$Model %in% model &
                                      dat_seabed_par$KD %in% KD &
                                      !is.na(dat_seabed_par$value), ])
    
    ## Calibration
    dat_seabed_par[dat_seabed_par$Site %in% site &
                     dat_seabed_par$Habitat %in% habitat &
                     dat_seabed_par$variable %in% variable &
                     dat_seabed_par$Model %in% model &
                     dat_seabed_par$KD %in% KD &
                     !is.na(dat_seabed_par$value), "Calibration"] <-
      calc_calibration(dat_seabed_par[dat_seabed_par$Site %in% site &
                                        dat_seabed_par$Habitat %in% habitat &
                                        dat_seabed_par$variable %in% variable &
                                        dat_seabed_par$Model %in% model &
                                        dat_seabed_par$KD %in% KD &
                                        !is.na(dat_seabed_par$value), ])
    
    ## Discrimination
    if (seabed_par_range_AUC) {
      dat_seabed_par[dat_seabed_par$Site %in% site &
                       dat_seabed_par$Habitat %in% habitat &
                       dat_seabed_par$variable %in% variable &
                       dat_seabed_par$Model %in% model &
                       dat_seabed_par$KD %in% KD &
                       !is.na(dat_seabed_par$value), "Discrimination"] <-
        calc_discrimination(dat_seabed_par[dat_seabed_par$Site %in% site &
                                             dat_seabed_par$Habitat %in% habitat &
                                             dat_seabed_par$variable %in% variable &
                                             dat_seabed_par$Model %in% model &
                                             dat_seabed_par$KD %in% KD &
                                             !is.na(dat_seabed_par$value), ])
    }
    
    # }
  }
  
}

dat_all <- unique(dat_all[, names(dat_all) %in% c("test_fold", "variable", "Site", "Model",
                                                  "Habitat", "Accuracy", "Precision",
                                                  "Calibration", "Discrimination", "Tjurr2")])
write.csv(dat_all, row.names = FALSE, file = paste0("../output/results/metrics_per_fold.csv"))

dat_depth <- unique(dat_depth[, names(dat_depth) %in% c("Depth", "variable", "Site", "Model",
                                                        "Habitat", "Accuracy", "Precision",
                                                        "Calibration", "Discrimination", "Tjurr2")])
write.csv(dat_depth, row.names = FALSE, file = paste0("../output/results/metrics_per_depth.csv"))

dat_seabed_par <- unique(dat_seabed_par[, names(dat_seabed_par) %in% c("KD", "variable", "Site", "Model",
                                                                       "Habitat", "Accuracy", "Precision",
                                                                       "Calibration", "Discrimination", "Tjurr2")])
write.csv(dat_seabed_par, row.names = FALSE, file = paste0("../output/results/metrics_per_KD.csv"))

