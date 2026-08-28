## Get stats per observation

library(ggplot2)
library(reshape)
library(sf)
library(terra)

stat_sdm <- data.frame(area = c("Finland", "Finland",
                                "Norway", "Wadden_Sea",
                                "Greece", "Estonia", "Estonia",
                                "Kattegat", "Kattegat",
                                "Black_Sea", "Black_Sea"),
                       file = c("../Finland/SDM/mdl_predictions_Finland_Fucus.Rdata",
                                "../Finland/SDM/mdl_predictions_Finland_OtherSAV.Rdata",
                                "../KD/mdl_predictions_Norway_Kelp.Rdata",
                                "../KD/mdl_predictions_Wadden_Sea_Zostera.Rdata",
                                "../KD/mdl_predictions_Greece_Posidonia.Rdata",
                                "../Estonia/SDM/mdl_predictions_Estonia_OtherSAV.Rdata",
                                "../Estonia/SDM/mdl_predictions_Estonia_Fucus.Rdata",
                                "../KD/mdl_predictions_Kattegat_SAV.Rdata",
                                "../KD/mdl_predictions_Kattegat_Algae.Rdata",
                                "../KD/mdl_predictions_Black_Sea_Algae.Rdata",
                                "../KD//mdl_predictions_Black_Sea_Zostera.Rdata"),
                       KD_var = c("KD", "KD",
                                  "KD", "KD", "KD",
                                  "KD", "KD",
                                  "KD", "KD",
                                  "KD", "KD"),
                       habitat = c("Fucus", "OtherSAV",
                                   "Kelp", "Zostera",
                                   "Posidonia",
                                   "OtherSAV", "Fucus",
                                   "SAV", "Algae",
                                   "Algae", "Zostera"))


dat_sub <- NULL

for (j in 1:nrow(stat_sdm)) {
  
  area <- stat_sdm[j, "area"]
  load(stat_sdm[j, "file"])
  habitat <- stat_sdm[j, "habitat"]
  
  ## Turn the direction
  names(dat)[names(dat) == paste0(stat_sdm[j, "KD_var"])] <- "KD"
  # if (stat_sdm[j, "KD_var"] == "zsd") {
  #   dat$KD <- NA
  # }
  
  dat[, "y"] <- 0
  dat[dat$hab_class %in% habitat, "y"] <- 1
  
  dat$Depth <- round(dat$depth)
  
  ######
  dat_t <- melt(dat[, names(dat) %in% c("BRT", "GAM", "GLM", "y",
                                        "depth", "Depth", "test_fold", "KD")],
                id.vars = c("y", "test_fold", "depth", "Depth", "KD"))
  
  
  dat_t$Site <- area
  dat_t$Model <- "SDM"
  dat_t$Habitat <- habitat
  
  dat_sub <- rbind(dat_sub, dat_t)
  
}

### Remote sensing predictions

rs_files_init <- list.files("R:/Spatial_block/results_KD/", full.names = TRUE)
rs_files_init <- rs_files_init[grep(".gpkg", rs_files_init)]

stat_rf <- data.frame(area = c("Finland", "Finland",
                               "FinlandVHR", "FinlandVHR",
                               "Kattegat", "Kattegat",
                               "Black_Sea", "Black_Sea",
                               "Estonia", "Estonia",
                               "Greece", "GreeceVHR",
                               "Norway", "Wadden_Sea"),
                      KD_var = c("KD", "KD",#"zsd", "zsd",
                                 "KD", "KD",# "zsd", "zsd",
                                 "KD", "KD",
                                 "KD", "KD",
                                 "KD", "KD", #"zsd", "zsd",
                                 "KD", "KD",
                                 "KD", "KD"),
                      habitat = c("Fucus", "OtherSAV",
                                  "Fucus", "OtherSAV",
                                  "Algae", "SAV",
                                  "Algae", "Zostera",
                                  "Fucus", "OtherSAV",
                                  "Posidonia", "Posidonia",
                                  "Kelp", "Zostera"))

for (i in 1:nrow(stat_rf)) {
  site <- stat_rf[i, "area"]
  habitat <- stat_rf[i, "habitat"]
  file <- grep(paste0(site, "_", "preds"), rs_files_init, value = TRUE)
  dat <- read_sf(file)
  
  dat <- as.data.frame(st_drop_geometry(dat))
  
  dat <- dat[!is.na(dat$test_fold), ]
  names(dat)[names(dat) == paste0("proba_RF_", habitat)] <- "RF"
  names(dat)[names(dat) == paste0("proba_SVM_", habitat)] <- "SVM"
  names(dat)[names(dat) == paste0("proba_XGB_", habitat)] <- "XGB"
  names(dat)[names(dat) == paste0(stat_rf[i, "KD_var"])] <- "KD"
  dat$Depth <- round(dat$depth)
  
  
  # if (stat_rf[i, "KD_var"] == "zsd")  {
  #   dat$KD <- NA
  #   
  # }
  
  dat[, "y"] <- 0
  dat[dat$hab_class_ml %in% habitat, "y"] <- 1
  # dat <- dat[!dat$hab_class_ml %in% c("Deep_water"), ]
  
  
  ######
  dat_t <- melt(dat[, names(dat) %in% c("y", "depth", "Depth",
                                        "RF", "XGB", "SVM",
                                        "test_fold", "KD")],
                id.vars = c("y", "test_fold", "depth", "Depth", "KD"))
  
  dat_t$Site <- site
  dat_t$Model <- "Sentinel2"
  dat_t$Habitat <- habitat
  dat_t$test_fold <- gsub("_test", "", dat_t$test_fold)
  
  dat_sub <- rbind(dat_sub, dat_t)
  print(i)
  
}

## Edit VHR methods
dat_sub[dat_sub$Site %in% c("FinlandVHR", "GreeceVHR"), "Model"] <- "VHR"
dat_sub[dat_sub$Site %in% "GreeceVHR", "Site"] <- "Greece"
dat_sub[dat_sub$Site %in% "FinlandVHR", "Site"] <- "Finland"

write.csv(dat_sub, row.names = FALSE, "../output/results/combined_predictions.csv")

