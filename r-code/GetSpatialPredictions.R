

GetPredictions <- function(site, habitat) {
  library(dismo)
  library(gbm)
  library(lme4)
  library(mgcv)
  library(terra)
  
  
  env_data <- rast(paste0("../", site,
                          "/data/environmental_variables/",
                          site, "_environmenta_variables.tif"))
  
  # BRT
  load(paste0("../", site, "/SDM/models/FULL_BRT_", site,
              "_", habitat, ".Rdata"))
  mdl_pred <- terra::predict(object = env_data,
                             model = model,
                             na.rm = TRUE,
                             n.trees = model$gbm.call$best.trees,
                             type = "response")
  
  mdl_pred <- round(mdl_pred * 100)
  rm(model)
  writeRaster(mdl_pred,
              file = paste0("../summary_rasters/",
                            site, "_", habitat,
                            "_BRT_model.tif"), datatype = "FLT4S",
              overwrite = TRUE)
  
  ## GAM
  load(paste0("../", site, "/SDM/models/FULL_GAM_", site,
              "_", habitat, ".Rdata"))
  mdl_pred <- terra::predict(object = env_data,
                             model = model,
                             na.rm = TRUE,
                             type = "response")
  
  mdl_pred <- round(mdl_pred * 100)
  rm(model)
  writeRaster(mdl_pred,
              file = paste0("../summary_rasters/",
                            site, "_", habitat,
                            "_GAM_model.tif"), datatype = "FLT4S",
              overwrite = TRUE)
  
  ## GLM
  load(paste0("../", site, "/SDM/models/FULL_GLM_", site,
              "_", habitat, ".Rdata"))
  mdl_pred <- terra::predict(object = env_data,
                             model = model,
                             na.rm = TRUE,
                             type = "response")
  
  mdl_pred <- round(mdl_pred * 100)
  rm(model)
  writeRaster(mdl_pred,
              file = paste0("../summary_rasters/",
                            site, "_", habitat,
                            "_GLM_model.tif"), datatype = "FLT4S",
              overwrite = TRUE)
  
}



GetPredictions(site = "Black_Sea", habitat = "Zostera")
GetPredictions(site = "Black_Sea", habitat = "Algae")
GetPredictions(site = "Estonia", habitat = "Fucus")
GetPredictions(site = "Estonia", habitat = "OtherSAV")
GetPredictions(site = "Greece", habitat = "Posidonia")

## Some adjustments to rasterstacks to remove factorial classes not in the models
# env_data[[1]][env_data[[1]] == 6] <- NA
# env_data[[1]][env_data[[1]] == 10] <- NA
GetPredictions(site = "Wadden_Sea", habitat = "Zostera")
# env_data <- env_data[[c(1:4, 6)]]
# env_data[[5]] <- as.factor(env_data[[5]])
GetPredictions(site = "Finland", habitat = "Fucus")
GetPredictions(site = "Finland", habitat = "OtherSAV")
# env_data[[5]][env_data[[5]] %in% c("Fine mud or Sandy mud or Muddy sand", "Fine mud",
#                                    "Mixed sediment", "Rock or other hard substrata")] <- NA
GetPredictions(site = "Norway", habitat = "Kelp")
# env_data[[3]][env_data[[3]] %in% c("Mixed sediment", "Fine mud", "Sandy mud")] <- NA

GetPredictions(site = "Kattegat", habitat = "SAV")
GetPredictions(site = "Kattegat", habitat = "Algae")
