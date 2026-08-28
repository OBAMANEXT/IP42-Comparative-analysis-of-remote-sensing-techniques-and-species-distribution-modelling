## Function that fits all the required SDM models

set.seed(7)
FitModels <- function(habitat, site, env_var,
                      gam_formula, glm_formula, LR) {
  
  library(dismo)
  library(gbm)
  library(lme4)
  library(mgcv)
  
  
  # load(paste0("../", site, "/data/habitat_data/", site, "_habitat_data_init.RData"))
  load(paste0("R:/Spatial_block/", site, "/", site, "_habitat_data_init.RData"))
  dat <- as.data.frame(dat)
  dat[, "y"] <- 0
  dat[dat$hab_class %in% habitat, ]$y <- 1
  
  folds <- unique(dat$test_fold)
  folds <- folds[!is.na(folds)]
  
  for (i in 1:length(folds)) {
    dat$test <- dat[, names(dat) %in% paste0("fold_", i, "_test")]
    dat$train <- dat[, names(dat) %in% paste0("fold_", i, "_train")]
    
    dat_train <- dat[dat$train == TRUE, ]
  
    
    ## Mallit
    ## BRT
    
    model <- gbm.step(learning.rate = LR,
                      tree.complexity = 3,
                      bag.fraction = 0.7,
                      data = dat_train,
                      gbm.x = env_var,
                      gbm.y = "y",
                      family = "bernoulli",
                      max.trees = 50000,
                      verbose = FALSE,
                      plot.main = TRUE)
    
    save(model, file = paste0("../", site, "/SDM/models/BRT_",
                              site, "_",
                              habitat, "_",
                              i, ".Rdata"))
    
    dat[dat$test %in% c(TRUE), "BRT"] <- gbm::predict.gbm(model,
                                                            newdata = dat[dat$test %in% TRUE, ],
                                                            n.trees = model$gbm.call$best.trees,
                                                            type = "response")
    
    rm(model)
    print("BRT done")
    
    ## GAM
    model <- gam(gam_formula,
                 family = binomial,
                 data = dat_train,
                 method = "REML")
    
    summary(model)
    dat[dat$test %in% TRUE, "GAM"] <- predict(model,
                                                   newdata = dat[dat$test %in% TRUE, ],
                                                   type = "response")
    
    
    save(model, file = paste0("../", site, "/SDM/models/GAM_",
                              site, "_",
                              habitat, "_",
                              i, ".Rdata"))
    
    rm(model)
    print("GAM done")
    
    ## GLM
    model <- glm(glm_formula,
                 family = binomial,
                 data = dat_train)
    
    summary(model)
    
    
    dat[dat$test %in% TRUE, "GLM"] <- predict(model,
                                                   newdata = dat[dat$test %in% TRUE, ],
                                                   type = "response")
    
    save(model, file = paste0("../", site, "/SDM/models/GLM_",
                              site, "_",
                              habitat, "_",
                              i, ".Rdata"))
    
    rm(model)
    print("GLM done")
  }
  
  save(dat, file = paste0("../", site, "/SDM/mdl_predictions_", site, "_", habitat, ".Rdata"))
  
  
  
  ## Fit and save final models
  ## Mallit
  ## BRT
  
  model <- gbm.step(learning.rate = LR,
                    tree.complexity = 3,
                    bag.fraction = 0.7,
                    data = dat,
                    gbm.x = env_var,
                    gbm.y = "y",
                    family = "bernoulli",
                    max.trees = 50000,
                    verbose = FALSE,
                    plot.main = TRUE)
  
  save(model, file = paste0("../", site, "/SDM/models/FULL_BRT_",
                            site, "_",
                            habitat, ".Rdata"))
  rm(model)
  print("BRT done FINAL")
  
  ## GAM
  model <- gam(gam_formula,
               family = binomial,
               data = dat,
               method = "REML")
  
  
  save(model, file = paste0("../", site, "/SDM/models/FULL_GAM_",
                            site, "_",
                            habitat, ".Rdata"))
  
  rm(model)
  print("GAM done FINAL")
  
  ## GLM
  model <- glm(glm_formula,
               family = binomial,
               data = dat)
  
  save(model, file = paste0("../", site, "/SDM/models/FULL_GLM_",
                            site, "_",
                            habitat, ".Rdata"))
  
  rm(model)
  print("GLM done FINAL")
  
  
  
}