
library(caret)
library(gbm)
library(mgcv)
library(ggplot2)

getVarImp <- function(site, habitat = NA) {
  mdls <- c("GLM", "GAM", "BRT")
  varImpData <- NULL
  
  for (k in 1:length(mdls)) {
    mdl = mdls[k]
    
    list_mdls <- list.files(paste0("../", site, "/SDM/models/"), full.names = TRUE)
    mdl_list <- grep(paste0("/", mdl), list_mdls, value = TRUE)
    
    if (!is.na(habitat)) {
      mdl_list <- grep(habitat, mdl_list, value = TRUE)
    }
    
    
    for(i in 1:length(mdl_list)) {
      mdl_file <- mdl_list[[i]]
      load(mdl_file)
      
      if (mdl == "GLM") {
        varImpRes <- varImp(model)
        varImpRes$Variables <- rownames(varImpRes)
        varImpRes$Model <- mdl
        varImpRes$N <- i
      } else if (mdl == "GAM") {
        varImpRes <- data.frame(Overall = summary(model)$s.table[, "Chi.sq"])
        varImpRes$Variables <- rownames(varImpRes)
        varImpRes$Model <- mdl
        varImpRes$N <- i
      } else if (mdl == "BRT") {
        varImpRes <- varImp(model, model$n.trees)
        varImpRes$Variables <- rownames(varImpRes)
        varImpRes$Model <- mdl
        varImpRes$N <- i
      }
      
      varImpData <- rbind(varImpData, varImpRes)
    }
  }
  varImpData$Site <- site
  varImpData$habitat <- habitat


  g <- ggplot(varImpData, aes(Overall, Variables)) + geom_boxplot()
  g <- g + facet_wrap(~Model, scales = "free")
  g <- g + ylab("") + xlab("Relative variable importance")
  g <- g + theme_classic() + theme(legend.background = element_rect("white"),
                                   legend.title = element_blank(),
                                   text = element_text(size = 16),
                                   axis.text = element_text(size = 16))
  g
  
  ggsave(paste0("../graphs/VarImp/", site, "_", habitat, ".png"),
         height = 4, width = 15)
  
  return(varImpData)
  
}


##
varimpt <- getVarImp(site = "Greece", habitat = NA)
varimpt <- getVarImp(site = "Finland", habitat = "OtherSAV")
varimpt <- getVarImp(site = "Finland", habitat = "Fucus")
varimpt <- getVarImp(site = "Estonia", habitat = "OtherSAV")
varimpt <- getVarImp(site = "Estonia", habitat = "Fucus")
varimpt <- getVarImp(site = "Norway", habitat = NA)
varimpt <- getVarImp(site = "Black_Sea", habitat = "Zostera")
varimpt <- getVarImp(site = "Black_Sea", habitat = "Algae")
varimpt <- getVarImp(site = "Wadden_Sea", habitat = NA)
varimpt <- getVarImp(site = "Kattegat", habitat = "SAV")
varimpt <- getVarImp(site = "Kattegat", habitat = "Algae")

# varimpt <- getVarImp(site = "Kattegat_e", habitat = "SAV")
# varimpt <- getVarImp(site = "Kattegat_e", habitat = "Algae")





