library(mgcv)
library(ggplot2)
library(reshape2)
library(ggpubr)
library(wesanderson)
library(plyr)
library(ggnewscale)
library(ggpubr)
library(ggsci)


wes_3 <- wes_palette("Chevalier1", 3, type = c("discrete"))



all_dat_f <- read.csv("../output/results/metrics_per_fold.csv")
all_dat_f[all_dat_f$Model == "Sentinel2", "Model"] <- "Sentinel-2"
all_dat_f$Tjurr2 <- NULL

## # Figure 3 Per method #####################################################
plot_res2 <- unique(all_dat_f[, names(all_dat_f) %in% c("test_fold", "Model",
                                                        "Habitat", "Site",
                                                        "variable", "Accuracy",
                                                        "Discrimination",
                                                        "Calibration")])

plot_res2 <- plot_res2[plot_res2$Site != "Kattegat_e", ]
plot_res2 <- melt(plot_res2,
                  id.vars = c("test_fold", "Model",
                              "variable", "Habitat", "Site"),
                  variable.name = "stat")
# mean per model
plot_res2 <- ddply(plot_res2, c("Model", "variable", "stat",
                                "Habitat", "Site"),
                   summarise,
                   mean_value = mean(value, na.rm = TRUE))


plot_res2$var <- factor(as.character(plot_res2$stat),
                        levels = c("Accuracy", "Calibration", "Discrimination"))

plot_res2_x <- ddply(plot_res2,
                     c("Model", "stat", "variable", "stat"),
                     summarise,
                     mean_value = median(mean_value, na.rm = TRUE))

plot_res2_x <- ddply(plot_res2_x,
                     c("Model", "stat"),
                     summarise,
                     mean_value = min(mean_value, na.rm = TRUE))

plot_res2_x$var <- factor(as.character(plot_res2_x$stat),
                          levels = c("Accuracy", "Calibration", "Discrimination"))

plot_res2_x$Approach <- plot_res2_x$Model
plot_res2$Approach <- plot_res2$Model

g <- ggplot(plot_res2[!plot_res2$Model %in% "VHR", ], aes(mean_value, variable, fill = Approach)) +
  geom_vline(data = plot_res2_x[!plot_res2_x$Model %in% "VHR", ], aes(xintercept = mean_value, col = Approach))
g <- g + geom_boxplot(position = position_dodge(preserve = "single"))
g <- g + facet_grid(~var)
g <- g + ylab("") + xlab("Average loss (CV)") + labs(tag = "A)")
g <- g + theme_classic2() + scale_fill_manual(values = wes_3)
g <- g + theme_classic2() + scale_color_manual(values = wes_3)
g <- g + scale_x_continuous(breaks = c(0, 0.25, 0.50, 0.75, 1),
                            labels = c("0", "0.25", "0.50", "0.75", "1.00"))
g <- g + theme(text = element_text(size = 16),
               panel.spacing.x = unit(2, "lines"),
               axis.text = element_text(colour = "black"))
g

## VHR
plot_res2 <- unique(all_dat_f[, names(all_dat_f) %in% c("test_fold", "Model", "Habitat", "Site",
                                                        "variable", "Accuracy",
                                                        "Discrimination", "Calibration")])
plot_res2 <- melt(plot_res2,
                  id.vars = c("test_fold", "Model",
                              "variable", "Habitat", "Site"),
                  variable.name = "stat")
# mean per model
plot_res2 <- ddply(plot_res2, c("Model", "variable", "stat",
                                "Habitat", "Site"),
                   summarise,
                   mean_value = mean(value, na.rm = TRUE))


plot_res2$var <- factor(as.character(plot_res2$stat),
                        levels = c("Accuracy", "Calibration", "Discrimination"))

plot_res2_x <- ddply(plot_res2[plot_res2$Site %in% c("Greece", "Finland"), ],
                     c("Model", "stat", "variable", "stat"),
                     summarise,
                     mean_value = median(mean_value, na.rm = TRUE))

plot_res2_x <- ddply(plot_res2_x,
                     c("Model", "stat"),
                     summarise,
                     mean_value = min(mean_value, na.rm = TRUE))

plot_res2_x$var <- factor(as.character(plot_res2_x$stat),
                          levels = c("Accuracy", "Calibration", "Discrimination"))

plot_res2_x$Approach <- plot_res2_x$Model
plot_res2$Approach <- plot_res2$Model

gg <- ggplot(plot_res2[plot_res2$Site %in% c("Greece", "Finland"), ], aes(mean_value, variable, fill = Approach)) +
  geom_vline(data = plot_res2_x, aes(xintercept = mean_value, col = Approach))
gg <- gg + geom_boxplot(position = position_dodge(preserve = "single"))
gg <- gg + facet_grid(~var)
gg <- gg + ylab("") + xlab("Average loss (CV)") + labs(tag = "B)")
gg <- gg + theme_classic2() + scale_fill_manual(values = wes_3)
gg <- gg + theme_classic2() + scale_color_manual(values = wes_3)
gg <- gg + scale_x_continuous(breaks = c(0, 0.25, 0.50, 0.75, 1),
                              labels = c("0", "0.25", "0.50", "0.75", "1.00"))
gg <- gg + theme(text = element_text(size = 16),
                 panel.spacing.x = unit(2, "lines"),
                 axis.text = element_text(colour = "black"))
gg

figure <- ggarrange(g, gg, ncol = 1, nrow = 2)
ggsave(paste0("../graphs/summary/Figure_3.jpg"),
       width = 30, height = 20, units = "cm", dpi = 400)

########################################################

col_pal <- pal_jco("default")(8)
point_alpha <- 0.4


## Data
all_dat_d <- read.csv("../output/results/metrics_per_depth.csv")
all_dat_d[all_dat_d$Site == "Estonia", "Depth"] <- abs(all_dat_d[all_dat_d$Site == "Estonia", "Depth"]) * -1
all_dat_d[all_dat_d$Model == "Sentinel2", "Model"] <- "Sentinel-2"
all_dat_d <- all_dat_d[all_dat_d$Site != "Kattegat_e", ]


all_dat_d[all_dat_d$Site == "Kattegat" &
            all_dat_d$Habitat == "SAV", "Site"] <- "Danish Straits "
all_dat_d[all_dat_d$Habitat %in% c("Algae", "SAV", "OtherSAV"), "Habitat"] <- "Multispecies"
all_dat_d[all_dat_d$Habitat %in% c("Fucus", "Kelp", "Posidonia",
                                   "Zostera"), "Habitat"] <- "Habitat forming"

all_dat_d[all_dat_d$Site == "Black_Sea", "Site"] <- "Nessebar coast"
all_dat_d[all_dat_d$Site == "Kattegat", "Site"] <- "Danish Straits"
all_dat_d[all_dat_d$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"
all_dat_d[all_dat_d$Site == "Greece", "Site"] <- "Saronikos Gulf"
all_dat_d[all_dat_d$Site == "Norway", "Site"] <- "Møre coast"
all_dat_d[all_dat_d$Site == "Estonia", "Site"] <- "NE Gulf of Riga"
all_dat_d[all_dat_d$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"
all_dat_d[all_dat_d$Site == "Finland", "Site"] <- "Bothnian Sea"


all_dat_m <- all_dat_d <- all_dat_d[, names(all_dat_d) %in% c("Depth", "Model", "Habitat", "Site",
                                                              "variable", "Accuracy",
                                                              "Discrimination", "Calibration")]

all_dat_m$Habitat <- as.factor(all_dat_m$Habitat)
all_dat_m$Site <- as.factor(all_dat_m$Site)
all_dat_m$Approach <- factor(all_dat_m$Model)

all_dat_m[all_dat_m$Discrimination %in% 1, "Discrimination"] <- 0.999
all_dat_m[all_dat_m$Discrimination %in% 0, "Discrimination"] <- 0.001
all_dat_m$ID <- paste0(all_dat_m$Site, "_", all_dat_m$Habitat, "_", all_dat_m$Approach)

stat_list <- c("Discrimination", "Accuracy", "Calibration")
stat_res <- NULL
all_ids <- unique(all_dat_m$ID)

for (i in stat_list) {
  
  for (j in all_ids) {
    
    
    mdl_dat_t <- all_dat_m[all_dat_m$ID %in% j, ]
    mdl_dat_t$stat <- mdl_dat_t[, i]
    mdl_dat_t <- mdl_dat_t[!is.na(mdl_dat_t$stat), ]
    
    if (length(unique(mdl_dat_t$Depth)) > 2) {
      mdl_t <- gam(stat ~ s(Depth, k = 3),
                   data = mdl_dat_t,
                   method = "REML",
                   family = "betar")
      
      summary(mdl_t)
      gam.vcomp(mdl_t)
      
      Depth <- data.frame(Depth = seq(0, min(mdl_dat_t$Depth),
                                      by = -0.2))
      pred_df <- merge(unique(mdl_dat_t[, names(mdl_dat_t) %in% c("Site", "Habitat", "Approach")]),
                       Depth, all = TRUE)
      
      res_t <- predict(mdl_t, newdata = pred_df,
                       type = "response", se.fit = TRUE)
      
      pred_df$var <- i
      pred_df$value <- res_t$fit
      pred_df$SE <- res_t$se.fit
      
      stat_res <- rbind(stat_res, pred_df)
    }
  }
}



#####################################################################
# Figure 4 Depth
#####################################################################

plot_res2 <- melt(all_dat_d,
                  id.vars = c("Depth", "Model", "variable",
                              "Habitat", "Site"), variable.name = "stat")

plot_res2$var <- factor(as.character(plot_res2$stat),
                        levels = c("Accuracy", "Calibration",
                                   "Discrimination"))


plot_res2$Approach <- as.factor(plot_res2$Model)

wes_3 <- wes_palette("Chevalier1", 3, type = c("discrete"))

plot_res2$Approach <- as.factor(plot_res2$Approach)
stat_res$Habitat <- as.factor(stat_res$Habitat)

stat_res$var <- factor(as.character(stat_res$var),
                       levels = c("Accuracy", "Calibration",
                                  "Discrimination"))

stat_res$CIupr <- stat_res$value + 1.96 * stat_res$SE
stat_res$CIlwr <- stat_res$value - 1.96 * stat_res$SE
plot_res2$Habitat <- as.factor(plot_res2$Habitat)

stat_res$Site_habitat <- paste0(as.character(stat_res$Site), " ", as.character(stat_res$Habitat))
plot_res2$Site_habitat <- paste0(as.character(plot_res2$Site), " ", as.character(plot_res2$Habitat))

plot_res2[plot_res2$Site_habitat == "Danish Straits  Multispecies",
          "Site_habitat"] <- "Danish Straits Multispecies (SAV)"
plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies",
          "Site_habitat"] <- "Danish Straits Multispecies"

stat_res[stat_res$Site_habitat == "Danish Straits  Multispecies",
         "Site_habitat"] <- "Danish Straits Multispecies (SAV)"
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies",
         "Site_habitat"] <- "Danish Straits Multispecies"

plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies (SAV)",
          "Site"] <- "Danish Straits (SAV)"
plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies",
          "Site"] <- "Danish Straits"

stat_res$Site <- as.character(stat_res$Site)
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies (SAV)",
         "Site"] <- "Danish Straits (SAV)"
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies",
         "Site"] <- "Danish Straits"


stat_res$Site_habitat <- as.factor(stat_res$Site_habitat)
plot_res2$Site_habitat <- as.factor(plot_res2$Site_habitat)


stat_res$Site <- factor(stat_res$Site, levels = c("Møre coast", "Bothnian Sea",
                                                  "NE Gulf of Riga", "Danish Straits",
                                                  "Danish Straits (SAV)",
                                                  "Wadden Sea", "Nessebar coast",
                                                  "Saronikos Gulf"))
plot_res2$Site <- factor(plot_res2$Site, levels = c("Møre coast", "Bothnian Sea",
                                                    "NE Gulf of Riga", "Danish Straits",
                                                    "Danish Straits (SAV)",
                                                    "Wadden Sea", "Nessebar coast",
                                                    "Saronikos Gulf"))


g <- ggplot(plot_res2[plot_res2$Habitat %in% "Habitat forming", ],
            aes(Depth, value, col = Site)) + geom_jitter(alpha = point_alpha)
g <- g + geom_line(data = stat_res[stat_res$Habitat %in% "Habitat forming", ],
                   aes(Depth, value, col = Site), lwd = 1)
g <- g + facet_wrap(Approach~var, scales = "free", ncol = 3)
g <- g + xlab("Depth (m)") + ylab("Estimated loss")
g <- g + theme_classic2() + labs(tag = "A)")
g <- g + scale_color_manual(values = col_pal[c(1, 2, 3, 6, 7, 8)])
g <- g + theme(text = element_text(size = 16),
               axis.text = element_text(colour = "black"))
g

p <- ggplot(plot_res2[!plot_res2$Habitat %in% "Habitat forming" &
                        plot_res2$Depth > -25, ],
            aes(Depth, value, col = Site)) +
  geom_jitter(alpha = point_alpha)
p <- p + geom_line(data = stat_res[!stat_res$Habitat %in% "Habitat forming", ],
                   aes(Depth, value, col = Site), lwd = 1)
p <- p + xlab("Depth (m)") + ylab("Estimated loss") + labs(tag = "B)")
p <- p + theme_classic2()
p <- p + facet_wrap(Approach~var, scales = "free", ncol = 3)
p <- p + scale_color_manual(values = col_pal[c(2, 3, 4, 5, 7)])
p <- p + theme(text = element_text(size = 16),
               axis.text = element_text(colour = "black"))
p


figure <- ggarrange(g, p, ncol = 1, nrow = 2)
ggsave(paste0("../graphs/summary/Figure_4_v2.jpg"),
       width = 35, height = 40, units = "cm", dpi = 400)


######### Water clarity

all_dat_d <- read.csv("../output/results/metrics_per_KD.csv")
all_dat_d[all_dat_d$Model == "Sentinel2", "Model"] <- "Sentinel-2"
all_dat_d <- all_dat_d[!all_dat_d$Site %in% c("Kattegat_e", "Finland", "Estonia"), ]


all_dat_d[all_dat_d$Site == "Kattegat" &
            all_dat_d$Habitat == "SAV", "Site"] <- "Danish Straits "
all_dat_d[all_dat_d$Habitat %in% c("Algae", "SAV", "OtherSAV"), "Habitat"] <- "Multispecies"
all_dat_d[all_dat_d$Habitat %in% c("Fucus", "Kelp", "Posidonia",
                                   "Zostera"), "Habitat"] <- "Habitat forming"

all_dat_d[all_dat_d$Site == "Black_Sea", "Site"] <- "Nessebar coast"
all_dat_d[all_dat_d$Site == "Kattegat", "Site"] <- "Danish Straits"
all_dat_d[all_dat_d$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"
all_dat_d[all_dat_d$Site == "Greece", "Site"] <- "Saronikos Gulf"
all_dat_d[all_dat_d$Site == "Norway", "Site"] <- "Møre coast"
all_dat_d[all_dat_d$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"

all_dat_m <- all_dat_d <- all_dat_d[, names(all_dat_d) %in% c("KD", "Model", "Habitat", "Site",
                                                              "variable", "Accuracy", 
                                                              "Discrimination", "Calibration")]

all_dat_m$Habitat <- as.factor(all_dat_m$Habitat)
all_dat_m$Site <- as.factor(all_dat_m$Site)
all_dat_m$Approach <- as.factor(all_dat_m$Model)

all_dat_m[all_dat_m$Discrimination %in% 1, "Discrimination"] <- 0.999
all_dat_m[all_dat_m$Discrimination %in% 0, "Discrimination"] <- 0.001
all_dat_m$ID <- paste0(all_dat_m$Site, "_", all_dat_m$Habitat, "_", all_dat_m$Approach)

stat_list <- c("Discrimination", "Accuracy", "Calibration")
stat_res <- NULL
all_ids <- unique(all_dat_m$ID)

for (i in stat_list) {
  
  for (j in all_ids) {
    
    
    mdl_dat_t <- all_dat_m[all_dat_m$ID %in% j, ]
    mdl_dat_t$stat <- mdl_dat_t[, i]
    mdl_dat_t <- mdl_dat_t[!is.na(mdl_dat_t$stat), ]
      
      if (length(unique(mdl_dat_t$KD)) > 2) {
        mdl_t <- gam(stat ~ s(KD, k = 3),
                     data = mdl_dat_t,
                     method = "REML",
                     family = "betar")
        KD <- data.frame(KD = seq(min(mdl_dat_t$KD), max(mdl_dat_t$KD),
                                  by = 0.01))
      
      
      pred_df <- merge(unique(mdl_dat_t[, names(mdl_dat_t) %in% c("Site", "Habitat", "Approach")]),
                       KD, all = TRUE)
      
      res_t <- predict(mdl_t, newdata = pred_df,
                       type = "response", se.fit = TRUE)
      
      pred_df$var <- i
      pred_df$value <- res_t$fit
      pred_df$SE <- res_t$se.fit
      
      stat_res <- rbind(stat_res, pred_df)
    }
  }
}




#####################################################################
# Figure 5 Water clarity
#####################################################################

plot_res2 <- melt(all_dat_d,
                  id.vars = c("KD", "Model", "variable",
                              "Habitat", "Site"), variable.name = "stat")

plot_res2$var <- factor(as.character(plot_res2$stat),
                        levels = c("Accuracy", "Calibration",
                                   "Discrimination"))

plot_res2$Approach <- as.factor(plot_res2$Model)


plot_res2$Approach <- as.factor(plot_res2$Approach)
stat_res$Habitat <- as.factor(stat_res$Habitat)

stat_res$var <- factor(as.character(stat_res$var),
                       levels = c("Accuracy", "Calibration",
                                  "Discrimination"))

stat_res$CIupr <- stat_res$value + 1.96 * stat_res$SE
stat_res$CIlwr <- stat_res$value - 1.96 * stat_res$SE
plot_res2$Habitat <- as.factor(plot_res2$Habitat)

stat_res$Site_habitat <- paste0(as.character(stat_res$Site), " ", as.character(stat_res$Habitat))
plot_res2$Site_habitat <- paste0(as.character(plot_res2$Site), " ", as.character(plot_res2$Habitat))

plot_res2[plot_res2$Site_habitat == "Danish Straits  Multispecies",
          "Site_habitat"] <- "Danish Straits Multispecies (SAV)"
plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies",
          "Site_habitat"] <- "Danish Straits Multispecies"

stat_res[stat_res$Site_habitat == "Danish Straits  Multispecies",
         "Site_habitat"] <- "Danish Straits Multispecies (SAV)"
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies",
         "Site_habitat"] <- "Danish Straits Multispecies"

plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies (SAV)",
          "Site"] <- "Danish Straits (SAV)"
plot_res2[plot_res2$Site_habitat == "Danish Straits Multispecies",
          "Site"] <- "Danish Straits"

stat_res$Site <- as.character(stat_res$Site)
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies (SAV)",
         "Site"] <- "Danish Straits (SAV)"
stat_res[stat_res$Site_habitat == "Danish Straits Multispecies",
         "Site"] <- "Danish Straits"


stat_res$Site_habitat <- as.factor(stat_res$Site_habitat)
plot_res2$Site_habitat <- as.factor(plot_res2$Site_habitat)


stat_res$Site <- factor(stat_res$Site, levels = c("Møre coast", "Bothnian Sea",
                                                  "NE Gulf of Riga", "Danish Straits",
                                                  "Danish Straits (SAV)",
                                                  "Wadden Sea", "Nessebar coast",
                                                  "Saronikos Gulf"))
plot_res2$Site <- factor(plot_res2$Site, levels = c("Møre coast", "Bothnian Sea",
                                                    "NE Gulf of Riga", "Danish Straits",
                                                    "Danish Straits (SAV)",
                                                    "Wadden Sea", "Nessebar coast",
                                                    "Saronikos Gulf"))

g <- ggplot(plot_res2[plot_res2$Habitat %in% "Habitat forming", ],
            aes(KD, value, col = Site)) + geom_jitter(alpha = point_alpha)
g <- g + geom_line(data = stat_res[stat_res$Habitat %in% "Habitat forming", ],
                   aes(KD, value, col = Site), lwd = 1)
g <- g + facet_wrap(Approach~var, ncol = 3)
g <- g + xlab(bquote("Water opacity, KD m"^-1)) + ylab("Estimated loss")
g <- g + theme_classic2() + labs(tag = "A)")
g <- g + scale_color_manual(values = col_pal[c(1, 6, 7, 8)])
g <- g + theme(text = element_text(size = 16),
               axis.text = element_text(colour = "black"),
               panel.spacing.x = unit(6, "mm"))
g

p <- ggplot(plot_res2[!plot_res2$Habitat %in% "Habitat forming", ],
            aes(KD, value, col = Site)) +
  geom_jitter(alpha = point_alpha)
p <- p + geom_line(data = stat_res[!stat_res$Habitat %in% "Habitat forming", ],
                   aes(KD, value, col = Site), lwd = 1)
p <- p + xlab(bquote("Water opacity, KD m"^-1)) + ylab("Estimated loss") + labs(tag = "B)")
p <- p + theme_classic2()
p <- p + facet_wrap(Approach~var, ncol = 3)
p <- p + scale_color_manual(values = col_pal[c(4, 5, 7)])
p <- p + theme(text = element_text(size = 16),
               axis.text = element_text(colour = "black"),
               panel.spacing.x = unit(6, "mm"))
p


figure <- ggarrange(g, p, ncol = 1, nrow = 2)
ggsave(paste0("../graphs/summary/Figure_5_v2.jpg"),
       width = 30, height = 30, units = "cm", dpi = 400)




#####################################################################
# Figure 6 TjurR2
######################################################################

all_dat_f <- read.csv("../output/results/metrics_per_fold.csv")
all_dat_f[all_dat_f$Model == "Sentinel2", "Model"] <- "Sentinel-2"

all_dat_f[all_dat_f$Habitat %in% c("SAV") &
            all_dat_f$Site %in% c("Kattegat"), "Habitat"] <- "Habitat forming"

all_dat_f[all_dat_f$Habitat %in% c("Algae", "SAV", "OtherSAV"), "Habitat"] <- "Multispecies"
all_dat_f[all_dat_f$Habitat %in% c("Fucus", "Kelp", "Posidonia",
                                   "Zostera"), "Habitat"] <- "Habitat forming"



all_dat_tjur <- unique(all_dat_f[, names(all_dat_f) %in% c("test_fold", "Tjurr2",
                                                           "variable", "Site",
                                                           "Model", "Habitat",
                                                           "Discrimination")])

all_dat_tjur <- ddply(all_dat_tjur, c("variable", "Site",
                                      "Model", "Habitat"),
                      mutate,
                      max_d = max(Discrimination),
                      mean_d = mean(Discrimination))

#####
all_dat_tjur[all_dat_tjur$Site == "Black_Sea", "Site"] <- "Nessebar coast"
all_dat_tjur[all_dat_tjur$Site == "Kattegat", "Site"] <- "Danish Straits"
all_dat_tjur[all_dat_tjur$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"
all_dat_tjur[all_dat_tjur$Site == "Greece", "Site"] <- "Saronikos Gulf"
all_dat_tjur[all_dat_tjur$Site == "Norway", "Site"] <- "Møre coast"
all_dat_tjur[all_dat_tjur$Site == "Estonia", "Site"] <- "NE Gulf of Riga"
all_dat_tjur[all_dat_tjur$Site == "Wadden_Sea", "Site"] <- "Wadden Sea"
all_dat_tjur[all_dat_tjur$Site == "Finland", "Site"] <- "Bothnian Sea"

all_dat_tjur$Approach <- all_dat_tjur$Model


all_dat_tjur_lines <- ddply(all_dat_tjur, c("Site", "variable",
                                            "Approach", "Habitat"),
                            summarise,
                            Tjurr2 = median(Tjurr2))

all_dat_tjur_lines <- ddply(all_dat_tjur_lines, c("Site", "Approach"),
                            summarise,
                            Tjurr2 = max(Tjurr2))


all_dat_tjur$Site <- factor(all_dat_tjur$Site, levels = c("Møre coast",
                                                          "Bothnian Sea",
                                                          "NE Gulf of Riga",
                                                          "Danish Straits",
                                                          "Wadden Sea",
                                                          "Nessebar coast",
                                                          "Saronikos Gulf"))

all_dat_tjur_lines$Site <- factor(all_dat_tjur_lines$Site, levels = c("Møre coast",
                                                                      "Bothnian Sea",
                                                                      "NE Gulf of Riga",
                                                                      "Danish Straits",
                                                                      "Wadden Sea",
                                                                      "Nessebar coast",
                                                                      "Saronikos Gulf"))


g <- ggplot(all_dat_tjur)
g <- g + geom_hline(data = all_dat_tjur_lines,
                    aes(yintercept = Tjurr2, col = Approach))
g <- g + scale_color_manual(values = wes_3)
g <- g + guides(color = "none")
g <- g + new_scale_color()
g <- g + geom_boxplot(aes(variable, Tjurr2,
                          fill = Approach, col = Habitat),
                      position = position_dodge(preserve = "single"))
g <- g + facet_wrap(~Site, scales = "free_x", ncol = 2)
g <- g + scale_color_manual(values = c("grey50", "black"),
                            limits = c("Habitat forming", "Multispecies"))
g <- g + scale_fill_manual(values = wes_3)
g <- g + ylim(0, 1)
g <- g + xlab("") + ylab("Average Tjur R2 (CV)")
g <- g + theme_classic2()
g <- g + scale_y_continuous(breaks = c(0, 0.25, 0.50, 0.75, 1),
                            labels = c("0", "0.25", "0.50", "0.75", "1.00"))
g <- g + theme(text = element_text(size = 16),
               legend.position = "bottom",
               legend.box = "vertical",
               axis.text = element_text(colour = "black"),
               axis.text.x = element_text(angle = 45, vjust = 1, hjust = 1))
g

ggsave(g, file = "../graphs/summary/Figure_6.jpg",
       width = 15, height = 30, units = "cm", dpi = 400)


