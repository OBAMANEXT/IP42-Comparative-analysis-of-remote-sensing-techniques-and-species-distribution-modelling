library(ggplot2)
library(reshape2)
library(ggpubr)
library(plyr)


## Per fold data
all_dat <- read.csv("../output/results/metrics_per_fold.csv")
all_dat$Model <- paste0(all_dat$Model, " - ", all_dat$variable)
all_dat$Site <- paste0(all_dat$Site, " ", all_dat$Habitat)
sites <- unique(all_dat$Site)

all_dat_d <- read.csv("../output/results/metrics_per_depth.csv")
all_dat_d[all_dat_d$Site == "Estonia", "Depth"] <- abs(all_dat_d[all_dat_d$Site == "Estonia", "Depth"]) * -1
all_dat_d$Model <- paste0(all_dat_d$Model, " - ", all_dat_d$variable)
all_dat_d$Site <- paste0(all_dat_d$Site, " ", all_dat_d$Habitat)

all_dat_k <- read.csv("../output/results/metrics_per_KD.csv")
## Turns Secchi the same way as other variables
all_dat_k[all_dat_k$Site == "Estonia", "KD"] <- all_dat_k[all_dat_k$Site == "Estonia", ]$KD *-1
all_dat_k$Model <- paste0(all_dat_k$Model, " - ", all_dat_k$variable)
all_dat_k$Site <- paste0(all_dat_k$Site, " ", all_dat_k$Habitat)


###########
for (i in 1:length(sites)) {
  
  site <- sites[i]
  dat_t <- all_dat[all_dat$Site == site, ]
  
  dat_dd <- all_dat_d[all_dat_d$Site == site, ]
  
  dat_k <- all_dat_k[all_dat_k$Site == site, ]
  
  plot_res <- melt(dat_t[, names(dat_t) %in% c("test_fold", "Model",
                                               "Accuracy", #"Precision",
                                               "Discrimination", "Calibration")],
                   variable_name = "variable",
                   id.vars = c("test_fold", "Model"))
  
  plot_res$variable <- factor(as.character(plot_res$variable),
                              levels = c("Accuracy", "Calibration",#"Precision",
                                         "Discrimination"))
  
  if (site %in% c("Black_Sea Zostera", "Black_Sea Algae")) {
    
    g <- ggplot(plot_res, aes(variable, value, color = Model)) +
      geom_boxplot()
    g <- g + ylim(0, 1)
    g <- g + xlab("") + ylab("Loss (leave-one-out)")
    g <- g + theme_classic() + scale_color_brewer(palette = "Set3")
    g <- g + theme(text = element_text(size = 16),
                   axis.text = element_text(colour = "black"))
    g
    
  } else {
    
    g <- ggplot(plot_res, aes(variable, value, fill = Model)) +
      geom_boxplot()
    g <- g + ylim(0, 1)
    g <- g + xlab("") + ylab("Average loss (10 fold CV)")
    g <- g + theme_classic() + scale_fill_brewer(palette = "Set3")
    g <- g + theme(text = element_text(size = 16),
                   axis.text = element_text(colour = "black"))
    g
    
  }
  
  d <- ggplot(dat_dd, aes(Depth, Discrimination, col = Model)) +
    geom_line() + geom_point()
  d <- d + xlab("Depth") + ylab("Discrimination loss") + ylim(0, 1)
  d <- d + theme_classic() + scale_color_brewer(palette = "Set3")
  d <- d + theme(legend.title = element_blank(),
                 text = element_text(size = 16),
                 axis.text = element_text(colour = "black"))
  d
  
  c <- ggplot(dat_dd, aes(Depth, Calibration, col = Model)) +
    geom_jitter(alpha = 0.5, width = 0.2, height = 0.2) + 
    geom_smooth(method = "gam",
                formula = y ~ s(x, k = 3), alpha = 0.2)
  c <- c + xlab("Depth") + ylab("Calibration loss")
  c <- c + theme_classic() + scale_color_brewer(palette = "Set3")
  c <- c + ylim(0, 1)
  c <- c + theme(legend.title = element_blank(), legend.position = "none",
                 text = element_text(size = 16),
                 axis.text = element_text(colour = "black"))
  c
  
  a <- ggplot(dat_dd, aes(Depth, Accuracy, col = Model)) +
    geom_jitter(alpha = 0.5, width = 0.2, height = 0.2) + 
    geom_smooth(method = "gam",
                formula = y ~ s(x, k = 3), alpha = 0.2)
  a <- a + xlab("Depth") + ylab("Accuracy loss")
  a <- a + ylim(0, 1)
  a <- a + theme_classic() + scale_color_brewer(palette = "Set3")
  a <- a + theme(legend.title = element_blank(), legend.position = "none",
                 text = element_text(size = 16),
                 axis.text = element_text(colour = "black"))
  a
  
  # p <- ggplot(dat_dd, aes(Depth, Precision, col = Model)) +
  #   geom_jitter(alpha = 0.5, width = 0.2, height = 0.2) + 
  #   geom_smooth(method = "gam",
  #               formula = y ~ s(x, k = 3), alpha = 0.2)
  # p <- p + xlab("Depth") + ylab("Precision loss") + ylim(0, 1)
  # p <- p + theme_classic() + scale_color_brewer(palette = "Set3")
  # p <- p + theme(legend.title = element_blank(), legend.position = "none",
  #                text = element_text(size = 16),
  #                axis.text = element_text(colour = "black"))
  # p
  # 
  ## seabed_par
  dd <- ggplot(dat_k, aes(KD, Discrimination, col = Model)) +
    geom_line() + geom_point()
  dd <- dd + xlab("Water opacity") + ylab("Discrimination loss") + ylim(0, 1)
  dd <- dd + theme_classic() + scale_color_brewer(palette = "Set3")
  dd <- dd + theme(legend.title = element_blank(),
                   text = element_text(size = 16),
                   axis.text = element_text(colour = "black"))
  dd
  
  cc <- ggplot(dat_k, aes(KD, Calibration, col = Model)) +
    geom_jitter(alpha = 0.5, width = 0.02, height = 0.02) + 
    geom_smooth(method = "gam",
                formula = y ~ s(x, k = 3), alpha = 0.2)
  cc <- cc + xlab("Water opacity") + ylab("Calibration loss") + ylim(0, 1)
  cc <- cc + theme_classic() + scale_color_brewer(palette = "Set3")
  cc <- cc + theme(legend.title = element_blank(), legend.position = "none",
                   text = element_text(size = 16),
                   axis.text = element_text(colour = "black"))
  c
  
  aa <- ggplot(dat_k, aes(KD, Accuracy, col = Model)) +
    geom_jitter(alpha = 0.5, width = 0.02, height = 0.02) + 
    geom_smooth(method = "gam",
                formula = y ~ s(x, k = 3), alpha = 0.2)
  aa <- aa + xlab("Water clarity") + ylab("Accuracy loss") + ylim(0, 1)
  aa <- aa + theme_classic() + scale_color_brewer(palette = "Set3")
  aa <- aa + theme(legend.title = element_blank(), legend.position = "none",
                   text = element_text(size = 16),
                   axis.text = element_text(colour = "black"))
  aa
  
  # pp <- ggplot(dat_k, aes(KD, Precision, col = Model)) +
  #   geom_jitter(alpha = 0.5, width = 0.02, height = 0.02) + 
  #   geom_smooth(method = "gam",
  #               formula = y ~ s(x, k = 3), alpha = 0.2, alpha = 0.2)
  # pp <- pp + xlab("Water clarity") + ylab("Precision loss") + ylim(0, 1)
  # pp <- pp + theme_classic() + scale_color_brewer(palette = "Set3")
  # pp <- pp + theme(legend.title = element_blank(), legend.position = "none",
  #                  text = element_text(size = 16),
  #                  axis.text = element_text(colour = "black"))
  # pp
  
  
  figure <- ggarrange(g,
                      ggarrange(a, c, d,
                                common.legend = TRUE, legend = "right",
                                # labels = c("B", "C", "D", "E"),
                                ncol = 2, nrow = 2, label.x = "Depth"),
                      ggarrange(aa, cc, dd,
                                common.legend = TRUE, legend = "right",
                                # labels = c("B", "C", "D", "E"),
                                ncol = 2, nrow = 2),
                      nrow = 3, labels = c("A", "B", "C")) #labels = "A"
  
  annotate_figure(figure,
                  bottom = text_grob("", size = 16))
  
  ggsave(paste0("../graphs/stat_comparison_", site, ".jpg"), height = 15, width = 10)
  
  
  
  
}




