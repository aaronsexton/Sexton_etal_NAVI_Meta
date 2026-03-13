

# Forest plots for Meta analysis on navigable river restoration


# Reference Comparison plot ----

library(tidyverse)
library(ggplot2)
library(ggpubr)
library(metafor)


# Read in df
submodel_outputs_2_ref <- read.csv("../Data/NAVIDIV/Meta/model_outcomes_ref.csv")


ggplot(data = submodel_outputs_2_ref, aes(x = term, y = me, ymin = ci_L, ymax = ci_U)) +
  geom_pointrange() +
  geom_hline(yintercept = 0, lty = 2) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)") +
  theme_bw()

# Re-org term so that it goes in order I want

rev(submodel_outputs_2_ref$term)

submodel_outputs_2_ref <- mutate(submodel_outputs_2_ref,
                                 fct_relevel(term,
                                             "Full Dataset",
                                             "All Abiotic",
                                             "All Biotic",
                                             "Riparian Vegetation",
                                             "Morphology: Floodplain",
                                             "Morphology: Planform",
                                             "Morphology: Instream",
                                             "Sediments",
                                             "Flow & Flooding",
                                             "Terrestrial",
                                             "Aquatic",
                                             "Population",
                                             "Community",
                                             "Terrestrial Plants",
                                             "Aquatic Plants",
                                             "Microbes",
                                             "Macroinvertebrate",
                                             "Fish",
                                             "Birds"))
submodel_outputs_2_ref <- dplyr::rename(submodel_outputs_2_ref, term_ordered = `fct_relevel(...)`)



# Now make it look good
ggplot(data = submodel_outputs_2_ref, aes(x = term_ordered, 
                                          y = me, ymin = ci_L, ymax = ci_U,
                                          color = term_ordered)) +
  geom_pointrange(size = 1) +
  geom_hline(yintercept = 0, lty = 2) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)")  +
  scale_color_manual(values = c("black", "black", "black",
                                "#bf4040", "#ff0000", "#ff4d00", "#ff7400", "#ff9a00", "#ffc100",                                "mediumpurple3", "mediumpurple1",
                                "seagreen3", "seagreen2",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_text(size = 14),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 12.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 14.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 10.5, color = "grey", size = 1.2) +
  ggtitle("Restoration vs. Reference River")


# Nice



# Now drop microbes and sediments because we won't be using them


submodel_outputs_3 <- submodel_outputs_2_ref

submodel_outputs_3[4,2:7] <- NA
submodel_outputs_3[12,2:7] <- NA


ref_gg <- ggplot(data = submodel_outputs_3, aes(x = term_ordered, 
                                                y = me, ymin = ci_L, ymax = ci_U,
                                                color = term_ordered)) +
  geom_hline(yintercept = 0, lty = 2) +
  geom_pointrange(size = 1.1) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)")  +
  scale_color_manual(values = c("black", "black", "black",
                                "#bf4040", "#ff0000", "#ff4d00", "#ff7400", "#ff9a00", "#ffc100",                                "mediumpurple3", "mediumpurple1",
                                "seagreen3", "seagreen2",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_text(size = 14),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 13.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 9.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 11.5, color = "grey", size = 1.2) +
  ggtitle("Restoration vs. Reference River") +
  annotate("text", x = 1,    y = 1, label = "(84)") +
  annotate("text", x = 2,    y = 1, label = "(12)") +
  annotate("text", x = 3,    y = 1, label = "(72)") +
  annotate("text", x = 4,    y = 1, label = "(18)") +
  annotate("text", x = 5,    y = 1, label = "(11)") +
  annotate("text", x = 6,    y = 1, label = "(6)") +
  annotate("text", x = 7,    y = 1, label = "(7)") +
  annotate("text", x = 8,    y = 1, label = "(3)") +
  annotate("text", x = 9,    y = 1, label = "(24)") +
  annotate("text", x = 10,   y = 1, label = "(37)") +
  annotate("text", x = 11,   y = 1, label = "(35)") +
  annotate("text", x = 12,   y = 1, label = "(10)") +
  annotate("text", x = 13,   y = 1, label = "(59)") +
  annotate("text", x = 14,   y = 1, label = "(18)") +
  annotate("text", x = 15,   y = 1, label = "(9)") +
  annotate("text", x = 16,   y = 1, label = "(1)") +
  annotate("text", x = 17,   y = 1, label = "(23)") +
  annotate("text", x = 18,   y = 1, label = "(9)") +
  annotate("text", x = 18.9, y = 1, label = "(12)") +
  annotate("text", x = 19.4, y = 1, label = "k", fontface = "bold")
ref_gg

# Nice




# Now do it with the y axis removed on reference

ref_gg2 <- ggplot(data = submodel_outputs_3, aes(x = term_ordered, 
                                                 y = me, ymin = ci_L, ymax = ci_U,
                                                 color = term_ordered)) +
  geom_hline(yintercept = 0, lty = 2) +
  geom_pointrange(size = 1.1) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)")  +
  scale_color_manual(values = c("black", "black", "black",
                                "orangered4", "orangered3", "chocolate", "sienna2", "sandybrown", "darkgoldenrod1",
                                "mediumpurple3", "mediumpurple1",
                                "chartreuse4", "palegreen3",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 13.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 9.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 11.5, color = "grey", size = 1.2) +
  ggtitle("Restoration vs. Reference River") +
  annotate("text", x = 1,    y = 1.3, label = "(84)") +
  annotate("text", x = 2,    y = 1.3, label = "(12)") +
  annotate("text", x = 3,    y = 1.3, label = "(72)") +
  annotate("text", x = 4,    y = 1.3, label = "(18)") +
  annotate("text", x = 5,    y = 1.3, label = "(11)") +
  annotate("text", x = 6,    y = 1.3, label = "(6)") +
  annotate("text", x = 7,    y = 1.3, label = "(7)") +
  annotate("text", x = 8,    y = 1.3, label = "(3)") +
  annotate("text", x = 9,    y = 1.3, label = "(24)") +
  annotate("text", x = 10,   y = 1.3, label = "(37)") +
  annotate("text", x = 11,   y = 1.3, label = "(35)") +
  annotate("text", x = 12,   y = 1.3, label = "(10)") +
  annotate("text", x = 13,   y = 1.3, label = "(59)") +
  annotate("text", x = 14,   y = 1.3, label = "(18)") +
  annotate("text", x = 15,   y = 1.3, label = "(9)") +
  annotate("text", x = 16,   y = 1.3, label = "(1)") +
  annotate("text", x = 17,   y = 1.3, label = "(23)") +
  annotate("text", x = 18,   y = 1.3, label = "(9)") +
  annotate("text", x = 18.9, y = 1.3, label = "(12)") +
  annotate("text", x = 19.4, y = 1.3, label = "k", fontface = "bold")
ref_gg2




# Degraded comparison ----

# Read in df
submodel_outputs_2 <- read.csv("../Data/NAVIDIV/Meta/model_outcomes.csv")


ggplot(data = submodel_outputs_2, aes(x = term, y = me, ymin = ci_L, ymax = ci_U)) +
  geom_pointrange() +
  geom_hline(yintercept = 0, lty = 2) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)") +
  theme_bw()

# Re-org term so that it goes in order I want

rev(submodel_outputs_2$term)

submodel_outputs_2 <- mutate(submodel_outputs_2,
                             fct_relevel(term,
                                         "Full Dataset",
                                         "All Abiotic",
                                         "All Biotic",
                                         "Riparian Vegetation",
                                         "Morphology: Floodplain",
                                         "Morphology: Planform",
                                         "Morphology: Instream",
                                         "Sediments",
                                         "Flow & Flooding",
                                         "Terrestrial",
                                         "Aquatic",
                                         "Population",
                                         "Community",
                                         "Terrestrial Plants",
                                         "Aquatic Plants",
                                         "Microbes",
                                         "Macroinvertebrate",
                                         "Fish",
                                         "Birds"))
submodel_outputs_2 <- dplyr::rename(submodel_outputs_2, term_ordered = `fct_relevel(...)`)



# Now make it look good
deg_gg <- ggplot(data = submodel_outputs_2, aes(x = term_ordered, 
                                                y = me, ymin = ci_L, ymax = ci_U,
                                                color = term_ordered)) +
  geom_pointrange(size = 1.2) +
  geom_hline(yintercept = 0, lty = 2) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)") +
  scale_color_manual(values = c("black", "black", "black",
                                "#bf4040", "#ff0000", "#ff4d00", "#ff7400", "#ff9a00", "#ffc100",                                "mediumpurple3", "mediumpurple1",
                                "chartreuse4", "palegreen3",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_text(size = 14),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1) +
  geom_vline(xintercept = 13.5, color = "grey", size = 1) +
  geom_vline(xintercept = 9.5, color = "grey", size = 1) +
  geom_vline(xintercept = 11.5, color = "grey", size = 1) +
  ggtitle("Restoration vs. Degraded River") +
  annotate("text", x = 1,    y = 2, label = "(201)") +
  annotate("text", x = 2,    y = 2, label = "(43)") +
  annotate("text", x = 3,    y = 2, label = "(158)") +
  annotate("text", x = 4,    y = 2, label = "(9)") +
  annotate("text", x = 5,    y = 2, label = "(70)") +
  annotate("text", x = 6,    y = 2, label = "(11)") +
  annotate("text", x = 7,    y = 2, label = "(70)") +
  annotate("text", x = 8,    y = 2, label = "(6)") +
  annotate("text", x = 9,    y = 2, label = "(22)") +
  annotate("text", x = 10,   y = 2, label = "(27)") +
  annotate("text", x = 11,   y = 2, label = "(131)") +
  annotate("text", x = 12,   y = 2, label = "(47)") +
  annotate("text", x = 13,   y = 2, label = "(107)") +
  annotate("text", x = 14,   y = 2, label = "(16)") +
  annotate("text", x = 15,   y = 2, label = "(5)") +
  annotate("text", x = 16,   y = 2, label = "(4)") +
  annotate("text", x = 17,   y = 2, label = "(31)") +
  annotate("text", x = 18,   y = 2, label = "(95)") +
  annotate("text", x = 18.9, y = 2, label = "(7)") +
  annotate("text", x = 19.4, y = 2, label = "k", fontface = "bold")
deg_gg











# Combine them ----

ggpubr::ggarrange(deg_gg, ref_gg, 
                  ncol = 2)



# Now do it with the y axis removed on reference

ref_gg2 <- ggplot(data = submodel_outputs_3, aes(x = term_ordered, 
                                                 y = me, ymin = ci_L, ymax = ci_U,
                                                 color = term_ordered)) +
  geom_hline(yintercept = 0, lty = 2) +
  geom_pointrange(size = 1.1) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)")  +
  scale_color_manual(values = c("black", "black", "black",
                                "orangered4", "orangered3", "chocolate", "sienna2", "sandybrown", "darkgoldenrod1",
                                "mediumpurple3", "mediumpurple1",
                                "chartreuse4", "palegreen3",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_blank(),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 13.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 9.5, color = "grey", size = 1.2) +
  geom_vline(xintercept = 11.5, color = "grey", size = 1.2) +
  ggtitle("Restoration vs. Reference River") +
  annotate("text", x = 1,    y = 1.3, label = "(84)") +
  annotate("text", x = 2,    y = 1.3, label = "(12)") +
  annotate("text", x = 3,    y = 1.3, label = "(72)") +
  annotate("text", x = 4,    y = 1.3, label = "(18)") +
  annotate("text", x = 5,    y = 1.3, label = "(11)") +
  annotate("text", x = 6,    y = 1.3, label = "(6)") +
  annotate("text", x = 7,    y = 1.3, label = "(7)") +
  annotate("text", x = 8,    y = 1.3, label = "(3)") +
  annotate("text", x = 9,    y = 1.3, label = "(24)") +
  annotate("text", x = 10,   y = 1.3, label = "(37)") +
  annotate("text", x = 11,   y = 1.3, label = "(35)") +
  annotate("text", x = 12,   y = 1.3, label = "(10)") +
  annotate("text", x = 13,   y = 1.3, label = "(59)") +
  annotate("text", x = 14,   y = 1.3, label = "(18)") +
  annotate("text", x = 15,   y = 1.3, label = "(9)") +
  annotate("text", x = 16,   y = 1.3, label = "(1)") +
  annotate("text", x = 17,   y = 1.3, label = "(23)") +
  annotate("text", x = 18,   y = 1.3, label = "(9)") +
  annotate("text", x = 18.9, y = 1.3, label = "(12)") +
  annotate("text", x = 19.4, y = 1.3, label = "k", fontface = "bold")
ref_gg2




# Degraded graph
deg_gg <- ggplot(data = submodel_outputs_2, aes(x = term_ordered, 
                                                y = me, ymin = ci_L, ymax = ci_U,
                                                color = term_ordered)) +
  geom_hline(yintercept = 0, lty = 2) +
  geom_pointrange(size = 1.2) +
  coord_flip() +
  xlab("Subgroup") + ylab("Hedges g (95% CI)") +
  scale_color_manual(values = c("black", "black", "black",
                                "orangered4", "orangered3", "chocolate", "sienna2", "sandybrown", "darkgoldenrod1",
                                "mediumpurple3", "mediumpurple1",
                                "chartreuse4", "palegreen3",
                                "#0038A9", "#4a8dff", "#6697ff", "#79aaff", "#89bbff", "#cdddff")) +
  theme_bw() + 
  theme(legend.position = "none",
        axis.title.y = element_blank(),
        axis.text.y  = element_text(size = 14),
        axis.title.x = element_text(size = 14),
        panel.grid.major = element_blank(),
        plot.title = element_text(hjust = 0.5, size = 28, face = "bold")) +
  geom_vline(xintercept = 3.5, color = "grey", size = 1) +
  geom_vline(xintercept = 13.5, color = "grey", size = 1) +
  geom_vline(xintercept = 9.5, color = "grey", size = 1) +
  geom_vline(xintercept = 11.5, color = "grey", size = 1) +
  ggtitle("Restoration vs. Degraded River") +
  annotate("text", x = 1,    y = 2, label = "(201)") +
  annotate("text", x = 2,    y = 2, label = "(43)") +
  annotate("text", x = 3,    y = 2, label = "(158)") +
  annotate("text", x = 4,    y = 2, label = "(9)") +
  annotate("text", x = 5,    y = 2, label = "(70)") +
  annotate("text", x = 6,    y = 2, label = "(11)") +
  annotate("text", x = 7,    y = 2, label = "(70)") +
  annotate("text", x = 8,    y = 2, label = "(6)") +
  annotate("text", x = 9,    y = 2, label = "(22)") +
  annotate("text", x = 10,   y = 2, label = "(27)") +
  annotate("text", x = 11,   y = 2, label = "(131)") +
  annotate("text", x = 12,   y = 2, label = "(47)") +
  annotate("text", x = 13,   y = 2, label = "(107)") +
  annotate("text", x = 14,   y = 2, label = "(16)") +
  annotate("text", x = 15,   y = 2, label = "(5)") +
  annotate("text", x = 16,   y = 2, label = "(4)") +
  annotate("text", x = 17,   y = 2, label = "(31)") +
  annotate("text", x = 18,   y = 2, label = "(95)") +
  annotate("text", x = 18.9, y = 2, label = "(7)") +
  annotate("text", x = 19.4, y = 2, label = "k", fontface = "bold")
deg_gg


ggpubr::ggarrange(deg_gg, ref_gg2,
                  ncol = 2,
                  widths = c(1, 0.75))





