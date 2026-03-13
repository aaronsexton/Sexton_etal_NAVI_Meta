

# Meta Analysis materfile


# Determining rivers of 5+ strahler in N America

library(sf)

# Read in river file
nam_rivers <- st_read("../GIS/Landscape/HydroRIVERS_v10_eu.gdb/North America/HydroRIVERS_v10_na.gdb/a00000009.gdbtable")
str(nam_rivers)

# Trim it to only include large rivers
nam_rivers_5plus <- dplyr::filter(nam_rivers, ORD_STRA >= 6)

# View it
mapview::mapview(nam_rivers_5plus)

# Wow thats a lot
# More than expected - even when restricting to rivers of strahler 6 or greater


# List of rivers that are 6+ in North America and had ships on them 
#  via Marine Traffic

# Mississippi River rivers
## Illinois river 
## Missouri river
## Ohio river
## Kanawha river
## Monongahela river
## Arkansas river
## Tennessee river
## Alabama river
## Mobile river

# Great Lakes / Quebec
## St. Lawrence river
## Riviere Saguenay
## Riviere des Prairies
## Niagara river
## Detroit river
## St Claire river
## St Marys river

# West rivers
## San Joaquin river
## Sacramento river deep water ship channel
## Columbia river
## Snake river

# There may be more? But I felt pretty exhaustive and at the very least,
#  these rivers should be included

# Guessing we don't want to include the Great Lakes?
# They definitely have navigation traffic, but they're not rivers











# Assigning Papers ----
library(tidyverse)

og_assignments <- read.csv("../Meta/Paper Assignments.csv")

# First run counts
og_assignments %>% count(Member)

# Need to get everyone to 37
#  Who is Above? 
#   CS, CW, JNB
#  Who is Below?
#   AJ, AS, VF

# Okay lets try that again

new_ass <- read.csv("../Meta/Paper Assignments.csv")

new_ass %>% count(Member)












# Compiling YES papers ----

library(tidyverse)

euro <- read.csv("../Meta/RRR_Europe_trimmed_bygroup.csv")
amer <- read.csv("../Meta/RRR_NorthAmerica_trimmed.csv")
asia <- read.csv("../Meta/RRR_Asia_trimmed.csv")

str(euro)

# Fix column names
euro <- euro[-c(1, 2), ]
colnames(euro) <- euro[1, ]
euro <- euro[-1, ]

colnames(amer) <- amer[3, ]
amer <- amer[-c(1,2,3), ]

colnames(asia) <- asia[3, ]
asia <- asia[-c(1, 2, 3), ]

str(euro)


# Count the types in the keep column
euro %>% count(`NAVIDIV Keep ?`)
euro$`NAVIDIV Keep ?` <- gsub("Y", "y", euro$`NAVIDIV Keep ?`)
asia %>% count(`NAVIDIV Keep ?`)
amer %>% count(`NAVIDIV Keep ?`)

# Keep only the yes columns
amer_y <- filter(amer, `NAVIDIV Keep ?` == 'y')
asia_y <- filter(asia, `NAVIDIV Keep ?` == 'y')
euro_y <- filter(euro, `NAVIDIV Keep ?` == 'y')

# Combine these yes df's
RRR_papers <- full_join(amer_y, euro_y)
RRR_papers <- full_join(RRR_papers, asia_y)

# Now keeo all the non yes columns
amer_n <- filter(amer, `NAVIDIV Keep ?` != 'y')
euro_n <- filter(euro, `NAVIDIV Keep ?` != 'y')
asia_n <- filter(asia, `NAVIDIV Keep ?` != 'y')

# Combine those no df's
RRR_nos <- full_join(amer_n, euro_n)
RRR_nos <- full_join(RRR_nos, asia_n)

# Save em
# write.csv(RRR_papers, "../Meta/RRR_YES_Papers.csv")
# write.csv(RRR_nos, "../Meta/RRR_NO_Papers.csv")









# Groupings ----

## Response types ----

library(tidyverse)

# Read in file of YES papers
meta <- read.csv("../Meta/RRR_YES_Papers.csv")
str(meta)

# How many have a biotic response?
meta %>% count(Biotic..BIO.)
# 87 yes
# 11 no

# What taxas?
meta %>% count(BIO_Fauna_Fish)
# Fish - 39
meta %>% count(BIO_Vegetation)
# Vegetation - 27
meta %>% count(BIO_Fauna_Macroinvertebrates_Terrestrial)
meta %>% count(BIO_Fauna_Macroinvertebrates_Aquatic)
# Macroinvertebrates - 23
meta %>% count(BIO_Fauna_Birds)
# Birds - 11
meta %>% count(BIO_Fauna_Reptiles)
# Reptiles - 2
meta %>% count(BIO_Fauna_Amphibians)
# Amphibians - 3
meta %>% count(BIO_Fauna_Mammals)
# Mammals - 1
meta %>% count(BIO_Fauna_Microorganisms_Terrestrial)
meta %>% count(BIO_Fauna_Microorganisms_Aquatic)
# Microorganisms - 11

# Total Breakdown
# Fish - 39
# Vegetation - 27
# Macroinvertebrates - 23
# Birds - 11
# Microorganisms - 11
# Amphibians - 3
# Reptiles - 2
# Mammals - 1
# Total 117


# What about abiotic responses
meta %>% count(Physical..PHYS.)
meta %>% count(PHYS_Meteorological)
meta %>% count(PHYS_Hydrogeomorphic)
meta %>% count(PHYS_Physico.chemistry)
meta %>% count(PHYS_Physico.chemistry_Substrate)
meta %>% count(PHYS_Physico.chemistry_Water)
meta %>% count(Landscape)
meta %>% count(Socio.economic)

# Total Breakdown
# Physical - 16
# Hydrogeomorphic - 14
# Physico.chem - 24
# Physico.chem.substrt - 13
# Physico.chem.water - 14
# Landscape - 1
# Socio.economic - 6
# Total - 88

























# Effect size calculations ----

## Rd. 1 ----

library(metafor)
library(dplyr)
library(tidyverse)

data <- read.csv("../Meta/Meta_Data_jan29.csv")
str(data)

# Remove extra columns and rows
data <- select(data, -X, -X.1, -X.2, -X.3, -X.4, -X.5, -X.6, 
               -NOTE..Some.effect.sizes.need.to.be.made.negative.because.a.decrease.is.a.good.thing..reducing.suspended.solids..and.sometimes.an.increase.is.a.good.thing..increasing.species.richness.)
data <- data %>% drop_na(Response_ID)

# Split by whether the comparison is with a reference site or a degraded site
data_degr <- data %>% drop_na(Degraded_N)
data_refr <- data %>% drop_na(Reference_N)

# Split into biotic and abiotic
data_degr_bio  <- dplyr::filter(data_degr, Response_Group == "BIOTIC")
data_degr_abio <- dplyr::filter(data_degr, Response_Group == "ABIOTIC")

data_refr_bio  <- dplyr::filter(data_refr, Response_Group == "BIOTIC")
data_refr_abio <- dplyr::filter(data_refr, Response_Group == "ABIOTIC")


# Calculate effect sizes

# Biotic
str(data_degr_bio)
eff_deg_bio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = data_degr_bio)
plot(eff_deg_bio$yi ~ eff_deg_bio$Hedges.g_Deg_compare)
plot(eff_deg_bio$yi ~ eff_deg_bio$Cohens_d_Deg_compare)
plot(eff_deg_bio$vi ~ eff_deg_bio$yi)

forest(eff_deg_bio$yi, eff_deg_bio$vi, header = T, top = 2)

res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res

baujat(res)

# Effect number 19 has a large influence on the overall result, so let's see 
#  what happens when we remove it
eff_deg_bio_no19 <- dplyr::filter(eff_deg_bio, Response_ID != "56")
res_no19 <- rma(yi, vi, data = eff_deg_bio_no19, method = "REML", weighted = F)
res_no19
baujat(res_no19)
# The result is still highly significant, and the Baujat plot looks better
# I would argue to keep it since it's a real result, but show this in the supps




# Paper descriptors
desc <- read.csv("../Meta/yes_paper_descriptors.csv")
str(desc)

# Lets trim this a bit
desc <- select(desc, 
               -IDENTIFICATION_Title, -IDENTIFICATION_Journal,
               -DESCRIPTION_Year_of_publication, 
               -DESCRIPTION_Restoration_project_name)

# Add these to the data file
str(data_degr_bio)
data_degr_bio <- dplyr::left_join(data_degr_bio, desc,
                                  by = c("Paper_ID" = "IDENTIFICATION_Id"))

eff_deg_bio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = data_degr_bio)

forest(eff_deg_bio$yi, eff_deg_bio$vi, header = T, top = 2)

# ggplot it
eff_deg_bio$row <- rownames(eff_deg_bio)

ggplot(eff_deg_bio, aes(x = yi, y = row, color = eff_deg_bio$BIO_Fauna_Fish)) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi))
ggplot(eff_deg_bio, aes(x = yi, y = row, color = eff_deg_bio$BIO_Vegetation)) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi))
ggplot(eff_deg_bio, aes(x = yi, y = row, color = eff_deg_bio$BIO_Fauna_Birds)) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi))
ggplot(eff_deg_bio, aes(x = yi, y = row, color = eff_deg_bio$BIO_Fauna_Macroinvertebrates_Aquatic)) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi))
ggplot(eff_deg_bio, aes(x = yi, y = row, color = eff_deg_bio$BIO_Fauna_Macroinvertebrates_Terrestrial)) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi))


ggplot(eff_deg_bio, aes(x = yi, y = row, color = GEOGRAPHIC_Land_use)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi)) +
  theme_bw() +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        legend.text = element_text(size = 14)) + 
  labs(x = "Effect Size", col = "Land Use")

eff_deg_bio[16,29] <- "Agricultural"
eff_deg_bio[17,29] <- "Agricultural"

#

write.csv(eff_deg_bio, "../Meta/working_degr_bio.csv")

eff_deg_bio2 <-read.csv("../Meta/working_degr_bio.csv")


ggplot(eff_deg_bio2, aes(x = yi, y = row, color = GEOGRAPHIC_Land_use)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi)) +
  theme_bw() +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_text(size = 18, hjust = 0.5, face = "bold"),
        legend.text = element_text(size = 14)) + 
  labs(x = "Effect Size", col = "Land Use")

ggplot(eff_deg_bio2, aes(x = yi, y = Order, color = Stradegy)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_pointrange(aes(xmin = yi - vi, xmax = yi + vi), size = 1) +
  theme_bw() +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_blank(),
        legend.text = element_text(size = 20),
        legend.key.size = unit(3, 'cm'),
        plot.title = element_text(hjust = 0.5, face = "bold", size = 30)) + 
  labs(x = "Effect Size", col = "Restoration Stradegy",
       title = "Efficacy of Restoration Stradegies") +
  scale_color_manual(
                       breaks=c("Wetland Creation",
                                "Riparian Reforestation",
                                "Water Quality Treatment",
                                "Flow Regime Modification", 
                                "Channel Reconfiguration"),
                       values = c("royalblue1", "tomato3", "gray20", 
                                  "mediumseagreen", "slateblue1"),
                       labels = c("Wetland\nCreation",
                                  "Riparian\nReforestation",
                                  "Water Quality\nTreatment",
                                  "Flow Regime\nModification", 
                                  "Channel\nReconfiguration"))

# Just for the legend
ggplot(eff_deg_bio2, aes(x = yi, y = Order, color = Stradegy)) +
  geom_vline(xintercept = 0, linetype = 2) +
  geom_point(size = 8) +
  theme_bw() +
  theme(axis.title.y = element_blank(),
        axis.text.y = element_blank(),
        axis.ticks.y = element_blank(),
        legend.title = element_blank(),
        legend.text = element_text(size = 20),
        legend.key.size = unit(3, 'cm'),
        plot.title = element_text(hjust = 0.5, face = "bold", size = 30)) + 
  labs(x = "Effect Size", col = "Restoration Stradegy",
       title = "Efficacy of Restoration Stradegies") +
  scale_color_manual(
    breaks=c("Wetland Creation",
             "Riparian Reforestation",
             "Water Quality Treatment",
             "Flow Regime Modification", 
             "Channel Reconfiguration"),
    values = c("royalblue1", "tomato3", "gray20", 
               "mediumseagreen", "slateblue1"),
    labels = c("Wetland\nCreation",
               "Riparian\nReforestation",
               "Water Quality\nTreatment",
               "Flow Regime\nModification", 
               "Channel\nReconfiguration"))



#














# Abiotic effects
eff_deg_abio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = data_degr_abio)
forest(eff_deg_abio$yi, eff_deg_abio$vi, header = T, top = 2)
resa <- rma(yi, vi, data = eff_deg_abio, method = "REML", weighted = F)
resa
baujat(resa)

# Remove effect number 39 and 20 on the baujat graph
eff_deg_abio_no39 <- dplyr::filter(eff_deg_abio, Response_ID != "89")
resa_no39 <- rma(yi, vi, data = eff_deg_abio_no39, method = "REML", weighted = F)
resa_no39
baujat(resa_no39)
forest(eff_deg_abio_no39$yi, eff_deg_abio_no39$vi, header = T, top = 2)
eff_deg_abio_no39_no20 <- dplyr::filter(eff_deg_abio_no39, Response_ID != "42")
resa_no39_no20 <- rma(yi, vi, data = eff_deg_abio_no39_no20, method = "REML", weighted = F)
resa_no39_no20
baujat(resa_no39_no20)






# Data extractions ----

## Cybil files ----

meyer_inverts <- table_effect_sizes_invertebrates_Meyer_20240205

meyer_inverts$avg <- as.numeric(gsub(",", ".", gsub("\\.", "", meyer_inverts$avg)))
meyer_inverts$sd <- as.numeric(gsub(",", ".", gsub("\\.", "", meyer_inverts$sd)))

options(scipen=999)
View(meyer_inverts)

write.csv(meyer_inverts, "../Meta/meyer_inverts.csv")

meyer_abio <- table_effect_sizes_Meyer_20240129_1_

rm(table_effect_sizes_invertebrates_Meyer_20240205)
rm(table_effect_sizes_Meyer_20240129_1_)

str(meyer_abio)

meyer_abio$avg <- as.numeric(gsub(",", ".", gsub("\\.", "", meyer_abio$avg)))
meyer_abio$sd <- as.numeric(gsub(",", ".", gsub("\\.", "", meyer_abio$sd)))

write.csv(meyer_abio, "../Meta/meyer_abio.csv")



## Drake files ----

drake <- read.csv("../Meta/Drake_etal2018_data_long.csv")
str(drake)

length(unique(drake$Bar..code))
length(unique(drake$Year))
length(unique(drake$Date))
length(unique(drake$area))

# Split it up by the treatment category
drake_deg <- dplyr::filter(drake, area == " -REF")
drake_rem <- dplyr::filter(drake, area == " +REF")
drake_dir <- dplyr::filter(drake, area == "DIR")
drake_ind <- dplyr::filter(drake, area == "IND")
drake_res <- dplyr::full_join(drake_dir, drake_ind)

# Calculate average and standard dev of species richness for each
drake_deg[2641,5] <- mean(drake_deg$Sp.count)
drake_deg[2641,1] <- "average_degraded"
drake_deg[2642,5] <- sd(drake_deg$Sp.count)
drake_deg[2642,1] <- "sd_degraded"
drake_deg[2643,1] <- "n_degraded"
drake_deg[2643,5] <- "2640"

drake_rem[1678,5] <- mean(drake_rem$Sp.count)
drake_rem[1678,1] <- "average_remnant"
drake_rem[1679,5] <- sd(drake_rem$Sp.count)
drake_rem[1679,1] <- "sd_remnant"
drake_rem[1680,1] <- "n_remnant"
drake_rem[1680,5] <- "1677"

drake_res[1670,5] <- mean(drake_res$Sp.count)
drake_res[1670,1] <- "average_restored"
drake_res[1671,5] <- sd(drake_res$Sp.count)
drake_res[1671,1] <- "sd_restored"
drake_res[1672,1] <- "n_restored"
drake_res[1672,5] <- "1669"

# Put those together
drake_res_stats <- drake_res[1670:1672,1:5]
drake_rem_stats <- drake_rem[1678:1680,1:5]
drake_deg_stats <- drake_deg[2641:2643,1:5]

drake_res_stats <- dplyr::select(drake_res_stats, Bar..code, Sp.count) 
drake_rem_stats <- dplyr::select(drake_rem_stats, Bar..code, Sp.count) 
drake_deg_stats <- dplyr::select(drake_deg_stats, Bar..code, Sp.count) 

drake_res_stats <- dplyr::rename(drake_res_stats, group = Bar..code)
drake_rem_stats <- dplyr::rename(drake_rem_stats, group = Bar..code)
drake_deg_stats <- dplyr::rename(drake_deg_stats, group = Bar..code)

drake_res_stats <- dplyr::rename(drake_res_stats, value = Sp.count)
drake_rem_stats <- dplyr::rename(drake_rem_stats, value = Sp.count)
drake_deg_stats <- dplyr::rename(drake_deg_stats, value = Sp.count)

drake_stats <- dplyr::full_join(drake_deg_stats, drake_rem_stats)
drake_stats <- dplyr::full_join(drake_stats, drake_res_stats)


# Oops - just realized this is also a pre-post study
# Restoration conducted in 2008-9
# So lets remove those years, and then split the data

drake <- read.csv("../Meta/Drake_etal2018_data_long.csv")
str(drake)

drake_pre  <- dplyr::filter(drake, Year <= "2007")
drake_post <- dplyr::filter(drake, Year >= "2010")

# Split it up by the treatment category
drake_deg <- dplyr::filter(drake, area == " -REF")
drake_rem <- dplyr::filter(drake, area == " +REF")
drake_dir <- dplyr::filter(drake, area == "DIR")
drake_ind <- dplyr::filter(drake, area == "IND")
drake_res <- dplyr::full_join(drake_dir, drake_ind)

# Now split and drop years where necessary
drake_res_pre  <- dplyr::filter(drake_res, Year <= "2007")
drake_res_post <- dplyr::filter(drake_res, Year >= "2010")
drake_rem_post <- dplyr::filter(drake_rem, Year >= "2010")
drake_deg_post <- dplyr::filter(drake_deg, Year >= "2010")

# Now calculate
group <- c("res_pre", "res_post", "rem", "deg")
number <- c("966", "536", "474", "872")
df <- as.data.frame(group)
df$n <- number
df$average <- ""
df$sd <- ""

df[1,3] <- mean(drake_res_pre$Sp.count)
df[2,3] <- mean(drake_res_post$Sp.count)
df[3,3] <- mean(drake_rem_post$Sp.count)
df[4,3] <- mean(drake_deg_post$Sp.count)

df[1,4] <- sd(drake_res_pre$Sp.count)
df[2,4] <- sd(drake_res_post$Sp.count)
df[3,4] <- sd(drake_rem_post$Sp.count)
df[4,4] <- sd(drake_deg_post$Sp.count)













## Starks ----
library(tidyverse)

stark <- read.csv("../Meta/Starks2016_data_long.csv")

str(stark)
length(unique(stark$Site))
length(unique(stark$Date))

# 12 sites
# 6 restored, 6 degraded sites

# Need to get the data wider, with species as columns
# First lets drop unneeded cols

stark <- dplyr::select(stark, -Data.Sheet.., -Method)

# Now pivot wide
stark_wide <- tidyr::pivot_wider(stark, names_from = Species,
                                 values_from = Abundance, values_fn = "sum")
stark_wide[is.na(stark_wide)] <- 0

# Nice.
# Most have six sample dates
stark_samples <- as.data.frame(stark_wide %>% dplyr::count(Site))

# Okay - now lets calculate abundance, richness and diversity
# For each sample
str(stark_wide)
stark_wide$abundance <- rowSums(stark_wide[ ,3:20])
stark_wide$sr <- rowSums(stark_wide[ ,3:20] > 0)
stark_wide$div <- vegan::diversity(stark_wide[, 3:20])

# Nice
# Now make a df with only the sites, sample dates, and metrics
stark_metrics <- dplyr::select(stark_wide, Site, Date, abundance, sr, div)

# Now split the df between restored and degraded sites
# Chute    = Jameson, Lisbon, Littles, OV, Rush & Worth
# Mainstem = the same, but _MOR site names

unique(stark_metrics$Site)

stark_metrics_chute <- dplyr::filter(stark_metrics, 
                                     Site %in% c("JAMESON", "LISBON", "LITTLES",   
                                               "OV", "RUSH", "WORTH"))
stark_metrics_main  <- dplyr::filter(stark_metrics, 
                                     Site %in% c("JAMESON MOR", "LISBON MOR", "LITTLES MOR",   
                                                 "OV MOR", "RUSH MOR", "WORTH MOR"))

# Now get average and sd of abundance, sr and div

stark_metrics_chute[34,2] <- "avg"
stark_metrics_chute[34,3] <- mean(stark_metrics_chute$abundance, na.rm = T)
stark_metrics_chute[34,4] <- mean(stark_metrics_chute$sr, na.rm = T)
stark_metrics_chute[34,5] <- mean(stark_metrics_chute$div, na.rm = T)

stark_metrics_main[35,2] <- "avg"
stark_metrics_main[35,3] <- mean(stark_metrics_main$abundance, na.rm = T)
stark_metrics_main[35,4] <- mean(stark_metrics_main$sr, na.rm = T)
stark_metrics_main[35,5] <- mean(stark_metrics_main$div, na.rm = T)


stark_metrics_chute[35,2] <- "sd"
stark_metrics_chute[35,3] <- sd(stark_metrics_chute$abundance[1:33])
stark_metrics_chute[35,4] <- sd(stark_metrics_chute$sr[1:33])
stark_metrics_chute[35,5] <- sd(stark_metrics_chute$div[1:33])

stark_metrics_main[36,2] <- "sd"
stark_metrics_main[36,3] <- sd(stark_metrics_main$abundance[1:34])
stark_metrics_main[36,4] <- sd(stark_metrics_main$sr[1:34])
stark_metrics_main[36,5] <- sd(stark_metrics_main$div[1:34])

stark_metrics_chute[36,2] <- "n"
stark_metrics_chute[36,3] <- 33
stark_metrics_chute[36,4] <- 33
stark_metrics_chute[36,5] <- 33

stark_metrics_main[37,2] <- "n"
stark_metrics_main[37,3] <- 34
stark_metrics_main[37,4] <- 34
stark_metrics_main[37,5] <- 34

stark_metrics_main[35,1]  <- "degraded"
stark_metrics_chute[34,1] <- "restored"

# all done




## Weber ----

weber_invert <- read.csv("../Meta/Weber2017_invert_metrics.csv")
str(weber_invert)

weber_abio <- Weber2017_df_mzb_env

str(weber_abio)
weber_abio <- dplyr::select(weber_abio,
                            WaterBody,     
                            Location,                              
                            Replicate,       
                            Temperature_C,   
                            pH,              
                            Conductivity,    
                            Oxygen_mg,       
                            Oxygen_perc,     
                            Waves_gt5,       
                            Waves_gt10)
plot(weber_abio$Waves_gt10 ~ weber_abio$Waves_gt5)


weber_abio$Waves_gt5 <- str_replace_all(weber_abio$Waves_gt5, ",", ".")
weber_abio$Waves_gt10 <- str_replace_all(weber_abio$Waves_gt10, ",", ".")

weber_abio$Waves_gt5  <- as.numeric(weber_abio$Waves_gt5)
weber_abio$Waves_gt10 <- as.numeric(weber_abio$Waves_gt10)

write.csv(weber_abio, "../Meta/Weber2017_abio_metrics.csv")










## Mouton ----

# For this one, we have boxplots that we extracted values from
# We now need to convert these into estimates of mean and sd using the metafor package

library(tidyverse)
library(metafor)

mouton <- read.csv("../Meta/Mouton2012_data.csv")
str(mouton)

`mouton`
'mouton'

# Need to send it wide
mouton_sr <- dplyr::select(mouton, -Ab, -Entropy)
mouton_ab <- dplyr::select(mouton, -SR, -Entropy)
mouton_en <- dplyr::select(mouton, -Ab, -SR)

mouton_wide_sr <- pivot_wider(mouton_sr, 
                           names_from = Metric,
                           values_from =  SR)
mouton_wide_ab <- pivot_wider(mouton_ab, 
                              names_from = Metric,
                              values_from =  Ab)
mouton_wide_en <- pivot_wider(mouton_en, 
                              names_from = Metric,
                              values_from =  Entropy)

mouton_wide_sr$Value = "SR"
mouton_wide_ab$Value = "Ab"
mouton_wide_en$Value = "Entropy"

mouton_wide <- dplyr::full_join(mouton_wide_sr, mouton_wide_ab)
mouton_wide <- dplyr::full_join(mouton_wide, mouton_wide_en)
mouton_wide$n <- "5"
mouton_wide$n <- as.numeric(mouton_wide$n)

str(mouton_wide)


# Now can calculate
mouton_meansd <- metafor::conv.fivenum(min = min, q1 = `1st`, median = med, q3 = `3rd`, max = max,
                      n = n, dat = mouton_wide)

mouton_meansd <- dplyr::select(mouton_meansd, Treatment, Value, n, mean, sd)

# Nuiiiiiice






## Verdonschot ----

# For this one, we have boxplots that we extracted values from
# We now need to convert these into estimates of mean and sd using the metafor package

library(tidyverse)
library(metafor)

verdon <- read.csv("../Meta/verdonschot2016_data.csv")
str(verdon)

verdon_sr    <- select(verdon, -Div, -EPT_SR, -EPT_Div)
verdon_div   <- select(verdon, -SR, -EPT_SR, -EPT_Div)
verdon_e_sr  <- select(verdon, -Div, -SR, -EPT_Div)
verdon_e_div <- select(verdon, -Div, -EPT_SR, -SR)

verdon_wide_sr    <- pivot_wider(verdon_sr,
                                 names_from = Metric,
                                 values_from = SR)
verdon_wide_div   <- pivot_wider(verdon_div,
                                 names_from = Metric,
                                 values_from = Div)
verdon_wide_e_sr  <- pivot_wider(verdon_e_sr,
                                 names_from = Metric,
                                 values_from = EPT_SR)
verdon_wide_e_div <- pivot_wider(verdon_e_div,
                                 names_from = Metric,
                                 values_from = EPT_Div)

verdon_wide_sr$Value <- "SR"
verdon_wide_div$Value <- "Div"
verdon_wide_e_sr$Value <- "EPT_SR"
verdon_wide_e_div$Value <- "EPT_Div"

verdon_wide <- full_join(verdon_wide_sr, verdon_wide_div)
verdon_wide <- full_join(verdon_wide, verdon_wide_e_sr)
verdon_wide <- full_join(verdon_wide, verdon_wide_e_div)

verdon_wide$n <- "19"
verdon_wide$n <- as.numeric(verdon_wide$n)
str(verdon_wide)

# now calculate

verdon_wide <- metafor::conv.fivenum(min = min, q1 = q1, median = med, q3 = q3, 
                                     max = max, n = n, dat = verdon_wide)

verdon_meansd <- dplyr::select(verdon_wide,
                        Treatment, Value, n, mean, sd)

verdon_meansd <- pivot_wider(verdon_meansd,
                             names_from = Treatment,
                             values_from = Value)


write.csv(verdon_meansd, "../Meta/verdonschot2016_meansd.csv", row.names = F)






## Le ----

library(tidyverse)
library(metafor)

le <- read.csv("../Meta/le2018_data.csv")
str(le)

le_sr_spr <- select(le, Treatment, Metric, div_spring)
le_sr_fal <- select(le, Treatment, Metric, div_fall)
le_chikad <- select(le, Treatment, Metric, chickadee)
le_woodpk <- select(le, Treatment, Metric, woodp)
le_flickr <- select(le, Treatment, Metric, flicker)
le_parula <- select(le, Treatment, Metric, parula)

spring_wide <- pivot_wider(le_sr_spr,
                           names_from = Metric,
                           values_from = div_spring)
fall_wide <- pivot_wider(le_sr_fal,
                           names_from = Metric,
                           values_from = div_fall)
chickadee_wide <- pivot_wider(le_chikad,
                           names_from = Metric,
                           values_from = chickadee)
woodpeck_wide <- pivot_wider(le_woodpk,
                           names_from = Metric,
                           values_from = woodp)
flicker_wide <- pivot_wider(le_flickr,
                           names_from = Metric,
                           values_from = flicker)
parula_wide <- pivot_wider(le_parula,
                           names_from = Metric,
                           values_from = parula)

spring_wide$Value    <- "SR_Spring"
fall_wide$Value      <- "SR_Fall"
chickadee_wide$Value <- "Chickadee"
woodpeck_wide$Value  <- "Woodpecker"
flicker_wide$Value   <- "Flicker"
parula_wide$Value    <- "Parula"

le_wide <- full_join(spring_wide, fall_wide)
le_wide <- full_join(le_wide, chickadee_wide)
le_wide <- full_join(le_wide, woodpeck_wide)
le_wide <- full_join(le_wide, flicker_wide)
le_wide <- full_join(le_wide, parula_wide)

le_wide$n <- 21
le_wide$n <- as.numeric(le_wide$n)
le_wide[1:3, 8] <- 18
le_wide[4:6, 8] <- 9

str(le_wide)

# now calculate

le_wide <- dplyr::select(le_wide, 
                         Treatment, 
                         Value,    
                         min,      
                         q1,       
                         med,      
                         q3,       
                         max,      
                         n)

le_wide <- metafor::conv.fivenum(min = min, q1 = q1, median = med, q3 = q3, 
                                 max = max, n = n, dat = le_wide, test = F)


le_meansd <- dplyr::select(le_wide,
                               Treatment, Value, n, mean, sd)

le_meansd <- pivot_wider(le_meansd,
                             names_from = Treatment,
                             values_from = Value)



write.table(le_meansd, "clipboard", sep = "\t")




## Poppe ----

library(tidyverse)
library(metafor)


poppe <- read.csv("../Meta/Poppe2016_data.csv")
str(poppe)

poppe$Treatment <- gsub("R1", "Restored", poppe$Treatment)
poppe$Treatment <- gsub("R2", "Restored", poppe$Treatment)
poppe$Treatment <- gsub("D1", "Degraded", poppe$Treatment)
poppe$Treatment <- gsub("D2", "Degraded", poppe$Treatment)









poppe_grouped <- group_by(poppe, Treatment)
str(poppe_grouped)
poppe_meansd <- summarise(poppe_grouped,
                          Hydromorpho_elevation_mean = mean(Hydromorpho_elevation),
                          Bankfull_width_min_mean = mean(Bankfull_width_min),
                          Bankfull_width_max_mean = mean(Bankfull_width_max),
                          Rip_Buffer_m_mean = mean(Rip_Buffer_m),
                          Share_of_mainchannel_width_perc_mean = mean(Share_of_mainchannel_width_perc),
                          Channel_features_n_mean = mean(Channel_features_n),
                          Natural_channelfeatures_diversity_mean = mean(Natural_channelfeatures_diversity),
                          Natural_microhabitats_n_mean = mean(Natural_microhabitats_n),
                          Natural_microhabitats_diversity_mean = mean(Natural_microhabitats_diversity),
                          Depth_min_mean = mean(Depth_min),
                          Depth_max_mean = mean(Depth_max),
                          Hydromorpho_elevation_sd = sd(Hydromorpho_elevation),            
                          Bankfull_width_min_sd = sd(Bankfull_width_min),               
                          Bankfull_width_max_sd = sd(Bankfull_width_max),               
                          Rip_Buffer_m_sd = sd(Rip_Buffer_m),                     
                          Share_of_mainchannel_width_perc_sd = sd(Share_of_mainchannel_width_perc),  
                          Channel_features_n_sd = sd(Channel_features_n),                
                          Natural_channelfeatures_diversity_sd = sd(Natural_channelfeatures_diversity),
                          Natural_microhabitats_n_sd = sd(Natural_microhabitats_n),          
                          Natural_microhabitats_diversity_sd = sd(Natural_microhabitats_diversity),  
                          Depth_min_sd = sd(Depth_min),                        
                          Depth_max_sd = sd(Depth_max)
)

                        

poppe_meansd <- as.data.frame(t(poppe_meansd))

# write.csv(poppe_meansd, "../Meta/Poppe2016_meansd.csv")










## Gosch ----

library(tidyverse)
library(metafor)


vel <- read.csv("../Meta/gosch2015_velocity_meansd.csv")

str(vel)

vel <- metafor::conv.fivenum(min = min, q1 = q1, median = med, q3 = q3, 
                             max = max, n = n, dat = vel, test = F)







# April data ----

library(tidyverse)
library(metafor)

meta <- read.csv("../Meta/Meta_Data_Apr10.csv")
str(meta)
meta <- meta %>% drop_na(Response_ID)

length(unique(meta$Paper_ID))

# Split it by if the response is a degraded comparison or reference comparison

meta_deg <- meta %>% drop_na(Degraded_N)
meta_deg <- select(meta_deg, -Reference_N,  -Reference_Avg, -Reference_SD,        
                    -Hedges_g_Ref_compare, -Cohens_d_Ref_compare)

meta_ref <- meta %>% drop_na(Reference_N)
meta_ref <- select(meta_ref, -Degraded_N, -Degraded_Avg, -Degraded_SD, 
                   -Hedges.g_Deg_compare, -Cohens_d_Deg_compare)


# Now split each by bio/abio
meta_deg_bio  <- filter(meta_deg, Response_Group == "BIOTIC")
meta_deg_abio <- filter(meta_deg, Response_Group == "ABIOTIC")

meta_ref_bio  <- filter(meta_ref, Response_Group == "BIOTIC")
meta_ref_abio <- filter(meta_ref, Response_Group == "ABIOTIC")

# Degraded Biotic  - 155
# Degraded Abiotic - 58
# Reference Biotic  - 67
# Reference Abiotic - 32
# Total            - 312



hist(meta_deg_bio$Hedges.g_Deg_compare)
hist(meta_deg_abio$Hedges.g_Deg_compare)
hist(meta_ref_bio$Hedges_g_Ref_compare)
hist(meta_ref_abio$Hedges_g_Ref_compare)

ggplot(meta_deg_bio) +
  geom_histogram(aes(Hedges.g_Deg_compare))

ggplot(meta_deg, aes(x = Hedges.g_Deg_compare, 
                     color = Response_Group,
                     fill = Response_Group)) + 
  geom_vline(xintercept = 0, linetype = 2, size = 1) +
  geom_histogram(alpha = 0.4, position = "identity") +
  theme_bw()

ggplot(meta_ref, aes(x = Hedges_g_Ref_compare, 
                     color = Response_Group,
                     fill = Response_Group)) + 
  geom_vline(xintercept = 0, linetype = 2, size = 1) +
  geom_histogram(alpha = 0.4, position = "identity") +
  theme_bw()


# Deg Biotic
eff_deg_bio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = meta_deg_bio)
plot(eff_deg_bio$yi ~ eff_deg_bio$Hedges.g_Deg_compare)
plot(eff_deg_bio$yi ~ eff_deg_bio$Cohens_d_Deg_compare)
plot(eff_deg_bio$vi ~ eff_deg_bio$yi)

forest(eff_deg_bio$yi, eff_deg_bio$vi, header = T, top = 2, order = eff_deg_bio$yi)
forest(eff_deg_bio$yi, eff_deg_bio$vi, header = T, top = 2, order = eff_deg_bio$vi)

res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res

baujat(res)


# Deg Abiotic
eff_deg_abio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = meta_deg_abio)
res_ab <- rma(yi, vi, data = eff_deg_abio, method = "REML", weighted = F)
res_ab





# Restor methods ----
library(tidyverse)

methods <- read.csv("../Meta/Paper_Descriptor_Restor_Mthds.csv")
str(methods)
methods <- methods %>% drop_na(Paper_ID)


# Join it with the effect sizes
meta <- read.csv("../Meta/Meta_Data_Apr10.csv")
str(meta)
# Trim it
meta <- meta %>% drop_na(Response_ID)
meta <- select(meta, -Row.filled.by., -Paper_Title)

# Can we join them
meta_method <- left_join(meta, methods, by = c("Paper_ID" = "Paper_ID"))
str(meta_method)
# Yup

# Currently there are 29 methods
# Lets get a count of how many effect sizes there are for each

count_Resoration_Fish_passage <- as.data.frame(meta_method %>% count(Resoration_Fish_passage))                                                    
count_Resoration_In.stream_species_management <- as.data.frame(meta_method %>% count(Resoration_In.stream_species_management))                                    
count_Resoration_Out.stream_animal_species_management_other_than_grazing_control <- as.data.frame(meta_method %>% count(Resoration_Out.stream_animal_species_management_other_than_grazing_control)) 
count_Resoration_Active_plant_introduction_._revegetation <- as.data.frame(meta_method %>% count(Resoration_Active_plant_introduction_._revegetation))                        
count_Resoration_Buffer_strips <- as.data.frame(meta_method %>% count(Resoration_Buffer_strips))                                                   
count_Resoration_Grazing_and_herbivore_management_and_control <- as.data.frame(meta_method %>% count(Resoration_Grazing_and_herbivore_management_and_control))                    
count_Resoration_Removal_of_undesired_plant_species <- as.data.frame(meta_method %>% count(Resoration_Removal_of_undesired_plant_species))                              
count_Resoration_Mycorrhizal_inoculation <- as.data.frame(meta_method %>% count(Resoration_Mycorrhizal_inoculation))                                         
count_Resoration_Bank_stabilization <- as.data.frame(meta_method %>% count(Resoration_Bank_stabilization))                                              
count_Resoration_Channel_reconfiguration <- as.data.frame(meta_method %>% count(Resoration_Channel_reconfiguration))                                         
count_Resoration_Dam_or_weir_removal <- as.data.frame(meta_method %>% count(Resoration_Dam_or_weir_removal))                                             
count_Resoration_Floodplain_reconnection <- as.data.frame(meta_method %>% count(Resoration_Floodplain_reconnection))                                         
count_Resoration_Sediment_regime_modification <- as.data.frame(meta_method %>% count(Resoration_Sediment_regime_modification))                                    
count_Resoration_In.stream_habitat_improvement <- as.data.frame(meta_method %>% count(Resoration_In.stream_habitat_improvement))                                   
count_Resoration_In.stream_habitat_improvement_Addition_of_wood <- as.data.frame(meta_method %>% count(Resoration_In.stream_habitat_improvement_Addition_of_wood))                  
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture <- as.data.frame(meta_method %>% count(Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)) 
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry <- as.data.frame(meta_method %>% count(Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry))   
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining <- as.data.frame(meta_method %>% count(Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining))     
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other <- as.data.frame(meta_method %>% count(Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other))    
count_Resoration_Levee_manipulation <- as.data.frame(meta_method %>% count(Resoration_Levee_manipulation))                                              
count_Resoration_Wetland_restoration_and_creation <- as.data.frame(meta_method %>% count(Resoration_Wetland_restoration_and_creation))                                
count_Resoration_Remediation_in_ecosystem_components_other_than_water <- as.data.frame(meta_method %>% count(Resoration_Remediation_in_ecosystem_components_other_than_water))            
count_Resoration_Deculverting <- as.data.frame(meta_method %>% count(Resoration_Deculverting))                                                    
count_Resoration_Other_terrestrial_habitat_improvement <- as.data.frame(meta_method %>% count(Resoration_Other_terrestrial_habitat_improvement))                           
count_Resoration_Flow_regime_modification <- as.data.frame(meta_method %>% count(Resoration_Flow_regime_modification))                                        
count_Resoration_Flow_regime_modification_Eflows <- as.data.frame(meta_method %>% count(Resoration_Flow_regime_modification_Eflows))                                 
count_Resoration_Water_quality_management_Liming <- as.data.frame(meta_method %>% count(Resoration_Water_quality_management_Liming))                                 
count_Resoration_Water_quality_management_Stormwater_management <- as.data.frame(meta_method %>% count(Resoration_Water_quality_management_Stormwater_management))                  
count_Resoration_Water_quality_management_Other <- as.data.frame(meta_method %>% count(Resoration_Water_quality_management_Other))                                  
count_Resoration_OTHER <- as.data.frame(meta_method %>% count(Resoration_OTHER))


count_Resoration_Fish_passage <- filter(count_Resoration_Fish_passage, Resoration_Fish_passage == "YES")
count_Resoration_In.stream_species_management <- filter(count_Resoration_In.stream_species_management, Resoration_In.stream_species_management == "YES")
count_Resoration_Out.stream_animal_species_management_other_than_grazing_control <- filter(count_Resoration_Out.stream_animal_species_management_other_than_grazing_control, Resoration_Out.stream_animal_species_management_other_than_grazing_control == "YES")
count_Resoration_Active_plant_introduction_._revegetation <- filter(count_Resoration_Active_plant_introduction_._revegetation, Resoration_Active_plant_introduction_._revegetation == "YES")
count_Resoration_Buffer_strips <- filter(count_Resoration_Buffer_strips, Resoration_Buffer_strips == "YES")
count_Resoration_Grazing_and_herbivore_management_and_control <- filter(count_Resoration_Grazing_and_herbivore_management_and_control, Resoration_Grazing_and_herbivore_management_and_control == "YES")
count_Resoration_Removal_of_undesired_plant_species <- filter(count_Resoration_Removal_of_undesired_plant_species, Resoration_Removal_of_undesired_plant_species == "YES")
count_Resoration_Mycorrhizal_inoculation <- filter(count_Resoration_Mycorrhizal_inoculation, Resoration_Mycorrhizal_inoculation == "YES")
count_Resoration_Bank_stabilization <- filter(count_Resoration_Bank_stabilization, Resoration_Bank_stabilization == "YES")
count_Resoration_Channel_reconfiguration <- filter(count_Resoration_Channel_reconfiguration, Resoration_Channel_reconfiguration == "YES")
count_Resoration_Dam_or_weir_removal <- filter(count_Resoration_Dam_or_weir_removal, Resoration_Dam_or_weir_removal == "YES")
count_Resoration_Floodplain_reconnection <- filter(count_Resoration_Floodplain_reconnection, Resoration_Floodplain_reconnection == "YES")
count_Resoration_Sediment_regime_modification <- filter(count_Resoration_Sediment_regime_modification, Resoration_Sediment_regime_modification == "YES")
count_Resoration_In.stream_habitat_improvement <- filter(count_Resoration_In.stream_habitat_improvement, Resoration_In.stream_habitat_improvement == "YES")
count_Resoration_In.stream_habitat_improvement_Addition_of_wood <- filter(count_Resoration_In.stream_habitat_improvement_Addition_of_wood, Resoration_In.stream_habitat_improvement_Addition_of_wood == "YES")
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture <- filter(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture, Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture == "YES")
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry <- filter(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry, Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry == "YES")
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining <- filter(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining, Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining == "YES")
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other <- filter(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other, Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other == "YES")
count_Resoration_Levee_manipulation <- filter(count_Resoration_Levee_manipulation, Resoration_Levee_manipulation == "YES")
count_Resoration_Wetland_restoration_and_creation <- filter(count_Resoration_Wetland_restoration_and_creation, Resoration_Wetland_restoration_and_creation == "YES")
count_Resoration_Remediation_in_ecosystem_components_other_than_water <- filter(count_Resoration_Remediation_in_ecosystem_components_other_than_water, Resoration_Remediation_in_ecosystem_components_other_than_water == "YES")
count_Resoration_Deculverting <- filter(count_Resoration_Deculverting, Resoration_Deculverting == "YES")
count_Resoration_Other_terrestrial_habitat_improvement <- filter(count_Resoration_Other_terrestrial_habitat_improvement, Resoration_Other_terrestrial_habitat_improvement == "YES")
count_Resoration_Flow_regime_modification <- filter(count_Resoration_Flow_regime_modification, Resoration_Flow_regime_modification == "YES")
count_Resoration_Flow_regime_modification_Eflows <- filter(count_Resoration_Flow_regime_modification_Eflows, Resoration_Flow_regime_modification_Eflows == "YES")
count_Resoration_Water_quality_management_Liming <- filter(count_Resoration_Water_quality_management_Liming, Resoration_Water_quality_management_Liming == "YES")
count_Resoration_Water_quality_management_Stormwater_management <- filter(count_Resoration_Water_quality_management_Stormwater_management, Resoration_Water_quality_management_Stormwater_management == "YES")
count_Resoration_Water_quality_management_Other <- filter(count_Resoration_Water_quality_management_Other, Resoration_Water_quality_management_Other == "YES")
count_Resoration_OTHER <- filter(count_Resoration_OTHER, Resoration_OTHER == "YES")


count_Resoration_In.stream_species_management <- as.data.frame(t(count_Resoration_In.stream_species_management))
count_Resoration_Out.stream_animal_species_management_other_than_grazing_control <- as.data.frame(t(count_Resoration_Out.stream_animal_species_management_other_than_grazing_control)) 
count_Resoration_Active_plant_introduction_._revegetation <- as.data.frame(t(count_Resoration_Active_plant_introduction_._revegetation)) 
count_Resoration_Buffer_strips <- as.data.frame(t(count_Resoration_Buffer_strips)) 
count_Resoration_Grazing_and_herbivore_management_and_control <- as.data.frame(t(count_Resoration_Grazing_and_herbivore_management_and_control)) 
count_Resoration_Removal_of_undesired_plant_species <- as.data.frame(t(count_Resoration_Removal_of_undesired_plant_species)) 
count_Resoration_Mycorrhizal_inoculation <- as.data.frame(t(count_Resoration_Mycorrhizal_inoculation)) 
count_Resoration_Bank_stabilization <- as.data.frame(t(count_Resoration_Bank_stabilization)) 
count_Resoration_Channel_reconfiguration <- as.data.frame(t(count_Resoration_Channel_reconfiguration)) 
count_Resoration_Dam_or_weir_removal <- as.data.frame(t(count_Resoration_Dam_or_weir_removal)) 
count_Resoration_Floodplain_reconnection <- as.data.frame(t(count_Resoration_Floodplain_reconnection)) 
count_Resoration_Sediment_regime_modification <- as.data.frame(t(count_Resoration_Sediment_regime_modification)) 
count_Resoration_In.stream_habitat_improvement <- as.data.frame(t(count_Resoration_In.stream_habitat_improvement)) 
count_Resoration_In.stream_habitat_improvement_Addition_of_wood <- as.data.frame(t(count_Resoration_In.stream_habitat_improvement_Addition_of_wood)) 
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture <- as.data.frame(t(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)) 
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry <- as.data.frame(t(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry)) 
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining <- as.data.frame(t(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining)) 
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other <- as.data.frame(t(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other)) 
count_Resoration_Levee_manipulation <- as.data.frame(t(count_Resoration_Levee_manipulation)) 
count_Resoration_Wetland_restoration_and_creation <- as.data.frame(t(count_Resoration_Wetland_restoration_and_creation)) 
count_Resoration_Remediation_in_ecosystem_components_other_than_water <- as.data.frame(t(count_Resoration_Remediation_in_ecosystem_components_other_than_water)) 
count_Resoration_Deculverting <- as.data.frame(t(count_Resoration_Deculverting)) 
count_Resoration_Other_terrestrial_habitat_improvement <- as.data.frame(t(count_Resoration_Other_terrestrial_habitat_improvement)) 
count_Resoration_Flow_regime_modification <- as.data.frame(t(count_Resoration_Flow_regime_modification)) 
count_Resoration_Flow_regime_modification_Eflows <- as.data.frame(t(count_Resoration_Flow_regime_modification_Eflows)) 
count_Resoration_Water_quality_management_Liming <- as.data.frame(t(count_Resoration_Water_quality_management_Liming)) 
count_Resoration_Water_quality_management_Stormwater_management <- as.data.frame(t(count_Resoration_Water_quality_management_Stormwater_management)) 
count_Resoration_Water_quality_management_Other <- as.data.frame(t(count_Resoration_Water_quality_management_Other)) 
count_Resoration_OTHER <- as.data.frame(t(count_Resoration_OTHER)) 


count_Resoration_In.stream_species_management$method <- row.names(count_Resoration_In.stream_species_management)
count_Resoration_Out.stream_animal_species_management_other_than_grazing_control$method <- row.names(count_Resoration_Out.stream_animal_species_management_other_than_grazing_control)
count_Resoration_Active_plant_introduction_._revegetation$method <- row.names(count_Resoration_Active_plant_introduction_._revegetation)
count_Resoration_Buffer_strips$method <- row.names(count_Resoration_Buffer_strips)
count_Resoration_Grazing_and_herbivore_management_and_control$method <- row.names(count_Resoration_Grazing_and_herbivore_management_and_control)
count_Resoration_Removal_of_undesired_plant_species$method <- row.names(count_Resoration_Removal_of_undesired_plant_species)
count_Resoration_Mycorrhizal_inoculation$method <- row.names(count_Resoration_Mycorrhizal_inoculation)
count_Resoration_Bank_stabilization$method <- row.names(count_Resoration_Bank_stabilization)
count_Resoration_Channel_reconfiguration$method <- row.names(count_Resoration_Channel_reconfiguration)
count_Resoration_Dam_or_weir_removal$method <- row.names(count_Resoration_Dam_or_weir_removal)
count_Resoration_Floodplain_reconnection$method <- row.names(count_Resoration_Floodplain_reconnection)
count_Resoration_Sediment_regime_modification$method <- row.names(count_Resoration_Sediment_regime_modification)
count_Resoration_In.stream_habitat_improvement$method <- row.names(count_Resoration_In.stream_habitat_improvement)
count_Resoration_In.stream_habitat_improvement_Addition_of_wood$method <- row.names(count_Resoration_In.stream_habitat_improvement_Addition_of_wood)
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture$method <- row.names(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry$method <- row.names(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry)
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining$method <- row.names(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining)
count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other$method <- row.names(count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other)
count_Resoration_Levee_manipulation$method <- row.names(count_Resoration_Levee_manipulation)
count_Resoration_Wetland_restoration_and_creation$method <- row.names(count_Resoration_Wetland_restoration_and_creation)
count_Resoration_Remediation_in_ecosystem_components_other_than_water$method <- row.names(count_Resoration_Remediation_in_ecosystem_components_other_than_water)
count_Resoration_Deculverting$method <- row.names(count_Resoration_Deculverting)
count_Resoration_Other_terrestrial_habitat_improvement$method <- row.names(count_Resoration_Other_terrestrial_habitat_improvement)
count_Resoration_Flow_regime_modification$method <- row.names(count_Resoration_Flow_regime_modification)
count_Resoration_Flow_regime_modification_Eflows$method <- row.names(count_Resoration_Flow_regime_modification_Eflows)
count_Resoration_Water_quality_management_Liming$method <- row.names(count_Resoration_Water_quality_management_Liming)
count_Resoration_Water_quality_management_Stormwater_management$method <- row.names(count_Resoration_Water_quality_management_Stormwater_management)
count_Resoration_Water_quality_management_Other$method <- row.names(count_Resoration_Water_quality_management_Other)
count_Resoration_OTHER$method <- row.names(count_Resoration_OTHER)


restor_counts <- full_join(count_Resoration_In.stream_species_management, count_Resoration_Out.stream_animal_species_management_other_than_grazing_control)
restor_counts <- full_join(restor_counts, count_Resoration_Active_plant_introduction_._revegetation)
restor_counts <- full_join(restor_counts, count_Resoration_Buffer_strips)
restor_counts <- full_join(restor_counts, count_Resoration_Grazing_and_herbivore_management_and_control)
restor_counts <- full_join(restor_counts, count_Resoration_Removal_of_undesired_plant_species)
restor_counts <- full_join(restor_counts, count_Resoration_Mycorrhizal_inoculation)
restor_counts <- full_join(restor_counts, count_Resoration_Bank_stabilization)
restor_counts <- full_join(restor_counts, count_Resoration_Channel_reconfiguration)
restor_counts <- full_join(restor_counts, count_Resoration_Dam_or_weir_removal)
restor_counts <- full_join(restor_counts, count_Resoration_Floodplain_reconnection)
restor_counts <- full_join(restor_counts, count_Resoration_Sediment_regime_modification)
restor_counts <- full_join(restor_counts, count_Resoration_In.stream_habitat_improvement)
restor_counts <- full_join(restor_counts, count_Resoration_In.stream_habitat_improvement_Addition_of_wood)
restor_counts <- full_join(restor_counts, count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)
restor_counts <- full_join(restor_counts, count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry)
restor_counts <- full_join(restor_counts, count_Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining)
restor_counts <- full_join(restor_counts, count_Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other)
restor_counts <- full_join(restor_counts, count_Resoration_Levee_manipulation)
restor_counts <- full_join(restor_counts, count_Resoration_Wetland_restoration_and_creation)
restor_counts <- full_join(restor_counts, count_Resoration_Remediation_in_ecosystem_components_other_than_water)
restor_counts <- full_join(restor_counts, count_Resoration_Deculverting)
restor_counts <- full_join(restor_counts, count_Resoration_Other_terrestrial_habitat_improvement)
restor_counts <- full_join(restor_counts, count_Resoration_Flow_regime_modification)
restor_counts <- full_join(restor_counts, count_Resoration_Flow_regime_modification_Eflows)
restor_counts <- full_join(restor_counts, count_Resoration_Water_quality_management_Liming)
restor_counts <- full_join(restor_counts, count_Resoration_Water_quality_management_Stormwater_management)
restor_counts <- full_join(restor_counts, count_Resoration_Water_quality_management_Other)
restor_counts <- full_join(restor_counts, count_Resoration_OTHER)

# write.csv(restor_counts, "../Meta/restor_methods_counts.csv")




# Now download the original meta_methods
# First remove the NO
meta_method$Resoration_Fish_passage <- sub("NO", NA, meta_method$Resoration_Fish_passage)
meta_method$Resoration_In.stream_species_management <- sub("NO", NA, meta_method$Resoration_In.stream_species_management)
meta_method$Resoration_Out.stream_animal_species_management_other_than_grazing_control <- sub("NO", NA, meta_method$Resoration_Out.stream_animal_species_management_other_than_grazing_control)
meta_method$Resoration_Active_plant_introduction_._revegetation <- sub("NO", NA, meta_method$Resoration_Active_plant_introduction_._revegetation)
meta_method$Resoration_Buffer_strips <- sub("NO", NA, meta_method$Resoration_Buffer_strips)
meta_method$Resoration_Grazing_and_herbivore_management_and_control <- sub("NO", NA, meta_method$Resoration_Grazing_and_herbivore_management_and_control)
meta_method$Resoration_Removal_of_undesired_plant_species <- sub("NO", NA, meta_method$Resoration_Removal_of_undesired_plant_species)
meta_method$Resoration_Mycorrhizal_inoculation <- sub("NO", NA, meta_method$Resoration_Mycorrhizal_inoculation)
meta_method$Resoration_Bank_stabilization <- sub("NO", NA, meta_method$Resoration_Bank_stabilization)
meta_method$Resoration_Channel_reconfiguration <- sub("NO", NA, meta_method$Resoration_Channel_reconfiguration)
meta_method$Resoration_Dam_or_weir_removal <- sub("NO", NA, meta_method$Resoration_Dam_or_weir_removal)
meta_method$Resoration_Floodplain_reconnection <- sub("NO", NA, meta_method$Resoration_Floodplain_reconnection)
meta_method$Resoration_Sediment_regime_modification <- sub("NO", NA, meta_method$Resoration_Sediment_regime_modification)
meta_method$Resoration_In.stream_habitat_improvement <- sub("NO", NA, meta_method$Resoration_In.stream_habitat_improvement)
meta_method$Resoration_In.stream_habitat_improvement_Addition_of_wood <- sub("NO", NA, meta_method$Resoration_In.stream_habitat_improvement_Addition_of_wood)
meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture <- sub("NO", NA, meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)
meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry <- sub("NO", NA, meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry)
meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining <- sub("NO", NA, meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining)
meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other <- sub("NO", NA, meta_method$Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other)
meta_method$Resoration_Levee_manipulation <- sub("NO", NA, meta_method$Resoration_Levee_manipulation)
meta_method$Resoration_Wetland_restoration_and_creation <- sub("NO", NA, meta_method$Resoration_Wetland_restoration_and_creation)
meta_method$Resoration_Remediation_in_ecosystem_components_other_than_water <- sub("NO", NA, meta_method$Resoration_Remediation_in_ecosystem_components_other_than_water)
meta_method$Resoration_Deculverting <- sub("NO", NA, meta_method$Resoration_Deculverting)
meta_method$Resoration_Other_terrestrial_habitat_improvement <- sub("NO", NA, meta_method$Resoration_Other_terrestrial_habitat_improvement)
meta_method$Resoration_Flow_regime_modification <- sub("NO", NA, meta_method$Resoration_Flow_regime_modification)
meta_method$Resoration_Flow_regime_modification_Eflows <- sub("NO", NA, meta_method$Resoration_Flow_regime_modification_Eflows)
meta_method$Resoration_Water_quality_management_Liming <- sub("NO", NA, meta_method$Resoration_Water_quality_management_Liming)
meta_method$Resoration_Water_quality_management_Stormwater_management <- sub("NO", NA, meta_method$Resoration_Water_quality_management_Stormwater_management)
meta_method$Resoration_Water_quality_management_Other <- sub("NO", NA, meta_method$Resoration_Water_quality_management_Other)
meta_method$Resoration_OTHER <- sub("NO", NA, meta_method$Resoration_OTHER)

# Now remove the blanks

meta_method[meta_method == ''] <- NA

# Save that an finish in excel
# write.csv(meta_method, "../Meta/meta_effects_methods_wide.csv", row.names = F)


# Make subtables with each restoration method
meta_method_Instream_species_management <- meta_method %>% drop_na(Resoration_In.stream_species_management)
# meta_method_Out.stream_animal_species_management_other_than_grazing_control <- meta_method %>% drop_na(Resoration_Out.stream_animal_species_management_other_than_grazing_control)
meta_method_Active_plant_introduction_._revegetation <- meta_method %>% drop_na(Resoration_Active_plant_introduction_._revegetation)
# meta_method_Buffer_strips <- meta_method %>% drop_na(Resoration_Buffer_strips)
meta_method_Grazing_and_herbivore_management_and_control <- meta_method %>% drop_na(Resoration_Grazing_and_herbivore_management_and_control)
meta_method_Removal_of_undesired_plant_species <- meta_method %>% drop_na(Resoration_Removal_of_undesired_plant_species)
# meta_method_Mycorrhizal_inoculation <- meta_method %>% drop_na(Resoration_Mycorrhizal_inoculation)
meta_method_Bank_stabilization <- meta_method %>% drop_na(Resoration_Bank_stabilization)
meta_method_Channel_reconfiguration <- meta_method %>% drop_na(Resoration_Channel_reconfiguration)
meta_method_Dam_or_weir_removal <- meta_method %>% drop_na(Resoration_Dam_or_weir_removal)
meta_method_Floodplain_reconnection <- meta_method %>% drop_na(Resoration_Floodplain_reconnection)
meta_method_Sediment_regime_modification <- meta_method %>% drop_na(Resoration_Sediment_regime_modification)
meta_method_In.stream_habitat_improvement <- meta_method %>% drop_na(Resoration_In.stream_habitat_improvement)
meta_method_In.stream_habitat_improvement_Addition_of_wood <- meta_method %>% drop_na(Resoration_In.stream_habitat_improvement_Addition_of_wood)
meta_method_Abandonment_of_human_activities_and_land_acquisition_Agriculture <- meta_method %>% drop_na(Resoration_Abandonment_of_human_activities_and_land_acquisition_Agriculture)
meta_method_Abandonment_of_human_activities_and_land_acquisition_Forestry <- meta_method %>% drop_na(Resoration_Abandonment_of_human_activities_and_land_acquisition_Forestry)
meta_method_Abandonment_of_human_activities_and_land_acquisition_Mining <- meta_method %>% drop_na(Resoration_Abandonment_of_human_activities_and_land_acquisition_Mining)
meta_method_Abandonment_of_human_activities_and_land_acquisition_._Other <- meta_method %>% drop_na(Resoration_Abandonment_of_human_activities_and_land_acquisition_._Other)
meta_method_Levee_manipulation <- meta_method %>% drop_na(Resoration_Levee_manipulation)
meta_method_Wetland_restoration_and_creation <- meta_method %>% drop_na(Resoration_Wetland_restoration_and_creation)
meta_method_Remediation_in_ecosystem_components_other_than_water <- meta_method %>% drop_na(Resoration_Remediation_in_ecosystem_components_other_than_water)
# meta_method_Deculverting <- meta_method %>% drop_na(Resoration_Deculverting)
meta_method_Other_terrestrial_habitat_improvement <- meta_method %>% drop_na(Resoration_Other_terrestrial_habitat_improvement)
meta_method_Flow_regime_modification <- meta_method %>% drop_na(Resoration_Flow_regime_modification)
# meta_method_Flow_regime_modification_Eflows <- meta_method %>% drop_na(Resoration_Flow_regime_modification_Eflows)
# meta_method_Water_quality_management_Liming <- meta_method %>% drop_na(Resoration_Water_quality_management_Liming)
# meta_method_Water_quality_management_Stormwater_management <- meta_method %>% drop_na(Resoration_Water_quality_management_Stormwater_management)
meta_method_Water_quality_management_Other <- meta_method %>% drop_na(Resoration_Water_quality_management_Other)
# meta_method_OTHER <- meta_method %>% drop_na(Resoration_OTHER)
















# excel worked

library(tidyverse)

meta_methods_wide <- read.csv("../Meta/meta_effects_methods_wide.csv")
str(meta_methods_wide)
papers <- as.data.frame(unique(meta_methods_wide$Title))

method1_n <- meta_methods_wide %>% count(Method1)
method2_n <- meta_methods_wide %>% count(Method2)
method3_n <- meta_methods_wide %>% count(Method3)
method4_n <- meta_methods_wide %>% count(Method4)
method5_n <- meta_methods_wide %>% count(Method5)
method6_n <- meta_methods_wide %>% count(Method6)
method7_n <- meta_methods_wide %>% count(Method7)
method8_n <- meta_methods_wide %>% count(Method8)


method1_n <- rename(method1_n, "Method" = "Method1")
method2_n <- rename(method2_n, "Method" = "Method2")

methods <- full_join(method1_n, method2_n)



































































# Final Categorizations ----

library(tidyverse)
library(metafor)


# Data completed on June 19th
meta <- read.csv("../Meta/Meta_Data_FINAL_methodsfixed.csv")
str(meta)

# Clean up columns for this
meta <- select(meta, -Row.filled.by., -Paper_Title, -Notes, -Method2)
meta <- meta %>% drop_na(Response_ID)

# Remove rows with "Drop" in the sign switch column
meta <- filter(meta, SignSwitch != "Drop")
# Removes 28 rows


# Split it by if the response is a degraded comparison or reference comparison
meta_deg <- meta %>% drop_na(Degraded_N)
meta_deg <- select(meta_deg, -Reference_N,  -Reference_Avg, -Reference_SD,        
                   -Hedges_g_Ref_compare, -Cohens_d_Ref_compare)

meta_ref <- meta %>% drop_na(Reference_N)
meta_ref <- select(meta_ref, -Degraded_N, -Degraded_Avg, -Degraded_SD, 
                   -Hedges.g_Deg_compare, -Cohens_d_Deg_compare)


# Now split each by bio/abio
meta_deg_bio  <- filter(meta_deg, Response_Group == "BIOTIC")
meta_deg_abio <- filter(meta_deg, Response_Group == "ABIOTIC")

meta_ref_bio  <- filter(meta_ref, Response_Group == "BIOTIC")
meta_ref_abio <- filter(meta_ref, Response_Group == "ABIOTIC")

# Degraded Biotic   - 158
# Degraded Abiotic  - 43
# Reference Biotic  - 72
# Reference Abiotic - 12
# Total             - 285



# Calculcate Hedge's g and var for each row

# Deg Biotic
eff_deg_bio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = meta_deg_bio)


# Switch signs that need to be
eff_deg_bio[36,19]  <- (eff_deg_bio[36,19] * -1)
eff_deg_bio[91,19]  <- (eff_deg_bio[91,19] * -1)
eff_deg_bio[94,19]  <- (eff_deg_bio[94,19] * -1)
eff_deg_bio[149,19]  <- (eff_deg_bio[149,19] * -1)



# Run the model
res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res

# Model Results:
#   
#   estimate      se    zval    pval   ci.lb   ci.ub      
#     0.4022   0.0584  6.8851  <.0001  0.2877  0.5168  *** 



# Deg Abiotic
eff_deg_abio <- escalc(measure = "SMDH",
                       n2i  = Degraded_N,
                       n1i  = Restored_N,
                       m2i  = Degraded_Avg,
                       m1i  = Restored_Avg,
                       sd2i = Degraded_SD,
                       sd1i = Restored_SD,
                       data = meta_deg_abio)

str(eff_deg_abio)

# Switch the rows that need to be 
eff_deg_abio[3,19]  <- (eff_deg_abio[3,19] * -1)
eff_deg_abio[4,19]  <- (eff_deg_abio[4,19] * -1)
eff_deg_abio[5,19]  <- (eff_deg_abio[5,19] * -1)
eff_deg_abio[6,19]  <- (eff_deg_abio[6,19] * -1)
eff_deg_abio[7,19]  <- (eff_deg_abio[7,19] * -1)
eff_deg_abio[8,19]  <- (eff_deg_abio[8,19] * -1)
eff_deg_abio[13,19]  <- (eff_deg_abio[13,19] * -1)
eff_deg_abio[14,19]  <- (eff_deg_abio[14,19] * -1)
eff_deg_abio[15,19]  <- (eff_deg_abio[15,19] * -1)
eff_deg_abio[16,19]  <- (eff_deg_abio[16,19] * -1)
eff_deg_abio[17,19]  <- (eff_deg_abio[17,19] * -1)
eff_deg_abio[20,19]  <- (eff_deg_abio[20,19] * -1)
eff_deg_abio[21,19]  <- (eff_deg_abio[21,19] * -1)
eff_deg_abio[22,19]  <- (eff_deg_abio[22,19] * -1)
eff_deg_abio[23,19]  <- (eff_deg_abio[23,19] * -1)
eff_deg_abio[24,19]  <- (eff_deg_abio[24,19] * -1)
eff_deg_abio[25,19]  <- (eff_deg_abio[25,19] * -1)
eff_deg_abio[26,19]  <- (eff_deg_abio[26,19] * -1)
eff_deg_abio[27,19]  <- (eff_deg_abio[27,19] * -1)
eff_deg_abio[37,19]  <- (eff_deg_abio[37,19] * -1)




res_ab <- rma(yi, vi, data = eff_deg_abio, method = "REML", weighted = F)
res_ab

# Model Results:
#   
#   estimate      se    zval    pval   ci.lb   ci.ub     
#      0.4335  0.1424  3.0437  0.0023  0.1543  0.7126  **





# Ref Biotic
eff_ref_bio <- escalc(measure = "SMDH",
                      n2i  = Reference_N,
                      n1i  = Restored_N,
                      m2i  = Reference_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Reference_SD,
                      sd1i = Restored_SD,
                      data = meta_ref_bio)


# Switch signs that need to be
eff_ref_bio[27,19]  <- (eff_ref_bio[27,19] * -1)
eff_ref_bio[30,19]  <- (eff_ref_bio[30,19] * -1)
eff_ref_bio[39,19]  <- (eff_ref_bio[39,19] * -1)


res_ref <- rma(yi, vi, data = eff_ref_bio, method = "REML", weighted = F)
res_ref

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub      
#     -0.5560  0.1443  -3.8523  0.0001  -0.8389  -0.2731  *** 
#   





# Ref Abiotic
eff_ref_abio <- escalc(measure = "SMDH",
                      n2i  = Reference_N,
                      n1i  = Restored_N,
                      m2i  = Reference_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Reference_SD,
                      sd1i = Restored_SD,
                      data = meta_ref_abio)


# Switch signs that need to be
eff_ref_abio[9,19]  <- (eff_ref_abio[9,19] * -1)
eff_ref_abio[10,19]  <- (eff_ref_abio[10,19] * -1)
eff_ref_abio[11,19]  <- (eff_ref_abio[11,19] * -1)
eff_ref_abio[12,19]  <- (eff_ref_abio[12,19] * -1)


res_ref_ab <- rma(yi, vi, data = eff_ref_abio, method = "REML", weighted = F)
res_ref_ab

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub    
#     -1.6706  0.8040  -2.0778  0.0377  -3.2464  -0.0948  * 
#   





# Both biotic and abiotic combined

## Degraded comp
eff_meta_deg <- full_join(eff_deg_bio, eff_deg_abio)
res_full <- rma(yi, vi, data = eff_meta_deg, method = "REML", weighted = F)
res_full


## Reference comp
eff_meta_ref <- full_join(eff_ref_bio, eff_ref_abio)
res_ref_full <- rma(yi, vi, data = eff_meta_ref, method = "REML", weighted = F)
res_ref_full



## Finer breakdowns ----

# Biotic 



### Taxa

# Degraded Comp
eff_deg_bio %>% count(Taxa)
#       Taxa           n 
#              Birds   7 
#               Fish  95 
#  Macroinvertebrate  31 
#           Microbes   4 
#             Plants  21 

# Reference Comp
eff_ref_bio %>% count(Taxa)
# Taxa  n 
#              Birds  12 
#               Fish   9 
#  Macroinvertebrate  23 
#           Microbes   1 
#             Plants  27 



### Organization

# Degraded Comp
eff_deg_bio %>% count(Pop_Comm)
#  Pop_Comm     n 
#   Community   107 
#  Population   47 
#    <NA>       4 

# Reference Comp
eff_ref_bio %>% count(Pop_Comm)
#   Pop_Comm    n 
#    Community  59 
#   Population  10 
#     <NA>      3 



### Habitat

# Degraded Comp
eff_deg_bio %>% count(Habitat)
#   Habitat      n 
#   Aquatic      131 
#  Terrestrial   27 

# Reference Comp
eff_ref_bio %>% count(Habitat)
#   Habitat      n 
#   Aquatic      35 
#  Terrestrial   37 



### Restoration Method

# Degraded Comp
eff_deg_bio %>% count(Method)
## Primary Method
#   Method   n 
#       1    19 
#       2    6 
#       4    60 
#       5    11
#       6    46
#       7    9
#       8    7


# Reference Comp
eff_ref_bio %>% count(Method)
## Primary Method
#   Method   n 
#       1    16
#       2    3
#       4    7
#       5    6
#       6    7
#       7    18
#       8    15




### Models ----

#### Degraded Biotic ----

### Full
res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res



### Taxa
res_taxa <- rma(yi, vi, mods = ~ factor(Taxa) - 1, 
                data = eff_deg_bio, 
                method = "REML", weighted = F)
res_taxa


### Organization
res_org <- rma(yi, vi, mods = ~ factor(Pop_Comm) - 1, 
               data = eff_deg_bio, 
               method = "REML", weighted = F)
res_org


### Habitat
res_hab <- rma(yi, vi, mods = ~ factor(Habitat) - 1, 
               data = eff_deg_bio, 
               method = "REML", weighted = F)
res_hab


### Restoration Method
res_methd <- rma(yi, vi, mods = ~ factor(Method) - 1, 
                 data = eff_deg_bio, 
                 method = "REML", weighted = F)
res_methd


# Can also run it seperated manually, gives the same result

# ### Taxa
# res_birds <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Taxa == "Birds"))
# res_birds
# res_fish <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Taxa == "Fish"))
# res_fish
# res_inverts <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Taxa == "Macroinvertebrate"))
# res_inverts
# res_microbe <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Taxa == "Microbes"))
# res_microbe
# res_plants <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Taxa == "Plants"))
# res_plants
# 
# 
# ### Organization
# res_comm <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Pop_Comm == "Community"))
# res_comm
# res_pop <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Pop_Comm == "Population"))
# res_pop
# 
# 
# ### Habitat
# res_aqua <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Habitat == "Aquatic"))
# res_aqua
# res_terr <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Habitat == "Terrestrial"))
# res_terr
# 
# 
# ### Restoration Method
# res_flow <- rma(yi, vi, data = eff_deg_bio, 
#                  method = "REML", weighted = F,
#                  subset = (Method == "1"))
# res_flow
# res_sdmnt <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Method == "2"))
# res_sdmnt
# # res_conty <- rma(yi, vi, data = eff_deg_bio, 
# #                    method = "REML", weighted = F,
# #                    subset = (Method == "3"))
# # res_conty
# res_instrm <- rma(yi, vi, data = eff_deg_bio, 
#                    method = "REML", weighted = F,
#                    subset = (Method == "4"))
# res_instrm
# res_ripa <- rma(yi, vi, data = eff_deg_bio, 
#                   method = "REML", weighted = F,
#                   subset = (Method == "5"))
# res_ripa
# res_multi <- rma(yi, vi, data = eff_deg_bio, 
#                 method = "REML", weighted = F,
#                 subset = (Method == "6"))
# res_multi
# 








### Save outputs as df's

# Full df
full_outputs      <- as.data.frame(res$b)
full_outputs$se   <- res$se
full_outputs$Z    <- res$zval
full_outputs$p    <- res$pval
full_outputs$ci_L <- res$ci.lb
full_outputs$ci_U <- res$ci.ub
full_outputs$term <- rownames(full_outputs)
full_outputs      <- rename(full_outputs, me = V1)
rownames(full_outputs) <- 1:nrow(full_outputs)
full_outputs[1,7] <- "Full Dataset"

# Taxa
taxa_outputs      <- as.data.frame(res_taxa$b)
taxa_outputs$se   <- res_taxa$se
taxa_outputs$Z    <- res_taxa$zval
taxa_outputs$p    <- res_taxa$pval
taxa_outputs$ci_L <- res_taxa$ci.lb
taxa_outputs$ci_U <- res_taxa$ci.ub
taxa_outputs$k    <- res_taxa$k
taxa_outputs$term <- rownames(taxa_outputs)
taxa_outputs      <- rename(taxa_outputs, me = V1)
rownames(taxa_outputs) <- 1:nrow(taxa_outputs)

# Organization
org_outputs      <- as.data.frame(res_org$b)
org_outputs$se   <- res_org$se
org_outputs$Z    <- res_org$zval
org_outputs$p    <- res_org$pval
org_outputs$ci_L <- res_org$ci.lb
org_outputs$ci_U <- res_org$ci.ub
org_outputs$term <- "Community"
org_outputs[2,7] <- "Population"
org_outputs      <- dplyr::rename(org_outputs, me = V1)
rownames(org_outputs) <- 1:nrow(org_outputs)

# Habitat
habitat_outputs      <- as.data.frame(res_hab$b)
habitat_outputs$se   <- res_hab$se
habitat_outputs$Z    <- res_hab$zval
habitat_outputs$p    <- res_hab$pval
habitat_outputs$ci_L <- res_hab$ci.lb
habitat_outputs$ci_U <- res_hab$ci.ub
habitat_outputs$term <- rownames(habitat_outputs)
habitat_outputs      <- rename(habitat_outputs, me = V1)
rownames(habitat_outputs) <- 1:nrow(habitat_outputs)

# Restoration Method
method_outputs      <- as.data.frame(res_methd$b)
method_outputs$se   <- res_methd$se
method_outputs$Z    <- res_methd$zval
method_outputs$p    <- res_methd$pval
method_outputs$ci_L <- res_methd$ci.lb
method_outputs$ci_U <- res_methd$ci.ub
method_outputs$term <- rownames(method_outputs)
method_outputs      <- rename(method_outputs, me = V1)
rownames(method_outputs) <- 1:nrow(method_outputs)


# Combine them
submodel_outputs <- dplyr::full_join(taxa_outputs, org_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, habitat_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, method_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, full_outputs)
submodel_outputs <- dplyr::select(submodel_outputs, 
                                  term, me, se, ci_L, ci_U, Z, p)

# Add in k
submodel_outputs$k     <- "158"
submodel_outputs[1,8]  <- "7"
submodel_outputs[2,8]  <- "95"
submodel_outputs[3,8]  <- "31"
submodel_outputs[4,8]  <- "4"
submodel_outputs[5,8]  <- "21"
submodel_outputs[6,8]  <- "107"
submodel_outputs[7,8]  <- "47"
submodel_outputs[8,8]  <- "131"
submodel_outputs[9,8]  <- "27"
submodel_outputs[10,8] <- "19"
submodel_outputs[11,8] <- "6"
submodel_outputs[12,8] <- "60"
submodel_outputs[13,8] <- "11"
submodel_outputs[14,8] <- "46"
submodel_outputs[15,8] <- "9"
submodel_outputs[16,8] <- "7"


# Save it
# write.csv(submodel_outputs, "../Meta/model_outcomes.csv", row.names = F)



rm(list = ls())


##### Plotting ----
library(tidyverse)
library(ggplot2)
library(ggpubr)
library(metafor)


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





#### Reference ----

# Ref Biotic
res_ref <- rma(yi, vi, data = eff_ref_bio, method = "REML", weighted = F)
res_ref

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub      
#    -0.5915   0.1447  -4.0885  <.0001  -0.8750  -0.3079  *** 
#   


# Ref Abiotic
res_ref_ab <- rma(yi, vi, data = eff_ref_abio, method = "REML", weighted = F)
res_ref_ab

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub    
#     -1.6706  0.8040  -2.0778  0.0377  -3.2464  -0.0948  * 
#   




### Taxa
res_ref_taxa <- rma(yi, vi, mods = ~ factor(Taxa2) - 1, 
                data = eff_ref_bio, 
                method = "REML", weighted = F)
res_ref_taxa


### Organization
res_ref_org <- rma(yi, vi, mods = ~ factor(Pop_Comm) - 1, 
               data = eff_ref_bio, 
               method = "REML", weighted = F)
res_ref_org


### Habitat
res_ref_hab <- rma(yi, vi, mods = ~ factor(Habitat) - 1, 
               data = eff_ref_bio, 
               method = "REML", weighted = F)
res_ref_hab


### Restoration Method
res_ref_methd <- rma(yi, vi, mods = ~ factor(Method) - 1, 
                 data = eff_meta_ref, 
                 method = "REML", weighted = F)
res_ref_methd


### Save outputs as df's

# Full df
full_outputs_ref      <- as.data.frame(res_ref$b)
full_outputs_ref$se   <- res_ref$se
full_outputs_ref$Z    <- res_ref$zval
full_outputs_ref$p    <- res_ref$pval
full_outputs_ref$ci_L <- res_ref$ci.lb
full_outputs_ref$ci_U <- res_ref$ci.ub
full_outputs_ref$term <- rownames(full_outputs_ref)
full_outputs_ref      <- rename(full_outputs_ref, me = V1)
rownames(full_outputs_ref) <- 1:nrow(full_outputs_ref)
full_outputs_ref[1,7] <- "Full Dataset"

# Taxa
taxa_outputs_ref      <- as.data.frame(res_ref_taxa$b)
taxa_outputs_ref$se   <- res_ref_taxa$se
taxa_outputs_ref$Z    <- res_ref_taxa$zval
taxa_outputs_ref$p    <- res_ref_taxa$pval
taxa_outputs_ref$ci_L <- res_ref_taxa$ci.lb
taxa_outputs_ref$ci_U <- res_ref_taxa$ci.ub
taxa_outputs_ref$k    <- res_ref_taxa$k
taxa_outputs_ref$term <- rownames(taxa_outputs_ref)
taxa_outputs_ref      <- rename(taxa_outputs_ref, me = V1)
rownames(taxa_outputs_ref) <- 1:nrow(taxa_outputs_ref)

# Organization
org_outputs_ref      <- as.data.frame(res_ref_org$b)
org_outputs_ref$se   <- res_ref_org$se
org_outputs_ref$Z    <- res_ref_org$zval
org_outputs_ref$p    <- res_ref_org$pval
org_outputs_ref$ci_L <- res_ref_org$ci.lb
org_outputs_ref$ci_U <- res_ref_org$ci.ub
org_outputs_ref$term <- "Community"
org_outputs_ref[2,7] <- "Population"
org_outputs_ref      <- dplyr::rename(org_outputs_ref, me = V1)
rownames(org_outputs_ref) <- 1:nrow(org_outputs_ref)

# Habitat
habitat_outputs_ref      <- as.data.frame(res_ref_hab$b)
habitat_outputs_ref$se   <- res_ref_hab$se
habitat_outputs_ref$Z    <- res_ref_hab$zval
habitat_outputs_ref$p    <- res_ref_hab$pval
habitat_outputs_ref$ci_L <- res_ref_hab$ci.lb
habitat_outputs_ref$ci_U <- res_ref_hab$ci.ub
habitat_outputs_ref$term <- rownames(habitat_outputs_ref)
habitat_outputs_ref      <- rename(habitat_outputs_ref, me = V1)
rownames(habitat_outputs_ref) <- 1:nrow(habitat_outputs_ref)

# Restoration Method
method_outputs_ref      <- as.data.frame(res_ref_methd$b)
method_outputs_ref$se   <- res_ref_methd$se
method_outputs_ref$Z    <- res_ref_methd$zval
method_outputs_ref$p    <- res_ref_methd$pval
method_outputs_ref$ci_L <- res_ref_methd$ci.lb
method_outputs_ref$ci_U <- res_ref_methd$ci.ub
method_outputs_ref$term <- rownames(method_outputs_ref)
method_outputs_ref      <- rename(method_outputs_ref, me = V1)
rownames(method_outputs_ref) <- 1:nrow(method_outputs_ref)
# Remove the Multiple Projects row
method_outputs_ref <- dplyr::filter(method_outputs_ref, term != "factor(Method)8")

# Combine them
submodel_outputs_ref <- dplyr::full_join(taxa_outputs_ref, org_outputs_ref)
submodel_outputs_ref <- dplyr::full_join(submodel_outputs_ref, habitat_outputs_ref)
submodel_outputs_ref <- dplyr::full_join(submodel_outputs_ref, method_outputs_ref)
submodel_outputs_ref <- dplyr::full_join(submodel_outputs_ref, full_outputs_ref)
submodel_outputs_ref <- dplyr::select(submodel_outputs_ref, 
                                  term, me, se, ci_L, ci_U, Z, p)



# Add in k
submodel_outputs_ref$k     <- "72"
submodel_outputs_ref[1,8]  <- "12"
submodel_outputs_ref[2,8]  <- "9"
submodel_outputs_ref[3,8]  <- "23"
submodel_outputs_ref[4,8]  <- "1"
submodel_outputs_ref[5,8]  <- "9"
submodel_outputs_ref[6,8]  <- "18"
submodel_outputs_ref[7,8]  <- "59"
submodel_outputs_ref[8,8]  <- "10"
submodel_outputs_ref[9,8]  <- "35"
submodel_outputs_ref[10,8]  <- "37"
submodel_outputs_ref[11,8] <- "16"
submodel_outputs_ref[12,8] <- "3"
submodel_outputs_ref[13,8] <- "7"
submodel_outputs_ref[14,8] <- "6"
submodel_outputs_ref[15,8] <- "7"
submodel_outputs_ref[16,8] <- "18"





# Save it
# write.csv(submodel_outputs_ref, "../Meta/model_outcomes_ref.csv", row.names = F)



rm(list = ls())


##### Plotting ----

library(ggplot2)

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



# Combine them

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




# Now make it with pts in grey

meta <- read.csv("../Data/NAVIDIV/Meta/Meta_Data_FINAL_methodsfixed.csv")









rm(list = ls())





# Country counts ----

library(tidyverse)

# Read in data
meta <- read.csv("../Data/NAVIDIV/Meta/Meta_Data_FINAL_methodsfixed.csv")
str(meta)

# Clean up columns
meta <- select(meta, -Row.filled.by., -Notes, -Method2)
meta <- meta %>% drop_na(Response_ID)

# Make it so that there is only one row per paper
papers <- meta[!duplicated(meta$Paper_ID),]

# Clean columns again
papers <- select(papers, Paper_ID, Paper_Title, Method)


# Add in location data
paper_location <- read.csv("../Data/NAVIDIV/Meta/Meta_quant_paper_descriptors_location.csv")
paper_location <- paper_location %>% drop_na(ID)
paper_location <- select(paper_location,
                         ID, Label, Title, 
                         IDENTIFICATION_Journal, DESCRIPTION_Year.of.publication,
                         GEOGRAPHIC_Continent, GEOGRAPHIC_Country, GEOGRAPHIC_River,
                         GEOGRAPHIC_Watershed, GEOGRAPHIC_Land.use,
                         Aaron_River)


# Join 
str(papers)
str(paper_location)
papers <- full_join(papers, paper_location,
                    by = c("Paper_ID" = "ID"))
papers <- select(papers, -Title)



# Country counts
papers %>% count(GEOGRAPHIC_Country)
papers %>% count(GEOGRAPHIC_River)
papers %>% count(GEOGRAPHIC_Watershed)
papers %>% count(Aaron_River)
# 
# Aaron_River n
# 1           Danube 1
# 2             Elbe 2
# 3          Garonne 1
# 4      Great Lakes 2
# 5      Mississippi 9
# 6  Multiple Europe 3
# 7             Oder 2
# 8            Rhine 7
# 9            Rhone 1
# 10    St. Lawrance 2
# 11         Yangtze 4
# 12            Yser 1
# 
# Aaron_River n
#        Danube 1
#         Rhone 1
#       Garonne 1
#          Elbe 2
#          Oder 2
# St. Lawrance  4
#      Yangtze  4
#         Rhine 7
#   Mississippi 9






# Join so that we can count the number of data points per river
meta2 <- meta
meta2 <- dplyr::full_join(meta2, paper_location,
                          by = c("Paper_ID" = "ID"))

meta2 %>% count(Aaron_River)
#
#        Aaron_River  n
# 1           Danube 35
# 2             Elbe 28
# 3          Garonne  6
# 4      Great Lakes 10
# 5      Mississippi 64
# 6  Multiple Europe 30
# 7             Oder 20
# 8            Rhine 51
# 9            Rhone  6
# 10    St. Lawrance  5
# 11         Yangtze 16
# 12            Yser  6

#       Garonne  6
#         Rhone  6
# St. Lawrance  15
#      Yangtze  16
#          Oder 20
#          Elbe 28
#        Danube 35
#         Rhine 51
#   Mississippi 64





## Spatial files ----

library(sf)

conts <- st_read("../Data/NAVIDIV/Meta/Continents.gpkg")
sheds <- st_read("../Data/NAVIDIV/Meta/Basins_wdata.shp")

str(sheds)

## Add a studies column

# Aaron_River n
# 1           Danube 1
# 2             Elbe 2
# 3          Garonne 1
# 4      Great Lakes 2
# 5      Mississippi 9
# 6  Multiple Europe 3
# 7             Oder 2
# 8            Rhine 7
# 9            Rhone 1
# 10    St. Lawrance 2
# 11         Yangtze 4
# 12            Yser 1
sheds$layer

sheds$studies <- "1"
sheds[2,18]   <- "2"
sheds[4,18]   <- "9"
sheds[5,18]   <- "2"
sheds[6,18]   <- "7"
sheds[7,18]   <- "7"
sheds[9,18]   <- "4"
sheds[10,18]  <- "4"

## Add a data points columm
#       Garonne  6
#         Rhone  6
# St. Lawrance  15
#      Yangtze  16
#          Oder 20
#          Elbe 28
#        Danube 35
#         Rhine 51
#   Mississippi 64

sheds$Datapts <- "6"
sheds[1,19]   <- "35"
sheds[2,19]   <- "28"
sheds[3,19]   <- "6"
sheds[4,19]   <- "64"
sheds[5,19]   <- "20"
sheds[6,19]   <- "51"
sheds[7,19]   <- "51"
sheds[8,19]   <- "6"
sheds[9,19]   <- "15"
sheds[10,19]  <- "16"


# Now ggplot
library(ggplot2)

sheds$Datapts <- as.numeric(sheds$Datapts)
sheds$studies <- as.numeric(sheds$studies)

ggplot() +
  geom_sf(data = conts, fill = " gray94" , color = "black", size = 0.5) +
  geom_sf(data = sheds, aes(fill = Datapts), color = NA) +
  theme_bw() +
  scale_fill_gradient(low = "lightblue1", high = "royalblue") +
  coord_sf(xlim = c(-15000000, 17000000), ylim = c(1000000, 10000000),
           expand = F)

datapts_gg <- ggplot() +
  geom_sf(data = conts, fill = "white" , color = "black", size = 0.5) +
  geom_sf(data = sheds, aes(fill = Datapts), color = "gray90") +
  theme_bw() +
  coord_sf(xlim = c(-15000000, 17000000), ylim = c(1000000, 10000000),
           expand = F) +
  ggtitle("Effect Sizes per Watershed") +
  labs(fill = "Effect Sizes") +
  theme(plot.title = element_text(size = 28, hjust = 0.5))+
  scale_fill_distiller(palette = "Purples", direction = 1)
datapts_gg

studies_gg <- ggplot() +
  geom_sf(data = conts, fill = "white" , color = "black", size = 0.5) +
  geom_sf(data = sheds, aes(fill = studies), color = "gray90") +
  theme_bw() +
  coord_sf(xlim = c(-15000000, 17000000), ylim = c(1000000, 10000000),
           expand = F) +
  ggtitle("Studies per watershed") +
  labs(fill = "Studies") +
  theme(plot.title = element_text(size = 28, hjust = 0.5))+
  scale_fill_distiller(palette = "Greens", direction = 1)
studies_gg


ggpubr::ggarrange(studies_gg, datapts_gg,
                  ncol = 1)


# Try diff colors
datapts_gg <- ggplot() +
  geom_sf(data = conts, fill = "white" , color = "black", size = 0.5) +
  geom_sf(data = sheds, aes(fill = Datapts), color = "gray90") +
  theme_bw() +
  coord_sf(xlim = c(-15000000, 17000000), ylim = c(1000000, 9000000),
           expand = F) +
  ggtitle("Effect Sizes per Watershed") +
  labs(fill = "Effect\nSizes") +
  theme(plot.title = element_text(size = 28, hjust = 0.5),
        legend.title = element_text(size = 22, hjust = 0.5, face = "bold"))+
  scale_fill_gradient(low = "lightblue", high = "royalblue3")
datapts_gg

studies_gg <- ggplot() +
  geom_sf(data = conts, fill = "white" , color = "black", size = 0.5) +
  geom_sf(data = sheds, aes(fill = studies), color = "gray90") +
  theme_bw() +
  coord_sf(xlim = c(-15000000, 17000000), ylim = c(1000000, 9000000),
           expand = F) +
  ggtitle("Studies per watershed") +
  labs(fill = "Studies") +
  theme(plot.title = element_text(size = 28, hjust = 0.5),
        legend.title = element_text(size = 22, hjust = 0.5, face = "bold"))+
  scale_fill_gradient(low = "pink", high = "red4",
                      breaks = c(2, 5, 8))
studies_gg


ggpubr::ggarrange(studies_gg, datapts_gg,
                  ncol = 1)











# Split plants by hab ----

library(tidyverse)
library(metafor)



# Read in data
meta <- read.csv("../Meta/Meta_Data_FINAL_methodsfixed.csv")
str(meta)

# Clean up columns for this
meta <- select(meta, -Row.filled.by., -Paper_Title, -Notes, -Method2)
meta <- meta %>% drop_na(Response_ID)

# Remove rows with "Drop" in the sign switch column
meta <- filter(meta, SignSwitch != "Drop")
# Removes 28 rows


# Split it by if the response is a degraded comparison or reference comparison
meta_deg <- meta %>% drop_na(Degraded_N)
meta_deg <- select(meta_deg, -Reference_N,  -Reference_Avg, -Reference_SD,        
                   -Hedges_g_Ref_compare, -Cohens_d_Ref_compare)

meta_ref <- meta %>% drop_na(Reference_N)
meta_ref <- select(meta_ref, -Degraded_N, -Degraded_Avg, -Degraded_SD, 
                   -Hedges.g_Deg_compare, -Cohens_d_Deg_compare)


# Now split each by bio/abio
meta_deg_bio  <- filter(meta_deg, Response_Group == "BIOTIC")
meta_deg_abio <- filter(meta_deg, Response_Group == "ABIOTIC")

meta_ref_bio  <- filter(meta_ref, Response_Group == "BIOTIC")
meta_ref_abio <- filter(meta_ref, Response_Group == "ABIOTIC")

# Degraded Biotic   - 158
# Degraded Abiotic  - 43
# Reference Biotic  - 72
# Reference Abiotic - 12
# Total             - 285



# Calculcate Hedge's g and var for each row

# Deg Biotic
eff_deg_bio <- escalc(measure = "SMDH",
                      n2i  = Degraded_N,
                      n1i  = Restored_N,
                      m2i  = Degraded_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Degraded_SD,
                      sd1i = Restored_SD,
                      data = meta_deg_bio)


# Switch signs that need to be
eff_deg_bio[36,20]  <- (eff_deg_bio[36,20] * -1)
eff_deg_bio[91,20]  <- (eff_deg_bio[91,20] * -1)
eff_deg_bio[94,20]  <- (eff_deg_bio[94,20] * -1)
eff_deg_bio[149,20]  <- (eff_deg_bio[149,20] * -1)



# Run the model
res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res

# Model Results:
#   
#   estimate      se    zval    pval   ci.lb   ci.ub      
#     0.4022   0.0584  6.8851  <.0001  0.2877  0.5168  *** 


# Deg Abiotic
eff_deg_abio <- escalc(measure = "SMDH",
                       n2i  = Degraded_N,
                       n1i  = Restored_N,
                       m2i  = Degraded_Avg,
                       m1i  = Restored_Avg,
                       sd2i = Degraded_SD,
                       sd1i = Restored_SD,
                       data = meta_deg_abio)

str(eff_deg_abio)

# Switch the rows that need to be 
eff_deg_abio[3,20]  <- (eff_deg_abio[3,20] * -1)
eff_deg_abio[4,20]  <- (eff_deg_abio[4,20] * -1)
eff_deg_abio[5,20]  <- (eff_deg_abio[5,20] * -1)
eff_deg_abio[6,20]  <- (eff_deg_abio[6,20] * -1)
eff_deg_abio[7,20]  <- (eff_deg_abio[7,20] * -1)
eff_deg_abio[8,20]  <- (eff_deg_abio[8,20] * -1)
eff_deg_abio[13,20]  <- (eff_deg_abio[13,20] * -1)
eff_deg_abio[14,20]  <- (eff_deg_abio[14,20] * -1)
eff_deg_abio[15,20]  <- (eff_deg_abio[15,20] * -1)
eff_deg_abio[16,20]  <- (eff_deg_abio[16,20] * -1)
eff_deg_abio[17,20]  <- (eff_deg_abio[17,20] * -1)
eff_deg_abio[20,20]  <- (eff_deg_abio[20,20] * -1)
eff_deg_abio[21,20]  <- (eff_deg_abio[21,20] * -1)
eff_deg_abio[22,20]  <- (eff_deg_abio[22,20] * -1)
eff_deg_abio[23,20]  <- (eff_deg_abio[23,20] * -1)
eff_deg_abio[24,20]  <- (eff_deg_abio[24,20] * -1)
eff_deg_abio[25,20]  <- (eff_deg_abio[25,20] * -1)
eff_deg_abio[26,20]  <- (eff_deg_abio[26,20] * -1)
eff_deg_abio[27,20]  <- (eff_deg_abio[27,20] * -1)
eff_deg_abio[37,20]  <- (eff_deg_abio[37,20] * -1)




res_ab <- rma(yi, vi, data = eff_deg_abio, method = "REML", weighted = F)
res_ab

# Model Results:
#   
#   estimate      se    zval    pval   ci.lb   ci.ub     
#      0.4335  0.1424  3.0437  0.0023  0.1543  0.7126  **





# Ref Biotic
eff_ref_bio <- escalc(measure = "SMDH",
                      n2i  = Reference_N,
                      n1i  = Restored_N,
                      m2i  = Reference_Avg,
                      m1i  = Restored_Avg,
                      sd2i = Reference_SD,
                      sd1i = Restored_SD,
                      data = meta_ref_bio)


# Switch signs that need to be
eff_ref_bio[27,20]  <- (eff_ref_bio[27,20] * -1)
eff_ref_bio[30,20]  <- (eff_ref_bio[30,20] * -1)
eff_ref_bio[39,20]  <- (eff_ref_bio[39,20] * -1)


res_ref <- rma(yi, vi, data = eff_ref_bio, method = "REML", weighted = F)
res_ref

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub      
#     -0.5915  0.1447  -4.0885  0.0001  -0.8750  -0.3079  *** 
#   





# Ref Abiotic
eff_ref_abio <- escalc(measure = "SMDH",
                       n2i  = Reference_N,
                       n1i  = Restored_N,
                       m2i  = Reference_Avg,
                       m1i  = Restored_Avg,
                       sd2i = Reference_SD,
                       sd1i = Restored_SD,
                       data = meta_ref_abio)


# Switch signs that need to be
eff_ref_abio[9, 20]  <- (eff_ref_abio[9, 20] * -1)
eff_ref_abio[10,20]  <- (eff_ref_abio[10,20] * -1)
eff_ref_abio[11,20]  <- (eff_ref_abio[11,20] * -1)
eff_ref_abio[12,20]  <- (eff_ref_abio[12,20] * -1)


res_ref_ab <- rma(yi, vi, data = eff_ref_abio, method = "REML", weighted = F)
res_ref_ab

# Model Results:
#   
#   estimate      se     zval    pval    ci.lb    ci.ub    
#     -1.6706  0.8040  -2.0778  0.0377  -3.2464  -0.0948  * 
#   





# Both biotic and abiotic combined

## Degraded comp
eff_meta_deg <- full_join(eff_deg_bio, eff_deg_abio)
res_full <- rma(yi, vi, data = eff_meta_deg, method = "REML", weighted = F)
res_full


## Reference comp
eff_meta_ref <- full_join(eff_ref_bio, eff_ref_abio)
res_ref_full <- rma(yi, vi, data = eff_meta_ref, method = "REML", weighted = F)
res_ref_full



## Finer breakdowns ----

# Biotic 



### Taxa

# Degraded Comp
eff_deg_bio %>% count(Taxa2)
#       Taxa           n 
#              Birds   7 
#               Fish  95 
#  Macroinvertebrate  31 
#           Microbes   4 
#     Plants Aquatic   5
# Plants Terrestrial  16

# Reference Comp
eff_ref_bio %>% count(Taxa2)
# Taxa  n 
#              Birds  12 
#               Fish   9 
#  Macroinvertebrate  23 
#           Microbes   1 
#     Plants Aquatic   9
# Plants Terrestrial  18 


### Organization

# Degraded Comp
eff_deg_bio %>% count(Pop_Comm)
#  Pop_Comm     n 
#   Community   107 
#  Population   47 
#    <NA>       4 

# Reference Comp
eff_ref_bio %>% count(Pop_Comm)
#   Pop_Comm    n 
#    Community  59 
#   Population  10 
#     <NA>      3 



### Habitat

# Degraded Comp
eff_deg_bio %>% count(Habitat)
#   Habitat      n 
#   Aquatic      131 
#  Terrestrial   27 

# Reference Comp
eff_ref_bio %>% count(Habitat)
#   Habitat      n 
#   Aquatic      35 
#  Terrestrial   37 



### Restoration Method

# Degraded Comp
eff_meta_deg %>% count(Method)
## Primary Method
#   Method   n 
#       1    22 
#       2    6 
#       4    70 
#       5    11
#       6    70
#       7    9
#       8    13


# Reference Comp
eff_meta_ref %>% count(Method)
## Primary Method
#   Method   n 
#       1    24
#       2    3
#       4    7
#       5    6
#       6    11
#       7    18
#       8    15




### Models ----

#### Degraded Biotic ----

### Full
res <- rma(yi, vi, data = eff_deg_bio, method = "REML", weighted = F)
res



### Taxa
res_taxa <- rma(yi, vi, mods = ~ factor(Taxa2) - 1, 
                data = eff_deg_bio, 
                method = "REML", weighted = F)
res_taxa


### Organization
res_org <- rma(yi, vi, mods = ~ factor(Pop_Comm) - 1, 
               data = eff_deg_bio, 
               method = "REML", weighted = F)
res_org


### Habitat
res_hab <- rma(yi, vi, mods = ~ factor(Habitat) - 1, 
               data = eff_deg_bio, 
               method = "REML", weighted = F)
res_hab


### Restoration Method
res_methd <- rma(yi, vi, mods = ~ factor(Method) - 1, 
                 data = eff_meta_deg, 
                 method = "REML", weighted = F)
res_methd







### Save outputs as df's

# Full df
full_outputs      <- as.data.frame(res$b)
full_outputs$se   <- res$se
full_outputs$Z    <- res$zval
full_outputs$p    <- res$pval
full_outputs$ci_L <- res$ci.lb
full_outputs$ci_U <- res$ci.ub
full_outputs$term <- rownames(full_outputs)
full_outputs      <- rename(full_outputs, me = V1)
rownames(full_outputs) <- 1:nrow(full_outputs)
full_outputs[1,7] <- "Full Dataset"

# Taxa
taxa_outputs      <- as.data.frame(res_taxa$b)
taxa_outputs$se   <- res_taxa$se
taxa_outputs$Z    <- res_taxa$zval
taxa_outputs$p    <- res_taxa$pval
taxa_outputs$ci_L <- res_taxa$ci.lb
taxa_outputs$ci_U <- res_taxa$ci.ub
taxa_outputs$k    <- res_taxa$k
taxa_outputs$term <- rownames(taxa_outputs)
taxa_outputs      <- rename(taxa_outputs, me = V1)
rownames(taxa_outputs) <- 1:nrow(taxa_outputs)

# Organization
org_outputs      <- as.data.frame(res_org$b)
org_outputs$se   <- res_org$se
org_outputs$Z    <- res_org$zval
org_outputs$p    <- res_org$pval
org_outputs$ci_L <- res_org$ci.lb
org_outputs$ci_U <- res_org$ci.ub
org_outputs$term <- "Community"
org_outputs[2,7] <- "Population"
org_outputs      <- dplyr::rename(org_outputs, me = V1)
rownames(org_outputs) <- 1:nrow(org_outputs)

# Habitat
habitat_outputs      <- as.data.frame(res_hab$b)
habitat_outputs$se   <- res_hab$se
habitat_outputs$Z    <- res_hab$zval
habitat_outputs$p    <- res_hab$pval
habitat_outputs$ci_L <- res_hab$ci.lb
habitat_outputs$ci_U <- res_hab$ci.ub
habitat_outputs$term <- rownames(habitat_outputs)
habitat_outputs      <- rename(habitat_outputs, me = V1)
rownames(habitat_outputs) <- 1:nrow(habitat_outputs)

# Restoration Method
method_outputs      <- as.data.frame(res_methd$b)
method_outputs$se   <- res_methd$se
method_outputs$Z    <- res_methd$zval
method_outputs$p    <- res_methd$pval
method_outputs$ci_L <- res_methd$ci.lb
method_outputs$ci_U <- res_methd$ci.ub
method_outputs$term <- rownames(method_outputs)
method_outputs      <- rename(method_outputs, me = V1)
rownames(method_outputs) <- 1:nrow(method_outputs)
# We will remove the Multiple Projects row
method_outputs <- dplyr::filter(method_outputs, term != "factor(Method)8")


# Combine them
submodel_outputs <- dplyr::full_join(taxa_outputs, org_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, habitat_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, method_outputs)
submodel_outputs <- dplyr::full_join(submodel_outputs, full_outputs)
submodel_outputs <- dplyr::select(submodel_outputs, 
                                  term, me, se, ci_L, ci_U, Z, p)

# Add in k
submodel_outputs$k     <- "158"
submodel_outputs[1,8]  <- "7"
submodel_outputs[2,8]  <- "95"
submodel_outputs[3,8]  <- "31"
submodel_outputs[4,8]  <- "4"
submodel_outputs[5,8]  <- "5"
submodel_outputs[6,8]  <- "16"
submodel_outputs[7,8]  <- "107"
submodel_outputs[8,8]  <- "47"
submodel_outputs[9,8]  <- "131"
submodel_outputs[10,8]  <- "27"
submodel_outputs[11,8] <- "19"
submodel_outputs[12,8] <- "6"
submodel_outputs[13,8] <- "60"
submodel_outputs[14,8] <- "11"
submodel_outputs[15,8] <- "46"
submodel_outputs[16,8] <- "9"


# Save it
write.csv(submodel_outputs, "../Meta/model_outcomes.csv", row.names = F)



rm(list = ls())












# Paper Counts ----

library(tidyverse)
library(metafor)

# Read in data
meta <- read.csv("../Meta/Meta_Data_FINAL_methodsfixed.csv")
meta <- read.csv("../Data/NAVIDIV/")
str(meta)

# Clean up columns for this
meta <- select(meta, -Row.filled.by., -Paper_Title, -Notes, -Method2)
meta <- meta %>% drop_na(Response_ID)

# Remove rows with "Drop" in the sign switch column
meta <- filter(meta, SignSwitch != "Drop")
# Removes 28 rows


# Split each by bio/abio
meta_bio  <- filter(meta, Response_Group == "BIOTIC")
meta_abio <- filter(meta, Response_Group == "ABIOTIC")

meta_bio %>% count(Paper_ID)
length(unique(meta_bio$Paper_ID))

meta_abio %>% count(Paper_ID)
length(unique(meta_abio$Paper_ID))


















