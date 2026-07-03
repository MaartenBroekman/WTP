#######################################
## Statistics of WTP data
## Maarten Broekman
## 24-06-2026
#######################################

packages<-c("sf", "rnaturalearth", "rnaturalearthdata", "tidyverse", "patchwork", "rphylopic")

#Install packages
#install.packages(packages)

#require packages
lapply(packages,require,character.only=TRUE)

## Set working directory
setwd("Y:/mbroekman/Monetarisation_Biodiversity_loss/Data_extraction")

## Paths to other directories

#pathRawData <- "/vol/milkunc/mbroekman/Monetarisation_Biodiversity_loss/Raw_data/" # For linux
pathRawData <- "Y:/mbroekman/Monetarisation_Biodiversity_loss/Raw_data/" # For windows

#pathDerivedData <- "/vol/milkunc/mbroekman/Monetarisation_Biodiversity_loss/Derived_data/" # For linux
pathDerivedData <- "Y:/mbroekman/Monetarisation_Biodiversity_loss/Derived_data/" # For windows

#pathResults <- "/vol/milkunC/mbroekman/Monetarisation_Biodiversity_loss/Results/" # For linux
pathResults <- "Y:/mbroekman/Monetarisation_Biodiversity_loss/Results/" # For windows

## different projections
WGS84Proj<-"+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"
mollweideProj<-"+proj=moll +lon_0=0 +x_0=0 +y_0=0 +ellps=WGS84 +units=m +no_defs"

## Personal API key or token
IUCN_REDLIST_KEY <- "e9d32e3edfee68de063ee84d71db332da486a5e60a72fc2b5d21c280f544c82e"

## ------------------------------------------------------------------------------------------------------

## Load WTP data
WTP_data <- readRDS(paste0(pathDerivedData, "WTP_data_publication.rds"))

## Number of WTP values
nrow(WTP_data)

## Number of bird species
length(unique(WTP_data$Species[which(WTP_data$Class == "Aves")]))

## Number of mammal species
length(unique(WTP_data$Species[which(WTP_data$Class == "Mammalia")]))

## Number of studies
length(unique(WTP_data$Reference))

## Plot geographic distribution of WTP values

## Make an sf dataframe of data
WTP_data_sf <- st_as_sf(WTP_data, coords = c("Longitude", "Latitude"), crs = WGS84Proj)

## Get map with polygons of countries
world.sf <- st_as_sf(rnaturalearth::ne_countries(scale = "medium"))

## Plot locations of WTP values
png(paste0(pathResults, "Plots/Locations_WTP.png"), width = 17.2, height = 10, unit = "cm", res = 200)
ggplot() +
  geom_sf(data = world.sf) +
  geom_sf(data = WTP_data_sf, aes(fill = Class), colour = "black", size = 2, shape = 21) +
  theme_bw() +
  scale_fill_manual(values = c("#D55E00", "#009E73"), labels = c("Birds", "Mammals")) +
  theme(axis.text.x = element_blank(), 
        axis.text.y = element_blank(), 
        axis.ticks = element_blank(), 
        axis.title = element_blank(),
        panel.border = element_blank(),
        panel.grid = element_blank(),
        plot.margin = unit(c(0,0,0,0), unit = "cm"),
        legend.key.size = unit(0.4, "cm"),
        legend.position = c(0.17, 0.3),
        legend.box.background = element_rect(colour = "black"),
        legend.margin = margin(0,1,0,0),
        legend.box.margin = margin(1,2,1,1),
        legend.title = element_blank()) +
  guides(fill = guide_legend(override.aes = list(shape = 21, size = 2)))
dev.off()

## Possible values for some variables
range(WTP_data$Sample_size, na.rm = TRUE)
range(WTP_data$Response_rate, na.rm = TRUE)
sort(unique(WTP_data$Household_individual))
sort(unique(WTP_data$Mode_administration))
sort(unique(WTP_data$Elicitation_format))
sort(unique(WTP_data$Payment_vehicle))
sort(unique(WTP_data$Payment_frequency))
sort(unique(WTP_data$Gain_maintain))
sort(unique(WTP_data$Resident_visitor))
range(WTP_data$Age_respondents_mean, na.rm = TRUE)
range(WTP_data$Male_respondents, na.rm = TRUE)
range(WTP_data$GDP_USD2024, na.rm = TRUE)
range(WTP_data$BM_g, na.rm = TRUE)
range(WTP_data$Wiki_views, na.rm = TRUE)
range(WTP_data$Flickr_photos, na.rm = TRUE)
sort(unique(WTP_data$RL_historic))
range(WTP_data$rangeSize, na.rm = TRUE)
range(WTP_data$Number_countries, na.rm = TRUE)

## Number of non-NA values for some variables
var <- c("Sample_size", "Response_rate", "Age_respondents_mean", "Male_respondents", "GDP_USD2024", "BM_g", "Wiki_views", "Flickr_photos", "rangeSize", "Number_countries")
apply(WTP_data[, var], 2, function(x) length(which(!is.na(x))))
sort(table(WTP_data$Household_individual))
sort(table(WTP_data$Mode_administration))
sort(table(WTP_data$Elicitation_format))
sort(table(WTP_data$Payment_vehicle))
sort(table(WTP_data$Payment_frequency))
sort(table(WTP_data$Gain_maintain))
sort(table(WTP_data$Resident_visitor))
sort(table(WTP_data$RL_historic))

## Number of different currencies
length(unique(WTP_data$Currency))

## Range of WTP values
range(WTP_data$WTP_USD2024_PPP, na.rm = TRUE)
range(WTP_data$WTP_USD2024_PPP[which(WTP_data$WTP_USD2024_PPP > 0)], na.rm = TRUE)

## Species with the lowest and highest WTP values
WTP_data$Species[which.min(WTP_data$WTP_USD2024_PPP)]
WTP_data$Species[which.max(WTP_data$WTP_USD2024_PPP)]
WTP_data$Species[which.min(WTP_data$WTP_USD2024_PPP[which(WTP_data$WTP_USD2024_PPP > 0)])]

## Plot a histogram of WTP values, with different panels for payment frequencies and birds/mammals

## First add a new column with payment frequency in which daily, weekly and monthly are one class
WTP_data$Payment_frequency2 <- WTP_data$Payment_frequency
WTP_data$Payment_frequency2[which(WTP_data$Payment_frequency %in% c("Daily", "Weekly", "Monthly"))] <- "Daily/Weekly/Monthly"

## Make separate plots for each payment frequency-class combination
rows_daily_bird <- which(WTP_data$Payment_frequency2 %in% c("Daily/Weekly/Monthly") & WTP_data$Class == "Aves")
hist_daily_bird <- ggplot(WTP_data[rows_daily_bird,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#D55E00") +
  theme_bw() +
  lims(x = c(-10,50), y = c(0,11)) +
  labs(x = "WTP (2024 US$)", y = "Number of values")
x_lim <- ggplot_build(hist_daily_bird)$layout$panel_scales_x[[1]]$limits
y_lim <- ggplot_build(hist_daily_bird)$layout$panel_scales_y[[1]]$limits
hist_daily_bird <- hist_daily_bird + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_daily_bird)))

rows_daily_mammal <- which(WTP_data$Payment_frequency2 %in% c("Daily/Weekly/Monthly") & WTP_data$Class == "Mammalia")
hist_daily_mammal <- ggplot(WTP_data[rows_daily_mammal,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#009E73") +
  theme_bw() +
  lims(x = c(-10,50), y = c(0,11)) +
  labs(x = "WTP (2024 US$)", y = "Number of values") +
  facet_grid(Payment_frequency2~1) +
  theme(strip.text.x = element_blank())
x_lim <- ggplot_build(hist_daily_mammal)$layout$panel_scales_x[[1]]$limits
y_lim <- ggplot_build(hist_daily_mammal)$layout$panel_scales_y[[1]]$limits
hist_daily_mammal <- hist_daily_mammal + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_daily_mammal)))

rows_annual_bird <- which(WTP_data$Payment_frequency == "Annual" & WTP_data$Class == "Aves")
hist_annual_bird <- ggplot(WTP_data[rows_annual_bird,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#D55E00") +
  theme_bw() +
  labs(x = "WTP (2024 US$)", y = "Number of values")
x_lim <- ggplot_build(hist_annual_bird)$layout$panel_scales_x[[1]]$range$range
y_lim <- ggplot_build(hist_annual_bird)$layout$panel_scales_y[[1]]$range$range
hist_annual_bird <- hist_annual_bird + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_annual_bird)))

rows_annual_mammal <- which(WTP_data$Payment_frequency == "Annual" & WTP_data$Class == "Mammalia" & !is.na(WTP_data$WTP_USD2024_PPP))
hist_annual_mammal <- ggplot(WTP_data[rows_annual_mammal,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#009E73") +
  theme_bw() +
  labs(x = "WTP (2024 US$)", y = "Number of values") +
  facet_grid(Payment_frequency~1) +
  theme(strip.text.x = element_blank())
x_lim <- ggplot_build(hist_annual_mammal)$layout$panel_scales_x[[1]]$range$range
y_lim <- ggplot_build(hist_annual_mammal)$layout$panel_scales_y[[1]]$range$range
hist_annual_mammal <- hist_annual_mammal + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_annual_mammal)))

rows_once_bird <- which(WTP_data$Payment_frequency == "Once" & WTP_data$Class == "Aves")
hist_once_bird <- ggplot(WTP_data[rows_once_bird,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#D55E00") +
  theme_bw() +
  labs(x = "WTP (2024 US$)", y = "Number of values")
x_lim <- ggplot_build(hist_once_bird)$layout$panel_scales_x[[1]]$range$range
y_lim <- ggplot_build(hist_once_bird)$layout$panel_scales_y[[1]]$range$range
hist_once_bird <- hist_once_bird + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_once_bird)))

rows_once_mammal <- which(WTP_data$Payment_frequency == "Once" & WTP_data$Class == "Mammalia")
hist_once_mammal <- ggplot(WTP_data[rows_once_mammal,]) +
  aes(x = WTP_USD2024_PPP) +
  geom_histogram(binwidth = 10, fill = "#009E73") +
  theme_bw() +
  labs(x = "WTP (2024 US$)", y = "Number of values") +
  facet_grid(Payment_frequency~1) +
  theme(strip.text.x = element_blank())
x_lim <- ggplot_build(hist_once_mammal)$layout$panel_scales_x[[1]]$range$range
y_lim <- ggplot_build(hist_once_mammal)$layout$panel_scales_y[[1]]$range$range
hist_once_mammal <- hist_once_mammal + annotate("text", x = 0.85 * x_lim[2], y = 0.95 * y_lim[2], label = paste("n =", length(rows_once_mammal)))

## Create plots with silhouettes from phylopic

## Bird
uuid <- get_uuid(name = "Haliaeetus leucocephalus", n = 3)[3]
eagle <- get_phylopic(uuid)
eagle_plot <- ggplot() + add_phylopic(eagle, alpha = 1, x = 1, y = 1) + theme_minimal() + theme(panel.border = element_blank(), panel.grid = element_blank(), axis.text = element_blank(), plot.margin = margin(1,1,1,1))

## Mammal
uuid <- get_uuid(name = "Loxodonta africana", n = 3)[3]
elephant <- get_phylopic(uuid)
elephant_plot <- ggplot() + add_phylopic(elephant, alpha = 1, x = 1, y = 1) + theme_minimal() + theme(panel.border = element_blank(), panel.grid = element_blank(), axis.text = element_blank(), plot.margin = margin(1,1,1,1))

## Combine panels into one plot
png(paste0(pathResults, "Plots/Histogram_WTP.png"), width = 17.2, height = 20, unit = "cm", res = 200)
eagle_plot + elephant_plot + hist_daily_bird + hist_daily_mammal + hist_annual_bird + hist_annual_mammal + hist_once_bird + hist_once_mammal + plot_layout(axis_titles = "collect", nrow = 4, ncol = 2, heights = c(1,3,3,3))
dev.off()