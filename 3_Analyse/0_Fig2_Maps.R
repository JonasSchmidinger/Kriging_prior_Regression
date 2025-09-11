library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)
library(ggspatial)


BB.250_boundary <- sf::st_read("Borders/BB.250_boundary.shp", quiet = TRUE)
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_dataset_coordinates.sf <- st_as_sf(BB.250_dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(BB.250_dataset_coordinates.sf) <- 25833


BB.250_dataset_coordinates.sf$title <- "BB.250"
BB.250_map <-ggplot(data = BB.250_dataset_coordinates.sf) +
  geom_sf(data = BB.250_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
  geom_sf(data = BB.250_dataset_coordinates.sf, size = 2,pch = 1) +
  coord_sf(datum = st_crs(25833))+
  theme_bw()+
  theme(
    axis.ticks = element_blank(),
    panel.grid.major = element_blank(),
    axis.text= element_blank(),
    axis.title=element_text(size = 18,colour = "black"),
    strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
    plot.title = element_blank(),
    legend.key = element_rect(colour = "black",fill = "black"),
    legend.title = element_text(size = 14,colour = "black"),
    legend.text = element_text(size = 14,colour = "black"),
    legend.position = c(0.8,0.3),
    legend.key.size = unit(0.55, "cm"),
    legend.background = element_blank()
  )+
  scale_x_continuous(limits = c(463100,464300)) +
  scale_y_continuous(limits = c(5805450,5804500))+
  annotation_scale(plot_unit="m",location="br",text_cex = 1)+


  facet_grid(. ~ title)
BB.250_map







BB.72_boundary <- sf::st_read("Borders/BB.72_boundary.shp", quiet = TRUE)
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_dataset_coordinates.sf <- st_as_sf(BB.72_dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(BB.72_dataset_coordinates.sf) <- 25833


BB.72_dataset_coordinates.sf$title <- "BB.72"
BB.72_map <-ggplot(data = BB.72_dataset_coordinates.sf) +
  geom_sf(data = BB.72_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
  geom_sf(data = BB.72_dataset_coordinates.sf, size = 2,pch = 1) +
  coord_sf(datum = st_crs(25833))+
  theme_bw()+
  theme(
    axis.ticks = element_blank(),
    panel.grid.major = element_blank(),
    axis.text= element_blank(),
    axis.title=element_text(size = 18,colour = "black"),
    strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
    plot.title = element_blank(),
    legend.key = element_rect(colour = "black",fill = "black"),
    legend.title = element_text(size = 14,colour = "black"),
    legend.text = element_text(size = 14,colour = "black"),
    legend.position = c(0.8,0.3),
    legend.key.size = unit(0.55, "cm"),
    legend.background = element_blank()
  )+
  scale_y_continuous(limits = c(5885000,5885250)) +
  scale_x_continuous(limits = c(426200,426500))+
  annotation_scale(plot_unit="m",location="br",text_cex = 1)+


  facet_grid(. ~ title)
BB.72_map



MG.112_boundary <- sf::st_read("Borders/MG.112_boundary.shp", quiet = TRUE)
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_dataset_coordinates.sf <- st_as_sf(MG.112_dataset_coordinates, coords = c("x_32721", "y_32721"))
st_crs(MG.112_dataset_coordinates.sf) <- 32721


MG.112_dataset_coordinates.sf$title <- "MG.112"
MG.112_map <-ggplot(data = MG.112_dataset_coordinates.sf) +
  geom_sf(data = MG.112_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
  geom_sf(data = MG.112_dataset_coordinates.sf, size = 2,pch = 1) +
  coord_sf(datum = st_crs(32721))+
  theme_bw()+
  theme(
    axis.ticks = element_blank(),
    panel.grid.major = element_blank(),
    axis.text= element_blank(),
    axis.title=element_text(size = 18,colour = "black"),
    strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
    plot.title = element_blank(),
    legend.key = element_rect(colour = "black",fill = "black"),
    legend.title = element_text(size = 14,colour = "black"),
    legend.text = element_text(size = 14,colour = "black"),
    legend.position = c(0.8,0.3),
    legend.key.size = unit(0.55, "cm"),
    legend.background = element_blank()
  )+
  scale_y_continuous(limits = c(8767300,8768700)) +
  scale_x_continuous(limits = c(574000,575400))+
  annotation_scale(plot_unit="m",location="br",text_cex = 1)+


  facet_grid(. ~ title)
MG.112_map
















G.150_boundary <- sf::st_read("Borders/G.150_boundary.shp", quiet = TRUE)


G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_dataset_coordinates.sf <- st_as_sf(G.150_dataset_coordinates, coords = c("x_32722", "y_32722"))

st_crs(G.150_dataset_coordinates.sf) <- 32722


G.150_dataset_coordinates.sf$title <- "G.150"
G.150_map <-ggplot(data = G.150_dataset_coordinates.sf) +
  geom_sf(data = G.150_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
  geom_sf(data = G.150_dataset_coordinates.sf, size = 2,pch = 1) +
  coord_sf(datum = st_crs(32722))+
  theme_bw()+
  theme(
    axis.ticks = element_blank(),
    panel.grid.major = element_blank(),
    axis.text= element_blank(),
    axis.title=element_text(size = 18,colour = "black"),
    strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
    plot.title = element_blank(),
    legend.key = element_rect(colour = "black",fill = "black"),
    legend.title = element_text(size = 14,colour = "black"),
    legend.text = element_text(size = 14,colour = "black"),
    legend.position = c(0.8,0.3),
    legend.key.size = unit(0.55, "cm"),
    legend.background = element_blank()
  )+
  scale_y_continuous(limits = c(8178000,8179300)) +
  scale_x_continuous(limits = c(713600,714700))+
  annotation_scale(plot_unit="m",location="br",text_cex = 1)+


  facet_grid(. ~ title)
G.150_map


#
#
# RP.62_boundary <- sf::st_read("Borders/RP.62_boundary.shp", quiet = TRUE)
# RP.62_coordinates <- read.csv("Coordinates/RP.62_coordinates.csv", header = TRUE, sep = ",")
# RP.62_dataset_coordinates <- cbind(RP.62$Dataset,RP.62_coordinates)
# RP.62_dataset_coordinates.sf <- st_as_sf(RP.62_dataset_coordinates, coords = c("x_32632", "y_32632"))
# st_crs(RP.62_dataset_coordinates.sf) <- 32632
#
#
# RP.62_dataset_coordinates.sf$title <- "RP.62"
# RP.62_map <-ggplot(data = RP.62_dataset_coordinates.sf) +
#   geom_sf(data = RP.62_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
#   geom_sf(data = RP.62_dataset_coordinates.sf, size = 2,pch = 1) +
#   coord_sf(datum = st_crs(32632))+
#   theme_bw()+
#   theme(
#     axis.ticks = element_blank(),
#     panel.grid.major = element_blank(),
#     axis.text= element_blank(),
#     axis.title=element_text(size = 18,colour = "black"),
#     strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
#     plot.title = element_blank(),
#     legend.key = element_rect(colour = "black",fill = "black"),
#     legend.title = element_text(size = 14,colour = "black"),
#     legend.text = element_text(size = 14,colour = "black"),
#     legend.position = c(0.8,0.3),
#     legend.key.size = unit(0.55, "cm"),
#     legend.background = element_blank()
#   )+
#   annotation_scale(plot_unit="m",location="br",text_cex = 1)+
#
#
#   facet_grid(. ~ title)
# RP.62_map
#
#
#
#
#
#
#
# SA.112_boundary <- sf::st_read("Borders/SA.112_boundary.shp", quiet = TRUE)
#
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112$Dataset,SA.112_coordinates)
# SA.112_dataset_coordinates.sf <- st_as_sf(SA.112_dataset_coordinates, coords = c("x_32633", "y_32633"))
# st_crs(SA.112_dataset_coordinates.sf) <- 32633
#
#
# SA.112_dataset_coordinates.sf$title <- "SA.112"
# SA.112_map <-ggplot(data = SA.112_dataset_coordinates.sf) +
#   geom_sf(data = SA.112_boundary, fill = NA, color = "black", linewidth = 0.6, show.legend = FALSE) +
#   geom_sf(data = SA.112_dataset_coordinates.sf, size = 2,pch = 1) +
#   coord_sf(datum = st_crs(32633))+
#   theme_bw()+
#   theme(
#     axis.ticks = element_blank(),
#     panel.grid.major = element_blank(),
#     axis.text= element_blank(),
#     axis.title=element_text(size = 18,colour = "black"),
#     strip.text.x = element_text(size = 18,colour = "black",hjust = 0.5 ),
#     plot.title = element_blank(),
#     legend.key = element_rect(colour = "black",fill = "black"),
#     legend.title = element_text(size = 14,colour = "black"),
#     legend.text = element_text(size = 14,colour = "black"),
#     legend.position = c(0.8,0.3),
#     legend.key.size = unit(0.55, "cm"),
#     legend.background = element_blank()
#   )+
#   annotation_scale(plot_unit="m",location="br",text_cex = 1)+
#
#
#   facet_grid(. ~ title)
# SA.112_map
#
#
# Fig2 <- egg::ggarrange(BB.250_map,G.150_map,MG.112_map,SA.112_map,BB.72_map, RP.62_map, ncol = 3, nrow = 2)
# ggsave("Figures/Fig2.tiff", plot = Fig2, dpi = 300,width = 11, height = 8, units = "in", device = "tiff")

egg::ggarrange(BB.250_map,G.150_map,MG.112_map,BB.72_map, ncol = 2, nrow = 2) # Fig 2 without SA.112 and RP.62
