# In this dataset we prepare EDF

library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)
library(dplyr)
library(units)


set.seed(2013)

#Prepare PCA if necessary
PCA_wl <- function(training_input,test_input){
  if (any(grepl("wl", names(training_input)))) {
    training_spectra_columns <- training_input %>% dplyr::select(matches("wl|wn"))
    testing_spectra_columns <- test_input %>% dplyr::select(matches("wl|wn"))

    PCA <- prcomp(training_spectra_columns, scale = TRUE)
    test_PCA <- predict(PCA, testing_spectra_columns)[,1:10]


    PCA_trainingdataframe <- training_input %>% dplyr::select(-matches("wl|wn"))
    PCA_testingdataframe <- test_input %>% dplyr::select(-matches("wl|wn"))

    trainingdataframe_adjusted <- cbind(PCA_trainingdataframe, as.data.frame(PCA$x[,1:10]))
    testingdataframe_adjusted <- cbind(PCA_testingdataframe, test_PCA)

    return(list(training_dataset_PCA = trainingdataframe_adjusted,
                test_dataset_PCA = testingdataframe_adjusted))
  }
  else {
    return(list(training_dataset_PCA = training_input,
                test_dataset_PCA = test_input))
  }
}






# Load G.150
G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_folds <- G.150$Folds

dataset_coordinates.sf <- st_as_sf(G.150_dataset_coordinates, coords = c("x_32722", "y_32722"))
st_crs(dataset_coordinates.sf) <- 32722
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")

dataset_coordinates.sf
coords <- st_coordinates(dataset_coordinates.sf)
highest_x <- max(coords[,1], na.rm = TRUE)
lowest_x  <- min(coords[,1], na.rm = TRUE)
highest_y <- max(coords[,2], na.rm = TRUE)
lowest_y  <- min(coords[,2], na.rm = TRUE)


right_top_corner <- c(highest_x, highest_y)
right_bottom_corner <- c(highest_x, lowest_y)
left_top_corner <- c(lowest_x, highest_y)
left_bottom_corner <- c(lowest_x, lowest_y)
center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)


corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))

corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
corners_center.sf
#
ggplot() +
  geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
  geom_sf(data = corners_center.sf, color = "red", size = 3) +
  geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
  theme_minimal()


euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
G.150_dataset_coordinates_edf <- cbind(G.150_dataset_coordinates, euclidean_distance_fields.bind)



for(i in 1:max(G.150_folds)){
  training_data <- G.150_dataset_coordinates_edf[G.150_folds != i,]
  test_data <- G.150_dataset_coordinates_edf[G.150_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/G.150_data/edf/training_data/training_data_G.150_edf", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/G.150_data/edf/test_data/test_data_G.150_edf", i, ".csv") , row.names = FALSE)

}









# Load MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds

dataset_coordinates.sf <- st_as_sf(MG.112_dataset_coordinates, coords = c("x_32721", "y_32721"))
st_crs(dataset_coordinates.sf) <- 32721
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")

dataset_coordinates.sf
coords <- st_coordinates(dataset_coordinates.sf)
highest_x <- max(coords[,1], na.rm = TRUE)
lowest_x  <- min(coords[,1], na.rm = TRUE)
highest_y <- max(coords[,2], na.rm = TRUE)
lowest_y  <- min(coords[,2], na.rm = TRUE)


right_top_corner <- c(highest_x, highest_y)
right_bottom_corner <- c(highest_x, lowest_y)
left_top_corner <- c(lowest_x, highest_y)
left_bottom_corner <- c(lowest_x, lowest_y)
center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)


corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))

corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
corners_center.sf
#
ggplot() +
  geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
  geom_sf(data = corners_center.sf, color = "red", size = 3) +
  geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
  theme_minimal()

euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
euclidean_distance_fields.bind
colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
MG.112_dataset_coordinates_edf <- cbind(MG.112_dataset_coordinates, euclidean_distance_fields.bind)

MG.112_dataset_coordinates_edf



for(i in 1:max(MG.112_folds)){
  training_data <- MG.112_dataset_coordinates_edf[MG.112_folds != i,]
  test_data <- MG.112_dataset_coordinates_edf[MG.112_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/MG.112_data/edf/training_data/training_data_MG.112_edf", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/MG.112_data/edf/test_data/test_data_MG.112_edf", i, ".csv") , row.names = FALSE)


}



















# Load BB.72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds

dataset_coordinates.sf <- st_as_sf(BB.72_dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(dataset_coordinates.sf) <- 25833
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")

dataset_coordinates.sf
coords <- st_coordinates(dataset_coordinates.sf)
highest_x <- max(coords[,1], na.rm = TRUE)
lowest_x  <- min(coords[,1], na.rm = TRUE)
highest_y <- max(coords[,2], na.rm = TRUE)
lowest_y  <- min(coords[,2], na.rm = TRUE)


right_top_corner <- c(highest_x, highest_y)
right_bottom_corner <- c(highest_x, lowest_y)
left_top_corner <- c(lowest_x, highest_y)
left_bottom_corner <- c(lowest_x, lowest_y)
center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)


corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))

corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
corners_center.sf
#
ggplot() +
  geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
  geom_sf(data = corners_center.sf, color = "red", size = 3) +
  geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
  theme_minimal()

euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
euclidean_distance_fields.bind
colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
BB.72_dataset_coordinates_edf <- cbind(BB.72_dataset_coordinates, euclidean_distance_fields.bind)

BB.72_dataset_coordinates_edf



for(i in 1:max(BB.72_folds)){
  training_data <- BB.72_dataset_coordinates_edf[BB.72_folds != i,]
  test_data <- BB.72_dataset_coordinates_edf[BB.72_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/BB.72_data/edf/training_data/training_data_BB.72_edf", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/BB.72_data/edf/test_data/test_data_BB.72_edf", i, ".csv") , row.names = FALSE)

}





# Load BB.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds

dataset_coordinates.sf <- st_as_sf(BB.250_dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(dataset_coordinates.sf) <- 25833
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")

dataset_coordinates.sf
coords <- st_coordinates(dataset_coordinates.sf)
highest_x <- max(coords[,1], na.rm = TRUE)
lowest_x  <- min(coords[,1], na.rm = TRUE)
highest_y <- max(coords[,2], na.rm = TRUE)
lowest_y  <- min(coords[,2], na.rm = TRUE)


right_top_corner <- c(highest_x, highest_y)
right_bottom_corner <- c(highest_x, lowest_y)
left_top_corner <- c(lowest_x, highest_y)
left_bottom_corner <- c(lowest_x, lowest_y)
center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)


corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))

corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
corners_center.sf
#
ggplot() +
  geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
  geom_sf(data = corners_center.sf, color = "red", size = 3) +
  geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
  theme_minimal()

euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
euclidean_distance_fields.bind
colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
BB.250_dataset_coordinates_edf <- cbind(BB.250_dataset_coordinates, euclidean_distance_fields.bind)

BB.250_dataset_coordinates_edf




for(i in 1:max(BB.250_folds)){
  training_data <- BB.250_dataset_coordinates_edf[BB.250_folds != i,]
  test_data <- BB.250_dataset_coordinates_edf[BB.250_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/BB.250_data/edf/training_data/training_data_BB.250_edf", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/BB.250_data/edf/test_data/test_data_BB.250_edf", i, ".csv") , row.names = FALSE)

}





# # Load SA.112
# SA.112_dataset <-SA.112$Dataset
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112_dataset,SA.112_coordinates)
# SA.112_folds <- SA.112$Folds
#
#
# dataset_coordinates.sf <- st_as_sf(SA.112_dataset_coordinates, coords = c("x_32633", "y_32633"))
# st_crs(dataset_coordinates.sf) <- 32633
# dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")
#
# dataset_coordinates.sf
# coords <- st_coordinates(dataset_coordinates.sf)
# highest_x <- max(coords[,1], na.rm = TRUE)
# lowest_x  <- min(coords[,1], na.rm = TRUE)
# highest_y <- max(coords[,2], na.rm = TRUE)
# lowest_y  <- min(coords[,2], na.rm = TRUE)
#
#
# right_top_corner <- c(highest_x, highest_y)
# right_bottom_corner <- c(highest_x, lowest_y)
# left_top_corner <- c(lowest_x, highest_y)
# left_bottom_corner <- c(lowest_x, lowest_y)
# center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)
#
#
# corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))
#
# corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
# corners_center.sf
# #
# ggplot() +
#   geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
#   geom_sf(data = corners_center.sf, color = "red", size = 3) +
#   geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
#   theme_minimal()
#
# euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
# euclidean_distance_fields.bind
# colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
# SA.112_dataset_coordinates_edf <- cbind(SA.112_dataset_coordinates, euclidean_distance_fields.bind)
#
# SA.112_dataset_coordinates_edf
#
#
#
#
# for(i in 1:max(SA.112_folds)){
#   training_data <- SA.112_dataset_coordinates_edf[SA.112_folds != i,]
#   test_data <- SA.112_dataset_coordinates_edf[SA.112_folds == i,]
#
#   PCA_wl_result <- PCA_wl(training_data, test_data)
#   training_data <- PCA_wl_result$training_dataset_PCA
#   test_data <- PCA_wl_result$test_dataset_PCA
#
#   write.csv(training_data, file = paste0("Dataset_for_python/SA.112_data/edf/training_data/training_data_SA.112_edf", i, ".csv") , row.names = FALSE)
#   write.csv(test_data, file = paste0("Dataset_for_python/SA.112_data/edf/test_data/test_data_SA.112_edf", i, ".csv") , row.names = FALSE)
#
# }
#
#
#
#
#
# # Load RP.62
# RP.62_dataset <-RP.62$Dataset
# RP.62_coordinates <- read.csv("Coordinates/RP.62_coordinates.csv", header = TRUE, sep = ",")
# RP.62_dataset_coordinates <- cbind(RP.62_dataset,RP.62_coordinates)
# RP.62_folds <- RP.62$Folds
#
#
# dataset_coordinates.sf <- st_as_sf(RP.62_dataset_coordinates, coords = c("x_32632", "y_32632"))
# st_crs(dataset_coordinates.sf) <- 32632
# dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")
#
# dataset_coordinates.sf
# coords <- st_coordinates(dataset_coordinates.sf)
# highest_x <- max(coords[,1], na.rm = TRUE)
# lowest_x  <- min(coords[,1], na.rm = TRUE)
# highest_y <- max(coords[,2], na.rm = TRUE)
# lowest_y  <- min(coords[,2], na.rm = TRUE)
#
#
# right_top_corner <- c(highest_x, highest_y)
# right_bottom_corner <- c(highest_x, lowest_y)
# left_top_corner <- c(lowest_x, highest_y)
# left_bottom_corner <- c(lowest_x, lowest_y)
# center <- c((highest_x + lowest_x) / 2, (highest_y + lowest_y) / 2)
#
#
# corners_center <- as.data.frame(rbind(right_top_corner, right_bottom_corner, left_top_corner, left_bottom_corner,center))
#
# corners_center.sf <- st_as_sf(corners_center, coords = c("V1", "V2"), crs = st_crs(dataset_coordinates.sf))
# corners_center.sf
# #
# ggplot() +
#   geom_sf(data = dataset_coordinates.sf, color = "lightblue") +
#   geom_sf(data = corners_center.sf, color = "red", size = 3) +
#   geom_sf(data = dataset_coordinates.sf[1,], color = "blue", size = 3) +
#   theme_minimal()
#
# euclidean_distance_fields.bind <- as.data.frame(drop_units(st_distance(dataset_coordinates.sf, corners_center.sf)))
# euclidean_distance_fields.bind
# colnames(euclidean_distance_fields.bind) <- c("rt", "rb", "lt", "lb", "c")
# RP.62_dataset_coordinates_edf <- cbind(RP.62_dataset_coordinates, euclidean_distance_fields.bind)
#
# RP.62_dataset_coordinates_edf
#
#
#
#
#
#
# for(i in 1:max(RP.62_folds)){
#   training_data <- RP.62_dataset_coordinates_edf[RP.62_folds != i,]
#   test_data <- RP.62_dataset_coordinates_edf[RP.62_folds == i,]
#
#   PCA_wl_result <- PCA_wl(training_data, test_data)
#   training_data <- PCA_wl_result$training_dataset_PCA
#   test_data <- PCA_wl_result$test_dataset_PCA
#
#   write.csv(training_data, file = paste0("Dataset_for_python/RP.62_data/edf/training_data/training_data_RP.62_edf", i, ".csv") , row.names = FALSE)
#   write.csv(test_data, file = paste0("Dataset_for_python/RP.62_data/edf/test_data/test_data_RP.62_edf", i, ".csv") , row.names = FALSE)
#
#
# }
