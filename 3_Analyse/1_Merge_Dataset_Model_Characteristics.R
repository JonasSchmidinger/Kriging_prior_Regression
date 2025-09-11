# In this script we compute and merge the Dataset and Model characteristics
library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(ggplot2)
library(gstat)
library(dplyr)
library(ape)
library(units)
library(ggpubr)
library(tidyr)
library(spdep)
library(e1071)


G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_folds <- G.150$Folds

G.150_coordinates <-G.150$Coordinates

G.150_coordinates.sf <- st_as_sf(G.150_coordinates, coords = c("x_32722", "y_32722"), crs = 32722)

knn <- knearneigh(G.150_coordinates.sf, k=6)
knn$nn
idw_weights <- nb2listwdist(knn2nb(knn), G.150_coordinates.sf, type="idw")
G.150_Clay_moran <- moran.test(G.150_dataset_coordinates$Clay_target, idw_weights)
G.150_SOC_moran <- moran.test(G.150_dataset_coordinates$SOC_target, idw_weights)
G.150_pH_moran <- moran.test(G.150_dataset_coordinates$pH_target, idw_weights)
G.150_Clay_moran
G.150_pH_moran
G.150_SOC_moran

G.150_local_moran_Clay <- localmoran(G.150_dataset_coordinates$Clay_target, listw=idw_weights)
G.150_cluster_Clay<- cbind(attr(G.150_local_moran_Clay, "quadr"),data.frame("p_values"=G.150_local_moran_Clay[,5]))
G.150_outliers_Clay <- G.150_cluster_Clay %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
G.150_fraction_outliers_Clay <- nrow(G.150_outliers_Clay)/nrow(G.150_dataset_coordinates)

G.150_local_moran_pH <- localmoran(G.150_dataset_coordinates$pH_target, listw=idw_weights)
G.150_cluster_pH<- cbind(attr(G.150_local_moran_pH, "quadr"),data.frame("p_values"=G.150_local_moran_pH[,5]))
G.150_outliers_pH <- G.150_cluster_pH %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
G.150_fraction_outliers_pH <- nrow(G.150_outliers_pH)/nrow(G.150_dataset_coordinates)

G.150_local_moran_SOC <- localmoran(G.150_dataset_coordinates$SOC_target, listw=idw_weights)
G.150_cluster_SOC<- cbind(attr(G.150_local_moran_SOC, "quadr"),data.frame("p_values"=G.150_local_moran_SOC[,5]))
G.150_outliers_SOC <- G.150_cluster_SOC %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
G.150_fraction_outliers_SOC <- nrow(G.150_outliers_SOC)/nrow(G.150_dataset_coordinates)


# get spatial autocorrelation of errors

empty_bind.df <- data.frame()
for (i in 1:10) {
  bind.df <- read.csv(paste0("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla", i, ".csv"), header = TRUE, sep = ",")
  empty_bind.df<- rbind(empty_bind.df, bind.df)
}

G.150_SOC_pred <- read.csv("Results/G.150/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
G.150_Clay_pred <-read.csv("Results/G.150/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
G.150_pH_pred <- read.csv("Results/G.150/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")

SOC_error <- empty_bind.df$SOC_target - G.150_SOC_pred$SOC_pred
SOC_error
pH_error <- empty_bind.df$pH_target - G.150_pH_pred$pH_pred
pH_error
Clay_error <- empty_bind.df$Clay_target - G.150_Clay_pred$Clay_pred
Clay_error
G.150_spatial_error_df <- data.frame("SOC_error"=SOC_error,
                                     "pH_error"=pH_error,
                                     "Clay_error"=Clay_error,
                                     "x_32722"=empty_bind.df$x_32722,
                                     "y_32722"=empty_bind.df$y_32722)


G.150_error_coordinates <-G.150_spatial_error_df[c("x_32722", "y_32722")]

G.150_error_coordinates.sf <- st_as_sf(G.150_error_coordinates, coords = c("x_32722", "y_32722"), crs = 32722)

G.150_error_distance_matrix <- as.matrix(st_distance(G.150_error_coordinates.sf))



knn_error <- knearneigh(G.150_error_coordinates.sf, k=6)


idw_weights_error <- nb2listwdist(knn2nb(knn_error), G.150_error_coordinates.sf, type="idw")
G.150_Clay_moran_error <- moran.test(G.150_spatial_error_df$Clay_error, idw_weights_error)
G.150_SOC_moran_error <- moran.test(G.150_spatial_error_df$SOC_error, idw_weights_error)
G.150_pH_moran_error <- moran.test(G.150_spatial_error_df$pH_error, idw_weights_error)
G.150_Clay_moran_error
G.150_pH_moran_error
G.150_SOC_moran_error








G.150_SOC_pred_ok <- read.csv("Results/G.150/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
G.150_Clay_pred_ok <-read.csv("Results/G.150/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
G.150_pH_pred_ok <- read.csv("Results/G.150/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")


SOC_error_OK <- empty_bind.df$SOC_target - G.150_SOC_pred_ok$SOC_pred
SOC_error_OK
pH_error_OK <- empty_bind.df$pH_target - G.150_pH_pred_ok$pH_pred
pH_error_OK
Clay_error_OK <- empty_bind.df$Clay_target - G.150_Clay_pred_ok$Clay_pred
Clay_error_OK
G.150_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
                                        "pH_error_OK"=pH_error_OK,
                                        "Clay_error_OK"=Clay_error_OK,
                                        "x_32722"=empty_bind.df$x_32722,
                                        "y_32722"=empty_bind.df$y_32722)


G.150_error_OK_coordinates <-G.150_spatial_error_OK_df[c("x_32722", "y_32722")]

G.150_error_OK_coordinates.sf <- st_as_sf(G.150_error_OK_coordinates, coords = c("x_32722", "y_32722"), crs = 32722)

G.150_error_OK_distance_matrix <- as.matrix(st_distance(G.150_error_OK_coordinates.sf))
knn_error_OK <- knearneigh(G.150_error_OK_coordinates.sf, k=6)
idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), G.150_error_OK_coordinates.sf, type="idw")
G.150_Clay_moran_error_OK <- moran.test(G.150_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
G.150_SOC_moran_error_OK <- moran.test(G.150_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
G.150_pH_moran_error_OK <- moran.test(G.150_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
G.150_Clay_moran_error_OK
G.150_pH_moran_error_OK
G.150_SOC_moran_error_OK





G.150_spatial_autocorrelation_df <- data.frame(dataset="G.150",
                                               target_soil_property=c("SOC","pH","Clay"),
                                               moran_I = c(G.150_SOC_moran$estimate[[1]], G.150_pH_moran$estimate[[1]], G.150_Clay_moran$estimate[[1]]),
                                               moran_I_var = c(var(G.150_local_moran_SOC[,1]), var(G.150_local_moran_pH[,1]), var(G.150_local_moran_Clay[,1])),
                                               CoV = c(sd(G.150_local_moran_SOC[,1]) / abs(mean(G.150_local_moran_SOC[,1])), sd(G.150_local_moran_pH[,1]) / abs(mean(G.150_local_moran_pH[,1])), sd(G.150_local_moran_Clay[,1]) / abs(mean(G.150_local_moran_Clay[,1]))),
                                               skewness = c(skewness(G.150_dataset_coordinates$SOC_target), skewness(G.150_dataset_coordinates$pH_target), skewness(G.150_dataset_coordinates$Clay_target)),
                                               moran_I_error=c(G.150_SOC_moran_error$estimate[[1]], G.150_pH_moran_error$estimate[[1]], G.150_Clay_moran_error$estimate[[1]]),
                                               moran_I_error_OK=c(G.150_SOC_moran_error_OK$estimate[[1]], G.150_pH_moran_error_OK$estimate[[1]], G.150_Clay_moran_error_OK$estimate[[1]]),
                                               fraction_outliers=c(G.150_fraction_outliers_SOC, G.150_fraction_outliers_pH, G.150_fraction_outliers_Clay),
                                               Number_PSS=1)
G.150_spatial_autocorrelation_df





#B.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds

BB.250_coordinates <-BB.250$Coordinates

BB.250_coordinates.sf <- st_as_sf(BB.250_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

knn <- knearneigh(BB.250_coordinates.sf, k=6)
knn$nn
idw_weights <- nb2listwdist(knn2nb(knn), BB.250_coordinates.sf, type="idw")
BB.250_Clay_moran <- moran.test(BB.250_dataset_coordinates$Clay_target, idw_weights)
BB.250_SOC_moran <- moran.test(BB.250_dataset_coordinates$SOC_target, idw_weights)
BB.250_pH_moran <- moran.test(BB.250_dataset_coordinates$pH_target, idw_weights)
BB.250_Clay_moran
BB.250_pH_moran
BB.250_SOC_moran

help(moran.test)
# get spatial autocorrelation of errors

empty_bind.df <- data.frame()
for (i in 1:10) {
  bind.df <- read.csv(paste0("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla", i, ".csv"), header = TRUE, sep = ",")
  empty_bind.df<- rbind(empty_bind.df, bind.df)
}

BB.250_SOC_pred <- read.csv("Results/BB.250/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
BB.250_Clay_pred <-read.csv("Results/BB.250/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
BB.250_pH_pred <- read.csv("Results/BB.250/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")

SOC_error <- empty_bind.df$SOC_target - BB.250_SOC_pred$SOC_pred
SOC_error
pH_error <- empty_bind.df$pH_target - BB.250_pH_pred$pH_pred
pH_error
Clay_error <- empty_bind.df$Clay_target - BB.250_Clay_pred$Clay_pred
Clay_error
BB.250_spatial_error_df <- data.frame("SOC_error"=SOC_error,
                                      "pH_error"=pH_error,
                                      "Clay_error"=Clay_error,
                                      "x_25833"=empty_bind.df$x_25833,
                                      "y_25833"=empty_bind.df$y_25833)


BB.250_error_coordinates <-BB.250_spatial_error_df[c("x_25833", "y_25833")]

BB.250_error_coordinates.sf <- st_as_sf(BB.250_error_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

BB.250_error_distance_matrix <- as.matrix(st_distance(BB.250_error_coordinates.sf))



knn_error <- knearneigh(BB.250_error_coordinates.sf, k=6)


idw_weights_error <- nb2listwdist(knn2nb(knn_error), BB.250_error_coordinates.sf, type="idw")
BB.250_Clay_moran_error <- moran.test(BB.250_spatial_error_df$Clay_error, idw_weights_error)
BB.250_SOC_moran_error <- moran.test(BB.250_spatial_error_df$SOC_error, idw_weights_error)
BB.250_pH_moran_error <- moran.test(BB.250_spatial_error_df$pH_error, idw_weights_error)
BB.250_Clay_moran_error
BB.250_pH_moran_error
BB.250_SOC_moran_error


BB.250_local_moran_Clay <- localmoran(BB.250_dataset_coordinates$Clay_target, listw=idw_weights)
BB.250_cluster_Clay<- cbind(attr(BB.250_local_moran_Clay, "quadr"),data.frame("p_values"=BB.250_local_moran_Clay[,5]))
BB.250_outliers_Clay <- BB.250_cluster_Clay %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.250_fraction_outliers_Clay <- nrow(BB.250_outliers_Clay)/nrow(BB.250_dataset_coordinates)

BB.250_local_moran_pH <- localmoran(BB.250_dataset_coordinates$pH_target, listw=idw_weights)
BB.250_cluster_pH<- cbind(attr(BB.250_local_moran_pH, "quadr"),data.frame("p_values"=BB.250_local_moran_pH[,5]))
BB.250_outliers_pH <- BB.250_cluster_pH %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.250_fraction_outliers_pH <- nrow(BB.250_outliers_pH)/nrow(BB.250_dataset_coordinates)

BB.250_local_moran_SOC <- localmoran(BB.250_dataset_coordinates$SOC_target, listw=idw_weights)
BB.250_cluster_SOC<- cbind(attr(BB.250_local_moran_SOC, "quadr"),data.frame("p_values"=BB.250_local_moran_SOC[,5]))
BB.250_outliers_SOC <- BB.250_cluster_SOC %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.250_fraction_outliers_SOC <- nrow(BB.250_outliers_SOC)/nrow(BB.250_dataset_coordinates)




BB.250_SOC_pred_ok <- read.csv("Results/BB.250/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
BB.250_Clay_pred_ok <-read.csv("Results/BB.250/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
BB.250_pH_pred_ok <- read.csv("Results/BB.250/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")


SOC_error_OK <- empty_bind.df$SOC_target - BB.250_SOC_pred_ok$SOC_pred
SOC_error_OK
pH_error_OK <- empty_bind.df$pH_target - BB.250_pH_pred_ok$pH_pred
pH_error_OK
Clay_error_OK <- empty_bind.df$Clay_target - BB.250_Clay_pred_ok$Clay_pred
Clay_error_OK
BB.250_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
                                         "pH_error_OK"=pH_error_OK,
                                         "Clay_error_OK"=Clay_error_OK,
                                         "x_25833"=empty_bind.df$x_25833,
                                         "y_25833"=empty_bind.df$y_25833)


BB.250_error_OK_coordinates <-BB.250_spatial_error_OK_df[c("x_25833", "y_25833")]

BB.250_error_OK_coordinates.sf <- st_as_sf(BB.250_error_OK_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

BB.250_error_OK_distance_matrix <- as.matrix(st_distance(BB.250_error_OK_coordinates.sf))
knn_error_OK <- knearneigh(BB.250_error_OK_coordinates.sf, k=6)
idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), BB.250_error_OK_coordinates.sf, type="idw")
BB.250_Clay_moran_error_OK <- moran.test(BB.250_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
BB.250_SOC_moran_error_OK <- moran.test(BB.250_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
BB.250_pH_moran_error_OK <- moran.test(BB.250_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
BB.250_Clay_moran_error_OK
BB.250_pH_moran_error_OK
BB.250_SOC_moran_error_OK



c(sd(BB.250_local_moran_SOC[,1]) / abs(mean(BB.250_local_moran_SOC[,1])),  sd(BB.250_local_moran_pH[,1])  / abs(mean(BB.250_local_moran_pH[,1])),  sd(BB.250_local_moran_Clay[,1]) / abs(mean(BB.250_local_moran_Clay[,1])))


BB.250_spatial_autocorrelation_df <- data.frame(dataset="BB.250",
                                                target_soil_property=c("SOC","pH","Clay"),
                                                moran_I = c(BB.250_SOC_moran$estimate[[1]], BB.250_pH_moran$estimate[[1]], BB.250_Clay_moran$estimate[[1]]),
                                                moran_I_var = c(var(BB.250_local_moran_SOC[,1]), var(BB.250_local_moran_pH[,1]), var(BB.250_local_moran_Clay[,1])),
                                                CoV = c(sd(BB.250_local_moran_SOC[,1]) / abs(mean(BB.250_local_moran_SOC[,1])), sd(BB.250_local_moran_pH[,1]) / abs(mean(BB.250_local_moran_pH[,1])), sd(BB.250_local_moran_Clay[,1]) / abs(mean(BB.250_local_moran_Clay[,1]))),
                                                skewness = c(skewness(BB.250_dataset_coordinates$SOC_target), skewness(BB.250_dataset_coordinates$pH_target), skewness(BB.250_dataset_coordinates$Clay_target)),
                                                moran_I_error=c(BB.250_SOC_moran_error$estimate[[1]], BB.250_pH_moran_error$estimate[[1]], BB.250_Clay_moran_error$estimate[[1]]),
                                                moran_I_error_OK=c(BB.250_SOC_moran_error_OK$estimate[[1]], BB.250_pH_moran_error_OK$estimate[[1]], BB.250_Clay_moran_error_OK$estimate[[1]]),
                                                fraction_outliers=c(BB.250_fraction_outliers_SOC, BB.250_fraction_outliers_pH, BB.250_fraction_outliers_Clay),
                                                Number_PSS=3)

BB.250_spatial_autocorrelation_df


#72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds

BB.72_coordinates <-BB.72$Coordinates

BB.72_coordinates.sf <- st_as_sf(BB.72_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

knn <- knearneigh(BB.72_coordinates.sf, k=6)
knn$nn
idw_weights <- nb2listwdist(knn2nb(knn), BB.72_coordinates.sf, type="idw")
BB.72_Clay_moran <- moran.test(BB.72_dataset_coordinates$Clay_target, idw_weights)
BB.72_SOC_moran <- moran.test(BB.72_dataset_coordinates$SOC_target, idw_weights)
BB.72_pH_moran <- moran.test(BB.72_dataset_coordinates$pH_target, idw_weights)
BB.72_Clay_moran
BB.72_pH_moran
BB.72_SOC_moran

help(moran.test)
# get spatial autocorrelation of errors

empty_bind.df <- data.frame()
for (i in 1:10) {
  bind.df <- read.csv(paste0("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla", i, ".csv"), header = TRUE, sep = ",")
  empty_bind.df<- rbind(empty_bind.df, bind.df)
}

BB.72_SOC_pred <- read.csv("Results/BB.72/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
BB.72_Clay_pred <-read.csv("Results/BB.72/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
BB.72_pH_pred <- read.csv("Results/BB.72/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")

SOC_error <- empty_bind.df$SOC_target - BB.72_SOC_pred$SOC_pred
SOC_error
pH_error <- empty_bind.df$pH_target - BB.72_pH_pred$pH_pred
pH_error
Clay_error <- empty_bind.df$Clay_target - BB.72_Clay_pred$Clay_pred
Clay_error
BB.72_spatial_error_df <- data.frame("SOC_error"=SOC_error,
                                     "pH_error"=pH_error,
                                     "Clay_error"=Clay_error,
                                     "x_25833"=empty_bind.df$x_25833,
                                     "y_25833"=empty_bind.df$y_25833)


BB.72_error_coordinates <-BB.72_spatial_error_df[c("x_25833", "y_25833")]

BB.72_error_coordinates.sf <- st_as_sf(BB.72_error_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

BB.72_error_distance_matrix <- as.matrix(st_distance(BB.72_error_coordinates.sf))



knn_error <- knearneigh(BB.72_error_coordinates.sf, k=6)


idw_weights_error <- nb2listwdist(knn2nb(knn_error), BB.72_error_coordinates.sf, type="idw")
BB.72_Clay_moran_error <- moran.test(BB.72_spatial_error_df$Clay_error, idw_weights_error)
BB.72_SOC_moran_error <- moran.test(BB.72_spatial_error_df$SOC_error, idw_weights_error)
BB.72_pH_moran_error <- moran.test(BB.72_spatial_error_df$pH_error, idw_weights_error)
BB.72_Clay_moran_error
BB.72_pH_moran_error
BB.72_SOC_moran_error



BB.72_local_moran_Clay <- localmoran(BB.72_dataset_coordinates$Clay_target, listw=idw_weights)
BB.72_cluster_Clay<- cbind(attr(BB.72_local_moran_Clay, "quadr"),data.frame("p_values"=BB.72_local_moran_Clay[,5]))
BB.72_outliers_Clay <- BB.72_cluster_Clay %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.72_fraction_outliers_Clay <- nrow(BB.72_outliers_Clay)/nrow(BB.72_dataset_coordinates)

BB.72_local_moran_pH <- localmoran(BB.72_dataset_coordinates$pH_target, listw=idw_weights)
BB.72_cluster_pH<- cbind(attr(BB.72_local_moran_pH, "quadr"),data.frame("p_values"=BB.72_local_moran_pH[,5]))
BB.72_outliers_pH <- BB.72_cluster_pH %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.72_fraction_outliers_pH <- nrow(BB.72_outliers_pH)/nrow(BB.72_dataset_coordinates)

BB.72_local_moran_SOC <- localmoran(BB.72_dataset_coordinates$SOC_target, listw=idw_weights)
BB.72_cluster_SOC<- cbind(attr(BB.72_local_moran_SOC, "quadr"),data.frame("p_values"=BB.72_local_moran_SOC[,5]))
BB.72_outliers_SOC <- BB.72_cluster_SOC %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
BB.72_fraction_outliers_SOC <- nrow(BB.72_outliers_SOC)/nrow(BB.72_dataset_coordinates)


BB.72_SOC_pred_ok <- read.csv("Results/BB.72/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
BB.72_Clay_pred_ok <-read.csv("Results/BB.72/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
BB.72_pH_pred_ok <- read.csv("Results/BB.72/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")


SOC_error_OK <- empty_bind.df$SOC_target - BB.72_SOC_pred_ok$SOC_pred
SOC_error_OK
pH_error_OK <- empty_bind.df$pH_target - BB.72_pH_pred_ok$pH_pred
pH_error_OK
Clay_error_OK <- empty_bind.df$Clay_target - BB.72_Clay_pred_ok$Clay_pred
Clay_error_OK
BB.72_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
                                        "pH_error_OK"=pH_error_OK,
                                        "Clay_error_OK"=Clay_error_OK,
                                        "x_25833"=empty_bind.df$x_25833,
                                        "y_25833"=empty_bind.df$y_25833)


BB.72_error_OK_coordinates <-BB.72_spatial_error_OK_df[c("x_25833", "y_25833")]

BB.72_error_OK_coordinates.sf <- st_as_sf(BB.72_error_OK_coordinates, coords = c("x_25833", "y_25833"), crs = 25833)

BB.72_error_OK_distance_matrix <- as.matrix(st_distance(BB.72_error_OK_coordinates.sf))
knn_error_OK <- knearneigh(BB.72_error_OK_coordinates.sf, k=6)
idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), BB.72_error_OK_coordinates.sf, type="idw")
BB.72_Clay_moran_error_OK <- moran.test(BB.72_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
BB.72_SOC_moran_error_OK <- moran.test(BB.72_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
BB.72_pH_moran_error_OK <- moran.test(BB.72_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
BB.72_Clay_moran_error_OK
BB.72_pH_moran_error_OK
BB.72_SOC_moran_error_OK






BB.72_spatial_autocorrelation_df <- data.frame(dataset="BB.72",
                                               target_soil_property=c("SOC","pH","Clay"),
                                               moran_I = c(BB.72_SOC_moran$estimate[[1]], BB.72_pH_moran$estimate[[1]], BB.72_Clay_moran$estimate[[1]]),
                                               moran_I_var = c(var(BB.72_local_moran_SOC[,1]), var(BB.72_local_moran_pH[,1]), var(BB.72_local_moran_Clay[,1])),
                                               CoV = c(sd(BB.72_local_moran_SOC[,1]) / abs(mean(BB.72_local_moran_SOC[,1])), sd(BB.72_local_moran_pH[,1]) / abs(mean(BB.72_local_moran_pH[,1])), sd(BB.72_local_moran_Clay[,1]) / abs(mean(BB.72_local_moran_Clay[,1]))),
                                               skewness = c(skewness(BB.72_dataset_coordinates$SOC_target), skewness(BB.72_dataset_coordinates$pH_target), skewness(BB.72_dataset_coordinates$Clay_target)),
                                               moran_I_error=c(BB.72_SOC_moran_error$estimate[[1]], BB.72_pH_moran_error$estimate[[1]], BB.72_Clay_moran_error$estimate[[1]]),
                                               moran_I_error_OK=c(BB.72_SOC_moran_error_OK$estimate[[1]], BB.72_pH_moran_error_OK$estimate[[1]], BB.72_Clay_moran_error_OK$estimate[[1]]),
                                               fraction_outliers=c(BB.72_fraction_outliers_SOC, BB.72_fraction_outliers_pH, BB.72_fraction_outliers_Clay),
                                               Number_PSS=3)
BB.72_spatial_autocorrelation_df







#MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds

MG.112_coordinates <-MG.112$Coordinates

MG.112_coordinates.sf <- st_as_sf(MG.112_coordinates, coords = c("x_32721", "y_32721"), crs = 32721)

knn <- knearneigh(MG.112_coordinates.sf, k=6)
knn$nn
idw_weights <- nb2listwdist(knn2nb(knn), MG.112_coordinates.sf, type="idw")
MG.112_Clay_moran <- moran.test(MG.112_dataset_coordinates$Clay_target, idw_weights)
MG.112_SOC_moran <- moran.test(MG.112_dataset_coordinates$SOC_target, idw_weights)
MG.112_pH_moran <- moran.test(MG.112_dataset_coordinates$pH_target, idw_weights)
MG.112_Clay_moran
MG.112_pH_moran
MG.112_SOC_moran

help(moran.test)
# get spatial autocorrelation of errors

empty_bind.df <- data.frame()
for (i in 1:10) {
  bind.df <- read.csv(paste0("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla", i, ".csv"), header = TRUE, sep = ",")
  empty_bind.df<- rbind(empty_bind.df, bind.df)
}

MG.112_SOC_pred <- read.csv("Results/MG.112/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
MG.112_Clay_pred <-read.csv("Results/MG.112/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
MG.112_pH_pred <- read.csv("Results/MG.112/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")

SOC_error <- empty_bind.df$SOC_target - MG.112_SOC_pred$SOC_pred
SOC_error
pH_error <- empty_bind.df$pH_target - MG.112_pH_pred$pH_pred
pH_error
Clay_error <- empty_bind.df$Clay_target - MG.112_Clay_pred$Clay_pred
Clay_error
MG.112_spatial_error_df <- data.frame("SOC_error"=SOC_error,
                                      "pH_error"=pH_error,
                                      "Clay_error"=Clay_error,
                                      "x_32721"=empty_bind.df$x_32721,
                                      "y_32721"=empty_bind.df$y_32721)


MG.112_error_coordinates <-MG.112_spatial_error_df[c("x_32721", "y_32721")]

MG.112_error_coordinates.sf <- st_as_sf(MG.112_error_coordinates, coords = c("x_32721", "y_32721"), crs = 32721)

MG.112_error_distance_matrix <- as.matrix(st_distance(MG.112_error_coordinates.sf))



knn_error <- knearneigh(MG.112_error_coordinates.sf, k=6)


idw_weights_error <- nb2listwdist(knn2nb(knn_error), MG.112_error_coordinates.sf, type="idw")
MG.112_Clay_moran_error <- moran.test(MG.112_spatial_error_df$Clay_error, idw_weights_error)
MG.112_SOC_moran_error <- moran.test(MG.112_spatial_error_df$SOC_error, idw_weights_error)
MG.112_pH_moran_error <- moran.test(MG.112_spatial_error_df$pH_error, idw_weights_error)
MG.112_Clay_moran_error
MG.112_pH_moran_error
MG.112_SOC_moran_error


MG.112_local_moran_Clay <- localmoran(MG.112_dataset_coordinates$Clay_target, listw=idw_weights)
MG.112_cluster_Clay<- cbind(attr(MG.112_local_moran_Clay, "quadr"),data.frame("p_values"=MG.112_local_moran_Clay[,5]))
MG.112_outliers_Clay <- MG.112_cluster_Clay %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
MG.112_fraction_outliers_Clay <- nrow(MG.112_outliers_Clay)/nrow(MG.112_dataset_coordinates)

MG.112_local_moran_pH <- localmoran(MG.112_dataset_coordinates$pH_target, listw=idw_weights)
MG.112_cluster_pH<- cbind(attr(MG.112_local_moran_pH, "quadr"),data.frame("p_values"=MG.112_local_moran_pH[,5]))
MG.112_outliers_pH <- MG.112_cluster_pH %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
MG.112_fraction_outliers_pH <- nrow(MG.112_outliers_pH)/nrow(MG.112_dataset_coordinates)

MG.112_local_moran_SOC <- localmoran(MG.112_dataset_coordinates$SOC_target, listw=idw_weights)
MG.112_cluster_SOC<- cbind(attr(MG.112_local_moran_SOC, "quadr"),data.frame("p_values"=MG.112_local_moran_SOC[,5]))
MG.112_outliers_SOC <- MG.112_cluster_SOC %>%
  filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
MG.112_fraction_outliers_SOC <- nrow(MG.112_outliers_SOC)/nrow(MG.112_dataset_coordinates)


MG.112_SOC_pred_ok <- read.csv("Results/MG.112/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
MG.112_Clay_pred_ok <-read.csv("Results/MG.112/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
MG.112_pH_pred_ok <- read.csv("Results/MG.112/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")


SOC_error_OK <- empty_bind.df$SOC_target - MG.112_SOC_pred_ok$SOC_pred
SOC_error_OK
pH_error_OK <- empty_bind.df$pH_target - MG.112_pH_pred_ok$pH_pred
pH_error_OK
Clay_error_OK <- empty_bind.df$Clay_target - MG.112_Clay_pred_ok$Clay_pred
Clay_error_OK
MG.112_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
                                         "pH_error_OK"=pH_error_OK,
                                         "Clay_error_OK"=Clay_error_OK,
                                         "x_32721"=empty_bind.df$x_32721,
                                         "y_32721"=empty_bind.df$y_32721)


MG.112_error_OK_coordinates <-MG.112_spatial_error_OK_df[c("x_32721", "y_32721")]

MG.112_error_OK_coordinates.sf <- st_as_sf(MG.112_error_OK_coordinates, coords = c("x_32721", "y_32721"), crs = 32721)

MG.112_error_OK_distance_matrix <- as.matrix(st_distance(MG.112_error_OK_coordinates.sf))
knn_error_OK <- knearneigh(MG.112_error_OK_coordinates.sf, k=6)
idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), MG.112_error_OK_coordinates.sf, type="idw")
MG.112_Clay_moran_error_OK <- moran.test(MG.112_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
MG.112_SOC_moran_error_OK <- moran.test(MG.112_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
MG.112_pH_moran_error_OK <- moran.test(MG.112_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
MG.112_Clay_moran_error_OK
MG.112_pH_moran_error_OK
MG.112_SOC_moran_error_OK






MG.112_spatial_autocorrelation_df <- data.frame(dataset="MG.112",
                                                target_soil_property=c("SOC","pH","Clay"),
                                                moran_I = c(MG.112_SOC_moran$estimate[[1]], MG.112_pH_moran$estimate[[1]], MG.112_Clay_moran$estimate[[1]]),
                                                moran_I_var = c(var(MG.112_local_moran_SOC[,1]), var(MG.112_local_moran_pH[,1]), var(MG.112_local_moran_Clay[,1])),
                                                CoV = c(sd(MG.112_local_moran_SOC[,1]) / abs(mean(MG.112_local_moran_SOC[,1])), sd(MG.112_local_moran_pH[,1]) / abs(mean(MG.112_local_moran_pH[,1])), sd(MG.112_local_moran_Clay[,1]) / abs(mean(MG.112_local_moran_Clay[,1]))),
                                                skewness = c(skewness(MG.112_dataset_coordinates$SOC_target), skewness(MG.112_dataset_coordinates$pH_target), skewness(MG.112_dataset_coordinates$Clay_target)),
                                                moran_I_error=c(MG.112_SOC_moran_error$estimate[[1]], MG.112_pH_moran_error$estimate[[1]], MG.112_Clay_moran_error$estimate[[1]]),
                                                moran_I_error_OK=c(MG.112_SOC_moran_error_OK$estimate[[1]], MG.112_pH_moran_error_OK$estimate[[1]], MG.112_Clay_moran_error_OK$estimate[[1]]),
                                                fraction_outliers=c(MG.112_fraction_outliers_SOC, MG.112_fraction_outliers_pH, MG.112_fraction_outliers_Clay),
                                                Number_PSS=1)



#
#
# #RP.62
# RP.62_dataset <-RP.62$Dataset
# RP.62_coordinates <- read.csv("Coordinates/RP.62_coordinates.csv", header = TRUE, sep = ",")
# RP.62_dataset_coordinates <- cbind(RP.62_dataset,RP.62_coordinates)
# RP.62_folds <- RP.62$Folds
# RP.62_coordinates
#
#
# RP.62_coordinates.sf <- st_as_sf(RP.62_coordinates, coords = c("x_32632", "y_32632"), crs = 32632)
#
# knn <- knearneigh(RP.62_coordinates.sf, k=6)
# knn$nn
# idw_weights <- nb2listwdist(knn2nb(knn), RP.62_coordinates.sf, type="idw")
# RP.62_Clay_moran <- moran.test(RP.62_dataset_coordinates$Clay_target, idw_weights)
# RP.62_SOC_moran <- moran.test(RP.62_dataset_coordinates$SOC_target, idw_weights)
# RP.62_pH_moran <- moran.test(RP.62_dataset_coordinates$pH_target, idw_weights)
# RP.62_Clay_moran
# RP.62_pH_moran
# RP.62_SOC_moran
#
# help(moran.test)
# # get spatial autocorrelation of errors
#
# empty_bind.df <- data.frame()
# for (i in 1:10) {
#   bind.df <- read.csv(paste0("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla", i, ".csv"), header = TRUE, sep = ",")
#   empty_bind.df<- rbind(empty_bind.df, bind.df)
# }
#
# RP.62_SOC_pred <- read.csv("Results/RP.62/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
# RP.62_Clay_pred <-read.csv("Results/RP.62/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
# RP.62_pH_pred <- read.csv("Results/RP.62/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")
#
# SOC_error <- empty_bind.df$SOC_target - RP.62_SOC_pred$SOC_pred
# SOC_error
# pH_error <- empty_bind.df$pH_target - RP.62_pH_pred$pH_pred
# pH_error
# Clay_error <- empty_bind.df$Clay_target - RP.62_Clay_pred$Clay_pred
# Clay_error
# RP.62_spatial_error_df <- data.frame("SOC_error"=SOC_error,
#                                      "pH_error"=pH_error,
#                                      "Clay_error"=Clay_error,
#                                      "x_32632"=empty_bind.df$x_32632,
#                                      "y_32632"=empty_bind.df$y_32632)
#
#
# RP.62_error_coordinates <-RP.62_spatial_error_df[c("x_32632", "y_32632")]
#
# RP.62_error_coordinates.sf <- st_as_sf(RP.62_error_coordinates, coords = c("x_32632", "y_32632"), crs = 32632)
#
# RP.62_error_distance_matrix <- as.matrix(st_distance(RP.62_error_coordinates.sf))
#
#
#
# knn_error <- knearneigh(RP.62_error_coordinates.sf, k=6)
#
#
# idw_weights_error <- nb2listwdist(knn2nb(knn_error), RP.62_error_coordinates.sf, type="idw")
# RP.62_Clay_moran_error <- moran.test(RP.62_spatial_error_df$Clay_error, idw_weights_error)
# RP.62_SOC_moran_error <- moran.test(RP.62_spatial_error_df$SOC_error, idw_weights_error)
# RP.62_pH_moran_error <- moran.test(RP.62_spatial_error_df$pH_error, idw_weights_error)
# RP.62_Clay_moran_error
# RP.62_pH_moran_error
# RP.62_SOC_moran_error
#
#
#
# RP.62_local_moran_Clay <- localmoran(RP.62_dataset_coordinates$Clay_target, listw=idw_weights)
# RP.62_cluster_Clay<- cbind(attr(RP.62_local_moran_Clay, "quadr"),data.frame("p_values"=RP.62_local_moran_Clay[,5]))
# RP.62_outliers_Clay <- RP.62_cluster_Clay %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# RP.62_fraction_outliers_Clay <- nrow(RP.62_outliers_Clay)/nrow(RP.62_dataset_coordinates)
#
# RP.62_local_moran_pH <- localmoran(RP.62_dataset_coordinates$pH_target, listw=idw_weights)
# RP.62_cluster_pH<- cbind(attr(RP.62_local_moran_pH, "quadr"),data.frame("p_values"=RP.62_local_moran_pH[,5]))
# RP.62_outliers_pH <- RP.62_cluster_pH %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# RP.62_fraction_outliers_pH <- nrow(RP.62_outliers_pH)/nrow(RP.62_dataset_coordinates)
#
# RP.62_local_moran_SOC <- localmoran(RP.62_dataset_coordinates$SOC_target, listw=idw_weights)
# RP.62_cluster_SOC<- cbind(attr(RP.62_local_moran_SOC, "quadr"),data.frame("p_values"=RP.62_local_moran_SOC[,5]))
# RP.62_outliers_SOC <- RP.62_cluster_SOC %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# RP.62_fraction_outliers_SOC <- nrow(RP.62_outliers_SOC)/nrow(RP.62_dataset_coordinates)
#
# RP.62_SOC_pred_ok <- read.csv("Results/RP.62/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
# RP.62_Clay_pred_ok <-read.csv("Results/RP.62/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
# RP.62_pH_pred_ok <- read.csv("Results/RP.62/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")
#
#
# SOC_error_OK <- empty_bind.df$SOC_target - RP.62_SOC_pred_ok$SOC_pred
# SOC_error_OK
# pH_error_OK <- empty_bind.df$pH_target - RP.62_pH_pred_ok$pH_pred
# pH_error_OK
# Clay_error_OK <- empty_bind.df$Clay_target - RP.62_Clay_pred_ok$Clay_pred
# Clay_error_OK
# RP.62_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
#                                         "pH_error_OK"=pH_error_OK,
#                                         "Clay_error_OK"=Clay_error_OK,
#                                         "x_32632"=empty_bind.df$x_32632,
#                                         "y_32632"=empty_bind.df$y_32632)
#
#
# RP.62_error_OK_coordinates <-RP.62_spatial_error_OK_df[c("x_32632", "y_32632")]
#
# RP.62_error_OK_coordinates.sf <- st_as_sf(RP.62_error_OK_coordinates, coords = c("x_32632", "y_32632"), crs = 32632)
#
# RP.62_error_OK_distance_matrix <- as.matrix(st_distance(RP.62_error_OK_coordinates.sf))
# knn_error_OK <- knearneigh(RP.62_error_OK_coordinates.sf, k=6)
# idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), RP.62_error_OK_coordinates.sf, type="idw")
# RP.62_Clay_moran_error_OK <- moran.test(RP.62_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
# RP.62_SOC_moran_error_OK <- moran.test(RP.62_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
# RP.62_pH_moran_error_OK <- moran.test(RP.62_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
# RP.62_Clay_moran_error_OK
# RP.62_pH_moran_error_OK
# RP.62_SOC_moran_error_OK
#
#
#
#
#
#
# RP.62_spatial_autocorrelation_df <- data.frame(dataset="RP.62",
#                                                target_soil_property=c("SOC","pH","Clay"),
#                                                moran_I = c(RP.62_SOC_moran$estimate[[1]], RP.62_pH_moran$estimate[[1]], RP.62_Clay_moran$estimate[[1]]),
#                                                moran_I_var = c(var(RP.62_local_moran_SOC[,1]), var(RP.62_local_moran_pH[,1]), var(RP.62_local_moran_Clay[,1])),
#                                                CoV = c(sd(RP.62_local_moran_SOC[,1]) / abs(mean(RP.62_local_moran_SOC[,1])), sd(RP.62_local_moran_pH[,1]) / abs(mean(RP.62_local_moran_pH[,1])), sd(RP.62_local_moran_Clay[,1]) / abs(mean(RP.62_local_moran_Clay[,1]))),
#                                                skewness = c(skewness(RP.62_dataset_coordinates$SOC_target), skewness(RP.62_dataset_coordinates$pH_target), skewness(RP.62_dataset_coordinates$Clay_target)),
#                                                moran_I_error=c(RP.62_SOC_moran_error$estimate[[1]], RP.62_pH_moran_error$estimate[[1]], RP.62_Clay_moran_error$estimate[[1]]),
#                                                moran_I_error_OK=c(RP.62_SOC_moran_error_OK$estimate[[1]], RP.62_pH_moran_error_OK$estimate[[1]], RP.62_Clay_moran_error_OK$estimate[[1]]),
#                                                fraction_outliers=c(RP.62_fraction_outliers_SOC, RP.62_fraction_outliers_pH, RP.62_fraction_outliers_Clay),
#                                                Number_PSS=4)
# RP.62_spatial_autocorrelation_df
#
#
# #SA.112
# SA.112_dataset <-SA.112$Dataset
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112_dataset,SA.112_coordinates)
# SA.112_folds <- SA.112$Folds
# SA.112_coordinates
#
#
# SA.112_coordinates.sf <- st_as_sf(SA.112_coordinates, coords = c("x_32633", "y_32633"), crs = 32633)
#
# knn <- knearneigh(SA.112_coordinates.sf, k=6)
# knn$nn
# idw_weights <- nb2listwdist(knn2nb(knn), SA.112_coordinates.sf, type="idw")
# SA.112_Clay_moran <- moran.test(SA.112_dataset_coordinates$Clay_target, idw_weights)
# SA.112_SOC_moran <- moran.test(SA.112_dataset_coordinates$SOC_target, idw_weights)
# SA.112_pH_moran <- moran.test(SA.112_dataset_coordinates$pH_target, idw_weights)
# SA.112_Clay_moran
# SA.112_pH_moran
# SA.112_SOC_moran
#
# help(moran.test)
# # get spatial autocorrelation of errors
#
# empty_bind.df <- data.frame()
# for (i in 1:10) {
#   bind.df <- read.csv(paste0("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla", i, ".csv"), header = TRUE, sep = ",")
#   empty_bind.df<- rbind(empty_bind.df, bind.df)
# }
#
# SA.112_SOC_pred <- read.csv("Results/SA.112/Vanilla/SOC_predictions_vanilla.csv", header = TRUE, sep = ",")
# SA.112_Clay_pred <-read.csv("Results/SA.112/Vanilla/Clay_predictions_vanilla.csv", header = TRUE, sep = ",")
# SA.112_pH_pred <- read.csv("Results/SA.112/Vanilla/pH_predictions_vanilla.csv", header = TRUE, sep = ",")
#
# SOC_error <- empty_bind.df$SOC_target - SA.112_SOC_pred$SOC_pred
# SOC_error
# pH_error <- empty_bind.df$pH_target - SA.112_pH_pred$pH_pred
# pH_error
# Clay_error <- empty_bind.df$Clay_target - SA.112_Clay_pred$Clay_pred
# Clay_error
# SA.112_spatial_error_df <- data.frame("SOC_error"=SOC_error,
#                                       "pH_error"=pH_error,
#                                       "Clay_error"=Clay_error,
#                                       "x_32633"=empty_bind.df$x_32633,
#                                       "y_32633"=empty_bind.df$y_32633)
#
#
# SA.112_error_coordinates <-SA.112_spatial_error_df[c("x_32633", "y_32633")]
#
# SA.112_error_coordinates.sf <- st_as_sf(SA.112_error_coordinates, coords = c("x_32633", "y_32633"), crs = 32633)
#
# SA.112_error_distance_matrix <- as.matrix(st_distance(SA.112_error_coordinates.sf))
#
#
#
# knn_error <- knearneigh(SA.112_error_coordinates.sf, k=6)
#
#
# idw_weights_error <- nb2listwdist(knn2nb(knn_error), SA.112_error_coordinates.sf, type="idw")
# SA.112_Clay_moran_error <- moran.test(SA.112_spatial_error_df$Clay_error, idw_weights_error)
# SA.112_SOC_moran_error <- moran.test(SA.112_spatial_error_df$SOC_error, idw_weights_error)
# SA.112_pH_moran_error <- moran.test(SA.112_spatial_error_df$pH_error, idw_weights_error)
# SA.112_Clay_moran_error
# SA.112_pH_moran_error
# SA.112_SOC_moran_error
#
#
#
#
# SA.112_local_moran_Clay <- localmoran(SA.112_dataset_coordinates$Clay_target, listw=idw_weights)
# SA.112_cluster_Clay<- cbind(attr(SA.112_local_moran_Clay, "quadr"),data.frame("p_values"=SA.112_local_moran_Clay[,5]))
# SA.112_outliers_Clay <- SA.112_cluster_Clay %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# SA.112_fraction_outliers_Clay <- nrow(SA.112_outliers_Clay)/nrow(SA.112_dataset_coordinates)
#
# SA.112_local_moran_pH <- localmoran(SA.112_dataset_coordinates$pH_target, listw=idw_weights)
# SA.112_cluster_pH<- cbind(attr(SA.112_local_moran_pH, "quadr"),data.frame("p_values"=SA.112_local_moran_pH[,5]))
# SA.112_outliers_pH <- SA.112_cluster_pH %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# SA.112_fraction_outliers_pH <- nrow(SA.112_outliers_pH)/nrow(SA.112_dataset_coordinates)
#
# SA.112_local_moran_SOC <- localmoran(SA.112_dataset_coordinates$SOC_target, listw=idw_weights)
# SA.112_cluster_SOC<- cbind(attr(SA.112_local_moran_SOC, "quadr"),data.frame("p_values"=SA.112_local_moran_SOC[,5]))
# SA.112_outliers_SOC <- SA.112_cluster_SOC %>%
#   filter(median %in% c("High-Low", "Low-High"), p_values < 0.05)
# SA.112_fraction_outliers_SOC <- nrow(SA.112_outliers_SOC)/nrow(SA.112_dataset_coordinates)
#
# SA.112_SOC_pred_ok <- read.csv("Results/SA.112/ok/SOC_predictions_ok.csv", header = TRUE, sep = ",")
# SA.112_Clay_pred_ok <-read.csv("Results/SA.112/ok/Clay_predictions_ok.csv", header = TRUE, sep = ",")
# SA.112_pH_pred_ok <- read.csv("Results/SA.112/ok/pH_predictions_ok.csv", header = TRUE, sep = ",")
#
#
# SOC_error_OK <- empty_bind.df$SOC_target - SA.112_SOC_pred_ok$SOC_pred
# SOC_error_OK
# pH_error_OK <- empty_bind.df$pH_target - SA.112_pH_pred_ok$pH_pred
# pH_error_OK
# Clay_error_OK <- empty_bind.df$Clay_target - SA.112_Clay_pred_ok$Clay_pred
# Clay_error_OK
# SA.112_spatial_error_OK_df <- data.frame("SOC_error_OK"=SOC_error_OK,
#                                          "pH_error_OK"=pH_error_OK,
#                                          "Clay_error_OK"=Clay_error_OK,
#                                          "x_32633"=empty_bind.df$x_32633,
#                                          "y_32633"=empty_bind.df$y_32633)
#
#
# SA.112_error_OK_coordinates <-SA.112_spatial_error_OK_df[c("x_32633", "y_32633")]
#
# SA.112_error_OK_coordinates.sf <- st_as_sf(SA.112_error_OK_coordinates, coords = c("x_32633", "y_32633"), crs = 32633)
#
# SA.112_error_OK_distance_matrix <- as.matrix(st_distance(SA.112_error_OK_coordinates.sf))
# knn_error_OK <- knearneigh(SA.112_error_OK_coordinates.sf, k=6)
# idw_weights_error_OK <- nb2listwdist(knn2nb(knn_error_OK), SA.112_error_OK_coordinates.sf, type="idw")
# SA.112_Clay_moran_error_OK <- moran.test(SA.112_spatial_error_OK_df$Clay_error_OK, idw_weights_error_OK)
# SA.112_SOC_moran_error_OK <- moran.test(SA.112_spatial_error_OK_df$SOC_error_OK, idw_weights_error_OK)
# SA.112_pH_moran_error_OK <- moran.test(SA.112_spatial_error_OK_df$pH_error_OK, idw_weights_error_OK)
# SA.112_Clay_moran_error_OK
# SA.112_pH_moran_error_OK
# SA.112_SOC_moran_error_OK
#
#
#
#
#
#
# SA.112_spatial_autocorrelation_df <- data.frame(dataset="SA.112",
#                                                 target_soil_property=c("SOC","pH","Clay"),
#                                                 moran_I = c(SA.112_SOC_moran$estimate[[1]], SA.112_pH_moran$estimate[[1]], SA.112_Clay_moran$estimate[[1]]),
#                                                 moran_I_var = c(var(SA.112_local_moran_SOC[,1]), var(SA.112_local_moran_pH[,1]), var(SA.112_local_moran_Clay[,1])),
#                                                 CoV = c(sd(SA.112_local_moran_SOC[,1]) / abs(mean(SA.112_local_moran_SOC[,1])), sd(SA.112_local_moran_pH[,1]) / abs(mean(SA.112_local_moran_pH[,1])), sd(SA.112_local_moran_Clay[,1]) / abs(mean(SA.112_local_moran_Clay[,1]))),
#                                                 skewness = c(skewness(SA.112_dataset_coordinates$SOC_target), skewness(SA.112_dataset_coordinates$pH_target), skewness(SA.112_dataset_coordinates$Clay_target)),
#                                                 moran_I_error=c(SA.112_SOC_moran_error$estimate[[1]], SA.112_pH_moran_error$estimate[[1]], SA.112_Clay_moran_error$estimate[[1]]),
#                                                 moran_I_error_OK=c(SA.112_SOC_moran_error_OK$estimate[[1]], SA.112_pH_moran_error_OK$estimate[[1]], SA.112_Clay_moran_error_OK$estimate[[1]]),
#                                                 fraction_outliers=c(SA.112_fraction_outliers_SOC, SA.112_fraction_outliers_pH, SA.112_fraction_outliers_Clay),
#                                                 Number_PSS=4)
# SA.112_spatial_autocorrelation_df
#




# The following code cannot be read, so we just later read what it will output from our script with the known coordinates for SA.112 and RP.62!!!!!!!!!

# # get SD df
# G.150_SD_SOC <- sd(G.150_dataset_coordinates$SOC_target)
# BB.250_SD_SOC <- sd(BB.250_dataset_coordinates$SOC_target)
# BB.72_SD_SOC <- sd(BB.72_dataset_coordinates$SOC_target)
# SA.112_SD_SOC <- sd(SA.112_dataset_coordinates$SOC_target)
# MG.112_SD_SOC <- sd(MG.112_dataset_coordinates$SOC_target)
# RP.62_SD_SOC <- sd(RP.62_dataset_coordinates$SOC_target)
#
# #min max standardization of the sd between the datasets
# G.150_SD_SOC_stand <- (G.150_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
# BB.250_SD_SOC_stand <- (BB.250_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
# BB.72_SD_SOC_stand <- (BB.72_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
# SA.112_SD_SOC_stand <- (SA.112_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
# MG.112_SD_SOC_stand <- (MG.112_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
# RP.62_SD_SOC_stand <- (RP.62_SD_SOC - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC)) / (max(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC) - min(G.150_SD_SOC,BB.250_SD_SOC,BB.72_SD_SOC,SA.112_SD_SOC,MG.112_SD_SOC,RP.62_SD_SOC))
#
# #get SD
# G.150_SD_Clay <- sd(G.150_dataset_coordinates$Clay_target)
# BB.250_SD_Clay <- sd(BB.250_dataset_coordinates$Clay_target)
# BB.72_SD_Clay <- sd(BB.72_dataset_coordinates$Clay_target)
# SA.112_SD_Clay <- sd(SA.112_dataset_coordinates$Clay_target)
# MG.112_SD_Clay <- sd(MG.112_dataset_coordinates$Clay_target)
# RP.62_SD_Clay <- sd(RP.62_dataset_coordinates$Clay_target)
#
# #min max standardization of the sd between the datasets
# G.150_SD_Clay_stand <- (G.150_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
# BB.250_SD_Clay_stand <- (BB.250_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
# BB.72_SD_Clay_stand <- (BB.72_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
# SA.112_SD_Clay_stand <- (SA.112_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
# MG.112_SD_Clay_stand <- (MG.112_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
# RP.62_SD_Clay_stand <- (RP.62_SD_Clay - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay)) / (max(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay) - min(G.150_SD_Clay,BB.250_SD_Clay,BB.72_SD_Clay,SA.112_SD_Clay,MG.112_SD_Clay,RP.62_SD_Clay))
#
# #get SD
# G.150_SD_pH <- sd(G.150_dataset_coordinates$pH_target)
# BB.250_SD_pH <- sd(BB.250_dataset_coordinates$pH_target)
# BB.72_SD_pH <- sd(BB.72_dataset_coordinates$pH_target)
# SA.112_SD_pH <- sd(SA.112_dataset_coordinates$pH_target)
# MG.112_SD_pH <- sd(MG.112_dataset_coordinates$pH_target)
# RP.62_SD_pH <- sd(RP.62_dataset_coordinates$pH_target)
#
# #min max standardization of the sd between the datasets
# G.150_SD_pH_stand <- (G.150_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
# BB.250_SD_pH_stand <- (BB.250_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
# BB.72_SD_pH_stand <- (BB.72_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
# SA.112_SD_pH_stand <- (SA.112_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
# MG.112_SD_pH_stand <- (MG.112_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
# RP.62_SD_pH_stand <- (RP.62_SD_pH - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH)) / (max(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH) - min(G.150_SD_pH,BB.250_SD_pH,BB.72_SD_pH,SA.112_SD_pH,MG.112_SD_pH,RP.62_SD_pH))
#
#
#
# SA.112_spatial_autocorrelation_SD_SS_df<- cbind(SA.112_spatial_autocorrelation_df,data.frame("SD" = rbind(SA.112_SD_SOC_stand, SA.112_SD_pH_stand,SA.112_SD_Clay_stand)),"Samplesize"=112)
# BB.250_spatial_autocorrelation_SD_SS_df<- cbind(BB.250_spatial_autocorrelation_df,data.frame("SD" = rbind(BB.250_SD_SOC_stand, BB.250_SD_pH_stand,BB.250_SD_Clay_stand)),"Samplesize"=250)
# BB.72_spatial_autocorrelation_SD_SS_df<- cbind(BB.72_spatial_autocorrelation_df,data.frame("SD" = rbind(BB.72_SD_SOC_stand, BB.72_SD_pH_stand,BB.72_SD_Clay_stand)),"Samplesize"=72)
# RP.62_spatial_autocorrelation_SD_SS_df<- cbind(RP.62_spatial_autocorrelation_df,data.frame("SD" = rbind(RP.62_SD_SOC_stand, RP.62_SD_pH_stand,RP.62_SD_Clay_stand)),"Samplesize"=62)
# MG.112_spatial_autocorrelation_SD_SS_df<- cbind(MG.112_spatial_autocorrelation_df,data.frame("SD" = rbind(MG.112_SD_SOC_stand, MG.112_SD_pH_stand,MG.112_SD_Clay_stand)),"Samplesize"=112)
# G.150_spatial_autocorrelation_SD_SS_df<- cbind(G.150_spatial_autocorrelation_df,data.frame("SD" = rbind(G.150_SD_SOC_stand, G.150_SD_pH_stand,G.150_SD_Clay_stand)),"Samplesize"=150)
#
#
#
#
# spatial_autocorrelation_sd_ss_df <- rbind(SA.112_spatial_autocorrelation_SD_SS_df,BB.250_spatial_autocorrelation_SD_SS_df,BB.72_spatial_autocorrelation_SD_SS_df,RP.62_spatial_autocorrelation_SD_SS_df,MG.112_spatial_autocorrelation_SD_SS_df,G.150_spatial_autocorrelation_SD_SS_df)
# spatial_autocorrelation_sd_ss_df$skewness <- abs(spatial_autocorrelation_sd_ss_df$skewness)

#write.csv(spatial_autocorrelation_sd_ss_df,file = "Results/Results_benchmark/Results_KpR_benchmark/Data_Model_characteristics.csv",row.names = FALSE)
