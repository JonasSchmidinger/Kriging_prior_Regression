# In this dataset we prepare KpR

library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)
library(dplyr)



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




#KpR framework
#We used a fixed variogram model from the whole training dataset, even in the nested approach, we doubt that this is a significant leak, since we would need to exclude one sample
#we did this, because we could not evaluate whether the variogram would change significantly. In the worst case, it would just decrease the performance of KpR slightly, but it does not leak into the test set
KpR_dataset_lists <- function(dataset_input,fold_input,coordinates_crs){
  list_of_training_data <- list()
  list_of_test_data <- list()

  for(i in 1:max(fold_input)){
    training_data <- dataset_input[fold_input != i,]
    test_data <- dataset_input[fold_input == i,]

    PCA_wl_results <- PCA_wl(training_data,test_data)
    training_data <- PCA_wl_results$training_dataset_PCA
    test_data <- PCA_wl_results$test_dataset_PCA


    x_col <- paste0("x_", coordinates_crs)
    y_col <- paste0("y_", coordinates_crs)

    training_data.sf <- st_as_sf(training_data, coords = c(x_col, y_col), crs = coordinates_crs)
    test_data.sf <- st_as_sf(test_data, coords = c(x_col, y_col), crs = coordinates_crs)
    training_data.sp <- as(training_data.sf, "Spatial")
    test_data.sp <- as(test_data.sf, "Spatial")


    KpR_SOC <-c()
    KpR_SOC_var <-c()
    variogram <- autofitVariogram(SOC_target~1,training_data.sp)
    for (j in 1:nrow(training_data)){
      OK_KpR_SOC <- krige(SOC_target~1, training_data.sp[-j,], training_data.sp[j,], model = variogram$var_model)
      KpR_SOC<-c(KpR_SOC, OK_KpR_SOC$var1.pred)
      KpR_SOC_var<-c(KpR_SOC_var, OK_KpR_SOC$var1.var)
    }

    KpR_Clay <-c()
    KpR_Clay_var <-c()
    variogram <- autofitVariogram(Clay_target~1,training_data.sp)
    for (j in 1:nrow(training_data)){
      OK_KpR_Clay <- krige(Clay_target~1, training_data.sp[-j,], training_data.sp[j,], model = variogram$var_model)
      KpR_Clay<-c(KpR_Clay, OK_KpR_Clay$var1.pred)
      KpR_Clay_var<-c(KpR_Clay_var, OK_KpR_Clay$var1.var)
    }

    KpR_pH <-c()
    KpR_pH_var <-c()
    variogram <- autofitVariogram(pH_target~1,training_data.sp)
    for (j in 1:nrow(training_data)){
      OK_KpR_pH <- krige(pH_target~1, training_data.sp[-j,], training_data.sp[j,], model = variogram$var_model)
      KpR_pH<-c(KpR_pH, OK_KpR_pH$var1.pred)
      KpR_pH_var<-c(KpR_pH_var, OK_KpR_pH$var1.var)
    }


    training_data_KpR_TSP <- cbind(training_data, data.frame("SOC_feature"=KpR_SOC,"SOC_krig_var"=KpR_SOC_var,
                                                             "Clay_feature"=KpR_Clay, "Clay_krig_var"=KpR_Clay_var,
                                                             "pH_feature"=KpR_pH,"pH_krig_var"=KpR_pH_var))

    OK_KpR_SOC_test <- krige(SOC_target~1, training_data.sp, test_data.sp, model = variogram$var_model)
    OK_KpR_pH_test <- krige(pH_target~1, training_data.sp, test_data.sp, model = variogram$var_model)
    OK_KpR_Clay_test <- krige(Clay_target~1, training_data.sp, test_data.sp, model = variogram$var_model)

    test_data_KpR_TSP<- cbind(test_data, data.frame("SOC_feature"=OK_KpR_SOC_test$var1.pred,"SOC_krig_var"=OK_KpR_SOC_test$var1.var,
                                                    "Clay_feature"=OK_KpR_Clay_test$var1.pred, "Clay_krig_var"=OK_KpR_Clay_test$var1.var,
                                                    "pH_feature"=OK_KpR_pH_test$var1.pred,"pH_krig_var"=OK_KpR_pH_test$var1.var))

    list_of_training_data[[i]] <- training_data_KpR_TSP
    list_of_test_data[[i]] <- test_data_KpR_TSP
  }
  return(list(training = list_of_training_data, test = list_of_test_data))
}



# Load G.150
G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_folds <- G.150$Folds

G.150_KpR_datasets <- KpR_dataset_lists(G.150_dataset_coordinates, G.150_folds, 32722)
G.150_KpR_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/G.150_data/KpR/training_data/training_data_G.150_KpR", i, ".csv")
  filename_test <- paste0("Dataset_for_python/G.150_data/KpR/test_data/test_data_G.150_KpR", i, ".csv")

  write.csv(G.150_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(G.150_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


# Load BB.72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds

BB.72_KpR_datasets <- KpR_dataset_lists(BB.72_dataset_coordinates, BB.72_folds, 25833)
BB.72_KpR_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/BB.72_data/KpR/training_data/training_data_BB.72_KpR", i, ".csv")
  filename_test <- paste0("Dataset_for_python/BB.72_data/KpR/test_data/test_data_BB.72_KpR", i, ".csv")

  write.csv(BB.72_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(BB.72_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
}



# Load BB.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds

BB.250_KpR_datasets <- KpR_dataset_lists(BB.250_dataset_coordinates, BB.250_folds, 25833)
BB.250_KpR_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/BB.250_data/KpR/training_data/training_data_BB.250_KpR", i, ".csv")
  filename_test <- paste0("Dataset_for_python/BB.250_data/KpR/test_data/test_data_BB.250_KpR", i, ".csv")

  write.csv(BB.250_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(BB.250_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


# Load MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds

MG.112_KpR_datasets <- KpR_dataset_lists(MG.112_dataset_coordinates, MG.112_folds, 32721)
MG.112_KpR_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/MG.112_data/KpR/training_data/training_data_MG.112_KpR", i, ".csv")
  filename_test <- paste0("Dataset_for_python/MG.112_data/KpR/test_data/test_data_MG.112_KpR", i, ".csv")

  write.csv(MG.112_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(MG.112_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
}




#
# # Load SA.112
# SA.112_dataset <-SA.112$Dataset
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112_dataset,SA.112_coordinates)
# SA.112_folds <- SA.112$Folds
#
#
#
# SA.112_KpR_datasets <- KpR_dataset_lists(SA.112_dataset_coordinates, SA.112_folds, 32633)
# SA.112_KpR_datasets
#
#
# for (i in 1:10) {
#   filename_train <- paste0("Dataset_for_python/SA.112_data/KpR/training_data/training_data_SA.112_KpR", i, ".csv")
#   filename_test <- paste0("Dataset_for_python/SA.112_data/KpR/test_data/test_data_SA.112_KpR", i, ".csv")
#
#   write.csv(SA.112_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
#   write.csv(SA.112_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
# }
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
#
# RP.62_KpR_datasets <- KpR_dataset_lists(RP.62_dataset_coordinates, RP.62_folds, 32632)
# RP.62_KpR_datasets
#
#
# for (i in 1:10) {
#   filename_train <- paste0("Dataset_for_python/RP.62_data/KpR/training_data/training_data_RP.62_KpR", i, ".csv")
#   filename_test <- paste0("Dataset_for_python/RP.62_data/KpR/test_data/test_data_RP.62_KpR", i, ".csv")
#
#   write.csv(RP.62_KpR_datasets$training[[i]], file = filename_train, row.names = FALSE)
#   write.csv(RP.62_KpR_datasets$test[[i]], file = filename_test, row.names = FALSE)
# }
#
#
#
