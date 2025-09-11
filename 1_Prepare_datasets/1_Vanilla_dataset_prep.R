# In this dataset we prepare the vanilla datasets for the CV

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




set.seed(2013)

# Load G.150
G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_folds <- G.150$Folds


for(i in 1:max(G.150_folds)){
  training_data <- G.150_dataset_coordinates[G.150_folds != i,]
  test_data <- G.150_dataset_coordinates[G.150_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla", i, ".csv") , row.names = FALSE)
}


# Load BB.72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds


for(i in 1:max(BB.72_folds)){
  training_data <- BB.72_dataset_coordinates[BB.72_folds != i,]
  test_data <- BB.72_dataset_coordinates[BB.72_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA

  write.csv(training_data, file = paste0("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla", i, ".csv") , row.names = FALSE)
}



# Load BB.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds


for(i in 1:max(BB.250_folds)){
  training_data <- BB.250_dataset_coordinates[BB.250_folds != i,]
  test_data <- BB.250_dataset_coordinates[BB.250_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA


  write.csv(training_data, file = paste0("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla", i, ".csv") , row.names = FALSE)
}



# Load MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds


for(i in 1:max(MG.112_folds)){
  training_data <- MG.112_dataset_coordinates[MG.112_folds != i,]
  test_data <- MG.112_dataset_coordinates[MG.112_folds == i,]

  PCA_wl_result <- PCA_wl(training_data, test_data)
  training_data <- PCA_wl_result$training_dataset_PCA
  test_data <- PCA_wl_result$test_dataset_PCA


  write.csv(training_data, file = paste0("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla", i, ".csv") , row.names = FALSE)
  write.csv(test_data, file = paste0("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla", i, ".csv") , row.names = FALSE)
}







#
# # Load SA.112
# SA.112_dataset <-SA.112$Dataset
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112_dataset,SA.112_coordinates)
# SA.112_folds <- SA.112$Folds
#
# for(i in 1:max(SA.112_folds)){
#   training_data <- SA.112_dataset_coordinates[SA.112_folds != i,]
#   test_data <- SA.112_dataset_coordinates[SA.112_folds == i,]
#
#   PCA_wl_result <- PCA_wl(training_data, test_data)
#   training_data <- PCA_wl_result$training_dataset_PCA
#   test_data <- PCA_wl_result$test_dataset_PCA
#
#
#   write.csv(training_data, file = paste0("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla", i, ".csv") , row.names = FALSE)
#   write.csv(test_data, file = paste0("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla", i, ".csv") , row.names = FALSE)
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
# for(i in 1:max(RP.62_folds)){
#   training_data <- RP.62_dataset_coordinates[RP.62_folds != i,]
#   test_data <- RP.62_dataset_coordinates[RP.62_folds == i,]
#
#   PCA_wl_result <- PCA_wl(training_data, test_data)
#   training_data <- PCA_wl_result$training_dataset_PCA
#   test_data <- PCA_wl_result$test_dataset_PCA
#
#
#   write.csv(training_data, file = paste0("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla", i, ".csv") , row.names = FALSE)
#   write.csv(test_data, file = paste0("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla", i, ".csv") , row.names = FALSE)
# }
#
