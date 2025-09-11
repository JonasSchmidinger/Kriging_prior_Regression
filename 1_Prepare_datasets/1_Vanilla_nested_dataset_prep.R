# In this dataset we prepare the vanilla datasets for the nested CV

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


for (i in 1:10) {
  G.150_dataset_coordinates_nested <- G.150_dataset_coordinates[G.150_folds != i,]
  G.150_nested_folds<- read.csv(paste0("Dataset_for_python/G.150_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))

  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/G.150_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_G.150_vanilla", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/G.150_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_G.150_vanilla", l, ".csv")

    G.150_PCA_list <- PCA_wl(G.150_dataset_coordinates_nested[G.150_nested_folds !=l,],
           G.150_dataset_coordinates_nested[G.150_nested_folds ==l,])

    write.csv(G.150_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
    write.csv(G.150_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
  }
}


# Load BB.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds

for (i in 1:10) {
  BB.250_dataset_coordinates_nested <- BB.250_dataset_coordinates[BB.250_folds != i,]
  BB.250_nested_folds<- read.csv(paste0("Dataset_for_python/BB.250_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))

  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/BB.250_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_BB.250_vanilla", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/BB.250_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_BB.250_vanilla", l, ".csv")

    BB.250_PCA_list <- PCA_wl(BB.250_dataset_coordinates_nested[BB.250_nested_folds !=l,],
                             BB.250_dataset_coordinates_nested[BB.250_nested_folds ==l,])

    write.csv(BB.250_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
    write.csv(BB.250_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
  }
}




# Load BB.72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds


for (i in 1:10) {
  BB.72_dataset_coordinates_nested <- BB.72_dataset_coordinates[BB.72_folds != i,]
  BB.72_nested_folds<- read.csv(paste0("Dataset_for_python/BB.72_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))

  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/BB.72_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_BB.72_vanilla", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/BB.72_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_BB.72_vanilla", l, ".csv")

    BB.72_PCA_list <- PCA_wl(BB.72_dataset_coordinates_nested[BB.72_nested_folds !=l,],
                              BB.72_dataset_coordinates_nested[BB.72_nested_folds ==l,])

    write.csv(BB.72_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
    write.csv(BB.72_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
  }
}





# Load MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds

for (i in 1:10) {
  MG.112_dataset_coordinates_nested <- MG.112_dataset_coordinates[MG.112_folds != i,]
  MG.112_nested_folds<- read.csv(paste0("Dataset_for_python/MG.112_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))

  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/MG.112_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_MG.112_vanilla", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/MG.112_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_MG.112_vanilla", l, ".csv")

    MG.112_PCA_list <- PCA_wl(MG.112_dataset_coordinates_nested[MG.112_nested_folds !=l,],
                              MG.112_dataset_coordinates_nested[MG.112_nested_folds ==l,])

    write.csv(MG.112_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
    write.csv(MG.112_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
  }
}





#
# # Load SA.112
# SA.112_dataset <-SA.112$Dataset
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# SA.112_dataset_coordinates <- cbind(SA.112_dataset,SA.112_coordinates)
# SA.112_folds <- SA.112$Folds
#
#
# for (i in 1:10) {
#   SA.112_dataset_coordinates_nested <- SA.112_dataset_coordinates[SA.112_folds != i,]
#   SA.112_nested_folds<- read.csv(paste0("Dataset_for_python/SA.112_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
#
#   for (l in 1:3) {
#     filename_train_nested <- paste0("Dataset_for_python/SA.112_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_SA.112_vanilla", l, ".csv")
#     filename_test_nested <- paste0("Dataset_for_python/SA.112_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_SA.112_vanilla", l, ".csv")
#
#     SA.112_PCA_list <- PCA_wl(SA.112_dataset_coordinates_nested[SA.112_nested_folds !=l,],
#                               SA.112_dataset_coordinates_nested[SA.112_nested_folds ==l,])
#
#     write.csv(SA.112_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
#     write.csv(SA.112_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
#   }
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
#
# for (i in 1:10) {
#   RP.62_dataset_coordinates_nested <- RP.62_dataset_coordinates[RP.62_folds != i,]
#   RP.62_nested_folds<- read.csv(paste0("Dataset_for_python/RP.62_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
#
#   for (l in 1:3) {
#     filename_train_nested <- paste0("Dataset_for_python/RP.62_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_RP.62_vanilla", l, ".csv")
#     filename_test_nested <- paste0("Dataset_for_python/RP.62_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_RP.62_vanilla", l, ".csv")
#
#     RP.62_PCA_list <- PCA_wl(RP.62_dataset_coordinates_nested[RP.62_nested_folds !=l,],
#                               RP.62_dataset_coordinates_nested[RP.62_nested_folds ==l,])
#
#     write.csv(RP.62_PCA_list$training_dataset_PCA, file = filename_train_nested, row.names = FALSE)
#     write.csv(RP.62_PCA_list$test_dataset_PCA, file = filename_test_nested, row.names = FALSE)
#   }
# }
#
