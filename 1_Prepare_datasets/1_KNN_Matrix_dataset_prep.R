# In this dataset we prepare KNN Matrix

library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)
library(dplyr)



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



#KNN Matrix framework
KNN_Matrix_dataset_lists <- function(dataset_input,fold_input,coordinates_crs,KNN_k){
  list_of_training_data <- list()
  list_of_test_data <- list()

  for(i in 1:max(fold_input)){
    training_data <- dataset_input[fold_input != i,]
    test_data <- dataset_input[fold_input == i,]

    #if wl do PCA
    PCA_wl_results <- PCA_wl(training_data,test_data)
    training_data <- PCA_wl_results$training_dataset_PCA
    test_data <- PCA_wl_results$test_dataset_PCA


    x_col <- paste0("x_", coordinates_crs)
    y_col <- paste0("y_", coordinates_crs)

    # Convert the coordinates to sf objects
    training_data.sf <- st_as_sf(training_data, coords = c(x_col, y_col), crs = coordinates_crs)
    test_data.sf <- st_as_sf(test_data, coords = c(x_col, y_col), crs = coordinates_crs)

    # Create empty data frames to store the results
    rbind_df_training <- data.frame()
    rbind_df_test <- data.frame()


    for (j in 1:nrow(training_data)){
      distance_matrix_training <- st_distance(training_data.sf[j, ], training_data.sf)
      distances_training <- as.numeric(distance_matrix_training)
      nearest_indices_training <- order(distances_training)[2:(max(KNN_k)+1)]
      nearest_distances_training <- distances_training[nearest_indices_training]
      nearest_observation_values_training <- training_data[1:3][nearest_indices_training,]

      row_list <- lapply(1:max(KNN_k), function(k) {
        setNames(
          list(
            nearest_distances_training[k],
            nearest_observation_values_training[k, 1],
            nearest_observation_values_training[k, 2],
            nearest_observation_values_training[k, 3]
          ),
          paste0(c("KNN_Distance_", "KNN_SOC_", "KNN_pH_", "KNN_Clay_"), k)
        )
      })

      KNN_Matrix_training_df <- as.data.frame(as.list(do.call(c, row_list)))
      rbind_df_training <- rbind(rbind_df_training, KNN_Matrix_training_df)
    }


    for (j in 1:nrow(test_data)){
      distance_matrix_test <- st_distance(test_data.sf[j, ], training_data.sf)
      distances_test <- as.numeric(distance_matrix_test)
      nearest_indices_test <- order(distances_test)[1:max(KNN_k)]
      nearest_distances_test <- distances_test[nearest_indices_test]
      nearest_observation_values_test <- training_data[1:3][nearest_indices_test,]

      row_list <- lapply(1:max(KNN_k), function(k) {
        setNames(
          list(
            nearest_distances_test[k],
            nearest_observation_values_test[k, 1],
            nearest_observation_values_test[k, 2],
            nearest_observation_values_test[k, 3]
          ),
          paste0(c("KNN_Distance_", "KNN_SOC_", "KNN_pH_", "KNN_Clay_"), k)
        )
      })

      KNN_Matrix_test_df <- as.data.frame(as.list(do.call(c, row_list)))
      rbind_df_test <- rbind(rbind_df_test, KNN_Matrix_test_df)
    }

    list_of_training_data[[i]] <- cbind(training_data, rbind_df_training)
    list_of_test_data[[i]] <- cbind(test_data, rbind_df_test)
  }

  return(list(training = list_of_training_data, test = list_of_test_data))
}











# Load G.150
G.150_dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
G.150_folds <- G.150$Folds

G.150_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(G.150_dataset_coordinates, G.150_folds, 32722, c(2,4,6,8,10)) #just inputted as the whole k vector but just using the max would have been enough.


G.150_KNN_Matrix_datasets

for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/G.150_data/KNN_Matrix/training_data/training_data_G.150_KNN_Matrix", i, ".csv")
  filename_test <- paste0("Dataset_for_python/G.150_data/KNN_Matrix/test_data/test_data_G.150_KNN_Matrix", i, ".csv")

  write.csv(G.150_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(G.150_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


for (i in 1:10) {
  G.150_dataset_coordinates_nested <- G.150_dataset_coordinates[G.150_folds != i,]
  G.150_nested_folds<- read.csv(paste0("Dataset_for_python/G.150_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
  G.150_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(G.150_dataset_coordinates_nested, G.150_nested_folds, 32722, c(2,4,6,8,10))


  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/G.150_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_G.150_KNN_Matrix", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/G.150_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_G.150_KNN_Matrix", l, ".csv")


    write.csv(G.150_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
    write.csv(G.150_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
  }
}









# Load BB.72
BB.72_dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
BB.72_folds <- BB.72$Folds


BB.72_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(BB.72_dataset_coordinates, BB.72_folds, 25833, c(2,4,6,8,10))
BB.72_KNN_Matrix_datasets$test


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/BB.72_data/KNN_Matrix/training_data/training_data_BB.72_KNN_Matrix", i, ".csv")
  filename_test <- paste0("Dataset_for_python/BB.72_data/KNN_Matrix/test_data/test_data_BB.72_KNN_Matrix", i, ".csv")

  write.csv(BB.72_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(BB.72_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


for (i in 1:10) {
  BB.72_dataset_coordinates_nested <- BB.72_dataset_coordinates[BB.72_folds != i,]
  BB.72_nested_folds<- read.csv(paste0("Dataset_for_python/BB.72_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
  BB.72_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(BB.72_dataset_coordinates_nested, BB.72_nested_folds, 25833, c(2,4,6,8,10))


  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/BB.72_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_BB.72_KNN_Matrix", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/BB.72_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_BB.72_KNN_Matrix", l, ".csv")


    write.csv(BB.72_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
    write.csv(BB.72_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
  }
}



# Load BB.250
BB.250_dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
BB.250_folds <- BB.250$Folds


BB.250_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(BB.250_dataset_coordinates, BB.250_folds, 25833, c(2,4,6,8,10))
BB.250_KNN_Matrix_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/BB.250_data/KNN_Matrix/training_data/training_data_BB.250_KNN_Matrix", i, ".csv")
  filename_test <- paste0("Dataset_for_python/BB.250_data/KNN_Matrix/test_data/test_data_BB.250_KNN_Matrix", i, ".csv")

  write.csv(BB.250_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(BB.250_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


for (i in 1:10) {
  BB.250_dataset_coordinates_nested <- BB.250_dataset_coordinates[BB.250_folds != i,]
  BB.250_nested_folds<- read.csv(paste0("Dataset_for_python/BB.250_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
  BB.250_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(BB.250_dataset_coordinates_nested, BB.250_nested_folds, 25833, c(2,4,6,8,10))


  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/BB.250_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_BB.250_KNN_Matrix", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/BB.250_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_BB.250_KNN_Matrix", l, ".csv")


    write.csv(BB.250_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
    write.csv(BB.250_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
  }
}






# Load MG.112
MG.112_dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
MG.112_folds <- MG.112$Folds



MG.112_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(MG.112_dataset_coordinates, MG.112_folds, 32721, c(2,4,6,8,10))
MG.112_KNN_Matrix_datasets


for (i in 1:10) {
  filename_train <- paste0("Dataset_for_python/MG.112_data/KNN_Matrix/training_data/training_data_MG.112_KNN_Matrix", i, ".csv")
  filename_test <- paste0("Dataset_for_python/MG.112_data/KNN_Matrix/test_data/test_data_MG.112_KNN_Matrix", i, ".csv")

  write.csv(MG.112_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
  write.csv(MG.112_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
}


for (i in 1:10) {
  MG.112_dataset_coordinates_nested <- MG.112_dataset_coordinates[MG.112_folds != i,]
  MG.112_nested_folds<- read.csv(paste0("Dataset_for_python/MG.112_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
  MG.112_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(MG.112_dataset_coordinates_nested, MG.112_nested_folds, 32721, c(2,4,6,8,10))


  for (l in 1:3) {
    filename_train_nested <- paste0("Dataset_for_python/MG.112_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_MG.112_KNN_Matrix", l, ".csv")
    filename_test_nested <- paste0("Dataset_for_python/MG.112_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_MG.112_KNN_Matrix", l, ".csv")


    write.csv(MG.112_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
    write.csv(MG.112_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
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
#
# SA.112_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(SA.112_dataset_coordinates, SA.112_folds, 32633, c(2,4,6,8,10))
# SA.112_KNN_Matrix_datasets
#
#
# for (i in 1:10) {
#   filename_train <- paste0("Dataset_for_python/SA.112_data/KNN_Matrix/training_data/training_data_SA.112_KNN_Matrix", i, ".csv")
#   filename_test <- paste0("Dataset_for_python/SA.112_data/KNN_Matrix/test_data/test_data_SA.112_KNN_Matrix", i, ".csv")
#
#   write.csv(SA.112_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
#   write.csv(SA.112_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
# }
#
#
# #nested CV
#
# for (i in 1:10) {
#   SA.112_dataset_coordinates_nested <- SA.112_dataset_coordinates[SA.112_folds != i,]
#   SA.112_nested_folds<- read.csv(paste0("Dataset_for_python/SA.112_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
#   SA.112_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(SA.112_dataset_coordinates_nested, SA.112_nested_folds, 32633, c(2,4,6,8,10))
#
#
#   for (l in 1:3) {
#     filename_train_nested <- paste0("Dataset_for_python/SA.112_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_SA.112_KNN_Matrix", l, ".csv")
#     filename_test_nested <- paste0("Dataset_for_python/SA.112_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_SA.112_KNN_Matrix", l, ".csv")
#
#
#     write.csv(SA.112_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
#     write.csv(SA.112_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
#   }
# }
#
#
#
#
#
#
#
#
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
# RP.62_KNN_Matrix_datasets <- KNN_Matrix_dataset_lists(RP.62_dataset_coordinates, RP.62_folds, 32632, c(2,4,6,8,10))
# RP.62_KNN_Matrix_datasets
#
#
# for (i in 1:10) {
#   filename_train <- paste0("Dataset_for_python/RP.62_data/KNN_Matrix/training_data/training_data_RP.62_KNN_Matrix", i, ".csv")
#   filename_test <- paste0("Dataset_for_python/RP.62_data/KNN_Matrix/test_data/test_data_RP.62_KNN_Matrix", i, ".csv")
#
#   write.csv(RP.62_KNN_Matrix_datasets$training[[i]], file = filename_train, row.names = FALSE)
#   write.csv(RP.62_KNN_Matrix_datasets$test[[i]], file = filename_test, row.names = FALSE)
# }
#
#
# #nested CV
#
# for (i in 1:10) {
#   RP.62_dataset_coordinates_nested <- RP.62_dataset_coordinates[RP.62_folds != i,]
#   RP.62_nested_folds<- read.csv(paste0("Dataset_for_python/RP.62_data/Folds_nested_3_fold_CV/",i,"_folds.csv"))
#   RP.62_KNN_Matrix_datasets_nested <- KNN_Matrix_dataset_lists(RP.62_dataset_coordinates_nested, RP.62_nested_folds, 32632, c(2,4,6,8,10))
#
#
#   for (l in 1:3) {
#     filename_train_nested <- paste0("Dataset_for_python/RP.62_data/KNN_Matrix/training_data/Nested/Fold",i,"/nested_training_data_RP.62_KNN_Matrix", l, ".csv")
#     filename_test_nested <- paste0("Dataset_for_python/RP.62_data/KNN_Matrix/test_data/Nested/Fold",i,"/nested_test_data_RP.62_KNN_Matrix", l, ".csv")
#
#
#     write.csv(RP.62_KNN_Matrix_datasets_nested$training[[l]], file = filename_train_nested, row.names = FALSE)
#     write.csv(RP.62_KNN_Matrix_datasets_nested$test[[l]], file = filename_test_nested, row.names = FALSE)
#   }
# }
#
