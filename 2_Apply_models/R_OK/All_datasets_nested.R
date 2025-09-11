library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)

# Function for R2 formula
R2 <- function(y, y_hat) {
  1 - sum((y - y_hat)^2) / sum((y - mean(y))^2)
}


set.seed(2013)

# Load BB.250
for(i in 1:10){
  predicted_OK_values_SOC <- c()
  observed_OK_values_SOC <- c()

  predicted_OK_values_Clay <- c()
  observed_OK_values_Clay <- c()

  predicted_OK_values_pH <- c()
  observed_OK_values_pH <- c()


  for(l in 1:3){
    nested_train <- read.csv(paste0("Dataset_for_python/BB.250_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_BB.250_vanilla", l, ".csv"))
    nested_test <- read.csv(paste0("Dataset_for_python/BB.250_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_BB.250_vanilla", l, ".csv"))

    nested_train.sf <- st_as_sf(nested_train, coords = c("x_25833", "y_25833"))
    nested_test.sf <- st_as_sf(nested_test, coords = c("x_25833", "y_25833"))
    st_crs(nested_train.sf) <- 25833
    st_crs(nested_test.sf) <- 25833

    OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
    observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)


    OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
    observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)

    OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
    observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
  }
  write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/BB.250/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/BB.250/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/BB.250/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)

  write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/BB.250/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/BB.250/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/BB.250/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
}



# Load BB.72
for(i in 1:10){
  predicted_OK_values_SOC <- c()
  observed_OK_values_SOC <- c()

  predicted_OK_values_Clay <- c()
  observed_OK_values_Clay <- c()

  predicted_OK_values_pH <- c()
  observed_OK_values_pH <- c()


  for(l in 1:3){
    nested_train <- read.csv(paste0("Dataset_for_python/BB.72_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_BB.72_vanilla", l, ".csv"))
    nested_test <- read.csv(paste0("Dataset_for_python/BB.72_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_BB.72_vanilla", l, ".csv"))

    nested_train.sf <- st_as_sf(nested_train, coords = c("x_25833", "y_25833"))
    nested_test.sf <- st_as_sf(nested_test, coords = c("x_25833", "y_25833"))
    st_crs(nested_train.sf) <- 25833
    st_crs(nested_test.sf) <- 25833

    OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
    observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)


    OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
    observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)

    OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
    observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
  }
  write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/BB.72/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/BB.72/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/BB.72/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)

  write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/BB.72/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/BB.72/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/BB.72/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
}



# Load G.150
for(i in 1:10){
  predicted_OK_values_SOC <- c()
  observed_OK_values_SOC <- c()

  predicted_OK_values_Clay <- c()
  observed_OK_values_Clay <- c()

  predicted_OK_values_pH <- c()
  observed_OK_values_pH <- c()


  for(l in 1:3){
    nested_train <- read.csv(paste0("Dataset_for_python/G.150_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_G.150_vanilla", l, ".csv"))
    nested_test <- read.csv(paste0("Dataset_for_python/G.150_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_G.150_vanilla", l, ".csv"))

    nested_train.sf <- st_as_sf(nested_train, coords = c("x_32722", "y_32722"))
    nested_test.sf <- st_as_sf(nested_test, coords = c("x_32722", "y_32722"))
    st_crs(nested_train.sf) <- 32722
    st_crs(nested_test.sf) <- 32722

    OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
    observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)


    OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
    observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)

    OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
    observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
  }
  write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/G.150/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/G.150/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/G.150/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)

  write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/G.150/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/G.150/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/G.150/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
}







# Load MG.112
for(i in 1:10){
  predicted_OK_values_SOC <- c()
  observed_OK_values_SOC <- c()

  predicted_OK_values_Clay <- c()
  observed_OK_values_Clay <- c()

  predicted_OK_values_pH <- c()
  observed_OK_values_pH <- c()


  for(l in 1:3){
    nested_train <- read.csv(paste0("Dataset_for_python/MG.112_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_MG.112_vanilla", l, ".csv"))
    nested_test <- read.csv(paste0("Dataset_for_python/MG.112_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_MG.112_vanilla", l, ".csv"))

    nested_train.sf <- st_as_sf(nested_train, coords = c("x_32721", "y_32721"))
    nested_test.sf <- st_as_sf(nested_test, coords = c("x_32721", "y_32721"))
    st_crs(nested_train.sf) <- 32721
    st_crs(nested_test.sf) <- 32721

    OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
    observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)


    OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
    observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)

    OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
    predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
    observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
  }
  write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/MG.112/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/MG.112/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/MG.112/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)

  write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/MG.112/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/MG.112/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/MG.112/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
}



#
# # Load SA.112
# for(i in 1:10){
#   predicted_OK_values_SOC <- c()
#   observed_OK_values_SOC <- c()
#
#   predicted_OK_values_Clay <- c()
#   observed_OK_values_Clay <- c()
#
#   predicted_OK_values_pH <- c()
#   observed_OK_values_pH <- c()
#
#
#   for(l in 1:3){
#     nested_train <- read.csv(paste0("Dataset_for_python/SA.112_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_SA.112_vanilla", l, ".csv"))
#     nested_test <- read.csv(paste0("Dataset_for_python/SA.112_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_SA.112_vanilla", l, ".csv"))
#
#     nested_train.sf <- st_as_sf(nested_train, coords = c("x_32633", "y_32633"))
#     nested_test.sf <- st_as_sf(nested_test, coords = c("x_32633", "y_32633"))
#     st_crs(nested_train.sf) <- 32633
#     st_crs(nested_test.sf) <- 32633
#
#     OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
#     observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)
#
#
#     OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
#     observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)
#
#     OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
#     observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
#   }
#   write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/SA.112/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/SA.112/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/SA.112/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)
#
#   write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/SA.112/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/SA.112/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/SA.112/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
# }
#
#
#
#
# # Load RP.62
# for(i in 1:10){
#   predicted_OK_values_SOC <- c()
#   observed_OK_values_SOC <- c()
#
#   predicted_OK_values_Clay <- c()
#   observed_OK_values_Clay <- c()
#
#   predicted_OK_values_pH <- c()
#   observed_OK_values_pH <- c()
#
#
#   for(l in 1:3){
#     nested_train <- read.csv(paste0("Dataset_for_python/RP.62_data/Vanilla/training_data/Nested/Fold",i,"/nested_training_data_RP.62_vanilla", l, ".csv"))
#     nested_test <- read.csv(paste0("Dataset_for_python/RP.62_data/Vanilla/test_data/Nested/Fold",i,"/nested_test_data_RP.62_vanilla", l, ".csv"))
#
#     nested_train.sf <- st_as_sf(nested_train, coords = c("x_32632", "y_32632"))
#     nested_test.sf <- st_as_sf(nested_test, coords = c("x_32632", "y_32632"))
#     st_crs(nested_train.sf) <- 32632
#     st_crs(nested_test.sf) <- 32632
#
#     OK_SOC = autoKrige(SOC_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
#     observed_OK_values_SOC <- c(observed_OK_values_SOC, nested_test$SOC_target)
#
#
#     OK_pH = autoKrige(pH_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
#     observed_OK_values_pH <- c(observed_OK_values_pH, nested_test$pH_target)
#
#     OK_Clay = autoKrige(Clay_target~1, input_data=nested_train.sf, new_data=nested_test.sf)
#     predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
#     observed_OK_values_Clay <- c(observed_OK_values_Clay, nested_test$Clay_target)
#   }
#   write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file=paste0("Results/RP.62/OK/Nested/SOC_predictions_OK_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file=paste0("Results/RP.62/OK/Nested/Clay_predictions_OK_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file=paste0("Results/RP.62/OK/Nested/pH_predictions_OK_",i,".csv"), row.names=FALSE)
#
#   write.csv(data.frame("SOC_target"=  observed_OK_values_SOC ), file=paste0("Results/RP.62/OK/Nested/SOC_test_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_target"=  observed_OK_values_Clay ), file=paste0("Results/RP.62/OK/Nested/Clay_test_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_target"=  observed_OK_values_pH), file=paste0("Results/RP.62/OK/Nested/pH_test_",i,".csv"), row.names=FALSE)
# }
#
#
#
