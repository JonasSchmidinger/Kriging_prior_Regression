library(automap)
library(sf)
library(sp)
library(randomForest)
library(ggplot2)
library(gstat)

R2 <- function(y, y_hat) {
  1 - sum((y - y_hat)^2) / sum((y - mean(y))^2)
}

Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.72/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.72/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}



y_pred<- read.csv("Results/BB.72/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/BB.72/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/BB.72/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.72/Vanilla/SOC_test.csv", header=TRUE)

R2(y_test$SOC_target,LOO_RK_pred)








Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.72/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.72/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)

}



y_pred<- read.csv("Results/BB.72/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/BB.72/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/BB.72/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.72/Vanilla/Clay_test.csv", header=TRUE)

R2(y_test$Clay_target,LOO_RK_pred)

















Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.72/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.72/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)

}



y_pred<- read.csv("Results/BB.72/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/BB.72/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/BB.72/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.72/Vanilla/pH_test.csv", header=TRUE)

R2(y_test$pH_target,LOO_RK_pred)








Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.250/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.250/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)

}



y_pred<- read.csv("Results/BB.250/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/BB.250/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/BB.250/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.250/Vanilla/SOC_test.csv", header=TRUE)

R2(y_test$SOC_target,LOO_RK_pred)








Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.250/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.250/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)

}



y_pred<- read.csv("Results/BB.250/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/BB.250/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/BB.250/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.250/Vanilla/Clay_test.csv", header=TRUE)

R2(y_test$Clay_target,LOO_RK_pred)

















Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/BB.250/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/BB.250/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_25833","y_25833")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 25833
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)

}



y_pred<- read.csv("Results/BB.250/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                          LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/BB.250/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/BB.250/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/BB.250/Vanilla/pH_test.csv", header=TRUE)

R2(y_test$pH_target,LOO_RK_pred)












Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/MG.112/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/MG.112/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32721","y_32721")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32721
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)

}



y_pred<- read.csv("Results/MG.112/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/MG.112/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/MG.112/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/MG.112/Vanilla/SOC_test.csv", header=TRUE)

R2(y_test$SOC_target,LOO_RK_pred)








Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/MG.112/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/MG.112/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32721","y_32721")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32721
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)

}



y_pred<- read.csv("Results/MG.112/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/MG.112/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/MG.112/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/MG.112/Vanilla/Clay_test.csv", header=TRUE)

R2(y_test$Clay_target,LOO_RK_pred)

















Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/MG.112/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/MG.112/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32721","y_32721")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32721
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)

}



y_pred<- read.csv("Results/MG.112/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                          LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/MG.112/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/MG.112/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/MG.112/Vanilla/pH_test.csv", header=TRUE)

R2(y_test$pH_target,LOO_RK_pred)















Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/G.150/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/G.150/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32722","y_32722")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32722
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)

}



y_pred<- read.csv("Results/G.150/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/G.150/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/G.150/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/G.150/Vanilla/SOC_test.csv", header=TRUE)

R2(y_test$SOC_target,LOO_RK_pred)








Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/G.150/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/G.150/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32722","y_32722")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32722
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)

}



y_pred<- read.csv("Results/G.150/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/G.150/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/G.150/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/G.150/Vanilla/Clay_test.csv", header=TRUE)

R2(y_test$Clay_target,LOO_RK_pred)

















Residuals_for_test <- c()
Residuals_var_for_test <- c()

for (i in 1:10){
  LOO_pred <-read.csv(paste("Results/G.150/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
  LOO_test <- read.csv(paste("Results/G.150/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)

  LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
  LOO_TabPFN_residuals


  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  coordinates <- train_dataset[c("x_32722","y_32722")]
  LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32722
  LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)

}



y_pred<- read.csv("Results/G.150/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                          LOO_RK_pred, Residuals_var_for_test)))

colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/G.150/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/G.150/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)




y_test <- read.csv("Results/G.150/Vanilla/pH_test.csv", header=TRUE)

R2(y_test$pH_target,LOO_RK_pred)

















#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/RP.62/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/RP.62/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32632
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/RP.62/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test
#
# quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_SOC, file="Results/RP.62/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/RP.62/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/RP.62/Vanilla/SOC_test.csv", header=TRUE)
#
# R2(y_test$SOC_target,LOO_RK_pred)
#
#
#
#
#
#
#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/RP.62/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/RP.62/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32632
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/RP.62/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test
#
# quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                             LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_Clay, file="Results/RP.62/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/RP.62/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/RP.62/Vanilla/Clay_test.csv", header=TRUE)
#
# R2(y_test$Clay_target,LOO_RK_pred)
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
#
#
#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/RP.62/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/RP.62/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32632
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/RP.62/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test
#
# quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                           LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_pH, file="Results/RP.62/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/RP.62/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/RP.62/Vanilla/pH_test.csv", header=TRUE)
#
# R2(y_test$pH_target,LOO_RK_pred)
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
#
#
#
#
#
#
#
#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/SA.112/LOO_RK/SOC_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/SA.112/LOO_RK/SOC_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$SOC_target - LOO_pred$SOC_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=LOO_TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32633
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/SA.112/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$SOC_pred+Residuals_for_test
#
# quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_SOC, file="Results/SA.112/LOO_RK/SOC_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("SOC_pred"=y_pred$SOC_pred+Residuals_for_test), file="Results/SA.112/LOO_RK/SOC_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/SA.112/Vanilla/SOC_test.csv", header=TRUE)
#
# R2(y_test$SOC_target,LOO_RK_pred)
#
#
#
#
#
#
#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/SA.112/LOO_RK/Clay_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/SA.112/LOO_RK/Clay_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$Clay_target - LOO_pred$Clay_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=LOO_TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32633
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/SA.112/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$Clay_pred+Residuals_for_test
#
# quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                             LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_Clay, file="Results/SA.112/LOO_RK/Clay_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("Clay_pred"=y_pred$Clay_pred+Residuals_for_test), file="Results/SA.112/LOO_RK/Clay_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/SA.112/Vanilla/Clay_test.csv", header=TRUE)
#
# R2(y_test$Clay_target,LOO_RK_pred)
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
#
#
#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
# for (i in 1:10){
#   LOO_pred <-read.csv(paste("Results/SA.112/LOO_RK/pH_predictions_vanilla",i,".csv", sep=""), header=TRUE)
#   LOO_test <- read.csv(paste("Results/SA.112/LOO_RK/pH_test",i,".csv", sep=""), header=TRUE)
#
#   LOO_TabPFN_residuals <- LOO_test$pH_target - LOO_pred$pH_pred
#   LOO_TabPFN_residuals
#
#
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   LOO_TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=LOO_TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   LOO_TabPFN_residuals_coordinates.sf <- st_as_sf(LOO_TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(LOO_TabPFN_residuals_coordinates.sf) <- 32633
#   LOO_TabPFN_residuals_coordinates.sp <- as(LOO_TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=LOO_TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
#
# }
#
#
#
# y_pred<- read.csv("Results/SA.112/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
# LOO_RK_pred <- y_pred$pH_pred+Residuals_for_test
#
# quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                           LOO_RK_pred, Residuals_var_for_test)))
#
# colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_pH, file="Results/SA.112/LOO_RK/pH_predictions_quantile_LOO_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("pH_pred"=y_pred$pH_pred+Residuals_for_test), file="Results/SA.112/LOO_RK/pH_predictions_LOO_RK.csv", row.names=FALSE)
#
#
#
#
# y_test <- read.csv("Results/SA.112/Vanilla/pH_test.csv", header=TRUE)
#
# R2(y_test$pH_target,LOO_RK_pred)
