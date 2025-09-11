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
  train_pred <-read.csv(paste("Results/BB.72/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.72/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/BB.72/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=RK_pred), file="Results/BB.72/RK/SOC_predictions_RK.csv", row.names=FALSE)








Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/BB.72/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.72/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/BB.72/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=RK_pred), file="Results/BB.72/RK/Clay_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/BB.72/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.72_data/Vanilla/test_data/test_data_BB.72_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.72/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/BB.72/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=RK_pred), file="Results/BB.72/RK/pH_predictions_RK.csv", row.names=FALSE)
write.csv(data.frame("SOC_pred"=RK_pred), file="Results/BB.72/RK/SOC_predictions_RK.csv", row.names=FALSE)


















Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/BB.250/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.250/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/BB.250/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=RK_pred), file="Results/BB.250/RK/SOC_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/BB.250/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.250/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/BB.250/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=RK_pred), file="Results/BB.250/RK/Clay_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/BB.250/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/BB.250_data/Vanilla/test_data/test_data_BB.250_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred

  coordinates <- train_dataset[c("x_25833","y_25833")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_25833"=coordinates$x_25833, "y_25833"=coordinates$y_25833)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_25833", "y_25833"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 25833
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_25833", "y_25833"))
  st_crs(test_data.sf) <- 25833
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
}

y_pred<- read.csv("Results/BB.250/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/BB.250/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=RK_pred), file="Results/BB.250/RK/pH_predictions_RK.csv", row.names=FALSE)






























Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/G.150/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred

  coordinates <- train_dataset[c("x_32722","y_32722")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32722
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}

y_pred<- read.csv("Results/G.150/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/G.150/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=RK_pred), file="Results/G.150/RK/SOC_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/G.150/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred

  coordinates <- train_dataset[c("x_32722","y_32722")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32722
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
}

y_pred<- read.csv("Results/G.150/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/G.150/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=RK_pred), file="Results/G.150/RK/Clay_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/G.150/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/G.150_data/Vanilla/test_data/test_data_G.150_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred

  coordinates <- train_dataset[c("x_32722","y_32722")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_32722"=coordinates$x_32722, "y_32722"=coordinates$y_32722)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32722", "y_32722"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32722
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32722", "y_32722"))
  st_crs(test_data.sf) <- 32722
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
}

y_pred<- read.csv("Results/G.150/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/G.150/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=RK_pred), file="Results/G.150/RK/pH_predictions_RK.csv", row.names=FALSE)








Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/MG.112/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred

  coordinates <- train_dataset[c("x_32721","y_32721")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32721
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
}

y_pred<- read.csv("Results/MG.112/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$SOC_pred+Residuals_for_test

quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_SOC, file="Results/MG.112/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("SOC_pred"=RK_pred), file="Results/MG.112/RK/SOC_predictions_RK.csv", row.names=FALSE)









Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/MG.112/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred

  coordinates <- train_dataset[c("x_32721","y_32721")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32721
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
}

y_pred<- read.csv("Results/MG.112/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$Clay_pred+Residuals_for_test

quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_Clay, file="Results/MG.112/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("Clay_pred"=RK_pred), file="Results/MG.112/RK/Clay_predictions_RK.csv", row.names=FALSE)








Residuals_for_test <- c()
Residuals_var_for_test <- c()


for (i in 1:10){
  train_pred <-read.csv(paste("Results/MG.112/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
  train_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)
  test_dataset <- read.csv(paste("Dataset_for_python/MG.112_data/Vanilla/test_data/test_data_MG.112_vanilla",i,".csv", sep=""), header=TRUE)


  TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred

  coordinates <- train_dataset[c("x_32721","y_32721")]
  TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_32721"=coordinates$x_32721, "y_32721"=coordinates$y_32721)

  TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32721", "y_32721"))
  st_crs(TabPFN_residuals_coordinates.sf) <- 32721
  TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")

  test_data.sf <- st_as_sf(test_dataset, coords = c("x_32721", "y_32721"))
  st_crs(test_data.sf) <- 32721
  test_data.sp <- as(test_data.sf, "Spatial")
  OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)

  Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
  Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
}

y_pred<- read.csv("Results/MG.112/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
RK_pred <- y_pred$pH_pred+Residuals_for_test

quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           RK_pred, Residuals_var_for_test)))
colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_RK_pH, file="Results/MG.112/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)

# save .csv
write.csv(data.frame("pH_pred"=RK_pred), file="Results/MG.112/RK/pH_predictions_RK.csv", row.names=FALSE)
















#
#
# Residuals_for_test <- c()
# Residuals_var_for_test <- c()
#
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/SA.112/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32633
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/SA.112/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$SOC_pred+Residuals_for_test
#
# quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_SOC, file="Results/SA.112/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("SOC_pred"=RK_pred), file="Results/SA.112/RK/SOC_predictions_RK.csv", row.names=FALSE)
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
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/SA.112/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32633
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/SA.112/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$Clay_pred+Residuals_for_test
#
# quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_Clay, file="Results/SA.112/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("Clay_pred"=RK_pred), file="Results/SA.112/RK/Clay_predictions_RK.csv", row.names=FALSE)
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
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/SA.112/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred
#
#   coordinates <- train_dataset[c("x_32633","y_32633")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_32633"=coordinates$x_32633, "y_32633"=coordinates$y_32633)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32633", "y_32633"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32633
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32633", "y_32633"))
#   st_crs(test_data.sf) <- 32633
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/SA.112/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$pH_pred+Residuals_for_test
#
# quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_pH, file="Results/SA.112/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("pH_pred"=RK_pred), file="Results/SA.112/RK/pH_predictions_RK.csv", row.names=FALSE)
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
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/RP.62/RK/SOC_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$SOC_target - train_pred$SOC_pred
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_SOC_residuals"=TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32632
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_SOC = autoKrige(TabPFN_SOC_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_SOC$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/RP.62/Vanilla/SOC_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$SOC_pred+Residuals_for_test
#
# quantiles_RK_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_SOC, file="Results/RP.62/RK/SOC_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("SOC_pred"=RK_pred), file="Results/RP.62/RK/SOC_predictions_RK.csv", row.names=FALSE)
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
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/RP.62/RK/Clay_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$Clay_target - train_pred$Clay_pred
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_Clay_residuals"=TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32632
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_Clay = autoKrige(TabPFN_Clay_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_Clay$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/RP.62/Vanilla/Clay_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$Clay_pred+Residuals_for_test
#
# quantiles_RK_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_Clay, file="Results/RP.62/RK/Clay_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("Clay_pred"=RK_pred), file="Results/RP.62/RK/Clay_predictions_RK.csv", row.names=FALSE)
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
#
# for (i in 1:10){
#   train_pred <-read.csv(paste("Results/RP.62/RK/pH_train_pred",i,".csv", sep=""), header=TRUE)
#   train_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#   test_dataset <- read.csv(paste("Dataset_for_python/RP.62_data/Vanilla/test_data/test_data_RP.62_vanilla",i,".csv", sep=""), header=TRUE)
#
#
#   TabPFN_residuals <- train_dataset$pH_target - train_pred$pH_pred
#
#   coordinates <- train_dataset[c("x_32632","y_32632")]
#   TabPFN_residuals_coordinates <-data.frame("TabPFN_pH_residuals"=TabPFN_residuals, "x_32632"=coordinates$x_32632, "y_32632"=coordinates$y_32632)
#
#   TabPFN_residuals_coordinates.sf <- st_as_sf(TabPFN_residuals_coordinates, coords = c("x_32632", "y_32632"))
#   st_crs(TabPFN_residuals_coordinates.sf) <- 32632
#   TabPFN_residuals_coordinates.sp <- as(TabPFN_residuals_coordinates.sf, "Spatial")
#
#   test_data.sf <- st_as_sf(test_dataset, coords = c("x_32632", "y_32632"))
#   st_crs(test_data.sf) <- 32632
#   test_data.sp <- as(test_data.sf, "Spatial")
#   OK_TabPFN_residuals_pH = autoKrige(TabPFN_pH_residuals~1, input_data=TabPFN_residuals_coordinates.sp, new_data=test_data.sp)
#
#   Residuals_for_test <- c(Residuals_for_test, OK_TabPFN_residuals_pH$krige_output$var1.pred)
#   Residuals_var_for_test <- c(Residuals_var_for_test, OK_TabPFN_residuals_pH$krige_output$var1.var)
# }
#
# y_pred<- read.csv("Results/RP.62/Vanilla/pH_predictions_vanilla.csv", header=TRUE)
# RK_pred <- y_pred$pH_pred+Residuals_for_test
#
# quantiles_RK_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                             RK_pred, Residuals_var_for_test)))
# colnames(quantiles_RK_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_RK_pH, file="Results/RP.62/RK/pH_predictions_quantile_RK.csv", row.names=FALSE)
#
# # save .csv
# write.csv(data.frame("pH_pred"=RK_pred), file="Results/RP.62/RK/pH_predictions_RK.csv", row.names=FALSE)
#
#
