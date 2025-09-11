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
dataset_coordinates <- cbind(BB.250$Dataset,BB.250$Coordinates)
folds <- BB.250$Folds


dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(dataset_coordinates.sf) <- 25833
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")


# OK

predicted_OK_values_SOC <- c()
observed_OK_values_SOC <- c()
OK_variance_SOC <- c()

predicted_OK_values_Clay <- c()
observed_OK_values_Clay <- c()
OK_variance_Clay <- c()

predicted_OK_values_pH <- c()
observed_OK_values_pH <- c()
OK_variance_pH <- c()

for(i in 1:max(folds)){
  training_data.sp <- dataset_coordinates.sp[folds != i,]
  test_data.sp <- dataset_coordinates.sp[folds == i,]
  OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
  observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
  OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)


  OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
  observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
  OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)

  OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
  observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
  OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)

  write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/BB.250/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/BB.250/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/BB.250/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
}

write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/BB.250/OK/SOC_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/BB.250/OK/Clay_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/BB.250/OK/pH_predictions_OK.csv", row.names=FALSE)

write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/BB.250/OK/SOC_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/BB.250/OK/Clay_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/BB.250/OK/pH_variance_OK.csv", row.names=FALSE)


quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                        predicted_OK_values_SOC, OK_variance_SOC)))
colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_SOC, file="Results/BB.250/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            predicted_OK_values_Clay, OK_variance_Clay)))
colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_Clay, file="Results/BB.250/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            predicted_OK_values_pH, OK_variance_pH)))
colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_pH, file="Results/BB.250/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)




# Load BB.72
dataset_coordinates <- cbind(BB.72$Dataset,BB.72$Coordinates)
folds <- BB.72$Folds


dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_25833", "y_25833"))
st_crs(dataset_coordinates.sf) <- 25833
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")


# OK

predicted_OK_values_SOC <- c()
observed_OK_values_SOC <- c()
OK_variance_SOC <- c()

predicted_OK_values_Clay <- c()
observed_OK_values_Clay <- c()
OK_variance_Clay <- c()

predicted_OK_values_pH <- c()
observed_OK_values_pH <- c()
OK_variance_pH <- c()

for(i in 1:max(folds)){
  training_data.sp <- dataset_coordinates.sp[folds != i,]
  test_data.sp <- dataset_coordinates.sp[folds == i,]
  OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
  observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
  OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)


  OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
  observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
  OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)

  OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
  observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
  OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)

  write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/BB.72/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/BB.72/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/BB.72/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
}

write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/BB.72/OK/SOC_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/BB.72/OK/Clay_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/BB.72/OK/pH_predictions_OK.csv", row.names=FALSE)

write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/BB.72/OK/SOC_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/BB.72/OK/Clay_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/BB.72/OK/pH_variance_OK.csv", row.names=FALSE)

quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            predicted_OK_values_SOC, OK_variance_SOC)))
colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_SOC, file="Results/BB.72/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                             predicted_OK_values_Clay, OK_variance_Clay)))
colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_Clay, file="Results/BB.72/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           predicted_OK_values_pH, OK_variance_pH)))
colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_pH, file="Results/BB.72/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)









# Load G.150
dataset_coordinates <- cbind(G.150$Dataset,G.150$Coordinates)
folds <- G.150$Folds


dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_32722", "y_32722"))
st_crs(dataset_coordinates.sf) <- 32722
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")


# OK



predicted_OK_values_SOC <- c()
observed_OK_values_SOC <- c()
OK_variance_SOC <- c()

predicted_OK_values_Clay <- c()
observed_OK_values_Clay <- c()
OK_variance_Clay <- c()

predicted_OK_values_pH <- c()
observed_OK_values_pH <- c()
OK_variance_pH <- c()

for(i in 1:max(folds)){
  training_data.sp <- dataset_coordinates.sp[folds != i,]
  test_data.sp <- dataset_coordinates.sp[folds == i,]
  OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
  observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
  OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)


  OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
  observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
  OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)

  OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
  observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
  OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)

  write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/G.150/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/G.150/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/G.150/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
}

write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/G.150/OK/SOC_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/G.150/OK/Clay_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/G.150/OK/pH_predictions_OK.csv", row.names=FALSE)

write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/G.150/OK/SOC_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/G.150/OK/Clay_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/G.150/OK/pH_variance_OK.csv", row.names=FALSE)


quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            predicted_OK_values_SOC, OK_variance_SOC)))
colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_SOC, file="Results/G.150/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                             predicted_OK_values_Clay, OK_variance_Clay)))
colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_Clay, file="Results/G.150/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           predicted_OK_values_pH, OK_variance_pH)))
colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_pH, file="Results/G.150/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)







# Load MG.112
dataset_coordinates <- cbind(MG.112$Dataset,MG.112$Coordinates)
folds <- MG.112$Folds


dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_32721", "y_32721"))
st_crs(dataset_coordinates.sf) <- 32721
dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")


# OK


predicted_OK_values_SOC <- c()
observed_OK_values_SOC <- c()
OK_variance_SOC <- c()

predicted_OK_values_Clay <- c()
observed_OK_values_Clay <- c()
OK_variance_Clay <- c()

predicted_OK_values_pH <- c()
observed_OK_values_pH <- c()
OK_variance_pH <- c()

for(i in 1:max(folds)){
  training_data.sp <- dataset_coordinates.sp[folds != i,]
  test_data.sp <- dataset_coordinates.sp[folds == i,]
  OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
  observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
  OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)


  OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
  observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
  OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)

  OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
  predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
  observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
  OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)

  write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/MG.112/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/MG.112/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
  write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/MG.112/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
}

write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/MG.112/OK/SOC_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/MG.112/OK/Clay_predictions_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/MG.112/OK/pH_predictions_OK.csv", row.names=FALSE)

write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/MG.112/OK/SOC_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/MG.112/OK/Clay_variance_OK.csv", row.names=FALSE)
write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/MG.112/OK/pH_variance_OK.csv", row.names=FALSE)

quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                            predicted_OK_values_SOC, OK_variance_SOC)))
colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_SOC, file="Results/MG.112/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                             predicted_OK_values_Clay, OK_variance_Clay)))
colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_Clay, file="Results/MG.112/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)

quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
                                           predicted_OK_values_pH, OK_variance_pH)))
colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
write.csv(quantiles_mat_pH, file="Results/MG.112/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)




#
# # Load SA.112
#
# SA.112_coordinates <- read.csv("Coordinates/SA.112_coordinates.csv", header = TRUE, sep = ",")
# dataset_coordinates <- cbind(SA.112$Dataset,SA.112_coordinates)
# folds <- SA.112$Folds
#
#
# dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_32633", "y_32633"))
# st_crs(dataset_coordinates.sf) <- 32633
# dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")
#
#
# # OK
#
#
#
# predicted_OK_values_SOC <- c()
# observed_OK_values_SOC <- c()
# OK_variance_SOC <- c()
#
# predicted_OK_values_Clay <- c()
# observed_OK_values_Clay <- c()
# OK_variance_Clay <- c()
#
# predicted_OK_values_pH <- c()
# observed_OK_values_pH <- c()
# OK_variance_pH <- c()
#
# for(i in 1:max(folds)){
#   training_data.sp <- dataset_coordinates.sp[folds != i,]
#   test_data.sp <- dataset_coordinates.sp[folds == i,]
#   OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
#   observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
#   OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)
#
#
#   OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
#   observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
#   OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)
#
#   OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
#   observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
#   OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)
#
#   write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/SA.112/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/SA.112/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/SA.112/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
# }
#
# write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/SA.112/OK/SOC_predictions_OK.csv", row.names=FALSE)
# write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/SA.112/OK/Clay_predictions_OK.csv", row.names=FALSE)
# write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/SA.112/OK/pH_predictions_OK.csv", row.names=FALSE)
#
# write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/SA.112/OK/SOC_variance_OK.csv", row.names=FALSE)
# write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/SA.112/OK/Clay_variance_OK.csv", row.names=FALSE)
# write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/SA.112/OK/pH_variance_OK.csv", row.names=FALSE)
#
#
# quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                             predicted_OK_values_SOC, OK_variance_SOC)))
# colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_SOC, file="Results/SA.112/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)
#
# quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                              predicted_OK_values_Clay, OK_variance_Clay)))
# colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_Clay, file="Results/SA.112/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)
#
# quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            predicted_OK_values_pH, OK_variance_pH)))
# colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_pH, file="Results/SA.112/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)
#
#
#
#
# # Load RP.62
#
# RP.62_coordinates <- read.csv("Coordinates/RP.62_coordinates.csv", header = TRUE, sep = ",")
# dataset_coordinates <- cbind(RP.62$Dataset,RP.62_coordinates)
# folds <- RP.62$Folds
#
#
# dataset_coordinates.sf <- st_as_sf(dataset_coordinates, coords = c("x_32632", "y_32632"))
# st_crs(dataset_coordinates.sf) <- 32632
# dataset_coordinates.sp <- as(dataset_coordinates.sf, "Spatial")
#
#
# # OK
#
#
#
# predicted_OK_values_SOC <- c()
# observed_OK_values_SOC <- c()
# OK_variance_SOC <- c()
#
# predicted_OK_values_Clay <- c()
# observed_OK_values_Clay <- c()
# OK_variance_Clay <- c()
#
# predicted_OK_values_pH <- c()
# observed_OK_values_pH <- c()
# OK_variance_pH <- c()
#
# for(i in 1:max(folds)){
#   training_data.sp <- dataset_coordinates.sp[folds != i,]
#   test_data.sp <- dataset_coordinates.sp[folds == i,]
#   OK_SOC = autoKrige(SOC_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_SOC <- c(predicted_OK_values_SOC, OK_SOC$krige_output$var1.pred)
#   observed_OK_values_SOC <- c(observed_OK_values_SOC, test_data.sp$SOC_target)
#   OK_variance_SOC <- c(OK_variance_SOC, OK_SOC$krige_output$var1.var)
#
#
#   OK_pH = autoKrige(pH_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_pH <- c(predicted_OK_values_pH, OK_pH$krige_output$var1.pred)
#   observed_OK_values_pH <- c(observed_OK_values_pH, test_data.sp$pH_target)
#   OK_variance_pH <- c(OK_variance_pH, OK_pH$krige_output$var1.var)
#
#   OK_Clay = autoKrige(Clay_target~1, input_data=training_data.sp, new_data=test_data.sp)
#   predicted_OK_values_Clay <- c(predicted_OK_values_Clay, OK_Clay$krige_output$var1.pred)
#   observed_OK_values_Clay <- c(observed_OK_values_Clay, test_data.sp$Clay_target)
#   OK_variance_Clay <- c(OK_variance_Clay, OK_Clay$krige_output$var1.var)
#
#   write.csv(data.frame("SOC_pred"=OK_SOC$krige_output$var1.pred), file=paste0("Results/RP.62/OK/SOC_predictions_OK_fold_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("Clay_pred"=OK_Clay$krige_output$var1.pred), file=paste0("Results/RP.62/OK/Clay_predictions_OK_fold_",i,".csv"), row.names=FALSE)
#   write.csv(data.frame("pH_pred"=OK_pH$krige_output$var1.pred), file=paste0("Results/RP.62/OK/pH_predictions_OK_fold_",i,".csv"), row.names=FALSE)
# }
#
# write.csv(data.frame("SOC_pred"=predicted_OK_values_SOC), file="Results/RP.62/OK/SOC_predictions_OK.csv", row.names=FALSE)
# write.csv(data.frame("Clay_pred"=predicted_OK_values_Clay), file="Results/RP.62/OK/Clay_predictions_OK.csv", row.names=FALSE)
# write.csv(data.frame("pH_pred"=predicted_OK_values_pH), file="Results/RP.62/OK/pH_predictions_OK.csv", row.names=FALSE)
#
# write.csv(data.frame("SOC_variance"=OK_variance_SOC), file="Results/RP.62/OK/SOC_variance_OK.csv", row.names=FALSE)
# write.csv(data.frame("Clay_variance"=OK_variance_Clay), file="Results/RP.62/OK/Clay_variance_OK.csv", row.names=FALSE)
# write.csv(data.frame("pH_variance"=OK_variance_pH), file="Results/RP.62/OK/pH_variance_OK.csv", row.names=FALSE)
#
# quantiles_mat_SOC <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                             predicted_OK_values_SOC, OK_variance_SOC)))
# colnames(quantiles_mat_SOC) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_SOC, file="Results/RP.62/OK/SOC_predictions_quantile_OK.csv", row.names=FALSE)
#
# quantiles_mat_Clay <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                              predicted_OK_values_Clay, OK_variance_Clay)))
# colnames(quantiles_mat_Clay) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_Clay, file="Results/RP.62/OK/Clay_predictions_quantile_OK.csv", row.names=FALSE)
#
# quantiles_mat_pH <- as.data.frame(t(mapply(function(mu, var) qnorm(c(0.001,0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.999), mean=mu, sd=sqrt(var)),
#                                            predicted_OK_values_pH, OK_variance_pH)))
# colnames(quantiles_mat_pH) <- c("q0.001","q0.1","q0.2","q0.3","q0.4","q0.5","q0.6","q0.7","q0.8","q0.9","q0.999")
# write.csv(quantiles_mat_pH, file="Results/RP.62/OK/pH_predictions_quantile_OK.csv", row.names=FALSE)
#
