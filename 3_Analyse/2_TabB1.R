#In this script we create the individual performance table 1b. Not so efficient, as we merge them twice. But it is what it is.
library(dplyr)
library(ggplot2)
library(tidyr)

R2 <- function(y, y_hat) {
  1 - sum((y - y_hat)^2) / sum((y - mean(y))^2)
}

RMSE <- function(y, y_hat) {
  sqrt(mean((y - y_hat)^2))
}

ME <- function(y, y_hat) {
  mean(y - y_hat)
}

#
G.150_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                 "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                 "ME"=ME((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                 "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                 "ME"=ME((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                 "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                 "ME"=ME((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


BB.250_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                 "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                 "ME"=ME((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                 "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                 "ME"=ME((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                 "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                 "ME"=ME((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))




BB.72_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="BB.72",
                                                  "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "ME"=ME((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="BB.72",
                                                  "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "ME"=ME((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="BB.72",
                                                  "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "ME"=ME((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))



MG.112_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "ME"=ME((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "ME"=ME((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "ME"=ME((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))



RP.62_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="RP.62",
                                                  "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "ME"=ME((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="RP.62",
                                                  "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "ME"=ME((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="RP.62",
                                                  "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "ME"=ME((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))



SA.112_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred),
                                                  "ME"=ME((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred),
                                                  "ME"=ME((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred),
                                                  "ME"=ME((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))







G.150_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/G.150/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/G.150/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/G.150/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/G.150/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/G.150/KpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/G.150/KpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR/pH_predictions_KpR.csv"))$pH_pred)))

BB.250_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.250/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/BB.250/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.250/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/BB.250/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.250/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/BB.250/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR/pH_predictions_KpR.csv"))$pH_pred)))


BB.72_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/BB.72/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/BB.72/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/BB.72/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR/pH_predictions_KpR.csv"))$pH_pred)))



MG.112_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/MG.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/MG.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/MG.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR/pH_predictions_KpR.csv"))$pH_pred)))

SA.112_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/SA.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/SA.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/SA.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR/pH_predictions_KpR.csv"))$pH_pred)))

RP.62_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/RP.62/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR/SOC_predictions_KpR.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/RP.62/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/RP.62/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR/Clay_predictions_KpR.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/RP.62/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/RP.62/KpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR/pH_predictions_KpR.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/RP.62/KpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR/pH_predictions_KpR.csv"))$pH_pred)))



BB.72_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN+RK",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN+RK",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN+RK",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/RK/pH_predictions_RK.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/RK/pH_predictions_RK.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/RK/pH_predictions_RK.csv"))$pH_pred)))



G.150_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN+RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN+RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN+RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/RK/pH_predictions_RK.csv"))$pH_pred)))




MG.112_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN+RK",dataset="MG.112",
                                            "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN+RK",dataset="MG.112",
                                            "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN+RK",dataset="MG.112",
                                            "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/RK/pH_predictions_RK.csv"))$pH_pred)))


SA.112_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN+RK",dataset="SA.112",
                                            "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN+RK",dataset="SA.112",
                                            "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN+RK",dataset="SA.112",
                                            "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/RK/pH_predictions_RK.csv"))$pH_pred)))


RP.62_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN+RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN+RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN+RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/RK/pH_predictions_RK.csv"))$pH_pred)))


BB.250_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN+RK",dataset="BB.250",
                                            "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/RK/SOC_predictions_RK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN+RK",dataset="BB.250",
                                            "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/RK/Clay_predictions_RK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN+RK",dataset="BB.250",
                                            "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/RK/pH_predictions_RK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/RK/pH_predictions_RK.csv"))$pH_pred)))



####


BB.72_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/OK/pH_predictions_OK.csv"))$pH_pred)))



G.150_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/OK/pH_predictions_OK.csv"))$pH_pred)))



BB.250_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                     model ="OK",dataset="BB.250",
                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                     "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                     "ME"=ME((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                          data.frame(target_soil_property="Clay",
                                     model ="OK",dataset="BB.250",
                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                     "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                     "ME"=ME((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                          data.frame(target_soil_property="pH",
                                     model ="OK",dataset="BB.250",
                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/OK/pH_predictions_OK.csv"))$pH_pred),
                                     "RMSE"=RMSE((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/OK/pH_predictions_OK.csv"))$pH_pred),
                                     "ME"=ME((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/OK/pH_predictions_OK.csv"))$pH_pred)))


MG.112_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/OK/pH_predictions_OK.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/OK/pH_predictions_OK.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/OK/pH_predictions_OK.csv"))$pH_pred)))


SA.112_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                             "ME"=ME((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                             "ME"=ME((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/OK/pH_predictions_OK.csv"))$pH_pred),
                                             "RMSE"=RMSE((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/OK/pH_predictions_OK.csv"))$pH_pred),
                                             "ME"=ME((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/OK/pH_predictions_OK.csv"))$pH_pred)))


RP.62_results_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/OK/SOC_predictions_OK.csv"))$SOC_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/OK/Clay_predictions_OK.csv"))$Clay_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "RMSE"=RMSE((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/OK/pH_predictions_OK.csv"))$pH_pred),
                                            "ME"=ME((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/OK/pH_predictions_OK.csv"))$pH_pred)))







#
Results_individual <- rbind(SA.112_results_TabPFN_KpR,BB.250_results_TabPFN_KpR,G.150_results_TabPFN_KpR,BB.72_results_TabPFN_KpR,MG.112_results_TabPFN_KpR,RP.62_results_TabPFN_KpR
                 ,SA.112_results_TabPFN_Vanilla,BB.250_results_TabPFN_Vanilla,G.150_results_TabPFN_Vanilla,BB.72_results_TabPFN_Vanilla,MG.112_results_TabPFN_Vanilla,RP.62_results_TabPFN_Vanilla
                 ,SA.112_results_OK,BB.250_results_OK,G.150_results_OK,BB.72_results_OK,MG.112_results_OK,RP.62_results_OK
                 ,SA.112_results_TabPFN_RK,BB.250_results_TabPFN_RK,G.150_results_TabPFN_RK,BB.72_results_TabPFN_RK,MG.112_results_TabPFN_RK,RP.62_results_TabPFN_RK)




desired_models <- c("OK", "TabPFN", "TabPFN+RK", "TabPFN+KpR")

Results_individual <- Results_individual %>%
  mutate(model = factor(model, levels = desired_models))

Results_individual_wide <- Results_individual %>%
  pivot_wider(
    id_cols = c(target_soil_property, dataset),
    names_from = model,
    values_from = c(R2, RMSE, ME),
    names_glue = "{.value}_{model}"
  )

model_names <- levels(Results_individual$model)
col_order <- unlist(lapply(model_names, function(m) c(
  paste0("R2_", m),
  paste0("RMSE_", m),
  paste0("ME_", m)
)))

Results_individual_wide <- Results_individual_wide %>%
  select(target_soil_property, dataset, all_of(col_order))
Results_individual_wide


write.csv(Results_individual_wide, file = "Tables/tableB1.csv", row.names = FALSE)
