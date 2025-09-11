# In this script we merge our probabilistic prediction performances and create the reliability plots
library(dplyr)
library(ggplot2)
library(tidyr)


quantile_coverage_function <- function(test, quantile_predictions) {
  coverage <- sapply(1:ncol(quantile_predictions), function(j) {
    mean(test <= quantile_predictions[, j]) * 100
  })

  coverage.df <- as.data.frame(t(coverage))
  MPIW <- mean(quantile_predictions$q0.9 - quantile_predictions$q0.1)+mean(quantile_predictions$q0.8 - quantile_predictions$q0.2)+
    mean(quantile_predictions$q0.7 - quantile_predictions$q0.3)+mean(quantile_predictions$q0.6 - quantile_predictions$q0.4)
  coverage_MPIW.df<- cbind(coverage.df,MPIW)

  colnames(coverage_MPIW.df) <- c("QCP0.001","QCP0.1","QCP0.2","QCP0.3","QCP0.4","QCP0.5","QCP0.6","QCP0.7","QCP0.8","QCP0.9","QCP0.999","MPIW")
  return(coverage_MPIW.df)
}



G.150_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN",dataset="G.150",
                                                             quantile_coverage_function(read.csv("Results/G.150/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/G.150/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN",dataset="G.150",
                                                             quantile_coverage_function(read.csv("Results/G.150/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/G.150/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN",dataset="G.150",
                                                             quantile_coverage_function(read.csv("Results/G.150/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/G.150/Vanilla/pH_predictions_quantile_vanilla.csv")))))

G.150_results_uncertainty_TabPFN_Vanilla







BB.250_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                              model="TabPFN",dataset="BB.250",
                                                              quantile_coverage_function(read.csv("Results/BB.250/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.250/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="Clay",
                                                              model="TabPFN",dataset="BB.250",
                                                              quantile_coverage_function(read.csv("Results/BB.250/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.250/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="pH",
                                                              model="TabPFN",dataset="BB.250",
                                                              quantile_coverage_function(read.csv("Results/BB.250/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.250/Vanilla/pH_predictions_quantile_vanilla.csv")))))

BB.250_results_uncertainty_TabPFN_Vanilla











BB.72_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN",dataset="BB.72",
                                                             quantile_coverage_function(read.csv("Results/BB.72/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.72/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN",dataset="BB.72",
                                                             quantile_coverage_function(read.csv("Results/BB.72/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.72/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN",dataset="BB.72",
                                                             quantile_coverage_function(read.csv("Results/BB.72/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.72/Vanilla/pH_predictions_quantile_vanilla.csv")))))

BB.72_results_uncertainty_TabPFN_Vanilla






MG.112_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                              model="TabPFN",dataset="MG.112",
                                                              quantile_coverage_function(read.csv("Results/MG.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/MG.112/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="Clay",
                                                              model="TabPFN",dataset="MG.112",
                                                              quantile_coverage_function(read.csv("Results/MG.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/MG.112/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="pH",
                                                              model="TabPFN",dataset="MG.112",
                                                              quantile_coverage_function(read.csv("Results/MG.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/MG.112/Vanilla/pH_predictions_quantile_vanilla.csv")))))

MG.112_results_uncertainty_TabPFN_Vanilla





SA.112_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                              model="TabPFN",dataset="SA.112",
                                                              quantile_coverage_function(read.csv("Results/SA.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/SA.112/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="Clay",
                                                              model="TabPFN",dataset="SA.112",
                                                              quantile_coverage_function(read.csv("Results/SA.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/SA.112/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                   data.frame(target_soil_property="pH",
                                                              model="TabPFN",dataset="SA.112",
                                                              quantile_coverage_function(read.csv("Results/SA.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/SA.112/Vanilla/pH_predictions_quantile_vanilla.csv")))))

SA.112_results_uncertainty_TabPFN_Vanilla






RP.62_results_uncertainty_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN",dataset="RP.62",
                                                             quantile_coverage_function(read.csv("Results/RP.62/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/RP.62/Vanilla/SOC_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN",dataset="RP.62",
                                                             quantile_coverage_function(read.csv("Results/RP.62/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/RP.62/Vanilla/Clay_predictions_quantile_vanilla.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN",dataset="RP.62",
                                                             quantile_coverage_function(read.csv("Results/RP.62/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/RP.62/Vanilla/pH_predictions_quantile_vanilla.csv")))))

RP.62_results_uncertainty_TabPFN_Vanilla






















G.150_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="OK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/G.150/OK/SOC_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="OK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/G.150/OK/Clay_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="OK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/G.150/OK/pH_predictions_quantile_OK.csv")))))

G.150_results_uncertainty_TabPFN_OK







BB.250_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="OK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.250/OK/SOC_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="OK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.250/OK/Clay_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="OK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.250/OK/pH_predictions_quantile_OK.csv")))))

BB.250_results_uncertainty_TabPFN_OK











BB.72_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="OK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.72/OK/SOC_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="OK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.72/OK/Clay_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="OK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.72/OK/pH_predictions_quantile_OK.csv")))))

BB.72_results_uncertainty_TabPFN_OK






MG.112_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="OK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/MG.112/OK/SOC_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="OK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/MG.112/OK/Clay_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="OK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/MG.112/OK/pH_predictions_quantile_OK.csv")))))

MG.112_results_uncertainty_TabPFN_OK





SA.112_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="OK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/SA.112/OK/SOC_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="OK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/SA.112/OK/Clay_predictions_quantile_OK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="OK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/SA.112/OK/pH_predictions_quantile_OK.csv")))))

SA.112_results_uncertainty_TabPFN_OK






RP.62_results_uncertainty_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="OK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/RP.62/OK/SOC_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="OK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/RP.62/OK/Clay_predictions_quantile_OK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="OK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/RP.62/OK/pH_predictions_quantile_OK.csv")))))

RP.62_results_uncertainty_TabPFN_OK



























G.150_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="TabPFN-RK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/G.150/RK/SOC_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="TabPFN-RK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/G.150/RK/Clay_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="TabPFN-RK",dataset="G.150",
                                                        quantile_coverage_function(read.csv("Results/G.150/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/G.150/RK/pH_predictions_quantile_RK.csv")))))

G.150_results_uncertainty_TabPFN_RK







BB.250_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-RK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.250/RK/SOC_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-RK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.250/RK/Clay_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-RK",dataset="BB.250",
                                                         quantile_coverage_function(read.csv("Results/BB.250/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.250/RK/pH_predictions_quantile_RK.csv")))))

BB.250_results_uncertainty_TabPFN_RK











BB.72_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="TabPFN-RK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.72/RK/SOC_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="TabPFN-RK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.72/RK/Clay_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="TabPFN-RK",dataset="BB.72",
                                                        quantile_coverage_function(read.csv("Results/BB.72/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.72/RK/pH_predictions_quantile_RK.csv")))))

BB.72_results_uncertainty_TabPFN_RK






MG.112_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-RK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/MG.112/RK/SOC_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-RK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/MG.112/RK/Clay_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-RK",dataset="MG.112",
                                                         quantile_coverage_function(read.csv("Results/MG.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/MG.112/RK/pH_predictions_quantile_RK.csv")))))

MG.112_results_uncertainty_TabPFN_RK





SA.112_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-RK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/SA.112/RK/SOC_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-RK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/SA.112/RK/Clay_predictions_quantile_RK.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-RK",dataset="SA.112",
                                                         quantile_coverage_function(read.csv("Results/SA.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/SA.112/RK/pH_predictions_quantile_RK.csv")))))

SA.112_results_uncertainty_TabPFN_RK






RP.62_results_uncertainty_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                                        model="TabPFN-RK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/RP.62/RK/SOC_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="Clay",
                                                        model="TabPFN-RK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/RP.62/RK/Clay_predictions_quantile_RK.csv")))),
                                             data.frame(target_soil_property="pH",
                                                        model="TabPFN-RK",dataset="RP.62",
                                                        quantile_coverage_function(read.csv("Results/RP.62/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/RP.62/RK/pH_predictions_quantile_RK.csv")))))

RP.62_results_uncertainty_TabPFN_RK








G.150_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-KpR",dataset="G.150",
                                                         quantile_coverage_function(read.csv("Results/G.150/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/G.150/KpR/SOC_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-KpR",dataset="G.150",
                                                         quantile_coverage_function(read.csv("Results/G.150/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/G.150/KpR/Clay_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-KpR",dataset="G.150",
                                                         quantile_coverage_function(read.csv("Results/G.150/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/G.150/KpR/pH_predictions_quantile_KpR.csv")))))

G.150_results_uncertainty_TabPFN_KpR







BB.250_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                          model="TabPFN-KpR",dataset="BB.250",
                                                          quantile_coverage_function(read.csv("Results/BB.250/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.250/KpR/SOC_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="Clay",
                                                          model="TabPFN-KpR",dataset="BB.250",
                                                          quantile_coverage_function(read.csv("Results/BB.250/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.250/KpR/Clay_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="pH",
                                                          model="TabPFN-KpR",dataset="BB.250",
                                                          quantile_coverage_function(read.csv("Results/BB.250/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.250/KpR/pH_predictions_quantile_KpR.csv")))))

BB.250_results_uncertainty_TabPFN_KpR











BB.72_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-KpR",dataset="BB.72",
                                                         quantile_coverage_function(read.csv("Results/BB.72/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.72/KpR/SOC_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-KpR",dataset="BB.72",
                                                         quantile_coverage_function(read.csv("Results/BB.72/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.72/KpR/Clay_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-KpR",dataset="BB.72",
                                                         quantile_coverage_function(read.csv("Results/BB.72/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.72/KpR/pH_predictions_quantile_KpR.csv")))))

BB.72_results_uncertainty_TabPFN_KpR






MG.112_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                          model="TabPFN-KpR",dataset="MG.112",
                                                          quantile_coverage_function(read.csv("Results/MG.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/MG.112/KpR/SOC_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="Clay",
                                                          model="TabPFN-KpR",dataset="MG.112",
                                                          quantile_coverage_function(read.csv("Results/MG.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/MG.112/KpR/Clay_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="pH",
                                                          model="TabPFN-KpR",dataset="MG.112",
                                                          quantile_coverage_function(read.csv("Results/MG.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/MG.112/KpR/pH_predictions_quantile_KpR.csv")))))

MG.112_results_uncertainty_TabPFN_KpR





SA.112_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                          model="TabPFN-KpR",dataset="SA.112",
                                                          quantile_coverage_function(read.csv("Results/SA.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/SA.112/KpR/SOC_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="Clay",
                                                          model="TabPFN-KpR",dataset="SA.112",
                                                          quantile_coverage_function(read.csv("Results/SA.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/SA.112/KpR/Clay_predictions_quantile_KpR.csv")))),
                                               data.frame(target_soil_property="pH",
                                                          model="TabPFN-KpR",dataset="SA.112",
                                                          quantile_coverage_function(read.csv("Results/SA.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/SA.112/KpR/pH_predictions_quantile_KpR.csv")))))

SA.112_results_uncertainty_TabPFN_KpR






RP.62_results_uncertainty_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                                         model="TabPFN-KpR",dataset="RP.62",
                                                         quantile_coverage_function(read.csv("Results/RP.62/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/RP.62/KpR/SOC_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="Clay",
                                                         model="TabPFN-KpR",dataset="RP.62",
                                                         quantile_coverage_function(read.csv("Results/RP.62/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/RP.62/KpR/Clay_predictions_quantile_KpR.csv")))),
                                              data.frame(target_soil_property="pH",
                                                         model="TabPFN-KpR",dataset="RP.62",
                                                         quantile_coverage_function(read.csv("Results/RP.62/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/RP.62/KpR/pH_predictions_quantile_KpR.csv")))))

RP.62_results_uncertainty_TabPFN_KpR





G.150_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                            model="TabPFN-LOO RK",dataset="G.150",
                                                            quantile_coverage_function(read.csv("Results/G.150/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/G.150/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="Clay",
                                                            model="TabPFN-LOO RK",dataset="G.150",
                                                            quantile_coverage_function(read.csv("Results/G.150/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/G.150/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="pH",
                                                            model="TabPFN-LOO RK",dataset="G.150",
                                                            quantile_coverage_function(read.csv("Results/G.150/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/G.150/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

G.150_results_uncertainty_TabPFN_LOO_RK







BB.250_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN-LOO RK",dataset="BB.250",
                                                             quantile_coverage_function(read.csv("Results/BB.250/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.250/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN-LOO RK",dataset="BB.250",
                                                             quantile_coverage_function(read.csv("Results/BB.250/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.250/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN-LOO RK",dataset="BB.250",
                                                             quantile_coverage_function(read.csv("Results/BB.250/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.250/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

BB.250_results_uncertainty_TabPFN_LOO_RK











BB.72_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                            model="TabPFN-LOO RK",dataset="BB.72",
                                                            quantile_coverage_function(read.csv("Results/BB.72/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/BB.72/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="Clay",
                                                            model="TabPFN-LOO RK",dataset="BB.72",
                                                            quantile_coverage_function(read.csv("Results/BB.72/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/BB.72/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="pH",
                                                            model="TabPFN-LOO RK",dataset="BB.72",
                                                            quantile_coverage_function(read.csv("Results/BB.72/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/BB.72/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

BB.72_results_uncertainty_TabPFN_LOO_RK






MG.112_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN-LOO RK",dataset="MG.112",
                                                             quantile_coverage_function(read.csv("Results/MG.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/MG.112/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN-LOO RK",dataset="MG.112",
                                                             quantile_coverage_function(read.csv("Results/MG.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/MG.112/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN-LOO RK",dataset="MG.112",
                                                             quantile_coverage_function(read.csv("Results/MG.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/MG.112/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

MG.112_results_uncertainty_TabPFN_LOO_RK





SA.112_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                             model="TabPFN-LOO RK",dataset="SA.112",
                                                             quantile_coverage_function(read.csv("Results/SA.112/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/SA.112/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="Clay",
                                                             model="TabPFN-LOO RK",dataset="SA.112",
                                                             quantile_coverage_function(read.csv("Results/SA.112/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/SA.112/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                  data.frame(target_soil_property="pH",
                                                             model="TabPFN-LOO RK",dataset="SA.112",
                                                             quantile_coverage_function(read.csv("Results/SA.112/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/SA.112/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

SA.112_results_uncertainty_TabPFN_LOO_RK






RP.62_results_uncertainty_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                            model="TabPFN-LOO RK",dataset="RP.62",
                                                            quantile_coverage_function(read.csv("Results/RP.62/Vanilla/SOC_test.csv")$SOC_target,(read.csv("Results/RP.62/LOO_RK/SOC_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="Clay",
                                                            model="TabPFN-LOO RK",dataset="RP.62",
                                                            quantile_coverage_function(read.csv("Results/RP.62/Vanilla/Clay_test.csv")$Clay_target,(read.csv("Results/RP.62/LOO_RK/Clay_predictions_quantile_LOO_RK.csv")))),
                                                 data.frame(target_soil_property="pH",
                                                            model="TabPFN-LOO RK",dataset="RP.62",
                                                            quantile_coverage_function(read.csv("Results/RP.62/Vanilla/pH_test.csv")$pH_target,(read.csv("Results/RP.62/LOO_RK/pH_predictions_quantile_LOO_RK.csv")))))

RP.62_results_uncertainty_TabPFN_LOO_RK





Results_uncertainty <- rbind(SA.112_results_uncertainty_TabPFN_OK,BB.250_results_uncertainty_TabPFN_OK,G.150_results_uncertainty_TabPFN_OK,BB.72_results_uncertainty_TabPFN_OK,MG.112_results_uncertainty_TabPFN_OK,RP.62_results_uncertainty_TabPFN_OK
                             ,SA.112_results_uncertainty_TabPFN_RK,BB.250_results_uncertainty_TabPFN_RK,G.150_results_uncertainty_TabPFN_RK,BB.72_results_uncertainty_TabPFN_RK,MG.112_results_uncertainty_TabPFN_RK,RP.62_results_uncertainty_TabPFN_RK
                             ,SA.112_results_uncertainty_TabPFN_KpR,BB.250_results_uncertainty_TabPFN_KpR,G.150_results_uncertainty_TabPFN_KpR,BB.72_results_uncertainty_TabPFN_KpR,MG.112_results_uncertainty_TabPFN_KpR,RP.62_results_uncertainty_TabPFN_KpR
                             ,SA.112_results_uncertainty_TabPFN_Vanilla,BB.250_results_uncertainty_TabPFN_Vanilla,G.150_results_uncertainty_TabPFN_Vanilla,BB.72_results_uncertainty_TabPFN_Vanilla,MG.112_results_uncertainty_TabPFN_Vanilla,RP.62_results_uncertainty_TabPFN_Vanilla
                             ,SA.112_results_uncertainty_TabPFN_LOO_RK,BB.250_results_uncertainty_TabPFN_LOO_RK,G.150_results_uncertainty_TabPFN_LOO_RK,BB.72_results_uncertainty_TabPFN_LOO_RK,MG.112_results_uncertainty_TabPFN_LOO_RK,RP.62_results_uncertainty_TabPFN_LOO_RK )



Results_uncertainty


Results_uncertainty_long <- Results_uncertainty %>%
  pivot_longer(
    cols = starts_with("QCP"),
    names_to = "quantile",
    values_to = "empirical_coverage"
  ) %>%
  mutate(
    target_quantile = as.numeric(gsub("QCP", "", quantile))* 100,,  # extract numeric part
    deviation = abs(empirical_coverage - target_quantile)
  )
Results_uncertainty_long

mean_deviation_per_model <- Results_uncertainty_long %>%
  group_by(model) %>%
  summarise(mean_absolute_deviation = mean(deviation, na.rm = TRUE),
            median_absolute_deviation = median(deviation, na.rm = TRUE)) %>%
  arrange(mean_absolute_deviation)

mean_deviation_per_model


RkvsLOO <- Results_uncertainty_long[Results_uncertainty_long$model %in% c("TabPFN-LOO RK", "TabPFN-RK"), , drop = FALSE]
RkvsLOO
mean_deviation_per_model_RKvsLOO <- mean_deviation_per_model[mean_deviation_per_model$model %in% c("TabPFN-LOO RK", "TabPFN-RK"), , drop = FALSE]



QCP_plot <- ggplot(RkvsLOO, aes(x = target_quantile , y = empirical_coverage , color = model, group = interaction(dataset, target_soil_property))) +
  geom_line(size = 0.6, alpha = 0.4) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  scale_x_continuous(name = "Target quantile (%)", breaks = seq(0, 100, 25), limits = c(0, 100)) +
  scale_y_continuous(name = "QCP (%)", breaks = seq(0, 100, 25), limits = c(0, 100)) +
  geom_text(
    data = mean_deviation_per_model_RKvsLOO,
    aes(
      x = 70, y = 10,
      label = paste0(
        "paste(bar(delta)[QCP] == ", round(mean_absolute_deviation, 1), ")"
      ),
      color = model
    ),
    parse = TRUE,
    inherit.aes = FALSE,
    size = 3.7
  ) +

  geom_text(
    data = mean_deviation_per_model_RKvsLOO,
    aes(
      x = 70, y = 25,
      label = paste0(
        "paste(widetilde(delta)[QCP] == ", round(median_absolute_deviation, 1), ")"
      ),
      color = model
    ),
    parse = TRUE,
    inherit.aes = FALSE,
    size = 3.7
  )+
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 16, color = "black"),
    axis.text = element_text(size = 14, color = "black"),
    strip.text = element_text(size = 12, face = "bold"),
    legend.position = "none"  # no need for color legend since it's faceted by model
  ) +
  scale_color_manual(
    values = c(
      "TabPFN-RK" = "#e6b800",
      "TabPFN-LOO RK" = "darkolivegreen4"
    )
  ) +
  facet_wrap(~ model)

QCP_plot

ggsave("Figures/FigB3.tiff", plot = QCP_plot, dpi = 300, width = 8, height = 5, units = "in", device = "tiff")





#Create Fig4
Results_uncertainty_main <- rbind(SA.112_results_uncertainty_TabPFN_OK,BB.250_results_uncertainty_TabPFN_OK,G.150_results_uncertainty_TabPFN_OK,BB.72_results_uncertainty_TabPFN_OK,MG.112_results_uncertainty_TabPFN_OK,RP.62_results_uncertainty_TabPFN_OK
                                  ,SA.112_results_uncertainty_TabPFN_RK,BB.250_results_uncertainty_TabPFN_RK,G.150_results_uncertainty_TabPFN_RK,BB.72_results_uncertainty_TabPFN_RK,MG.112_results_uncertainty_TabPFN_RK,RP.62_results_uncertainty_TabPFN_RK
                                  ,SA.112_results_uncertainty_TabPFN_KpR,BB.250_results_uncertainty_TabPFN_KpR,G.150_results_uncertainty_TabPFN_KpR,BB.72_results_uncertainty_TabPFN_KpR,MG.112_results_uncertainty_TabPFN_KpR,RP.62_results_uncertainty_TabPFN_KpR
                                  ,SA.112_results_uncertainty_TabPFN_Vanilla,BB.250_results_uncertainty_TabPFN_Vanilla,G.150_results_uncertainty_TabPFN_Vanilla,BB.72_results_uncertainty_TabPFN_Vanilla,MG.112_results_uncertainty_TabPFN_Vanilla,RP.62_results_uncertainty_TabPFN_Vanilla)


MPIW_normalized <- Results_uncertainty_main %>%
  group_by(dataset, target_soil_property) %>%
  mutate(
    MPIW_norm = (MPIW - min(MPIW, na.rm = TRUE)) /
      (max(MPIW, na.rm = TRUE) - min(MPIW, na.rm = TRUE)),

  ) %>%
  ungroup()
MPIW_normalized

MPIW_avg_model <- MPIW_normalized %>%
  group_by(model) %>%
  summarise(
    MPIW_norm_mean = mean(MPIW_norm, na.rm = TRUE),
    MPIW_norm_median = median(MPIW_norm, na.rm = TRUE)
  )
MPIW_avg_model

Results_uncertainty_main_long <- Results_uncertainty_main %>%
  pivot_longer(
    cols = starts_with("QCP"),
    names_to = "quantile",
    values_to = "empirical_coverage"
  ) %>%
  mutate(
    target_quantile = as.numeric(gsub("QCP", "", quantile))* 100,,  # extract numeric part
    deviation = abs(empirical_coverage - target_quantile)
  )
Results_uncertainty_main_long

mean_deviation_per_model <- Results_uncertainty_main_long %>%
  group_by(model) %>%
  summarise(mean_absolute_deviation = mean(deviation, na.rm = TRUE),
            median_absolute_deviation = median(deviation, na.rm = TRUE)) %>%
  arrange(mean_absolute_deviation)

mean_deviation_MPIW_per_model <- mean_deviation_per_model %>%
  left_join(MPIW_avg_model, by = "model")
mean_deviation_MPIW_per_model




QCP_plot <- ggplot(Results_uncertainty_main_long, aes(x = target_quantile , y = empirical_coverage , color = model, group = interaction(dataset, target_soil_property))) +
  geom_line(size = 0.6, alpha = 0.4) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "grey40") +
  scale_x_continuous(name = "Target quantile (%)", breaks = seq(0, 100, 25), limits = c(0, 100)) +
  scale_y_continuous(name = "QCP (%)", breaks = seq(0, 100, 25), limits = c(0, 100)) +
  geom_text(
    data = mean_deviation_MPIW_per_model,
    aes(
      x = 70, y = 10,
      label = paste0(
        "paste(bar(delta)[QCP] == ", round(mean_absolute_deviation, 1),
        ", \", \", bar(PIW)[norm] == ", round(MPIW_norm_mean, 1), ")"
      ),
      color = model
    ),
    parse = TRUE,
    inherit.aes = FALSE,
    size = 3.7
  ) +

  geom_text(
    data = mean_deviation_MPIW_per_model,
    aes(
      x = 70, y = 25,
      label = paste0(
        "paste(widetilde(delta)[QCP] == ", round(median_absolute_deviation, 1),
        ", \", \", widetilde(PIW)[norm] == ", round(MPIW_norm_median, 1), ")"
      ),
      color = model
    ),
    parse = TRUE,
    inherit.aes = FALSE,
    size = 3.7
  )+
  theme_bw() +
  theme(
    panel.grid.minor = element_blank(),
    axis.title = element_text(size = 18, color = "black"),
    axis.text = element_text(size = 16, color = "black"),
    strip.text = element_text(size = 14, face = "bold"),
    legend.position = "none"  # no need for color legend since it's faceted by model
  ) +
  scale_color_manual(
    values = c(
      "OK" = "#222222",
      "TabPFN-KpR" = "#cc6699",
      "TabPFN" = "#009999",
      "TabPFN-RK" = "#e6b800"
    )
  ) +
  facet_wrap(~ model)
QCP_plot


ggsave("Figures/Fig4.tiff", plot = QCP_plot, dpi = 300,width = 10, height = 7, units = "in", device = "tiff")
