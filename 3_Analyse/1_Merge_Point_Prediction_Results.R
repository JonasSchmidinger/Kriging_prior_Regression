# In this script we compute the R2 them for all the different methods
# We also have included some older results where we combined KpR with coordinates and edf, but the results were in our opinion not interesting enough for the paper.
library(dplyr)

R2 <- function(y, y_hat) {
  1 - sum((y - y_hat)^2) / sum((y - mean(y))^2)
}



#
########
# read a csv
G.150_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-IDWpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-IDWpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-IDWpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))


BB.250_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-IDWpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-IDWpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-IDWpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))


BB.72_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-IDWpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-IDWpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-IDWpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))


MG.112_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-IDWpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-IDWpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-IDWpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))


RP.62_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-IDWpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-IDWpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-IDWpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))


SA.112_results_TabPFN_IDWpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-IDWpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/IDWpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/IDWpR/SOC_predictions_IDWpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-IDWpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/IDWpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/IDWpR/Clay_predictions_IDWpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-IDWpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/IDWpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/IDWpR/pH_predictions_IDWpR.csv"))$pH_pred)))










G.150_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


BB.250_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


BB.72_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


MG.112_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


RP.62_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))


SA.112_results_TabPFN_Vanilla <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Vanilla/SOC_predictions_Vanilla.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Vanilla/Clay_predictions_Vanilla.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Vanilla/pH_predictions_Vanilla.csv"))$pH_pred)))




G.150_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-KpR",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/KpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR/pH_predictions_KpR.csv"))$pH_pred)))


BB.250_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-KpR",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-KpR",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-KpR",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR/pH_predictions_KpR.csv"))$pH_pred)))


BB.72_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-KpR",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/KpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR/pH_predictions_KpR.csv"))$pH_pred)))


MG.112_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-KpR",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-KpR",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-KpR",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR/pH_predictions_KpR.csv"))$pH_pred)))


RP.62_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-KpR",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/KpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR/pH_predictions_KpR.csv"))$pH_pred)))


SA.112_results_TabPFN_KpR <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-KpR",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/KpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR/SOC_predictions_KpR.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-KpR",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/KpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR/Clay_predictions_KpR.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-KpR",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/KpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR/pH_predictions_KpR.csv"))$pH_pred)))











G.150_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-KNNpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-KNNpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-KNNpR",dataset="G.150",
                                               "R2"=R2((read.csv("Results/G.150/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))


BB.250_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-KNNpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-KNNpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-KNNpR",dataset="BB.250",
                                                "R2"=R2((read.csv("Results/BB.250/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))


BB.72_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-KNNpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-KNNpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-KNNpR",dataset="BB.72",
                                               "R2"=R2((read.csv("Results/BB.72/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))


MG.112_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-KNNpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-KNNpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-KNNpR",dataset="MG.112",
                                                "R2"=R2((read.csv("Results/MG.112/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))


RP.62_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                               model ="TabPFN-KNNpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                    data.frame(target_soil_property="Clay",
                                               model ="TabPFN-KNNpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                    data.frame(target_soil_property="pH",
                                               model ="TabPFN-KNNpR",dataset="RP.62",
                                               "R2"=R2((read.csv("Results/RP.62/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))


SA.112_results_TabPFN_KNNpR <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-KNNpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/KNNpR/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KNNpR/SOC_predictions_KNNpR.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-KNNpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/KNNpR/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KNNpR/Clay_predictions_KNNpR.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-KNNpR",dataset="SA.112",
                                                "R2"=R2((read.csv("Results/SA.112/KNNpR/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KNNpR/pH_predictions_KNNpR.csv"))$pH_pred)))







G.150_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN-RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN-RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN-RK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/RK/pH_predictions_RK.csv"))$pH_pred)))


BB.250_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-RK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-RK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-RK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/RK/pH_predictions_RK.csv"))$pH_pred)))


BB.72_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN-RK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN-RK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN-RK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/RK/pH_predictions_RK.csv"))$pH_pred)))


MG.112_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-RK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-RK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-RK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/RK/pH_predictions_RK.csv"))$pH_pred)))


RP.62_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="TabPFN-RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="TabPFN-RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="TabPFN-RK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/RK/pH_predictions_RK.csv"))$pH_pred)))


SA.112_results_TabPFN_RK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-RK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/RK/SOC_predictions_RK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-RK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/RK/Clay_predictions_RK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-RK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/RK/pH_predictions_RK.csv"))$pH_pred)))







G.150_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="G.150",
                                            "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/OK/pH_predictions_OK.csv"))$pH_pred)))


BB.250_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="OK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="OK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="OK",dataset="BB.250",
                                             "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/OK/pH_predictions_OK.csv"))$pH_pred)))


BB.72_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="BB.72",
                                            "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/OK/pH_predictions_OK.csv"))$pH_pred)))


MG.112_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="OK",dataset="MG.112",
                                             "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/OK/pH_predictions_OK.csv"))$pH_pred)))


RP.62_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                 data.frame(target_soil_property="Clay",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                 data.frame(target_soil_property="pH",
                                            model ="OK",dataset="RP.62",
                                            "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/OK/pH_predictions_OK.csv"))$pH_pred)))


SA.112_results_TabPFN_OK <- rbind(data.frame(target_soil_property="SOC",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/OK/SOC_predictions_OK.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/OK/Clay_predictions_OK.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="OK",dataset="SA.112",
                                             "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/OK/pH_predictions_OK.csv"))$pH_pred)))













G.150_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-Coordinates",dataset="G.150",
                                                     "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-Coordinates",dataset="G.150",
                                                     "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-Coordinates",dataset="G.150",
                                                     "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))


BB.250_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                      model ="TabPFN-Coordinates",dataset="BB.250",
                                                      "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                           data.frame(target_soil_property="Clay",
                                                      model ="TabPFN-Coordinates",dataset="BB.250",
                                                      "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                           data.frame(target_soil_property="pH",
                                                      model ="TabPFN-Coordinates",dataset="BB.250",
                                                      "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))


BB.72_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-Coordinates",dataset="BB.72",
                                                     "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-Coordinates",dataset="BB.72",
                                                     "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-Coordinates",dataset="BB.72",
                                                     "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))


MG.112_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                      model ="TabPFN-Coordinates",dataset="MG.112",
                                                      "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                           data.frame(target_soil_property="Clay",
                                                      model ="TabPFN-Coordinates",dataset="MG.112",
                                                      "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                           data.frame(target_soil_property="pH",
                                                      model ="TabPFN-Coordinates",dataset="MG.112",
                                                      "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))


RP.62_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-Coordinates",dataset="RP.62",
                                                     "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-Coordinates",dataset="RP.62",
                                                     "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-Coordinates",dataset="RP.62",
                                                     "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))


SA.112_results_TabPFN_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                      model ="TabPFN-Coordinates",dataset="SA.112",
                                                      "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Coordinates/SOC_predictions_Coordinates.csv"))$SOC_pred)),
                                           data.frame(target_soil_property="Clay",
                                                      model ="TabPFN-Coordinates",dataset="SA.112",
                                                      "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Coordinates/Clay_predictions_Coordinates.csv"))$Clay_pred)),
                                           data.frame(target_soil_property="pH",
                                                      model ="TabPFN-Coordinates",dataset="SA.112",
                                                      "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Coordinates/pH_predictions_Coordinates.csv"))$pH_pred)))





G.150_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                         model ="TabPFN-KpR_Coordinates",dataset="G.150",
                                                         "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                              data.frame(target_soil_property="Clay",
                                                         model ="TabPFN-KpR_Coordinates",dataset="G.150",
                                                         "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                              data.frame(target_soil_property="pH",
                                                         model ="TabPFN-KpR_Coordinates",dataset="G.150",
                                                         "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))


BB.250_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                          model ="TabPFN-KpR_Coordinates",dataset="BB.250",
                                                          "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                               data.frame(target_soil_property="Clay",
                                                          model ="TabPFN-KpR_Coordinates",dataset="BB.250",
                                                          "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                               data.frame(target_soil_property="pH",
                                                          model ="TabPFN-KpR_Coordinates",dataset="BB.250",
                                                          "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))


BB.72_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                         model ="TabPFN-KpR_Coordinates",dataset="BB.72",
                                                         "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                              data.frame(target_soil_property="Clay",
                                                         model ="TabPFN-KpR_Coordinates",dataset="BB.72",
                                                         "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                              data.frame(target_soil_property="pH",
                                                         model ="TabPFN-KpR_Coordinates",dataset="BB.72",
                                                         "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))


MG.112_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                          model ="TabPFN-KpR_Coordinates",dataset="MG.112",
                                                          "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                               data.frame(target_soil_property="Clay",
                                                          model ="TabPFN-KpR_Coordinates",dataset="MG.112",
                                                          "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                               data.frame(target_soil_property="pH",
                                                          model ="TabPFN-KpR_Coordinates",dataset="MG.112",
                                                          "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))


RP.62_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                         model ="TabPFN-KpR_Coordinates",dataset="RP.62",
                                                         "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                              data.frame(target_soil_property="Clay",
                                                         model ="TabPFN-KpR_Coordinates",dataset="RP.62",
                                                         "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                              data.frame(target_soil_property="pH",
                                                         model ="TabPFN-KpR_Coordinates",dataset="RP.62",
                                                         "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))


SA.112_results_TabPFN_KpR_Coordinates <- rbind(data.frame(target_soil_property="SOC",
                                                          model ="TabPFN-KpR_Coordinates",dataset="SA.112",
                                                          "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR_Coordinates/SOC_predictions_KpR_Coordinates.csv"))$SOC_pred)),
                                               data.frame(target_soil_property="Clay",
                                                          model ="TabPFN-KpR_Coordinates",dataset="SA.112",
                                                          "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR_Coordinates/Clay_predictions_KpR_Coordinates.csv"))$Clay_pred)),
                                               data.frame(target_soil_property="pH",
                                                          model ="TabPFN-KpR_Coordinates",dataset="SA.112",
                                                          "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR_Coordinates/pH_predictions_KpR_Coordinates.csv"))$pH_pred)))




G.150_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KNN_Matrix",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KNN_Matrix",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KNN_Matrix",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))


BB.250_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KNN_Matrix",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KNN_Matrix",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KNN_Matrix",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))


BB.72_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KNN_Matrix",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KNN_Matrix",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KNN_Matrix",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))


MG.112_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KNN_Matrix",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KNN_Matrix",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KNN_Matrix",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))


RP.62_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KNN_Matrix",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KNN_Matrix",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KNN_Matrix",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))


SA.112_results_TabPFN_KNN_Matrix <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KNN_Matrix",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KNN_Matrix/SOC_predictions_KNN_Matrix.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KNN_Matrix",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KNN_Matrix/Clay_predictions_KNN_Matrix.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KNN_Matrix",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KNN_Matrix/pH_predictions_KNN_Matrix.csv"))$pH_pred)))







G.150_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-EDF",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-EDF",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-EDF",dataset="G.150",
                                             "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/edf/pH_predictions_edf.csv"))$pH_pred)))


BB.250_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-EDF",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-EDF",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-EDF",dataset="BB.250",
                                              "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/edf/pH_predictions_edf.csv"))$pH_pred)))


BB.72_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-EDF",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-EDF",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-EDF",dataset="BB.72",
                                             "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/edf/pH_predictions_edf.csv"))$pH_pred)))


MG.112_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-EDF",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-EDF",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-EDF",dataset="MG.112",
                                              "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/edf/pH_predictions_edf.csv"))$pH_pred)))


RP.62_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                             model ="TabPFN-EDF",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                  data.frame(target_soil_property="Clay",
                                             model ="TabPFN-EDF",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                  data.frame(target_soil_property="pH",
                                             model ="TabPFN-EDF",dataset="RP.62",
                                             "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/edf/pH_predictions_edf.csv"))$pH_pred)))


SA.112_results_TabPFN_edf <- rbind(data.frame(target_soil_property="SOC",
                                              model ="TabPFN-EDF",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/edf/SOC_predictions_edf.csv"))$SOC_pred)),
                                   data.frame(target_soil_property="Clay",
                                              model ="TabPFN-EDF",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/edf/Clay_predictions_edf.csv"))$Clay_pred)),
                                   data.frame(target_soil_property="pH",
                                              model ="TabPFN-EDF",dataset="SA.112",
                                              "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/edf/pH_predictions_edf.csv"))$pH_pred)))


G.150_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-KpR_edf",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-KpR_edf",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-KpR_edf",dataset="G.150",
                                                 "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))


BB.250_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN-KpR_edf",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN-KpR_edf",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN-KpR_edf",dataset="BB.250",
                                                  "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))


BB.72_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-KpR_edf",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-KpR_edf",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-KpR_edf",dataset="BB.72",
                                                 "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))


MG.112_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN-KpR_edf",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN-KpR_edf",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN-KpR_edf",dataset="MG.112",
                                                  "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))


RP.62_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-KpR_edf",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-KpR_edf",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-KpR_edf",dataset="RP.62",
                                                 "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))


SA.112_results_TabPFN_KpR_edf <- rbind(data.frame(target_soil_property="SOC",
                                                  model ="TabPFN-KpR_edf",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR_edf/SOC_predictions_KpR_edf.csv"))$SOC_pred)),
                                       data.frame(target_soil_property="Clay",
                                                  model ="TabPFN-KpR_edf",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR_edf/Clay_predictions_KpR_edf.csv"))$Clay_pred)),
                                       data.frame(target_soil_property="pH",
                                                  model ="TabPFN-KpR_edf",dataset="SA.112",
                                                  "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR_edf/pH_predictions_KpR_edf.csv"))$pH_pred)))








G.150_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-LOO RK",dataset="G.150",
                                                "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-LOO RK",dataset="G.150",
                                                "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-LOO RK",dataset="G.150",
                                                "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))


BB.250_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-LOO RK",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-LOO RK",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-LOO RK",dataset="BB.250",
                                                 "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))


BB.72_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-LOO RK",dataset="BB.72",
                                                "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-LOO RK",dataset="BB.72",
                                                "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-LOO RK",dataset="BB.72",
                                                "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))


MG.112_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-LOO RK",dataset="MG.112",
                                                 "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-LOO RK",dataset="MG.112",
                                                 "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-LOO RK",dataset="MG.112",
                                                 "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))


RP.62_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                model ="TabPFN-LOO RK",dataset="RP.62",
                                                "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                     data.frame(target_soil_property="Clay",
                                                model ="TabPFN-LOO RK",dataset="RP.62",
                                                "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                     data.frame(target_soil_property="pH",
                                                model ="TabPFN-LOO RK",dataset="RP.62",
                                                "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))


SA.112_results_TabPFN_LOO_RK <- rbind(data.frame(target_soil_property="SOC",
                                                 model ="TabPFN-LOO RK",dataset="SA.112",
                                                 "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/LOO_RK/SOC_predictions_LOO_RK.csv"))$SOC_pred)),
                                      data.frame(target_soil_property="Clay",
                                                 model ="TabPFN-LOO RK",dataset="SA.112",
                                                 "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/LOO_RK/Clay_predictions_LOO_RK.csv"))$Clay_pred)),
                                      data.frame(target_soil_property="pH",
                                                 model ="TabPFN-LOO RK",dataset="SA.112",
                                                 "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/LOO_RK/pH_predictions_LOO_RK.csv"))$pH_pred)))

















G.150_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                        model ="Stack:TabPFN+OK",dataset="G.150",
                                        "R2"=R2((read.csv("Results/G.150/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                             data.frame(target_soil_property="Clay",
                                        model ="Stack:TabPFN+OK",dataset="G.150",
                                        "R2"=R2((read.csv("Results/G.150/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                             data.frame(target_soil_property="pH",
                                        model ="Stack:TabPFN+OK",dataset="G.150",
                                        "R2"=R2((read.csv("Results/G.150/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/G.150/Stack/pH_predictions_Stack.csv"))$pH_pred)))


BB.250_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                         model ="Stack:TabPFN+OK",dataset="BB.250",
                                         "R2"=R2((read.csv("Results/BB.250/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                              data.frame(target_soil_property="Clay",
                                         model ="Stack:TabPFN+OK",dataset="BB.250",
                                         "R2"=R2((read.csv("Results/BB.250/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                              data.frame(target_soil_property="pH",
                                         model ="Stack:TabPFN+OK",dataset="BB.250",
                                         "R2"=R2((read.csv("Results/BB.250/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/Stack/pH_predictions_Stack.csv"))$pH_pred)))


BB.72_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                        model ="Stack:TabPFN+OK",dataset="BB.72",
                                        "R2"=R2((read.csv("Results/BB.72/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                             data.frame(target_soil_property="Clay",
                                        model ="Stack:TabPFN+OK",dataset="BB.72",
                                        "R2"=R2((read.csv("Results/BB.72/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                             data.frame(target_soil_property="pH",
                                        model ="Stack:TabPFN+OK",dataset="BB.72",
                                        "R2"=R2((read.csv("Results/BB.72/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/Stack/pH_predictions_Stack.csv"))$pH_pred)))



MG.112_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                         model ="Stack:TabPFN+OK",dataset="MG.112",
                                         "R2"=R2((read.csv("Results/MG.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                              data.frame(target_soil_property="Clay",
                                         model ="Stack:TabPFN+OK",dataset="MG.112",
                                         "R2"=R2((read.csv("Results/MG.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                              data.frame(target_soil_property="pH",
                                         model ="Stack:TabPFN+OK",dataset="MG.112",
                                         "R2"=R2((read.csv("Results/MG.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/Stack/pH_predictions_Stack.csv"))$pH_pred)))


RP.62_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                        model ="Stack:TabPFN+OK",dataset="RP.62",
                                        "R2"=R2((read.csv("Results/RP.62/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                             data.frame(target_soil_property="Clay",
                                        model ="Stack:TabPFN+OK",dataset="RP.62",
                                        "R2"=R2((read.csv("Results/RP.62/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                             data.frame(target_soil_property="pH",
                                        model ="Stack:TabPFN+OK",dataset="RP.62",
                                        "R2"=R2((read.csv("Results/RP.62/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/Stack/pH_predictions_Stack.csv"))$pH_pred)))


SA.112_results_Stack <- rbind(data.frame(target_soil_property="SOC",
                                         model ="Stack:TabPFN+OK",dataset="SA.112",
                                         "R2"=R2((read.csv("Results/SA.112/Vanilla/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/Stack/SOC_predictions_Stack.csv"))$SOC_pred)),
                              data.frame(target_soil_property="Clay",
                                         model ="Stack:TabPFN+OK",dataset="SA.112",
                                         "R2"=R2((read.csv("Results/SA.112/Vanilla/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/Stack/Clay_predictions_Stack.csv"))$Clay_pred)),
                              data.frame(target_soil_property="pH",
                                         model ="Stack:TabPFN+OK",dataset="SA.112",
                                         "R2"=R2((read.csv("Results/SA.112/Vanilla/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/Stack/pH_predictions_Stack.csv"))$pH_pred)))













G.150_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KpR_no_var",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/G.150/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KpR_no_var",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/G.150/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KpR_no_var",dataset="G.150",
                                                    "R2"=R2((read.csv("Results/G.150/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/G.150/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))


BB.250_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KpR_no_var",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.250/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KpR_no_var",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.250/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KpR_no_var",dataset="BB.250",
                                                     "R2"=R2((read.csv("Results/BB.250/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/BB.250/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))


BB.72_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KpR_no_var",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/BB.72/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KpR_no_var",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/BB.72/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KpR_no_var",dataset="BB.72",
                                                    "R2"=R2((read.csv("Results/BB.72/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/BB.72/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))


MG.112_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KpR_no_var",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/MG.112/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KpR_no_var",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/MG.112/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KpR_no_var",dataset="MG.112",
                                                     "R2"=R2((read.csv("Results/MG.112/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/MG.112/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))


RP.62_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                    model ="TabPFN-KpR_no_var",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/RP.62/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                         data.frame(target_soil_property="Clay",
                                                    model ="TabPFN-KpR_no_var",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/RP.62/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                         data.frame(target_soil_property="pH",
                                                    model ="TabPFN-KpR_no_var",dataset="RP.62",
                                                    "R2"=R2((read.csv("Results/RP.62/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/RP.62/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))


SA.112_results_TabPFN_KpR_no_var <- rbind(data.frame(target_soil_property="SOC",
                                                     model ="TabPFN-KpR_no_var",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/KpR_no_var/SOC_test.csv"))$SOC_target,(read.csv("Results/SA.112/KpR_no_var/SOC_predictions_KpR_no_var.csv"))$SOC_pred)),
                                          data.frame(target_soil_property="Clay",
                                                     model ="TabPFN-KpR_no_var",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/KpR_no_var/Clay_test.csv"))$Clay_target,(read.csv("Results/SA.112/KpR_no_var/Clay_predictions_KpR_no_var.csv"))$Clay_pred)),
                                          data.frame(target_soil_property="pH",
                                                     model ="TabPFN-KpR_no_var",dataset="SA.112",
                                                     "R2"=R2((read.csv("Results/SA.112/KpR_no_var/pH_test.csv"))$pH_target,(read.csv("Results/SA.112/KpR_no_var/pH_predictions_KpR_no_var.csv"))$pH_pred)))



#
Results <- rbind(SA.112_results_TabPFN_KpR,BB.250_results_TabPFN_KpR,G.150_results_TabPFN_KpR,BB.72_results_TabPFN_KpR,MG.112_results_TabPFN_KpR,RP.62_results_TabPFN_KpR
                 ,SA.112_results_TabPFN_KpR_no_var,BB.250_results_TabPFN_KpR_no_var,G.150_results_TabPFN_KpR_no_var,BB.72_results_TabPFN_KpR_no_var,MG.112_results_TabPFN_KpR_no_var,RP.62_results_TabPFN_KpR_no_var
                 ,SA.112_results_TabPFN_IDWpR,BB.250_results_TabPFN_IDWpR,G.150_results_TabPFN_IDWpR,BB.72_results_TabPFN_IDWpR,MG.112_results_TabPFN_IDWpR,RP.62_results_TabPFN_IDWpR
                 ,SA.112_results_TabPFN_Vanilla,BB.250_results_TabPFN_Vanilla,G.150_results_TabPFN_Vanilla,BB.72_results_TabPFN_Vanilla,MG.112_results_TabPFN_Vanilla,RP.62_results_TabPFN_Vanilla
                 ,SA.112_results_TabPFN_OK,BB.250_results_TabPFN_OK,G.150_results_TabPFN_OK,BB.72_results_TabPFN_OK,MG.112_results_TabPFN_OK,RP.62_results_TabPFN_OK
                 ,SA.112_results_TabPFN_RK,BB.250_results_TabPFN_RK,G.150_results_TabPFN_RK,BB.72_results_TabPFN_RK,MG.112_results_TabPFN_RK,RP.62_results_TabPFN_RK
                 ,SA.112_results_TabPFN_LOO_RK,BB.250_results_TabPFN_LOO_RK,G.150_results_TabPFN_LOO_RK,BB.72_results_TabPFN_LOO_RK,MG.112_results_TabPFN_LOO_RK,RP.62_results_TabPFN_LOO_RK
                 ,SA.112_results_TabPFN_Coordinates,BB.250_results_TabPFN_Coordinates,G.150_results_TabPFN_Coordinates,BB.72_results_TabPFN_Coordinates,MG.112_results_TabPFN_Coordinates,RP.62_results_TabPFN_Coordinates
                 ,SA.112_results_TabPFN_KpR_Coordinates,BB.250_results_TabPFN_KpR_Coordinates,G.150_results_TabPFN_KpR_Coordinates,BB.72_results_TabPFN_KpR_Coordinates,MG.112_results_TabPFN_KpR_Coordinates,RP.62_results_TabPFN_KpR_Coordinates
                 ,SA.112_results_TabPFN_KNN_Matrix,BB.250_results_TabPFN_KNN_Matrix,G.150_results_TabPFN_KNN_Matrix,BB.72_results_TabPFN_KNN_Matrix,MG.112_results_TabPFN_KNN_Matrix,RP.62_results_TabPFN_KNN_Matrix
                 ,SA.112_results_TabPFN_edf,BB.250_results_TabPFN_edf,G.150_results_TabPFN_edf,BB.72_results_TabPFN_edf,MG.112_results_TabPFN_edf,RP.62_results_TabPFN_edf
                 ,SA.112_results_TabPFN_KpR_edf,BB.250_results_TabPFN_KpR_edf,G.150_results_TabPFN_KpR_edf,BB.72_results_TabPFN_KpR_edf,MG.112_results_TabPFN_KpR_edf,RP.62_results_TabPFN_KpR_edf
                 ,SA.112_results_TabPFN_KNNpR,BB.250_results_TabPFN_KNNpR,G.150_results_TabPFN_KNNpR,BB.72_results_TabPFN_KNNpR,MG.112_results_TabPFN_KNNpR,RP.62_results_TabPFN_KNNpR
                 ,SA.112_results_Stack,BB.250_results_Stack,G.150_results_Stack,BB.72_results_Stack,MG.112_results_Stack,RP.62_results_Stack)

Results

BB.72_results_TabPFN_LOO_RK
BB.72_results_TabPFN_RK

RP.62_results_TabPFN_LOO_RK
RP.62_results_TabPFN_RK

SA.112_results_TabPFN_LOO_RK
SA.112_results_TabPFN_RK

MG.112_results_TabPFN_LOO_RK
MG.112_results_TabPFN_RK

write.csv(Results, file = "Results/Results_benchmark/Results_KpR_benchmark/Point_prediction_results.csv", row.names = FALSE)
