library(dplyr)
library(ggplot2)


predicted_stack_values_SOC <- c()
predicted_stack_values_Clay <- c()
predicted_stack_values_pH <- c()


for (i in 1:10){
  Nested_OK_pred_SOC <-read.csv(paste("Results/BB.72/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/BB.72/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_SOC  <-read.csv(paste("Results/BB.72/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_Clay <-read.csv(paste("Results/BB.72/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/BB.72/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_Clay  <-read.csv(paste("Results/BB.72/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_pH <-read.csv(paste("Results/BB.72/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_pH  <-read.csv(paste("Results/BB.72/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_pH  <-read.csv(paste("Results/BB.72/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)

  Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
  colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
  lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)

  Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
  colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
  lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)

  Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
  colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
  lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)


  OK_pred_SOC <-read.csv(paste("Results/BB.72/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_SOC  <-read.csv(paste("Results/BB.72/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_Clay <-read.csv(paste("Results/BB.72/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_Clay  <-read.csv(paste("Results/BB.72/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_pH <-read.csv(paste("Results/BB.72/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_pH  <-read.csv(paste("Results/BB.72/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)


  SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
  colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
  SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
  predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))


  Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
  colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
  Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
  predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))

  pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
  colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
  pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
  predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
}


write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/BB.72/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/BB.72/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/BB.72/Stack/pH_predictions_Stack.csv", row.names=FALSE)





predicted_stack_values_SOC <- c()
predicted_stack_values_Clay <- c()
predicted_stack_values_pH <- c()


for (i in 1:10){
  Nested_OK_pred_SOC <-read.csv(paste("Results/BB.250/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/BB.250/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_SOC  <-read.csv(paste("Results/BB.250/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_Clay <-read.csv(paste("Results/BB.250/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/BB.250/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_Clay  <-read.csv(paste("Results/BB.250/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_pH <-read.csv(paste("Results/BB.250/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_pH  <-read.csv(paste("Results/BB.250/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_pH  <-read.csv(paste("Results/BB.250/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)

  Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
  colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
  lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)

  Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
  colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
  lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)

  Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
  colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
  lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)


  OK_pred_SOC <-read.csv(paste("Results/BB.250/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_SOC  <-read.csv(paste("Results/BB.250/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_Clay <-read.csv(paste("Results/BB.250/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_Clay  <-read.csv(paste("Results/BB.250/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_pH <-read.csv(paste("Results/BB.250/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_pH  <-read.csv(paste("Results/BB.250/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)


  SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
  colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
  SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
  predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))


  Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
  colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
  Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
  predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))

  pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
  colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
  pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
  predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
}


write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/BB.250/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/BB.250/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/BB.250/Stack/pH_predictions_Stack.csv", row.names=FALSE)



predicted_stack_values_SOC <- c()
predicted_stack_values_Clay <- c()
predicted_stack_values_pH <- c()


for (i in 1:10){
  Nested_OK_pred_SOC <-read.csv(paste("Results/MG.112/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/MG.112/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_SOC  <-read.csv(paste("Results/MG.112/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_Clay <-read.csv(paste("Results/MG.112/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/MG.112/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_Clay  <-read.csv(paste("Results/MG.112/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_pH <-read.csv(paste("Results/MG.112/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_pH  <-read.csv(paste("Results/MG.112/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_pH  <-read.csv(paste("Results/MG.112/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)

  Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
  colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
  lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)

  Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
  colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
  lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)

  Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
  colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
  lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)


  OK_pred_SOC <-read.csv(paste("Results/MG.112/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_SOC  <-read.csv(paste("Results/MG.112/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_Clay <-read.csv(paste("Results/MG.112/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_Clay  <-read.csv(paste("Results/MG.112/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_pH <-read.csv(paste("Results/MG.112/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_pH  <-read.csv(paste("Results/MG.112/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)


  SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
  colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
  SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
  predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))


  Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
  colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
  Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
  predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))

  pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
  colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
  pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
  predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
}


write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/MG.112/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/MG.112/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/MG.112/Stack/pH_predictions_Stack.csv", row.names=FALSE)




predicted_stack_values_SOC <- c()
predicted_stack_values_Clay <- c()
predicted_stack_values_pH <- c()


for (i in 1:10){
  Nested_OK_pred_SOC <-read.csv(paste("Results/G.150/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/G.150/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_SOC  <-read.csv(paste("Results/G.150/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_Clay <-read.csv(paste("Results/G.150/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/G.150/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_Clay  <-read.csv(paste("Results/G.150/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)

  Nested_OK_pred_pH <-read.csv(paste("Results/G.150/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
  Nested_Vanilla_pred_pH  <-read.csv(paste("Results/G.150/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
  Nested_test_pH  <-read.csv(paste("Results/G.150/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)

  Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
  colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
  lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)

  Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
  colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
  lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)

  Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
  colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
  lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)


  OK_pred_SOC <-read.csv(paste("Results/G.150/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_SOC  <-read.csv(paste("Results/G.150/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_Clay <-read.csv(paste("Results/G.150/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_Clay  <-read.csv(paste("Results/G.150/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)

  OK_pred_pH <-read.csv(paste("Results/G.150/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
  Vanilla_pred_pH  <-read.csv(paste("Results/G.150/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)


  SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
  colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
  SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
  predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))


  Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
  colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
  Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
  predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))

  pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
  colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
  pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
  predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
}


write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/G.150/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/G.150/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/G.150/Stack/pH_predictions_Stack.csv", row.names=FALSE)







#
#
# predicted_stack_values_SOC <- c()
# predicted_stack_values_Clay <- c()
# predicted_stack_values_pH <- c()
#
#
# for (i in 1:10){
#   Nested_OK_pred_SOC <-read.csv(paste("Results/SA.112/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/SA.112/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_SOC  <-read.csv(paste("Results/SA.112/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_OK_pred_Clay <-read.csv(paste("Results/SA.112/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/SA.112/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_Clay  <-read.csv(paste("Results/SA.112/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_OK_pred_pH <-read.csv(paste("Results/SA.112/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_pH  <-read.csv(paste("Results/SA.112/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_pH  <-read.csv(paste("Results/SA.112/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
#   colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
#   lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)
#
#   Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
#   colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
#   lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)
#
#   Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
#   colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
#   lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)
#
#
#   OK_pred_SOC <-read.csv(paste("Results/SA.112/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_SOC  <-read.csv(paste("Results/SA.112/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#   OK_pred_Clay <-read.csv(paste("Results/SA.112/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_Clay  <-read.csv(paste("Results/SA.112/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#   OK_pred_pH <-read.csv(paste("Results/SA.112/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_pH  <-read.csv(paste("Results/SA.112/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#
#   SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
#   colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
#   SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
#   predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))
#
#
#   Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
#   colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
#   Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
#   predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))
#
#   pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
#   colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
#   pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
#   predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
# }
#
#
# write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/SA.112/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
# write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/SA.112/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
# write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/SA.112/Stack/pH_predictions_Stack.csv", row.names=FALSE)
#
#
#
#
#
#


#
# predicted_stack_values_SOC <- c()
# predicted_stack_values_Clay <- c()
# predicted_stack_values_pH <- c()
#
#
# for (i in 1:10){
#   Nested_OK_pred_SOC <-read.csv(paste("Results/RP.62/OK/Nested/SOC_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_SOC  <-read.csv(paste("Results/RP.62/Vanilla/Nested/SOC_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_SOC  <-read.csv(paste("Results/RP.62/Vanilla/Nested/SOC_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_OK_pred_Clay <-read.csv(paste("Results/RP.62/OK/Nested/Clay_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_Clay  <-read.csv(paste("Results/RP.62/Vanilla/Nested/Clay_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_Clay  <-read.csv(paste("Results/RP.62/Vanilla/Nested/Clay_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_OK_pred_pH <-read.csv(paste("Results/RP.62/OK/Nested/pH_predictions_OK_",i,".csv", sep=""), header=TRUE)
#   Nested_Vanilla_pred_pH  <-read.csv(paste("Results/RP.62/Vanilla/Nested/pH_predictions_Vanilla_",i,".csv", sep=""), header=TRUE)
#   Nested_test_pH  <-read.csv(paste("Results/RP.62/Vanilla/Nested/pH_test_",i,".csv", sep=""), header=TRUE)
#
#   Nested_bind_SOC <- cbind( Nested_OK_pred_SOC, Nested_Vanilla_pred_SOC, Nested_test_SOC)
#   colnames(Nested_bind_SOC) <-  c("SOC_OK_pred","SOC_TabPFN_pred","SOC_target")
#   lm_nested_SOC <- lm(SOC_target ~ ., data=Nested_bind_SOC)
#
#   Nested_bind_Clay <- cbind( Nested_OK_pred_Clay, Nested_Vanilla_pred_Clay, Nested_test_Clay)
#   colnames(Nested_bind_Clay) <-  c("Clay_OK_pred","Clay_TabPFN_pred","Clay_target")
#   lm_nested_Clay <- lm(Clay_target ~ ., data=Nested_bind_Clay)
#
#   Nested_bind_pH <- cbind( Nested_OK_pred_pH, Nested_Vanilla_pred_pH, Nested_test_pH)
#   colnames(Nested_bind_pH) <-  c("pH_OK_pred","pH_TabPFN_pred","pH_target")
#   lm_nested_pH <- lm(pH_target ~ ., data=Nested_bind_pH)
#
#
#   OK_pred_SOC <-read.csv(paste("Results/RP.62/OK/SOC_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_SOC  <-read.csv(paste("Results/RP.62/Vanilla/SOC_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#   OK_pred_Clay <-read.csv(paste("Results/RP.62/OK/Clay_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_Clay  <-read.csv(paste("Results/RP.62/Vanilla/Clay_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#   OK_pred_pH <-read.csv(paste("Results/RP.62/OK/pH_predictions_OK_fold_",i,".csv", sep=""), header=TRUE)
#   Vanilla_pred_pH  <-read.csv(paste("Results/RP.62/Vanilla/pH_predictions_Vanilla_fold_",i,".csv", sep=""), header=TRUE)
#
#
#   SOC_bind <- cbind(OK_pred_SOC, Vanilla_pred_SOC)
#   colnames(SOC_bind) <- c("SOC_OK_pred","SOC_TabPFN_pred")
#   SOC_stack_prediction <- predict(lm_nested_SOC, newdata=SOC_bind)
#   predicted_stack_values_SOC <- c(predicted_stack_values_SOC, as.vector(SOC_stack_prediction))
#
#
#   Clay_bind <- cbind(OK_pred_Clay, Vanilla_pred_Clay)
#   colnames(Clay_bind) <- c("Clay_OK_pred","Clay_TabPFN_pred")
#   Clay_stack_prediction <- predict(lm_nested_Clay, newdata=Clay_bind)
#   predicted_stack_values_Clay <- c(predicted_stack_values_Clay, as.vector(Clay_stack_prediction))
#
#   pH_bind <- cbind(OK_pred_pH, Vanilla_pred_pH)
#   colnames(pH_bind) <- c("pH_OK_pred","pH_TabPFN_pred")
#   pH_stack_prediction <- predict(lm_nested_pH, newdata=pH_bind)
#   predicted_stack_values_pH <- c(predicted_stack_values_pH, as.vector(pH_stack_prediction))
# }
#
#
# write.csv(data.frame("SOC_pred"=predicted_stack_values_SOC), file="Results/RP.62/Stack/SOC_predictions_Stack.csv", row.names=FALSE)
# write.csv(data.frame("Clay_pred"=predicted_stack_values_Clay), file="Results/RP.62/Stack/Clay_predictions_Stack.csv", row.names=FALSE)
# write.csv(data.frame("pH_pred"=predicted_stack_values_pH), file="Results/RP.62/Stack/pH_predictions_Stack.csv", row.names=FALSE)
