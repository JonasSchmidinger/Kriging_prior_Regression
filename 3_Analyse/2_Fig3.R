# In this script we create the correlation plot of the main four methods
library(dplyr)
library(ggplot2)
library(ggcorrplot)



G.150_Vanilla_SOC<-read.csv("Results/G.150/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
G.150_Vanilla_Clay<-read.csv("Results/G.150/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
G.150_Vanilla_pH<-read.csv("Results/G.150/Vanilla/pH_predictions_vanilla.csv")$pH_pred


BB.250_Vanilla_SOC<-read.csv("Results/BB.250/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
BB.250_Vanilla_Clay<-read.csv("Results/BB.250/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
BB.250_Vanilla_pH<-read.csv("Results/BB.250/Vanilla/pH_predictions_vanilla.csv")$pH_pred


BB.72_Vanilla_SOC<-read.csv("Results/BB.72/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
BB.72_Vanilla_Clay<-read.csv("Results/BB.72/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
BB.72_Vanilla_pH<-read.csv("Results/BB.72/Vanilla/pH_predictions_vanilla.csv")$pH_pred


MG.112_Vanilla_SOC<-read.csv("Results/MG.112/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
MG.112_Vanilla_Clay<-read.csv("Results/MG.112/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
MG.112_Vanilla_pH<-read.csv("Results/MG.112/Vanilla/pH_predictions_vanilla.csv")$pH_pred


RP.62_Vanilla_SOC<-read.csv("Results/RP.62/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
RP.62_Vanilla_Clay<-read.csv("Results/RP.62/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
RP.62_Vanilla_pH<-read.csv("Results/RP.62/Vanilla/pH_predictions_vanilla.csv")$pH_pred


SA.112_Vanilla_SOC<-read.csv("Results/SA.112/Vanilla/SOC_predictions_vanilla.csv")$SOC_pred
SA.112_Vanilla_Clay<-read.csv("Results/SA.112/Vanilla/Clay_predictions_vanilla.csv")$Clay_pred
SA.112_Vanilla_pH<-read.csv("Results/SA.112/Vanilla/pH_predictions_vanilla.csv")$pH_pred


###


G.150_KpR_SOC<-read.csv("Results/G.150/KpR/SOC_predictions_KpR.csv")$SOC_pred
G.150_KpR_Clay<-read.csv("Results/G.150/KpR/Clay_predictions_KpR.csv")$Clay_pred
G.150_KpR_pH<-read.csv("Results/G.150/KpR/pH_predictions_KpR.csv")$pH_pred


BB.250_KpR_SOC<-read.csv("Results/BB.250/KpR/SOC_predictions_KpR.csv")$SOC_pred
BB.250_KpR_Clay<-read.csv("Results/BB.250/KpR/Clay_predictions_KpR.csv")$Clay_pred
BB.250_KpR_pH<-read.csv("Results/BB.250/KpR/pH_predictions_KpR.csv")$pH_pred


BB.72_KpR_SOC<-read.csv("Results/BB.72/KpR/SOC_predictions_KpR.csv")$SOC_pred
BB.72_KpR_Clay<-read.csv("Results/BB.72/KpR/Clay_predictions_KpR.csv")$Clay_pred
BB.72_KpR_pH<-read.csv("Results/BB.72/KpR/pH_predictions_KpR.csv")$pH_pred


MG.112_KpR_SOC<-read.csv("Results/MG.112/KpR/SOC_predictions_KpR.csv")$SOC_pred
MG.112_KpR_Clay<-read.csv("Results/MG.112/KpR/Clay_predictions_KpR.csv")$Clay_pred
MG.112_KpR_pH<-read.csv("Results/MG.112/KpR/pH_predictions_KpR.csv")$pH_pred


RP.62_KpR_SOC<-read.csv("Results/RP.62/KpR/SOC_predictions_KpR.csv")$SOC_pred
RP.62_KpR_Clay<-read.csv("Results/RP.62/KpR/Clay_predictions_KpR.csv")$Clay_pred
RP.62_KpR_pH<-read.csv("Results/RP.62/KpR/pH_predictions_KpR.csv")$pH_pred


SA.112_KpR_SOC<-read.csv("Results/SA.112/KpR/SOC_predictions_KpR.csv")$SOC_pred
SA.112_KpR_Clay<-read.csv("Results/SA.112/KpR/Clay_predictions_KpR.csv")$Clay_pred
SA.112_KpR_pH<-read.csv("Results/SA.112/KpR/pH_predictions_KpR.csv")$pH_pred



###


G.150_RK_SOC<-read.csv("Results/G.150/RK/SOC_predictions_RK.csv")$SOC_pred
G.150_RK_Clay<-read.csv("Results/G.150/RK/Clay_predictions_RK.csv")$Clay_pred
G.150_RK_pH<-read.csv("Results/G.150/RK/pH_predictions_RK.csv")$pH_pred


BB.250_RK_SOC<-read.csv("Results/BB.250/RK/SOC_predictions_RK.csv")$SOC_pred
BB.250_RK_Clay<-read.csv("Results/BB.250/RK/Clay_predictions_RK.csv")$Clay_pred
BB.250_RK_pH<-read.csv("Results/BB.250/RK/pH_predictions_RK.csv")$pH_pred


BB.72_RK_SOC<-read.csv("Results/BB.72/RK/SOC_predictions_RK.csv")$SOC_pred
BB.72_RK_Clay<-read.csv("Results/BB.72/RK/Clay_predictions_RK.csv")$Clay_pred
BB.72_RK_pH<-read.csv("Results/BB.72/RK/pH_predictions_RK.csv")$pH_pred


MG.112_RK_SOC<-read.csv("Results/MG.112/RK/SOC_predictions_RK.csv")$SOC_pred
MG.112_RK_Clay<-read.csv("Results/MG.112/RK/Clay_predictions_RK.csv")$Clay_pred
MG.112_RK_pH<-read.csv("Results/MG.112/RK/pH_predictions_RK.csv")$pH_pred


RP.62_RK_SOC<-read.csv("Results/RP.62/RK/SOC_predictions_RK.csv")$SOC_pred
RP.62_RK_Clay<-read.csv("Results/RP.62/RK/Clay_predictions_RK.csv")$Clay_pred
RP.62_RK_pH<-read.csv("Results/RP.62/RK/pH_predictions_RK.csv")$pH_pred


SA.112_RK_SOC<-read.csv("Results/SA.112/RK/SOC_predictions_RK.csv")$SOC_pred
SA.112_RK_Clay<-read.csv("Results/SA.112/RK/Clay_predictions_RK.csv")$Clay_pred
SA.112_RK_pH<-read.csv("Results/SA.112/RK/pH_predictions_RK.csv")$pH_pred



###


G.150_OK_SOC<-read.csv("Results/G.150/OK/SOC_predictions_OK.csv")$SOC_pred
G.150_OK_Clay<-read.csv("Results/G.150/OK/Clay_predictions_OK.csv")$Clay_pred
G.150_OK_pH<-read.csv("Results/G.150/OK/pH_predictions_OK.csv")$pH_pred


BB.250_OK_SOC<-read.csv("Results/BB.250/OK/SOC_predictions_OK.csv")$SOC_pred
BB.250_OK_Clay<-read.csv("Results/BB.250/OK/Clay_predictions_OK.csv")$Clay_pred
BB.250_OK_pH<-read.csv("Results/BB.250/OK/pH_predictions_OK.csv")$pH_pred


BB.72_OK_SOC<-read.csv("Results/BB.72/OK/SOC_predictions_OK.csv")$SOC_pred
BB.72_OK_Clay<-read.csv("Results/BB.72/OK/Clay_predictions_OK.csv")$Clay_pred
BB.72_OK_pH<-read.csv("Results/BB.72/OK/pH_predictions_OK.csv")$pH_pred


MG.112_OK_SOC<-read.csv("Results/MG.112/OK/SOC_predictions_OK.csv")$SOC_pred
MG.112_OK_Clay<-read.csv("Results/MG.112/OK/Clay_predictions_OK.csv")$Clay_pred
MG.112_OK_pH<-read.csv("Results/MG.112/OK/pH_predictions_OK.csv")$pH_pred


RP.62_OK_SOC<-read.csv("Results/RP.62/OK/SOC_predictions_OK.csv")$SOC_pred
RP.62_OK_Clay<-read.csv("Results/RP.62/OK/Clay_predictions_OK.csv")$Clay_pred
RP.62_OK_pH<-read.csv("Results/RP.62/OK/pH_predictions_OK.csv")$pH_pred


SA.112_OK_SOC<-read.csv("Results/SA.112/OK/SOC_predictions_OK.csv")$SOC_pred
SA.112_OK_Clay<-read.csv("Results/SA.112/OK/Clay_predictions_OK.csv")$Clay_pred
SA.112_OK_pH<-read.csv("Results/SA.112/OK/pH_predictions_OK.csv")$pH_pred





G.150_predictions_SOC <-data.frame("OK"=G.150_OK_SOC, "TabPFN-RK"=G.150_RK_SOC, "TabPFN-KpR"=G.150_KpR_SOC, "TabPFN"=G.150_Vanilla_SOC)
G.150_cor_matrix_SOC <- cor(G.150_predictions_SOC)

corrplot::corrplot(G.150_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="G.150 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




G.150_predictions_Clay <-data.frame("OK"=G.150_OK_Clay, "TabPFN-RK"=G.150_RK_Clay, "TabPFN-KpR"=G.150_KpR_Clay, "TabPFN"=G.150_Vanilla_Clay)
G.150_cor_matrix_Clay <- cor(G.150_predictions_Clay)


corrplot::corrplot(G.150_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="G.150 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




G.150_predictions_pH <-data.frame("OK"=G.150_OK_pH, "TabPFN-RK"=G.150_RK_pH, "TabPFN-KpR"=G.150_KpR_pH, "TabPFN"=G.150_Vanilla_pH)
G.150_cor_matrix_pH <- cor(G.150_predictions_pH)


corrplot::corrplot(G.150_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="G.150 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)






BB.250_predictions_SOC <-data.frame("OK"=BB.250_OK_SOC, "TabPFN-RK"=BB.250_RK_SOC, "TabPFN-KpR"=BB.250_KpR_SOC, "TabPFN"=BB.250_Vanilla_SOC)
BB.250_cor_matrix_SOC <- cor(BB.250_predictions_SOC)


corrplot::corrplot(BB.250_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.250 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




BB.250_predictions_Clay <-data.frame("OK"=BB.250_OK_Clay, "TabPFN-RK"=BB.250_RK_Clay, "TabPFN-KpR"=BB.250_KpR_Clay, "TabPFN"=BB.250_Vanilla_Clay)
BB.250_cor_matrix_Clay <- cor(BB.250_predictions_Clay)


corrplot::corrplot(BB.250_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.250 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




BB.250_predictions_pH <-data.frame("OK"=BB.250_OK_pH, "TabPFN-RK"=BB.250_RK_pH, "TabPFN-KpR"=BB.250_KpR_pH, "TabPFN"=BB.250_Vanilla_pH)
BB.250_cor_matrix_pH <- cor(BB.250_predictions_pH)


corrplot::corrplot(BB.250_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.250 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)









BB.72_predictions_SOC <-data.frame("OK"=BB.72_OK_SOC, "TabPFN-RK"=BB.72_RK_SOC, "TabPFN-KpR"=BB.72_KpR_SOC, "TabPFN"=BB.72_Vanilla_SOC)
BB.72_cor_matrix_SOC <- cor(BB.72_predictions_SOC)


corrplot::corrplot(BB.72_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.72 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




BB.72_predictions_Clay <-data.frame("OK"=BB.72_OK_Clay, "TabPFN-RK"=BB.72_RK_Clay, "TabPFN-KpR"=BB.72_KpR_Clay, "TabPFN"=BB.72_Vanilla_Clay)
BB.72_cor_matrix_Clay <- cor(BB.72_predictions_Clay)


corrplot::corrplot(BB.72_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.72 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




BB.72_predictions_pH <-data.frame("OK"=BB.72_OK_pH, "TabPFN-RK"=BB.72_RK_pH, "TabPFN-KpR"=BB.72_KpR_pH, "TabPFN"=BB.72_Vanilla_pH)
BB.72_cor_matrix_pH <- cor(BB.72_predictions_pH)


corrplot::corrplot(BB.72_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="BB.72 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)










##########
SA.112_predictions_SOC <-data.frame("OK"=SA.112_OK_SOC, "TabPFN-RK"=SA.112_RK_SOC, "TabPFN-KpR"=SA.112_KpR_SOC, "TabPFN"=SA.112_Vanilla_SOC)
SA.112_cor_matrix_SOC <- cor(SA.112_predictions_SOC)


corrplot::corrplot(SA.112_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="SA.112 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




SA.112_predictions_Clay <-data.frame("OK"=SA.112_OK_Clay, "TabPFN-RK"=SA.112_RK_Clay, "TabPFN-KpR"=SA.112_KpR_Clay, "TabPFN"=SA.112_Vanilla_Clay)
SA.112_cor_matrix_Clay <- cor(SA.112_predictions_Clay)


corrplot::corrplot(SA.112_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="SA.112 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




SA.112_predictions_pH <-data.frame("OK"=SA.112_OK_pH, "TabPFN-RK"=SA.112_RK_pH, "TabPFN-KpR"=SA.112_KpR_pH, "TabPFN"=SA.112_Vanilla_pH)
SA.112_cor_matrix_pH <- cor(SA.112_predictions_pH)


corrplot::corrplot(SA.112_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="SA.112 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)


###

RP.62_predictions_SOC <-data.frame("OK"=RP.62_OK_SOC, "TabPFN-RK"=RP.62_RK_SOC, "TabPFN-KpR"=RP.62_KpR_SOC, "TabPFN"=RP.62_Vanilla_SOC)
RP.62_cor_matrix_SOC <- cor(RP.62_predictions_SOC)


corrplot::corrplot(RP.62_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="RP.62 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




RP.62_predictions_Clay <-data.frame("OK"=RP.62_OK_Clay, "TabPFN-RK"=RP.62_RK_Clay, "TabPFN-KpR"=RP.62_KpR_Clay, "TabPFN"=RP.62_Vanilla_Clay)
RP.62_cor_matrix_Clay <- cor(RP.62_predictions_Clay)


corrplot::corrplot(RP.62_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="RP.62 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




RP.62_predictions_pH <-data.frame("OK"=RP.62_OK_pH, "TabPFN-RK"=RP.62_RK_pH, "TabPFN-KpR"=RP.62_KpR_pH, "TabPFN"=RP.62_Vanilla_pH)
RP.62_cor_matrix_pH <- cor(RP.62_predictions_pH)


corrplot::corrplot(RP.62_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="RP.62 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)






MG.112_predictions_SOC <-data.frame("OK"=MG.112_OK_SOC, "TabPFN-RK"=MG.112_RK_SOC, "TabPFN-KpR"=MG.112_KpR_SOC, "TabPFN"=MG.112_Vanilla_SOC)
MG.112_cor_matrix_SOC <- cor(MG.112_predictions_SOC)


corrplot::corrplot(MG.112_cor_matrix_SOC, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="MG.112 SOC predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




MG.112_predictions_Clay <-data.frame("OK"=MG.112_OK_Clay, "TabPFN-RK"=MG.112_RK_Clay, "TabPFN-KpR"=MG.112_KpR_Clay, "TabPFN"=MG.112_Vanilla_Clay)
MG.112_cor_matrix_Clay <- cor(MG.112_predictions_Clay)


corrplot::corrplot(MG.112_cor_matrix_Clay, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="MG.112 Clay predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




MG.112_predictions_pH <-data.frame("OK"=MG.112_OK_pH, "TabPFN-RK"=MG.112_RK_pH, "TabPFN-KpR"=MG.112_KpR_pH, "TabPFN"=MG.112_Vanilla_pH)
MG.112_cor_matrix_pH <- cor(MG.112_predictions_pH)


corrplot::corrplot(MG.112_cor_matrix_pH, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="MG.112 pH predictions correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




total_correlation<-  (G.150_cor_matrix_SOC+G.150_cor_matrix_Clay+G.150_cor_matrix_pH+
                        BB.250_cor_matrix_SOC+BB.250_cor_matrix_Clay+BB.250_cor_matrix_pH+
                        SA.112_cor_matrix_SOC+SA.112_cor_matrix_Clay+SA.112_cor_matrix_pH+
                        RP.62_cor_matrix_SOC+RP.62_cor_matrix_Clay+RP.62_cor_matrix_pH+
                        MG.112_cor_matrix_SOC+MG.112_cor_matrix_Clay+MG.112_cor_matrix_pH+
                        BB.72_cor_matrix_SOC+BB.72_cor_matrix_Clay+BB.72_cor_matrix_pH)

total_correlation_corrplot<- total_correlation/18
corrplot::corrplot(total_correlation_corrplot, method = "number", type = "upper", tl.col = "black", tl.srt = 45, title="Total correlation matrix", mar=c(0,0,1,0), number.cex=0.7)




old_names <- c("TabPFN.RK", "TabPFN.KpR")
new_names <- c("TabPFN-RK", "TabPFN-KpR")

colnames(total_correlation_corrplot)[colnames(total_correlation_corrplot) %in% old_names] <- new_names
rownames(total_correlation_corrplot)[rownames(total_correlation_corrplot) %in% old_names] <- new_names



corrplot_predictions <- ggcorrplot(total_correlation_corrplot,
                                   type = "lower",
                                   outline.color = "grey",
                                   lab_size = 5,
                                   lab = TRUE)+
  scale_fill_gradient(breaks=c(0.8,0.9, 1), limit=c(0.77, 1.02), low="darkgrey", high = "brown3")+
  labs(fill = "Correlation (r)")+
  guides(fill = guide_colorbar(
    title.vjust = 0.5,
    frame.colour = "black",  # Color of the box around the legend
    ticks.colour = "black"
  ))+
  theme(axis.text.x = element_text(size = 14, color = "black"),   # Customize x-axis text size and color
        axis.text.y = element_text(size = 14, color = "black"),
        legend.title = element_text(size = 16),      # Customize legend title size
        plot.title = element_text(size = 18, hjust=0.5),      # Customize legend title size
        legend.text = element_text(size = 14),       # Customize legend text size
        legend.key.size = unit(1.5, "lines"),                # Remove grid
        panel.border = element_blank())  # Customize y-axis text size and color
corrplot_predictions


ggsave("Figures/Fig3.tiff", plot = corrplot_predictions, dpi = 300,width = 6, height = 6, units = "in", device = "tiff")





