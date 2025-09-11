# In this script we compute plots about the dataset and model dependent performance
library(LimeSoDa)
library(automap)
library(sf)
library(sp)
library(ggplot2)
library(gstat)
library(dplyr)
library(ape)
library(units)
library(ggpubr)
library(tidyr)
library(spdep)
library(e1071)


Data_Model_characteristics <- read.csv("Results/Results_benchmark/Results_KpR_benchmark/Data_Model_characteristics.csv")

R2_results <-read.csv("Results/Results_benchmark/Results_KpR_benchmark/Point_prediction_results.csv", header = TRUE, sep = ",")
R2_results_joined <- merge(R2_results, Data_Model_characteristics, by = c("dataset", "target_soil_property"))

R2_results_joined_relevant_models <- R2_results_joined %>%
  filter(model %in% c("OK", "TabPFN", "TabPFN-KpR"))
R2_results_joined_relevant_models




df_delta <- R2_results_joined %>%
  filter(model %in% c("TabPFN-KpR", "TabPFN","OK")) %>%
  dplyr::select(target_soil_property, dataset, model, R2,moran_I,moran_I_var,SD,Samplesize,moran_I_error,fraction_outliers,skewness,Number_PSS,moran_I_error_OK, CoV ) %>%
  pivot_wider(names_from = model, values_from = R2) %>%
  mutate(
    R2_delta_KpR_T = `TabPFN-KpR` - `TabPFN`,
    R2_delta_KpR_OK = `TabPFN-KpR` - `OK`,
    R2_TabPFN = `TabPFN`,
    R2_OK = `OK`,
    R2_KpR = `TabPFN-KpR`,
    R2_delta_T_OK = `TabPFN` - `OK`,
    model = "Delta TabPFN-KpR & TabPFN"
  ) %>%
  dplyr::select(target_soil_property, dataset, model, R2_delta_KpR_T, R2_delta_KpR_OK,moran_I,R2_TabPFN,R2_delta_T_OK,R2_OK,SD,Samplesize,moran_I_error,R2_KpR,fraction_outliers,skewness,moran_I_error_OK,moran_I_var,Number_PSS, CoV)

df_delta

df_delta$color_group <- ifelse(df_delta$R2_delta_KpR_T > 0, "positive", "negative")

# Create Fig6


moran.I_r2_color <- ggplot(R2_results_joined_relevant_models, aes(x = moran_I, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = "left", label.y.npc = "top", size = 3,
           show.legend = FALSE) +
  theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "none",
    axis.title.y = element_blank(),
    legend.text = element_text(size = 14)
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))+
  labs(
    title = "(a)",
    color=NULL,
    x = expression(MI[y]),
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ))
moran.I_r2_color

Moran_I_plot <- ggplot(df_delta, aes(x = moran_I, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(b)",
    x = expression(MI[y]),
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
Moran_I_plot









moran.I_var_r2_color <- ggplot(R2_results_joined_relevant_models, aes(x = moran_I_var, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", , label.x.npc = 0.05,
           label.y.npc = 1, size = 3) +
  theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "none"
  ) +
  labs(
    title = "(c)",
    x =expression(var(MI[y])),
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ))
moran.I_var_r2_color



moran_I_var_plot <- ggplot(df_delta, aes(x = moran_I_var, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(d)",
    x = expression(var(MI[y])),
    y = expression(Delta["TabK" - "Tab"] * R^2 == R[TabPFN - KpR]^2 - R[TabPFN]^2)
  )
moran_I_var_plot








PSS_r2_color <- ggplot(R2_results_joined_relevant_models, aes(x = Number_PSS, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = 0.1,
           label.y.npc = 0.95,
           size = 3,
           show.legend = FALSE) +    theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box.just = "right",
    legend.text = element_text(size = 14),
    axis.title.y = element_blank()
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))+
  labs(
    title = "(e)",
    color=NULL,
    x = "Number of PSSs",
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ),
    labels = c(
      "TabPFN" = "TabPFN",
      "TabPFN-KpR" = "TabPFN-KpR",
      "OK" = "OK"
    ))
PSS_r2_color


number_PSS_plot <- ggplot(df_delta, aes(x = Number_PSS, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black"),
    axis.title.y = element_blank()
  ) +
  labs(
    title = "(f)",
    x = "Number of PSSs",
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
number_PSS_plot


color_vs_delta <-egg::ggarrange(moran.I_r2_color, Moran_I_plot,
                                moran.I_var_r2_color, moran_I_var_plot,
                                PSS_r2_color,   number_PSS_plot,
                                ncol = 2, nrow = 3)
color_vs_delta


ggsave(filename = "Figures/Fig6.tiff",plot=color_vs_delta,width = 9, height = 8, device='tiff', dpi=300)




# Create Fig 7

R2_results_joined
df_delta <- R2_results_joined %>%
  filter(model %in% c("TabPFN-KpR", "TabPFN","OK")) %>%
  dplyr::select(target_soil_property, dataset, model, R2,moran_I,moran_I_var,SD,Samplesize,moran_I_error,fraction_outliers,skewness,Number_PSS,moran_I_error_OK, CoV ) %>%
  pivot_wider(names_from = model, values_from = R2) %>%
  mutate(
    R2_delta_KpR_T = `TabPFN-KpR` - `TabPFN`,
    R2_delta_KpR_OK = `TabPFN-KpR` - `OK`,
    R2_TabPFN = `TabPFN`,
    R2_OK = `OK`,
    R2_KpR = `TabPFN-KpR`,
    R2_delta_T_OK = `TabPFN` - `OK`,
    model = "Delta TabPFN-KpR & TabPFN"
  ) %>%
  dplyr::select(target_soil_property, dataset, model, R2_delta_KpR_T, R2_delta_KpR_OK,moran_I,R2_TabPFN,R2_delta_T_OK,R2_OK,SD,Samplesize,moran_I_error,R2_KpR,fraction_outliers,skewness,moran_I_error_OK,moran_I_var,Number_PSS, CoV)

df_delta

df_delta$color_group <- ifelse(df_delta$R2_delta_KpR_T > 0, "positive", "negative")

R2_delta_plot <- ggplot(df_delta, aes(x = R2_delta_T_OK, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(a)",
    x = expression(Delta["TabK" - "OK"] * R^2 == R[TabPFN]^2 - R[OK]^2),
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
R2_delta_plot

Moran_I_error_plot <- ggplot(df_delta, aes(x = moran_I_error, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black")
  ) +
  labs(
    title = "(b)",
    x = expression(MI[y - hat(y)[TabPFN]]),
    y = expression(Delta["TabK" - "Tab"] * R^2 == R[TabPFN - KpR]^2 - R[TabPFN]^2)
  )
Moran_I_error_plot







R2_TabPFN_plot <-ggplot(df_delta, aes(x = R2_TabPFN, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black"),
    axis.title.y = element_blank()
  ) +
  labs(
    title = "(c)",
    x = expression(R[TabPFN]^2),
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  ) +
  scale_x_continuous(breaks = c(0, 0.5, 1),limits = c(0, 1))
R2_TabPFN_plot


delta_model <-egg::ggarrange(R2_delta_plot, Moran_I_error_plot, R2_TabPFN_plot,
                             ncol = 1, nrow = 3)
delta_model


ggsave(filename = "Figures/Fig7.tiff",plot=delta_model,width = 5.5, height = 11, device='tiff', dpi=300)







# Fig B1
outliers_r2_color <- ggplot(R2_results_joined_relevant_models, aes(x = fraction_outliers*100, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = 0.15,
           label.y.npc = 1, size = 3,
           show.legend = FALSE) +
  theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "none",
    axis.title.y = element_blank(),
    legend.text = element_text(size = 14)
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))+
  labs(
    title = "(a)",
    color=NULL,
    x = "Fraction of spatial outliers (%)",
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ))
outliers_r2_color



outliers_plot <- ggplot(df_delta, aes(x = fraction_outliers*100, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(b)",
    x = "Fraction of spatial outliers (%)",
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
outliers_plot









SD_r2_color <- ggplot(R2_results_joined_relevant_models, aes(x = SD, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = 0.05,
           label.y.npc = 1, size = 3) +
  theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title.x = element_text(size = 14, color = "black"),
    axis.title.y = element_text(size = 14, color = "black",hjust = -0.3),
    axis.text = element_text(size = 12, color = "black"),
    legend.position = "none"
  ) +
  labs(
    title = "(c)",
    x = "Normalised SD per soil property",
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ))
SD_r2_color



SD_plot <- ggplot(df_delta, aes(x = SD, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title.x = element_text(size = 14, color = "black"),
    axis.title.y = element_text(size = 14, color = "black",hjust = 2),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(d)",
    x = "Normalised SD per soil property",
    y = expression(Delta["TabK" - "Tab"] * R^2 == R[TabPFN - KpR]^2 - R[TabPFN]^2)
  )
SD_plot





Samplesize_color <- ggplot(R2_results_joined_relevant_models, aes(x = Samplesize, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = 0.3,
           label.y.npc = 0.95,
           size = 3,
           show.legend = FALSE) +    theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "none",
    legend.direction = "horizontal",
    legend.box.just = "right",
    legend.text = element_text(size = 14),
    axis.title.y = element_blank()
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))+
  labs(
    title = "(e)",
    color=NULL,
    x = "Sample size",
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",
      "TabPFN-KpR" = "#cc6699",
      "OK" = "#222222"))
Samplesize_color


Samplesize_plot <- ggplot(df_delta, aes(x = Samplesize, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black"),
    axis.title.y = element_blank()
  ) +
  labs(
    title = "(f)",
    x = "Sample size",
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
Samplesize_plot








skewness_color <- ggplot(R2_results_joined_relevant_models, aes(x = skewness, y = R2,color=model)) +
  geom_point(alpha = 0.7,size = 2) +
  stat_cor(method = "pearson", label.x.npc = 0.3,
           label.y.npc = 0.3,
           size = 3,
           show.legend = FALSE) +    theme_bw() +
  ylim(0, 1.02) +
  theme(
    strip.text = element_text(size = 16),  # Increase size of facet headings
    axis.title = element_text(size = 14, color = "black"),  # Increase size and set color of axis headers
    axis.text = element_text(size = 12, color = "black"),  # Increase size and set color of axis text
    legend.position = "bottom",
    legend.direction = "horizontal",
    legend.box.just = "right",
    legend.text = element_text(size = 14),
    axis.title.y = element_blank()
  ) +
  guides(color = guide_legend(override.aes = list(size = 3)))+
  labs(
    title = "(g)",
    color=NULL,
    x = "Skewness",
    y = expression(R^2)
  )+
  scale_color_manual(
    values = c(
      "TabPFN" = "#009999",     # blue
      "TabPFN-KpR" = "#cc6699", # red
      "OK" = "#222222"          # black/gray
    ),
    labels = c(
      "TabPFN" = "TabPFN",
      "TabPFN-KpR" = "TabPFN-KpR",
      "OK" = "OK"
    ))
skewness_color


skewness_plot <- ggplot(df_delta, aes(x = skewness, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.6,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black"),
    axis.title.y = element_blank()
  ) +
  labs(
    title = "(h)",
    x = "Skewness",
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
skewness_plot





color_vs_delta_extended <- egg::ggarrange(outliers_r2_color, outliers_plot,
                                          SD_r2_color, SD_plot,
                                          Samplesize_color,   Samplesize_plot,
                                          skewness_color, skewness_plot,
                                          ncol = 2, nrow = 4)





ggsave(filename = "Figures/FigB1.tiff",plot=color_vs_delta_extended,width = 9.5, height = 11.5, device='tiff', dpi=300)








R2_OK_plot<- ggplot(df_delta, aes(x = R2_OK, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.5,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(a)",
    x = expression(R[OK]^2),
    y = expression(Delta["TabK" - "Tab"] * R^2 == R[TabPFN - KpR]^2 - R[TabPFN]^2)
  ) +
  scale_x_continuous(breaks = c(0, 0.5, 1),limits = c(0, 1))
R2_OK_plot







moran_I_error_OK_plot <- ggplot(df_delta, aes(x = moran_I_error_OK, y = R2_delta_KpR_T)) +
  geom_point(size = 2, alpha = 0.8) +
  geom_hline(yintercept = 0, color = "black", linewidth = 1) +
  stat_cor(method = "pearson",   label.x.npc = 0.5,  label.y.npc = 0.1, size = 4
  ) +
  theme_bw() +
  theme(
    strip.text = element_text(size = 16),
    axis.title = element_text(size = 14, color = "black"),
    axis.title.y = element_blank(),
    axis.text = element_text(size = 12, color = "black")  ) +
  labs(
    title = "(b)",
    x = expression(MI[y - hat(y)[OK]]),
    y = expression(Delta * R^2 == R[TabPFN-KpR]^2 - R[TabPFN]^2)
  )
moran_I_error_OK_plot


delta_model_extended <-egg::ggarrange(R2_OK_plot, moran_I_error_OK_plot,
                                      ncol = 2, nrow = 1)
delta_model_extended


ggsave(filename = "Figures/FigB2.tiff",plot=delta_model_extended,width = 7, height = 4, device='tiff', dpi=300)




