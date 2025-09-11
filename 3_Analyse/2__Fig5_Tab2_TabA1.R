#In this script we create all the Figures and Tables associated to the point prediction performance comparison, apart from the individual performance Table
library(dplyr)
library(ggplot2)

Results <- read.csv("Results/Results_benchmark/Results_KpR_benchmark/Point_prediction_results.csv")

#Create Table 1a
Results_table <- Results %>%
  group_by(model) %>%
  summarise(
    "Mean R2"   = mean(R2, na.rm = TRUE),
    "Median R2" = median(R2, na.rm = TRUE),
    "SD R2"     = sd(R2, na.rm = TRUE)
  ) %>%
  mutate(model = recode(model,
                        "TabPFN-KNN_Matrix" = "TabPFN-KNN Matrix")) %>%
  mutate(
    `Mean R2` = round(`Mean R2`, 3),
    `Median R2` = round(`Median R2`, 3),
    `SD R2` = round(`SD R2`, 3))

Results_table_ordered <- Results_table[-c(1,3,10,11), ]
Results_table_ordered <- Results_table_ordered[order(Results_table_ordered$`Mean R2`), ]
Results_table_ordered
write.csv(Results_table_ordered, "Tables/table1a.csv", row.names = FALSE)





#Create Fig Fig5
Results_connect_TabPFN_reduced <- Results %>%
  filter(model   %in% c("OK", "TabPFN-KpR","TabPFN")) %>%
  mutate(model   = factor(model  , levels = c("OK", "TabPFN-KpR","TabPFN"))) %>%
  group_by(dataset, target_soil_property) %>%
  mutate(max_R2 = max(R2)) %>%
  mutate(best_model = if_else(R2 == max_R2, model  , NA_character_)) %>%
  mutate(best_model = first(na.omit(best_model))) %>%
  ungroup() %>%
  mutate(color = case_when(
    best_model == "OK" ~ "#222222",
    best_model == "TabPFN-KpR" ~ "#cc6699",
    best_model == "TabPFN" ~ "#009999",
    TRUE ~ "black"
  ))
Results_connect_TabPFN_reduced




line_plot <- ggplot(
  data = Results_connect_TabPFN_reduced,
  aes(x = model, y = R2, group = interaction(dataset, target_soil_property))
) +
  geom_point(aes(color = best_model), size = 4, alpha=0.5) +
  geom_line(aes(color = best_model), size = 1.4, alpha = 0.5) +
  scale_color_manual(
    name = "Best method per prediction task by color",
    values = c(
      "OK" = "#222222",
      "TabPFN-KpR" = "#cc6699",
      "TabPFN" = "#009999"
    )
  ) +
  labs(x = "Model",
       y = expression(R^2)) +
  theme_bw() +
  theme(
    panel.grid.major.x = element_blank(),
    panel.grid.minor.x = element_blank(),
    strip.text = element_text(size = 16, color = "black"),
    axis.title = element_text(size = 18, color = "black"),
    axis.text = element_text(size = 16, color = "black"),
    axis.title.x = element_blank(),
    axis.line = element_line(color = "black"),
    axis.ticks.x = element_line(color = "black"),  # Add x-axis ticks
    axis.ticks.y = element_line(color = "black"),
    plot.margin = margin(t = 20, r = 5, b = 5, l = 5),
    legend.text = element_text(size = 14),
    legend.title = element_text(size = 16),
    legend.position = "top",
    legend.direction = "horizontal" ) +
  scale_y_continuous(limits = c(0.04, 0.96), breaks = c(0, 0.25, 0.5, 0.75, 1)) +
  scale_x_discrete(expand = expansion(add = 0.2))+
  guides(color = guide_legend(override.aes = list(size = 4),title.position = "top", title.hjust = 0.5))


line_plot
ggsave(filename = "Figures/Fig5.tiff",plot=line_plot,width = 6, height = 8, device='tiff', dpi=300)


# Create Table 2
main_four_models <- Results %>%
  filter(model %in% c("OK", "TabPFN", "TabPFN-RK",
                      "TabPFN-KpR"))

main_four_models

main_four_models_R2_average_median <- main_four_models %>%
  group_by(model) %>%
  summarise(
    "Mean R2"   = mean(R2, na.rm = TRUE),
    "Median R2" = median(R2, na.rm = TRUE),
    "SD R2"     = sd(R2, na.rm = TRUE)
  ) %>%
  mutate(model = recode(model,
                        "OK" = "OK",
                        "TabPFN-RK" = "TabPFN-RK")) %>%
  rename(Method = model)  %>%
  mutate(
    `Mean R2` = round(`Mean R2`, 3),
    `Median R2` = round(`Median R2`, 3),
    `SD R2` = round(`SD R2`, 3)
  )

main_four_models_R2_average_median


Results_bind <-readRDS("Results/Results_benchmark/Results_LimeSoDa_Benchmarking/Stored_benchmarking_predictions/Results_bind.rds")

filtered_data <- Results_bind %>%
  filter(Dataset %in% c("BB.250", "BB.72", "SA.112", "MG.112", "RP.62", "G.150"))
other_results <- filtered_data[c("R2","learning_algorithm","Property","Dataset")]
other_results

other_results_average_median <- other_results %>%
  group_by(learning_algorithm) %>%
  summarise(
    "Mean R2"   = mean(R2, na.rm = TRUE),
    "Median R2" = median(R2, na.rm = TRUE),
    "SD R2"     = sd(R2, na.rm = TRUE)
  ) %>%
  mutate(learning_algorithm = recode(learning_algorithm,
                                     "RF" = "Random forest",
                                     "MLR" = "Multiple linear regression",
                                     "SVR" = "Support vector regression")) %>%
  rename(Method = learning_algorithm)  %>%
  mutate(
    `Mean R2` = round(`Mean R2`, 3),
    `Median R2` = round(`Median R2`, 3),
    `SD R2` = round(`SD R2`, 3))
other_results_average_median



store_table <- rbind(main_four_models_R2_average_median[order(main_four_models_R2_average_median$`Mean R2`), ]
                     , other_results_average_median[order(other_results_average_median$`Mean R2`), ])
store_table
write.csv(store_table, "Tables/table2.csv", row.names = FALSE)


