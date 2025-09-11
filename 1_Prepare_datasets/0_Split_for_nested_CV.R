# In this script, we simply prepare the splits for the nested CV, other splits for outer loop are already defined by LimeSoDa package

# Function for random splits:
sample_cv <- function(df_input, folds_input) {
  desired_length <- nrow(df_input)
  values <- 1:folds_input
  vector_fill <- rep(values, times = floor(desired_length / length(values)))
  if (length(vector_fill) != desired_length) {
    rest_vector <- sample(1:folds_input, desired_length - length(vector_fill))
    vector_fill <- append(vector_fill, rest_vector)
  }
  permuted_vec <- sample(vector_fill)
  return(permuted_vec)
}



set.seed(2025)
for (K in 1:10) {
  dataset <- read.csv(paste0("Dataset_for_python/G.150_data/Vanilla/training_data/training_data_G.150_vanilla",K,".csv"))
  nested_folds <- sample_cv(dataset, folds_input = 3)
  write.csv(nested_folds, file = paste0("Dataset_for_python/G.150_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
}

# set.seed(2025)
# for (K in 1:10) {
#   dataset <- read.csv(paste0("Dataset_for_python/RP.62_data/Vanilla/training_data/training_data_RP.62_vanilla",K,".csv"))
#   nested_folds <- sample_cv(dataset, folds_input = 3)
#   write.csv(nested_folds, file = paste0("Dataset_for_python/RP.62_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
# }

set.seed(2025)
for (K in 1:10) {
  dataset <- read.csv(paste0("Dataset_for_python/BB.250_data/Vanilla/training_data/training_data_BB.250_vanilla",K,".csv"))
  nested_folds <- sample_cv(dataset, folds_input = 3)
  write.csv(nested_folds, file = paste0("Dataset_for_python/BB.250_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
}

set.seed(2025)
for (K in 1:10) {
  dataset <- read.csv(paste0("Dataset_for_python/BB.72_data/Vanilla/training_data/training_data_BB.72_vanilla",K,".csv"))
  nested_folds <- sample_cv(dataset, folds_input = 3)
  write.csv(nested_folds, file = paste0("Dataset_for_python/BB.72_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
}

set.seed(2025)
for (K in 1:10) {
  dataset <- read.csv(paste0("Dataset_for_python/MG.112_data/Vanilla/training_data/training_data_MG.112_vanilla",K,".csv"))
  nested_folds <- sample_cv(dataset, folds_input = 3)
  write.csv(nested_folds, file = paste0("Dataset_for_python/MG.112_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
}

# set.seed(2025)
# for (K in 1:10) {
#   dataset <- read.csv(paste0("Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla",K,".csv"))
#   nested_folds <- sample_cv(dataset, folds_input = 3)
#   write.csv(nested_folds, file = paste0("Dataset_for_python/SA.112_data/Folds_nested_3_fold_CV/",K,"_folds.csv"), row.names = FALSE)
# }

