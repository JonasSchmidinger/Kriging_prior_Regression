import re
import numpy as np
import pandas as pd
import os
from sklearn.linear_model import LinearRegression
from sklearn.metrics import r2_score, mean_squared_error
from LimeSoDa import load_dataset
from LimeSoDa.utils import split_dataset
from tabpfn import TabPFNRegressor  
import torch



os.chdir(r'C:\Users\Jonas\Desktop\Kriging_based_feature_engineering\Code') #needs to be adjusted


# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'SOC_target']
coord_columns = ['x_32721', 'y_32721']  # add other coordinate columns if present
drop_cols_general = target_columns + coord_columns

# Define target
target = 'SOC'



y_true_SOC = []
y_pred_SOC = []
best_K_vector =[]


for fold in range(1,11):
    print(fold)

    training_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/training_data/training_data_MG.112_KNN_Matrix{fold}.csv')
    test_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/test_data/test_data_MG.112_KNN_Matrix{fold}.csv')

    y_train = training_dataset_KNN_Matrix[f'{target}_target']
    y_test = test_dataset_KNN_Matrix[f'{target}_target']
    y_true_SOC.extend(y_test.values)

    # check best K for KNN approach in KNN_Matrix
    nested_predictions = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/SOC_predictions_KNN_Matrix_{fold}.csv')
    nested_test_data = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/SOC_test_{fold}.csv')
    true_values = nested_test_data['SOC_target']
    r2_results = {}
    for col in nested_predictions.columns:
        r2 = r2_score(true_values, nested_predictions[col])
        r2_results[col] = r2
    best_col = max(r2_results, key=r2_results.get)
    best_r2 = r2_results[best_col]

    match = re.search(r"(\d+)$", best_col)
    best_K = int(match.group(1)) if match else None


    all_knn_features = [col for col in training_dataset_KNN_Matrix.columns if col.startswith('KNN_')]

    knn_distance_features_to_keep = [f'KNN_Distance_{i}' for i in range(1, best_K + 1)]
    knn_target_features_to_keep = [f'KNN_{target}_{i}' for i in range(1, best_K + 1)]
    knn_features_to_keep = knn_distance_features_to_keep + knn_target_features_to_keep

    knn_features_to_drop = [col for col in all_knn_features if col not in knn_features_to_keep]
    drop_cols = drop_cols_general + knn_features_to_drop


    X_train = training_dataset_KNN_Matrix.drop(columns=drop_cols)
    X_test = test_dataset_KNN_Matrix.drop(columns=drop_cols)

    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_KNN_Matrix = TabPFN_model.predict(X_test)
    y_pred_SOC.extend(y_pred_KNN_Matrix)
    best_K_vector.append(best_K)
    
    
true_df = pd.DataFrame({'SOC_target': y_true_SOC})
true_df.to_csv('Results/MG.112/KNN_Matrix/SOC_test.csv', index=False)
        
pred_df = pd.DataFrame({'SOC_pred': y_pred_SOC})
pred_df.to_csv('Results/MG.112/KNN_Matrix/SOC_predictions_KNN_Matrix.csv', index=False)

best_K_vector_df = pd.DataFrame({'best_k': best_K_vector})
best_K_vector_df.to_csv('Results/MG.112/KNN_Matrix/SOC_best_K_KNN_Matrix.csv', index=False)


print(r2_score(y_true_SOC, y_pred_SOC))









#
target = 'Clay'



y_true_Clay = []
y_pred_Clay = []
best_K_vector =[]


for fold in range(1,11):
    print(fold)

    training_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/training_data/training_data_MG.112_KNN_Matrix{fold}.csv')
    test_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/test_data/test_data_MG.112_KNN_Matrix{fold}.csv')

    y_train = training_dataset_KNN_Matrix[f'{target}_target']
    y_test = test_dataset_KNN_Matrix[f'{target}_target']
    y_true_Clay.extend(y_test.values)

    # check best K for KNN approach in KNN_Matrix
    nested_predictions = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/Clay_predictions_KNN_Matrix_{fold}.csv')
    nested_test_data = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/Clay_test_{fold}.csv')
    true_values = nested_test_data['Clay_target']
    r2_results = {}
    for col in nested_predictions.columns:
        r2 = r2_score(true_values, nested_predictions[col])
        r2_results[col] = r2
    best_col = max(r2_results, key=r2_results.get)
    best_r2 = r2_results[best_col]

    match = re.search(r"(\d+)$", best_col)
    best_K = int(match.group(1)) if match else None


    all_knn_features = [col for col in training_dataset_KNN_Matrix.columns if col.startswith('KNN_')]

    knn_distance_features_to_keep = [f'KNN_Distance_{i}' for i in range(1, best_K + 1)]
    knn_target_features_to_keep = [f'KNN_{target}_{i}' for i in range(1, best_K + 1)]
    knn_features_to_keep = knn_distance_features_to_keep + knn_target_features_to_keep

    knn_features_to_drop = [col for col in all_knn_features if col not in knn_features_to_keep]
    drop_cols = drop_cols_general + knn_features_to_drop


    X_train = training_dataset_KNN_Matrix.drop(columns=drop_cols)
    X_test = test_dataset_KNN_Matrix.drop(columns=drop_cols)

    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_KNN_Matrix = TabPFN_model.predict(X_test)
    y_pred_Clay.extend(y_pred_KNN_Matrix)
    best_K_vector.append(best_K)
    
    
true_df = pd.DataFrame({'Clay_target': y_true_Clay})
true_df.to_csv('Results/MG.112/KNN_Matrix/Clay_test.csv', index=False)
        
pred_df = pd.DataFrame({'Clay_pred': y_pred_Clay})
pred_df.to_csv('Results/MG.112/KNN_Matrix/Clay_predictions_KNN_Matrix.csv', index=False)

best_K_vector_df = pd.DataFrame({'best_k': best_K_vector})
best_K_vector_df.to_csv('Results/MG.112/KNN_Matrix/Clay_best_K_KNN_Matrix.csv', index=False)


print(r2_score(y_true_Clay, y_pred_Clay))




#
target = 'pH'



y_true_pH = []
y_pred_pH = []
best_K_vector =[]


for fold in range(1,11):
    print(fold)

    training_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/training_data/training_data_MG.112_KNN_Matrix{fold}.csv')
    test_dataset_KNN_Matrix = pd.read_csv(f'Dataset_for_python/MG.112_data/KNN_Matrix/test_data/test_data_MG.112_KNN_Matrix{fold}.csv')

    y_train = training_dataset_KNN_Matrix[f'{target}_target']
    y_test = test_dataset_KNN_Matrix[f'{target}_target']
    y_true_pH.extend(y_test.values)

    # check best K for KNN approach in KNN_Matrix
    nested_predictions = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/pH_predictions_KNN_Matrix_{fold}.csv')
    nested_test_data = pd.read_csv(f'Results/MG.112/KNN_Matrix/Nested/pH_test_{fold}.csv')
    true_values = nested_test_data['pH_target']
    r2_results = {}
    for col in nested_predictions.columns:
        r2 = r2_score(true_values, nested_predictions[col])
        r2_results[col] = r2
    best_col = max(r2_results, key=r2_results.get)
    best_r2 = r2_results[best_col]

    match = re.search(r"(\d+)$", best_col)
    best_K = int(match.group(1)) if match else None


    all_knn_features = [col for col in training_dataset_KNN_Matrix.columns if col.startswith('KNN_')]

    knn_distance_features_to_keep = [f'KNN_Distance_{i}' for i in range(1, best_K + 1)]
    knn_target_features_to_keep = [f'KNN_{target}_{i}' for i in range(1, best_K + 1)]
    knn_features_to_keep = knn_distance_features_to_keep + knn_target_features_to_keep

    knn_features_to_drop = [col for col in all_knn_features if col not in knn_features_to_keep]
    drop_cols = drop_cols_general + knn_features_to_drop


    X_train = training_dataset_KNN_Matrix.drop(columns=drop_cols)
    X_test = test_dataset_KNN_Matrix.drop(columns=drop_cols)

    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_KNN_Matrix = TabPFN_model.predict(X_test)
    y_pred_pH.extend(y_pred_KNN_Matrix)
    best_K_vector.append(best_K)
    
    
true_df = pd.DataFrame({'pH_target': y_true_pH})
true_df.to_csv('Results/MG.112/KNN_Matrix/pH_test.csv', index=False)
        
pred_df = pd.DataFrame({'pH_pred': y_pred_pH})
pred_df.to_csv('Results/MG.112/KNN_Matrix/pH_predictions_KNN_Matrix.csv', index=False)

best_K_vector_df = pd.DataFrame({'best_k': best_K_vector})
best_K_vector_df.to_csv('Results/MG.112/KNN_Matrix/pH_best_K_KNN_Matrix.csv', index=False)


print(r2_score(y_true_pH, y_pred_pH))
