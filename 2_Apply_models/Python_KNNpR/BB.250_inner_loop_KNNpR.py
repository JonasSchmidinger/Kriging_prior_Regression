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


# Perform 3-fold nested CV
KNN_K = [2, 4, 6, 8, 10]

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'SOC_target']
coord_columns = ['x_25833', 'y_25833']  # add other coordinate columns if present
drop_cols_general = target_columns + coord_columns

# Define target
target = 'SOC'

for fold in range(1,11):
    y_pred_SOC_KNNpR = {k: [] for k in KNN_K}
    y_true_SOC = []
    
    for nested_fold in range(1, 4):
        training_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/training_data/Nested/Fold{fold}/nested_training_data_BB.250_KNNpR{nested_fold}.csv')
        test_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/test_data/Nested/Fold{fold}/nested_test_data_BB.250_KNNpR{nested_fold}.csv')
        
        y_train = training_dataset_KNN[f'{target}_target']
        y_test = test_dataset_KNN[f'{target}_target']
        y_true_SOC.extend(y_test.values)
        
    
        for k in KNN_K:
            target_KNN_feature = f'KNNpR_{target}_{k}'
            KNN_features = [col for col in training_dataset_KNN.columns if col.startswith('KNNpR_')]
            KNN_features_to_drop = [col for col in KNN_features if col != target_KNN_feature]
            drop_cols = drop_cols_general + KNN_features_to_drop
        
            X_train = training_dataset_KNN.drop(columns=drop_cols)
            X_test = test_dataset_KNN.drop(columns=drop_cols)
            
            TabPFN_model = TabPFNRegressor()
            TabPFN_model.fit(X_train, y_train)
            y_pred_KNNpR = TabPFN_model.predict(X_test)
            y_pred_SOC_KNNpR[k].extend(y_pred_KNNpR.tolist())
            
        
    true_df = pd.DataFrame({'SOC_target': y_true_SOC})
    true_df.to_csv(f'Results/BB.250/KNNpR/Nested/SOC_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({f'SOC_pred_KNNpR_{k}': y_pred_SOC_KNNpR[k] for k in KNN_K})
    pred_df.to_csv(f'Results/BB.250/KNNpR/Nested/SOC_predictions_KNNpR_{fold}.csv', index=False)
        
    print(fold)
    for k in KNN_K:
        r2 = r2_score(y_true_SOC, y_pred_SOC_KNNpR[k])
        print(f"k = {k}: R² = {r2:.3f}")
        
    
    
    
y_pred_SOC_KNNpR





# Define target
target = 'Clay'

for fold in range(1,11):
    y_pred_Clay_KNNpR = {k: [] for k in KNN_K}
    y_true_Clay = []
    
    for nested_fold in range(1, 4):
        training_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/training_data/Nested/Fold{fold}/nested_training_data_BB.250_KNNpR{nested_fold}.csv')
        test_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/test_data/Nested/Fold{fold}/nested_test_data_BB.250_KNNpR{nested_fold}.csv')
        
        y_train = training_dataset_KNN[f'{target}_target']
        y_test = test_dataset_KNN[f'{target}_target']
        y_true_Clay.extend(y_test.values)
        
    
        for k in KNN_K:
            target_KNN_feature = f'KNNpR_{target}_{k}'
            KNN_features = [col for col in training_dataset_KNN.columns if col.startswith('KNNpR_')]
            KNN_features_to_drop = [col for col in KNN_features if col != target_KNN_feature]
            drop_cols = drop_cols_general + KNN_features_to_drop
        
            X_train = training_dataset_KNN.drop(columns=drop_cols)
            X_test = test_dataset_KNN.drop(columns=drop_cols)
            
            TabPFN_model = TabPFNRegressor()
            TabPFN_model.fit(X_train, y_train)
            y_pred_KNNpR = TabPFN_model.predict(X_test)
            y_pred_Clay_KNNpR[k].extend(y_pred_KNNpR.tolist())
            
        
    true_df = pd.DataFrame({'Clay_target': y_true_Clay})
    true_df.to_csv(f'Results/BB.250/KNNpR/Nested/Clay_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({f'Clay_pred_KNNpR_{k}': y_pred_Clay_KNNpR[k] for k in KNN_K})
    pred_df.to_csv(f'Results/BB.250/KNNpR/Nested/Clay_predictions_KNNpR_{fold}.csv', index=False)
        
    print(fold)
    for k in KNN_K:
        r2 = r2_score(y_true_Clay, y_pred_Clay_KNNpR[k])
        print(f"k = {k}: R² = {r2:.3f}")
    




# Define target
target = 'pH'
for fold in range(1,11):
    y_pred_pH_KNNpR = {k: [] for k in KNN_K}
    y_true_pH = []
    
    for nested_fold in range(1, 4):
        training_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/training_data/Nested/Fold{fold}/nested_training_data_BB.250_KNNpR{nested_fold}.csv')
        test_dataset_KNN = pd.read_csv(f'Dataset_for_python/BB.250_data/KNNpR/test_data/Nested/Fold{fold}/nested_test_data_BB.250_KNNpR{nested_fold}.csv')
        
        y_train = training_dataset_KNN[f'{target}_target']
        y_test = test_dataset_KNN[f'{target}_target']
        y_true_pH.extend(y_test.values)
        
    
        for k in KNN_K:
            target_KNN_feature = f'KNNpR_{target}_{k}'
            KNN_features = [col for col in training_dataset_KNN.columns if col.startswith('KNNpR_')]
            KNN_features_to_drop = [col for col in KNN_features if col != target_KNN_feature]
            drop_cols = drop_cols_general + KNN_features_to_drop
        
            X_train = training_dataset_KNN.drop(columns=drop_cols)
            X_test = test_dataset_KNN.drop(columns=drop_cols)
            
            TabPFN_model = TabPFNRegressor()
            TabPFN_model.fit(X_train, y_train)
            y_pred_KNNpR = TabPFN_model.predict(X_test)
            y_pred_pH_KNNpR[k].extend(y_pred_KNNpR.tolist())
            
        
    true_df = pd.DataFrame({'pH_target': y_true_pH})
    true_df.to_csv(f'Results/BB.250/KNNpR/Nested/pH_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({f'pH_pred_KNNpR_{k}': y_pred_pH_KNNpR[k] for k in KNN_K})
    pred_df.to_csv(f'Results/BB.250/KNNpR/Nested/pH_predictions_KNNpR_{fold}.csv', index=False)
        
    print(fold)
    for k in KNN_K:
        r2 = r2_score(y_true_pH, y_pred_pH_KNNpR[k])
        print(f"k = {k}: R² = {r2:.3f}")
        
    


