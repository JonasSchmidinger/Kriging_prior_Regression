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


# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'SOC_target']
coord_columns = ['x_25833', 'y_25833']  # add other coordinate columns if present
drop_cols_general = target_columns + coord_columns

# Define target
target = 'SOC'

for fold in range(1,11):
    y_true_SOC = []
    y_pred_SOC = []

    for nested_fold in range(1, 4):
        training_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/training_data/Nested/Fold{fold}/nested_training_data_BB.250_vanilla{nested_fold}.csv')
        test_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/test_data/Nested/Fold{fold}/nested_test_data_BB.250_vanilla{nested_fold}.csv')
        
        y_train = training_dataset_vanilla_nested[f'{target}_target']
        y_test = test_dataset_vanilla_nested[f'{target}_target']
        y_true_SOC.extend(y_test.values)
                
        X_train = training_dataset_vanilla_nested.drop(columns=drop_cols_general)
        X_test = test_dataset_vanilla_nested.drop(columns=drop_cols_general)
            
        TabPFN_model = TabPFNRegressor()
        TabPFN_model.fit(X_train, y_train)
        y_pred_nested_vanilla = TabPFN_model.predict(X_test)
        y_pred_SOC.extend(y_pred_nested_vanilla)
            
        
    true_df = pd.DataFrame({'SOC_target': y_true_SOC})
    true_df.to_csv(f'Results/BB.250/Vanilla/Nested/SOC_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({'SOC_pred': y_pred_SOC})
    pred_df.to_csv(f'Results/BB.250/Vanilla/Nested/SOC_predictions_Vanilla_{fold}.csv', index=False)
        
    print(r2_score(y_true_SOC, y_pred_SOC))
        
    
    
    

# Define target
target = 'Clay'

for fold in range(1,11):
    y_true_Clay = []
    y_pred_Clay = []

    for nested_fold in range(1, 4):
        training_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/training_data/Nested/Fold{fold}/nested_training_data_BB.250_vanilla{nested_fold}.csv')
        test_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/test_data/Nested/Fold{fold}/nested_test_data_BB.250_vanilla{nested_fold}.csv')
        
        y_train = training_dataset_vanilla_nested[f'{target}_target']
        y_test = test_dataset_vanilla_nested[f'{target}_target']
        y_true_Clay.extend(y_test.values)
                
        X_train = training_dataset_vanilla_nested.drop(columns=drop_cols_general)
        X_test = test_dataset_vanilla_nested.drop(columns=drop_cols_general)
            
        TabPFN_model = TabPFNRegressor()
        TabPFN_model.fit(X_train, y_train)
        y_pred_nested_vanilla = TabPFN_model.predict(X_test)
        y_pred_Clay.extend(y_pred_nested_vanilla)
            
        
    true_df = pd.DataFrame({'Clay_target': y_true_Clay})
    true_df.to_csv(f'Results/BB.250/Vanilla/Nested/Clay_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({'Clay_pred': y_pred_Clay})
    pred_df.to_csv(f'Results/BB.250/Vanilla/Nested/Clay_predictions_Vanilla_{fold}.csv', index=False)
        
    print(r2_score(y_true_Clay, y_pred_Clay))    





# Define target
target = 'pH'

for fold in range(1,11):
    y_true_pH = []
    y_pred_pH = []

    for nested_fold in range(1, 4):
        training_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/training_data/Nested/Fold{fold}/nested_training_data_BB.250_vanilla{nested_fold}.csv')
        test_dataset_vanilla_nested = pd.read_csv(f'Dataset_for_python/BB.250_data/Vanilla/test_data/Nested/Fold{fold}/nested_test_data_BB.250_vanilla{nested_fold}.csv')
        
        y_train = training_dataset_vanilla_nested[f'{target}_target']
        y_test = test_dataset_vanilla_nested[f'{target}_target']
        y_true_pH.extend(y_test.values)
                
        X_train = training_dataset_vanilla_nested.drop(columns=drop_cols_general)
        X_test = test_dataset_vanilla_nested.drop(columns=drop_cols_general)
            
        TabPFN_model = TabPFNRegressor()
        TabPFN_model.fit(X_train, y_train)
        y_pred_nested_vanilla = TabPFN_model.predict(X_test)
        y_pred_pH.extend(y_pred_nested_vanilla)
            
        
    true_df = pd.DataFrame({'pH_target': y_true_pH})
    true_df.to_csv(f'Results/BB.250/Vanilla/Nested/pH_test_{fold}.csv', index=False)
        
    pred_df = pd.DataFrame({'pH_pred': y_pred_pH})
    pred_df.to_csv(f'Results/BB.250/Vanilla/Nested/pH_predictions_Vanilla_{fold}.csv', index=False)
        
    print(r2_score(y_true_pH, y_pred_pH))    



