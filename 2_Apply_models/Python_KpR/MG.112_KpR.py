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
y_quantiles_all_folds_SOC = []



for fold in range(1,11):
    print(fold)

    training_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/training_data/training_data_MG.112_KpR{fold}.csv')
    test_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/test_data/test_data_MG.112_KpR{fold}.csv')

    y_train = training_dataset_KpR[f'{target}_target']
    y_test = test_dataset_KpR[f'{target}_target']
    y_true_SOC.extend(y_test.values)

    
    target_KpR_feature = f'{target}_feature'
    target_KpR_var_feature = f'{target}_krig_var'
    
    
    
    KpR_features = [col for col in training_dataset_KpR.columns if col.endswith('feature')]
    KpR_features_to_drop = [col for col in KpR_features if col != target_KpR_feature]
    
    KpR_var_features = [col for col in training_dataset_KpR.columns if col.endswith('var')]
    KpR_var_features_to_drop = [col for col in KpR_var_features if col != target_KpR_var_feature]
    
    drop_cols = drop_cols_general + KpR_features_to_drop + KpR_var_features_to_drop
        
    X_train = training_dataset_KpR.drop(columns=drop_cols)
    X_test = test_dataset_KpR.drop(columns=drop_cols)
            
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    
    y_pred_KpR = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_SOC.extend(y_pred_KpR['mean'])
    fold_quantiles = np.stack(y_pred_KpR['quantiles'], axis=1)
    y_quantiles_all_folds_SOC.append(fold_quantiles)

    
    
true_df = pd.DataFrame({'SOC_target': y_true_SOC})
true_df.to_csv('Results/MG.112/KpR/SOC_test.csv', index=False)
        
pred_df = pd.DataFrame({'SOC_pred': y_pred_SOC})
pred_df.to_csv('Results/MG.112/KpR/SOC_predictions_KpR.csv', index=False)

y_quantiles_all_folds_SOC = np.concatenate(y_quantiles_all_folds_SOC, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_SOC, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/MG.112/KpR/SOC_predictions_quantile_KpR.csv', index=False)


print(r2_score(y_true_SOC, y_pred_SOC))














# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'Clay_target']
coord_columns = ['x_32721', 'y_32721']  # add other coordinate columns if present
drop_cols_general = target_columns + coord_columns

# Define target
target = 'Clay'



y_true_Clay = []
y_pred_Clay = []
y_quantiles_all_folds_Clay = []


for fold in range(1,11):
    print(fold)

    training_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/training_data/training_data_MG.112_KpR{fold}.csv')
    test_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/test_data/test_data_MG.112_KpR{fold}.csv')

    y_train = training_dataset_KpR[f'{target}_target']
    y_test = test_dataset_KpR[f'{target}_target']
    y_true_Clay.extend(y_test.values)

    
    target_KpR_feature = f'{target}_feature'
    target_KpR_var_feature = f'{target}_krig_var'
    
    
    
    KpR_features = [col for col in training_dataset_KpR.columns if col.endswith('feature')]
    KpR_features_to_drop = [col for col in KpR_features if col != target_KpR_feature]
    
    KpR_var_features = [col for col in training_dataset_KpR.columns if col.endswith('var')]
    KpR_var_features_to_drop = [col for col in KpR_var_features if col != target_KpR_var_feature]
    
    drop_cols = drop_cols_general + KpR_features_to_drop + KpR_var_features_to_drop
        
    X_train = training_dataset_KpR.drop(columns=drop_cols)
    X_test = test_dataset_KpR.drop(columns=drop_cols)
            
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_KpR = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_Clay.extend(y_pred_KpR['mean'])
    fold_quantiles = np.stack(y_pred_KpR['quantiles'], axis=1)
    y_quantiles_all_folds_Clay.append(fold_quantiles)
    
    
true_df = pd.DataFrame({'Clay_target': y_true_Clay})
true_df.to_csv('Results/MG.112/KpR/Clay_test.csv', index=False)
        
pred_df = pd.DataFrame({'Clay_pred': y_pred_Clay})
pred_df.to_csv('Results/MG.112/KpR/Clay_predictions_KpR.csv', index=False)


y_quantiles_all_folds_Clay = np.concatenate(y_quantiles_all_folds_Clay, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_Clay, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/MG.112/KpR/Clay_predictions_quantile_KpR.csv', index=False)

print(r2_score(y_true_Clay, y_pred_Clay))
















# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'pH_target']
coord_columns = ['x_32721', 'y_32721']  # add other coordinate columns if present
drop_cols_general = target_columns + coord_columns

# Define target
target = 'pH'



y_true_pH = []
y_pred_pH = []
y_quantiles_all_folds_pH = []


for fold in range(1,11):
    print(fold)

    training_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/training_data/training_data_MG.112_KpR{fold}.csv')
    test_dataset_KpR = pd.read_csv(f'Dataset_for_python/MG.112_data/KpR/test_data/test_data_MG.112_KpR{fold}.csv')

    y_train = training_dataset_KpR[f'{target}_target']
    y_test = test_dataset_KpR[f'{target}_target']
    y_true_pH.extend(y_test.values)

    
    target_KpR_feature = f'{target}_feature'
    target_KpR_var_feature = f'{target}_krig_var'
    
    
    
    KpR_features = [col for col in training_dataset_KpR.columns if col.endswith('feature')]
    KpR_features_to_drop = [col for col in KpR_features if col != target_KpR_feature]
    
    KpR_var_features = [col for col in training_dataset_KpR.columns if col.endswith('var')]
    KpR_var_features_to_drop = [col for col in KpR_var_features if col != target_KpR_var_feature]
    
    drop_cols = drop_cols_general + KpR_features_to_drop + KpR_var_features_to_drop
        
    X_train = training_dataset_KpR.drop(columns=drop_cols)
    X_test = test_dataset_KpR.drop(columns=drop_cols)
            
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_KpR = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_pH.extend(y_pred_KpR['mean'])
    fold_quantiles = np.stack(y_pred_KpR['quantiles'], axis=1)
    y_quantiles_all_folds_pH.append(fold_quantiles)
    
    
true_df = pd.DataFrame({'pH_target': y_true_pH})
true_df.to_csv('Results/MG.112/KpR/pH_test.csv', index=False)
        
pred_df = pd.DataFrame({'pH_pred': y_pred_pH})
pred_df.to_csv('Results/MG.112/KpR/pH_predictions_KpR.csv', index=False)

y_quantiles_all_folds_pH = np.concatenate(y_quantiles_all_folds_pH, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_pH, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/MG.112/KpR/pH_predictions_quantile_KpR.csv', index=False)


print(r2_score(y_true_pH, y_pred_pH))








