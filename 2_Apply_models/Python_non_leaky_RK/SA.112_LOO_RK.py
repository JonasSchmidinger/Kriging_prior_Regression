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




print("SA.112")


# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'SOC_target']
coord_columns = ['x_32633', 'y_32633'] 




target = 'SOC'
drop_cols_general = target_columns + coord_columns





for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    y_true_SOC_loo = []
    y_pred_SOC_loo = []
    
    for i in range(len(training_dataset )):
        if i % 25 == 0:
            print(f"Nested: {fold} {i}")
        X_train_loo = X_train.drop(index=i)
        y_train_loo = y_train.drop(index=i)
        X_val_loo = X_train.iloc[[i]]  
        y_val_loo = y_train.iloc[i]   
        TabPFN_model_nested = TabPFNRegressor()
        TabPFN_model_nested.fit(X_train_loo, y_train_loo)
        y_pred_loo = TabPFN_model_nested.predict(X_val_loo)[0]
        
        y_pred_SOC_loo.append(y_pred_loo)
        y_true_SOC_loo.append(y_val_loo)
        
    true_loo_df = pd.DataFrame({'SOC_target': y_true_SOC_loo})
    true_loo_df.to_csv(f'Results/SA.112/LOO_RK/SOC_test{fold}.csv', index=False)
            
    pred_loo_df = pd.DataFrame({'SOC_pred': y_pred_SOC_loo})
    pred_loo_df.to_csv(f'Results/SA.112/LOO_RK/SOC_predictions_vanilla{fold}.csv', index=False)
        
    






# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'Clay_target']
coord_columns = ['x_32633', 'y_32633'] 




target = 'Clay'
drop_cols_general = target_columns + coord_columns






for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    y_true_Clay_loo = []
    y_pred_Clay_loo = []
    
    for i in range(len(training_dataset )):
        if i % 25 == 0:
            print(f"Nested: {fold} {i}")
        X_train_loo = X_train.drop(index=i)
        y_train_loo = y_train.drop(index=i)
        X_val_loo = X_train.iloc[[i]]  
        y_val_loo = y_train.iloc[i]   
        TabPFN_model_nested = TabPFNRegressor()
        TabPFN_model_nested.fit(X_train_loo, y_train_loo)
        y_pred_loo = TabPFN_model_nested.predict(X_val_loo)[0]
        
        y_pred_Clay_loo.append(y_pred_loo)
        y_true_Clay_loo.append(y_val_loo)
        
    true_loo_df = pd.DataFrame({'Clay_target': y_true_Clay_loo})
    true_loo_df.to_csv(f'Results/SA.112/LOO_RK/Clay_test{fold}.csv', index=False)
            
    pred_loo_df = pd.DataFrame({'Clay_pred': y_pred_Clay_loo})
    pred_loo_df.to_csv(f'Results/SA.112/LOO_RK/Clay_predictions_vanilla{fold}.csv', index=False)
        
    










# Define columns to drop
target_columns = ['pH_target', 'pH_target', 'pH_target']
coord_columns = ['x_32633', 'y_32633'] 




target = 'pH'
drop_cols_general = target_columns + coord_columns




for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    y_true_pH_loo = []
    y_pred_pH_loo = []
    
    for i in range(len(training_dataset )):
        if i % 25 == 0:
            print(f"Nested: {fold} {i}")
        X_train_loo = X_train.drop(index=i)
        y_train_loo = y_train.drop(index=i)
        X_val_loo = X_train.iloc[[i]]  
        y_val_loo = y_train.iloc[i]   
        TabPFN_model_nested = TabPFNRegressor()
        TabPFN_model_nested.fit(X_train_loo, y_train_loo)
        y_pred_loo = TabPFN_model_nested.predict(X_val_loo)[0]
        
        y_pred_pH_loo.append(y_pred_loo)
        y_true_pH_loo.append(y_val_loo)
        
    true_loo_df = pd.DataFrame({'pH_target': y_true_pH_loo})
    true_loo_df.to_csv(f'Results/SA.112/LOO_RK/pH_test{fold}.csv', index=False)
            
    pred_loo_df = pd.DataFrame({'pH_pred': y_pred_pH_loo})
    pred_loo_df.to_csv(f'Results/SA.112/LOO_RK/pH_predictions_vanilla{fold}.csv', index=False)
        
    



