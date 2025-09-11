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



target = 'SOC'
drop_cols_general = target_columns 



y_true_SOC = []
y_pred_SOC = []


for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']
    y_true_SOC.extend(y_test.values)

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_Coordinates = TabPFN_model.predict(X_test)
    y_pred_SOC.extend(y_pred_Coordinates)
    
    
    

    
    
    
    
true_df = pd.DataFrame({'SOC_target': y_true_SOC})
true_df.to_csv('Results/SA.112/Coordinates/SOC_test.csv', index=False)
        
pred_df = pd.DataFrame({'SOC_pred': y_pred_SOC})
pred_df.to_csv('Results/SA.112/Coordinates/SOC_predictions_Coordinates.csv', index=False)


print(r2_score(y_true_SOC, y_pred_SOC))





# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'Clay_target']



target = 'Clay'
drop_cols_general = target_columns 



y_true_Clay = []
y_pred_Clay = []


for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']
    y_true_Clay.extend(y_test.values)

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_Coordinates = TabPFN_model.predict(X_test)
    y_pred_Clay.extend(y_pred_Coordinates)
    

    
    
true_df = pd.DataFrame({'Clay_target': y_true_Clay})
true_df.to_csv('Results/SA.112/Coordinates/Clay_test.csv', index=False)
        
pred_df = pd.DataFrame({'Clay_pred': y_pred_Clay})
pred_df.to_csv('Results/SA.112/Coordinates/Clay_predictions_Coordinates.csv', index=False)


print(r2_score(y_true_Clay, y_pred_Clay))









# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'pH_target']



target = 'pH'
drop_cols_general = target_columns 



y_true_pH = []
y_pred_pH = []


for fold in range(1,11):
    print(fold)

    training_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/training_data/training_data_SA.112_vanilla{fold}.csv')
    test_dataset = pd.read_csv(f'Dataset_for_python/SA.112_data/Vanilla/test_data/test_data_SA.112_vanilla{fold}.csv')
    
    y_train = training_dataset[f'{target}_target']
    y_test = test_dataset[f'{target}_target']
    y_true_pH.extend(y_test.values)

    X_train = training_dataset.drop(columns=drop_cols_general)
    X_test = test_dataset.drop(columns=drop_cols_general)
    
    TabPFN_model = TabPFNRegressor()
    TabPFN_model.fit(X_train, y_train)
    y_pred_Coordinates = TabPFN_model.predict(X_test)
    y_pred_pH.extend(y_pred_Coordinates)
    


    
    
true_df = pd.DataFrame({'pH_target': y_true_pH})
true_df.to_csv('Results/SA.112/Coordinates/pH_test.csv', index=False)
        
pred_df = pd.DataFrame({'pH_pred': y_pred_pH})
pred_df.to_csv('Results/SA.112/Coordinates/pH_predictions_Coordinates.csv', index=False)


print(r2_score(y_true_pH, y_pred_pH))

