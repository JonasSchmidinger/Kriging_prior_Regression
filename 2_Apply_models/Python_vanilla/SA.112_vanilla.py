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
coord_columns = ['x_32633', 'y_32633'] 




target = 'SOC'
drop_cols_general = target_columns + coord_columns



y_true_SOC = []
y_pred_SOC = []
y_quantiles_all_folds_SOC = []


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
    y_pred_vanilla = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_SOC.extend(y_pred_vanilla['mean'])
    fold_quantiles = np.stack(y_pred_vanilla['quantiles'], axis=1)
    y_quantiles_all_folds_SOC.append(fold_quantiles)

    fold_pred = pd.DataFrame({'SOC_pred': y_pred_vanilla['mean']})
    fold_pred.to_csv(f'Results/SA.112/Vanilla/SOC_predictions_vanilla_fold_{fold}.csv', index=False)    
    
    y_train_pred = TabPFN_model.predict(X_train)
    y_train_pred_df = pd.DataFrame({'SOC_pred': y_train_pred})
    y_train_pred_df.to_csv(f'Results/SA.112/RK/SOC_train_pred{fold}.csv', index=False)
    
    
true_df = pd.DataFrame({'SOC_target': y_true_SOC})
true_df.to_csv('Results/SA.112/Vanilla/SOC_test.csv', index=False)
        
pred_df = pd.DataFrame({'SOC_pred': y_pred_SOC})
pred_df.to_csv('Results/SA.112/Vanilla/SOC_predictions_vanilla.csv', index=False)

y_quantiles_all_folds_SOC = np.concatenate(y_quantiles_all_folds_SOC, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_SOC, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/SA.112/Vanilla/SOC_predictions_quantile_vanilla.csv', index=False)



print(r2_score(y_true_SOC, y_pred_SOC))





# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'Clay_target']
coord_columns = ['x_32633', 'y_32633'] 




target = 'Clay'
drop_cols_general = target_columns + coord_columns



y_true_Clay = []
y_pred_Clay = []
y_quantiles_all_folds_Clay = []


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
    y_pred_vanilla = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_Clay.extend(y_pred_vanilla['mean'])
    fold_quantiles = np.stack(y_pred_vanilla['quantiles'], axis=1)
    y_quantiles_all_folds_Clay.append(fold_quantiles)
    
    fold_pred = pd.DataFrame({'Clay_pred': y_pred_vanilla['mean']})
    fold_pred.to_csv(f'Results/SA.112/Vanilla/Clay_predictions_vanilla_fold_{fold}.csv', index=False)    
    
    y_train_pred = TabPFN_model.predict(X_train)
    y_train_pred_df = pd.DataFrame({'Clay_pred': y_train_pred})
    y_train_pred_df.to_csv(f'Results/SA.112/RK/Clay_train_pred{fold}.csv', index=False)

    
    
true_df = pd.DataFrame({'Clay_target': y_true_Clay})
true_df.to_csv('Results/SA.112/Vanilla/Clay_test.csv', index=False)
        
pred_df = pd.DataFrame({'Clay_pred': y_pred_Clay})
pred_df.to_csv('Results/SA.112/Vanilla/Clay_predictions_vanilla.csv', index=False)

y_quantiles_all_folds_Clay = np.concatenate(y_quantiles_all_folds_Clay, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_Clay, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/SA.112/Vanilla/Clay_predictions_quantile_vanilla.csv', index=False)



print(r2_score(y_true_Clay, y_pred_Clay))









# Perform 10-fold CV

# Define columns to drop
target_columns = ['pH_target', 'Clay_target', 'pH_target']
coord_columns = ['x_32633', 'y_32633'] 




target = 'pH'
drop_cols_general = target_columns + coord_columns



y_true_pH = []
y_pred_pH = []
y_quantiles_all_folds_pH = []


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
    y_pred_vanilla = TabPFN_model.predict(X_test,
                                          output_type="main",
                                          quantiles= [0.001, 0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 0.999])
    y_pred_pH.extend(y_pred_vanilla['mean'])
    fold_quantiles = np.stack(y_pred_vanilla['quantiles'], axis=1)
    y_quantiles_all_folds_pH.append(fold_quantiles)
    
    fold_pred = pd.DataFrame({'pH_pred': y_pred_vanilla['mean']})
    fold_pred.to_csv(f'Results/SA.112/Vanilla/pH_predictions_vanilla_fold_{fold}.csv', index=False)    
    
    y_train_pred = TabPFN_model.predict(X_train)
    y_train_pred_df = pd.DataFrame({'pH_pred': y_train_pred})
    y_train_pred_df.to_csv(f'Results/SA.112/RK/pH_train_pred{fold}.csv', index=False)


    
    
true_df = pd.DataFrame({'pH_target': y_true_pH})
true_df.to_csv('Results/SA.112/Vanilla/pH_test.csv', index=False)
        
pred_df = pd.DataFrame({'pH_pred': y_pred_pH})
pred_df.to_csv('Results/SA.112/Vanilla/pH_predictions_vanilla.csv', index=False)

y_quantiles_all_folds_pH = np.concatenate(y_quantiles_all_folds_pH, axis=0) 
y_quantiles_df = pd.DataFrame(y_quantiles_all_folds_pH, columns=['q0.001', 'q0.1', 'q0.2', 'q0.3', 'q0.4', 'q0.5', 'q0.6', 'q0.7', 'q0.8', 'q0.9', 'q0.999'])
y_quantiles_df.to_csv('Results/SA.112/Vanilla/pH_predictions_quantile_vanilla.csv', index=False)



print(r2_score(y_true_pH, y_pred_pH))












