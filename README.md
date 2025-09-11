# Kriging_prior_Regression Rep
This repository is associated to the paper "Kriging prior Regression: A Case for Kriging-Based Spatial Features with TabPFN in Soil Mapping". Keep in mind that we did not have the rights to share the SA.112 and RP.62 coordinates. Hence, we have mostly commented out SA.112 and RP.62 in the scripts to not raise errors. 

# Structure
1_Prepare_datasets -> Contains the R-scripts to create the features for the spatial techniques (e.g., KpR).

2_Apply_models -> Contains R and Python-scripts to run TabPFN with the different spatial techniques (Python), and kriging models (R).

1_Prepare_datasets -> Contains the R-scripts to create the features for the spatial techniques (e.g., KpR).

Borders -> Contains the boundaries of the fields (excluding SA.112 and RP.62).

Dataset_for_python -> Contains the datasets with adjusted spatial features to run TabPFN in Python.

Figures -> Repo to generate the Figures from "3_Analyse", else .tiff files have been too large so we left them out. Contains Fig. 1. and 2, as they cannot be generated from the code in "3_Analyse"

Residuals -> Contains the residuals for RK.

Results -> Contains the predictions for the datasets and the validation results (e.g., R2) from the benchmark.

Tables -> Contains the tables supporting the results of the paper (but the order was sometimes changed in the paper).

docs -> Contains the html for the KpR-R tutorial.

# Contact
If you have trouble to run the code, please contact me (Jonas Schmidinger) at "jonas.schmidinger@uni-osnabrueck.de". 
If you want to have access to coordinates of SA.112 and RP.62, you may get it granted by Stefan Paetzold (s.paetzold@uni-bonn.de).

