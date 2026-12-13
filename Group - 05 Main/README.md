This project does not contain a single main R script that integrates all the individual scripts. Therefore, each R script must be executed separately in the correct order to complete the project tasks successfully.


Execute the R Scripts in the Following Order


01_1_Data_preparation.R

Performs data inspection, data quality checking, data preparation, feature selection, and creates the final modelling dataset.



01_2_Split_File_Creation.R

Creates the stratified 80:20 training and testing data split indices.



01_3_Model_Setup.R

Sets up the training and testing datasets and saves the shared split information for model development.



02_EDA.R

Performs Exploratory Data Analysis (EDA), including descriptive statistics, frequency distributions, group summaries, and correlation analysis.



03_Visualization.R

Generates visualizations to explore streaming distributions, genres, countries, record labels, audio characteristics, and release trends.



04_linear_regression.R

Develops and evaluates the Linear Regression model to predict log-transformed streaming counts.



05_logistic_regression.R

Develops and evaluates the Binary Logistic Regression model to classify tracks into High and Other streaming performance categories.



06_K_Means_ clustering.R

Performs K-Means Clustering to identify groups of tracks based on their audio characteristics.