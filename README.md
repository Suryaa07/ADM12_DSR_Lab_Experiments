
# ADM12_Foundations_of_Data_Science_Using_R_Lab_Experiments

**M.Tech Artificial Intelligence & Data Science – SIMATS (Foundation of Data Science using R)**

Practical implementations of Data Science experiments using R programming and RStudio. The experiments cover data collection, database operations, statistical modelling, MapReduce, and data visualisation.

## Unit I (Lab 1)

- Experiment 1: Collecting Data from Spreadsheets and Tidying WHO Tuberculosis Records
- Experiment 2: Querying a Relational Flight Database with DBI, SQL and dbplyr
- Experiment 3: Serverless NoSQL Document Store with nodbi and SQLite JSON
- Experiment 4: Cleaning, Imputing and Resampling Raw Penguin Field Records

## Unit II (Lab 2)

- Experiment 5: Multiple Regression Diagnostics, Model Selection and Regularisation
- Experiment 6: Logistic Regression for an Imbalanced Insurance Campaign
- Experiment 7: Naive Bayes Text Classifier for SMS Spam Filtering
- Experiment 8: Hierarchical Clustering and Cluster Validation

## Unit III (Lab 3)

- Experiment 9: Ordered and Unordered Factors in Statistical Models
- Experiment 10: Arrays and Matrix Algebra for Regression and Principal Component Analysis
- Experiment 11: Reading Data into R, Nested Lists and an S3 Class for Data Quality
- Experiment 12: Maximum Likelihood, Distribution Fitting and Statistical Tests

## Unit IV (Lab 4)

- Experiment 13: MapReduce Phases, Combiners and Partitioners in R
- Experiment 14: Hadoop Streaming Mapper and Reducer Scripts in R for an Inverted Index
- Experiment 15: Matrix–Matrix Multiplication using MapReduce
- Experiment 16: Relational Algebra Operations using MapReduce

## Unit V (Lab 5)

- Experiment 17: Graphical Analysis with plot() and Graphics Parameters
- Experiment 18: Displaying Multivariate Data with Matrix Plots
- Experiment 19: Reproducible Reports and Effective Presentation Graphics
- Experiment 20: Case Study: Bike-Sharing Demand from Data to Interactive Dashboard

## Requirements

- R and RStudio
- Install the required R packages using `install.packages()`.

**Data Handling**
- `readxl`, `writexl`, `dplyr`, `tidyr`

**Database Operations**
- `DBI`, `RSQLite`, `dbplyr`, `nodbi`, `jsonlite`

**Statistical Modelling**
- `MASS`, `car`, `lmtest`, `glmnet`

**Machine Learning**
- `e1071`, `cluster`, `factoextra`

**Data Visualisation**
- `ggplot2`, `patchwork`, `knitr`

**Hadoop and Interactive Applications**
- Hadoop Streaming (Experiments 13–16)
- `shiny` (Experiment 20)

## Usage

1. Install the required R packages using `install.packages()`.
2. Open RStudio and run the respective experiment's R script to view the execution and output.
3. Follow the experiments sequentially to understand each Data Science concept.
4. Experiments 13–16 cover MapReduce and Hadoop Streaming implementations.
5. Experiment 20 includes a Shiny interactive dashboard, which can be launched using `shiny::runApp()`.
