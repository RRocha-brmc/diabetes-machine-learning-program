---
---
---

**\# Diabetes Machine Learning Program**

A machine learning program that applies K-nearest neighbor to a dataset compiled from the NHANES 2021-2023 survey data.

3 Target classification groups

Training split of 80/20

Confusion Matrix

Feature Importance uses 30 permutations

**\## Overview**

Trains a model using K-nearest neighbors using training data. Then applies the model to the test data and predicts the classification groups.

Target classification groups include: normal, pre-diabetes, and diabetes.

**\## Features**

- Results table with overall test accuracy and
- Confusion matrix on test data
- Bar graph comparison on permutation feature importance method.

**\## Technologies Used**

\- R

\- Excel

**\## Project Structure** cat('

```{=html}
project/
├── demographics_data/
│   └── DEMO_L.xpt
│
├── examination_data/
│   └── BMX_L.xpt
│
├── lab_data/
│   ├── ALB_CR_L.xpt
│   ├── BIOPRO_L.xpt
│   ├── CBC_L.xpt
│   ├── GHB_L.xpt
│   ├── HDL_L.xpt
│   ├── HSCRP_L.xpt
│   ├── TCHOL_L.xpt
│   └── TST_L.xpt
│
├── questionaire_data/
│   ├── alc_data/
│   │   └── ALQ_L.xpt
│   ├── food_security_data/
│   │   └── FSQ_L.xpt
│   ├── mental_health_data/
│   │   └── DPQ_L.xpt
│   ├── physical_health_data/
│   │   └── PAQ_L.xpt
│   ├── sleep_data/
│   │   └── SLQ_L.xpt
│   └── smoking_data/
│       └── SMQ_L.xpt
│
├── main_driver.R
└── README.md
```

**\## Future Improvements**

- Fix class imbalance with target groups. Test data (595 observations) had 398 normal, 144 Prediabetes, and 53 diabetes.

  1.  Could possibly get more if we change the training data split to 60/40.

  2.  Use data pooling. NHANES has previous survey data collected.

  3.  Data Augmentation: SMOTE-NC - creates synthetic data from training data and reduces class imbalance. Could also

  use stratified cross validation - keeps targets groups constant but other data gets folded into k times.

- Try a different learning model such as convolutional neural network. If you make it too complicated it may take a toll on the laptop. You could use google colab or databricks for cloud computing power.

- Do not suffer and work on this in R. Use python in VS code, but I would recommend using jupyter notebook. Its way better to read as the code gets complex and easier to debug if problems arise.

**\## Author**

Roger Rocha-Claros

rogerrocha12\@gmail.com - If you want to email me use AmeriCorps-BRMC in the subject line.
