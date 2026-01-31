# Predicting Matches at a Speed Dating Event 💘

**Author:** Gabriele La Milia  
**Course:** Data and Text Mining C.I., University of Palermo  
**Date:** January 2026

## 📌 Project Overview
This project presents a statistical analysis and predictive modeling of the `df_dating` dataset derived from a Speed Dating experiment. The goal is to identify the key factors that lead to a "Match" (both participants wanting to see each other again) and to predict the outcome of a date.

The analysis covers:
- **Data Cleaning:** Handling encoding errors, logical reconstruction of missing ages ("Digital Fingerprint" strategy), and MICE imputation.
- **EDA:** Exploring gender differences in preferences, age distribution, and the impact of racial/age homophily.
- **Modeling:** Addressing severe class imbalance (only ~17% matches) using **Balanced Random Forest** to improve sensitivity.

## 🔑 Key Findings
- **Stated vs. Revealed Preferences:** What people *say* they want (e.g., shared interests) often differs from what drives their decisions.
- **The "Spark":** Success is driven almost exclusively by the subjective perception of **Attractiveness** and **Humor** experienced during the encounter.
- **Variables:** Attributes like Ambition or Intelligence play a minor role compared to the immediate chemistry.

## 🛠️ Technologies & Libraries
The analysis was performed using **R**. Key libraries include:
- `tidyverse` (Data manipulation & visualization)
- `caret` (Machine Learning workflow)
- `rpart` & `randomForest` (Classification models)
- `mice` (Imputation of missing values)
- `stringr` (String manipulation)

## 📂 Repository Structure
- `data/`: Contains the dataset used for analysis.
- `scripts/`: R source code for preprocessing, EDA, and modeling.
- `reports/`: Full PDF report and presentation slides.

## 📊 Model Performance
The final Balanced Random Forest model achieved:
- **Sensitivity (Recall):** 55.3% (Significant improvement over baseline)
- **Specificity:** 82.7%
- **F1-Score:** 0.479