## Outcomes of Animal Shelters in Metro Atlanta

# Project Overview

This project examines animal shelter activity and recorded outcome patterns across government animal shelters in the Metro Atlanta region. Using monthly shelter reports from the Georgia Department of Agriculture, the analysis explores differences in canine and feline outcomes across shelters and identifies similarities in overall shelter activity.
The study applies exploratory data analysis, Principal Component Analysis (PCA), and K-means clustering to better understand patterns in animal intake, shelter activity, and recorded outcomes.

# Research Question

How are animal species and intake types associated with monthly shelter outcome patterns in Metro Atlanta government animal shelters?

# Project Objectives

- Examine monthly animal intake and outcome patterns across Metro Atlanta shelters.
- Compare recorded outcomes for dogs and cats.
- Identify similarities and differences in shelter activity using PCA and K-means clustering.
- Explore differences in positive and negative outcome proportions across shelters.
- Examine geographic patterns in shelter outcomes across the Metro Atlanta region.

# Dataset

The analysis uses monthly government animal shelter reports obtained from the Georgia Department of Agriculture.

# Study Details:

- Geographic Coverage: 11 Metro Atlanta counties
- Shelters: 12 government animal shelters
- Study Period: November 2024 – October 2026
- Observations: 284 available shelter-month reports
- Species: Canine and feline
- Final Dataset: 284 observations and 36 variables

Shelter licensing information was also used to identify and validate shelter locations and county classifications.

# Methodology

# 1. Data Collection and Preparation

- Obtained and cleaned monthly animal shelter reporting data.
- Standardized shelter names, licensing information, counties, and reporting dates.
- Combined shelter records with Georgia Department of Agriculture licensing information.
- Classified recorded outcomes into positive, negative, and unknown categories.
- Calculated outcome proportions separately for dogs and cats.

# 2. Exploratory Data Analysis (EDA)

Explored shelter activity through summary statistics, distributions, and comparisons of:

- Animal intake categories
- Canine and feline populations
- Positive and negative outcomes
- Shelter activity across counties and reporting periods

# 3. Principal Component Analysis (PCA)

PCA was performed using 28 numeric shelter activity variables, including animal starting counts, intake categories, and outcome counts. The first two principal components explained approximately 49.07% of the total variation and were used to examine similarities in monthly shelter activity.

# 4. K-Means Clustering

Two clustering approaches were conducted:

# Shelter Activity Clustering

- Applied K-means clustering to PCA scores.
- Identified three groups of shelter-month observations with similar activity patterns.

# Species-Based Outcome Clustering

Aggregated canine and feline outcomes across the study period for each shelter.
- Calculated positive and negative outcome proportions.
- Conducted separate K-means analyses for dogs and cats.
- Used elbow plots and silhouette scores to evaluate cluster selection.

# Key Findings

PCA-based clustering identified three groups among 284 monthly shelter observations.

- The first two principal components explained 49.07% of the variation in shelter activity.
- Canine outcome clustering identified three groups across the 12 shelters.
- Feline outcome clustering identified two groups across the 12 shelters.
- Henry County had the highest negative outcome proportions for both dogs (43.9%) and cats (47.4%).Cherokee, Cobb, and Douglas counties showed comparatively higher negative outcome proportions for dogs than cats.
- Recorded outcome patterns varied across shelters and between animal species.

# Conclusion

The analysis identified differences in animal shelter activity and recorded outcomes across Metro Atlanta government shelters. PCA and K-means clustering helped reveal similarities in monthly shelter activity and differences in canine and feline outcome distributions. Although intake categories were included in the PCA analysis, this project did not establish whether specific intake types directly predicted negative outcomes. Future research could incorporate additional animal-level information and predictive modeling techniques to further investigate factors associated with shelter outcomes.

# Tools and Technologies

- R – Data cleaning, statistical analysis, and visualization
- RStudio – Statistical programming environment
- Principal Component Analysis (PCA) – Dimensionality reduction
- K-Means Clustering – Unsupervised machine learning
- Exploratory Data Analysis – Data exploration and interpretation

# Data Sources

- Georgia Department of Agriculture – Government Shelter Data Reporting
https://agr.georgia.gov/government-shelter-data-reporting

- ASPCA – U.S. Animal Shelter Statistics
https://www.aspca.org/helping-shelters-people-pets/us-animal-shelter-statistics

- Atlanta Regional Commission – About the Atlanta Region
https://atlantaregional.org/about-arc/about-the-atlanta-region/

# Project Contributors

Lenee Blot & Victoria Silva

Data Science and Analytics | DS 7240

December 2026
