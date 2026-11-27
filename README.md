> **AI use declaration:** We used AI tools (Claude) to help format and frame this project's materials, and to organise and push this repository to GitHub.

# Predicting and Classifying National Homicide Rates

**DSC 210: Introduction to Data Science, American University of Sharjah (Fall 2026)**
Instructor: Dr. Stephen Chan

**Team:** Yamen Abukhaled, Jehad Al Fityani, Newaf Kheiredin

Linear regression and Naive Bayes on country-year data, 2000–2024, in R.

## Research questions

1. **Regression:** How well do economic and demographic indicators (GDP per capita, unemployment, urbanisation, share of young men, region) predict a country's homicide rate per 100,000 people?
2. **Classification:** Can the same indicators classify a country-year as **High** violence (10 or more homicides per 100,000, the WHO "endemic" threshold) or **Not High**?

## Key findings

- **Data:** 3,120 raw rows were cleaned down to 2,793 country-years across 162 countries. We split the data **by country** (75% train / 25% test), so no country appears in both sets.
- **Regression:** The multiple model (MAE 5.38) beat the baseline mean (MAE 6.71) and explained 53% of the variance in training. Its RMSE was slightly worse (9.20 vs 8.77) because of a few large misses, mainly South Africa, which accounts for 42% of the squared error. Region was the strongest predictor: Latin America & Caribbean averages about 21.7 more homicides per 100,000, holding the other variables fixed.
- **Classification:** Naive Bayes with region reached 81.9% accuracy, 52.8% sensitivity and 87.6% specificity. The majority-class baseline reached 83.6% accuracy but caught **none** of the High cases. Without region, Naive Bayes did much worse (64.9% accuracy).
- **Caveat:** These are associations, not causes. Region stands in for many factors the dataset does not measure.

## Repository structure

```
├── DSC210_Project_Homicide.R          # full analysis script (cleaning → EDA → regression → classification)
├── data/
│   ├── firearm_homicides_country_year.csv   # raw data (Kaggle)
│   └── DSC210_Project_Model_Data.csv        # cleaned modelling sample
├── figures/                           # the 8 plots produced by the script
├── outputs/                           # regression and classification result tables
├── report/                            # final report (PDF + Word)
└── presentation/                      # presentation slides (PowerPoint)
```

## How to run

1. Install R and RStudio, then install the two packages:
   ```r
   install.packages(c("tidyverse", "e1071"))
   ```
2. Clone or download this repository and open `DSC210_Project_Homicide.R` in RStudio.
3. Set the working directory to the repository folder (**Session → Set Working Directory → To Source File Location**).
4. Run the script top to bottom. The split uses `set.seed(210)`, so the results match the report.

## Data source

Kaggle: [Global Gun Violence & Civilian Firearms](https://www.kaggle.com/datasets/dhananjayk2609/global-gun-violence-and-civilian-firearms) by D. Kothawale (Kaggle user dhananjayk2609), file `firearm_homicides_country_year.csv`. Licensed under **CC BY-SA 4.0**. The raw file is included here unchanged, with credit to the original author. The underlying indicators come from UNODC and the World Bank World Development Indicators.
