# How does a car's features affect its CO2 emissions?
## A prediction model using multiple linear regression in R

### Introduction

This project uses multiple linear regression to predict car CO2 emissions. It looks at how engine size, fuel consumption ratings, vehicle class and fuel type influence emission levels. 
The work starts with exploratory data analysis (EDA) to get a clear picture of the dataset, then builds three separate regression models to estimate CO2 output. The models performance are being assessed using the Variance Inflation Factor (VIF) for multicollinearity and the following Residuals Diagnostics Tests:

- Shapiro - distribution,
- Goldfeld-Quant - Heteroskedasticity/ Homoskedasticity,
- Durbin-Watson - Autocorrelation.


**Model 1 (Numerical Variables)**

*Independent variables:* engine_size_l, fuel_consumption_comb_l_100_km

*Dependent variable:* co2_emissions_g_km


**Model 2 (Categorical Variables)**

*Independent variables:* vehicle_class, fuel_type

*Dependent variable:* co2_emissions_g_km


**Model 3 (Combined Variables)**

*Independent variables:* engine_size_l, fuel_type

*Dependent variable:* co2_emissions_g_km

### Key Findings
- Fuel consumption and engine size emerge as the strongest predictors of CO₂ emissions. Larger engines and higher fuel use are associated with higher emission levels. However, the two variables capture overlapping information, which introduces multicollinearity in the model.

- The categorical model shows that fuel type and vehicle class on their own account for a substantial share of the differences in emissions, at roughly 46 percent. Vehicle class differences are large. Vans and pick-ups emit far more than compact cars, even within the same fuel category.

- The combined model that uses one numeric predictor (engine size) and one categorical predictor (fuel type) accounts for roughly 73% of the variation in emissions. This is a clear improvement over models that rely only on categorical predictors and makes it the most suitable option to use.
