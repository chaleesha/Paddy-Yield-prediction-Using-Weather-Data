# Paddy Yield Prediction Using Weather Data 

This project uses **statistical regression analysis** in R to predict **paddy production** for Sri Lanka's **Yala** and **Maha** seasons based on historical weather and agricultural data.  
By analyzing factors such as **rainfall, temperature, humidity, district, and season**, the project builds separate regression models for each season to capture seasonal variations in yield patterns.



##  Objectives
- Analyze the relationship between weather variables and paddy yield.
- Develop **separate regression models** for Yala and Maha seasons.
- Evaluate and compare model performance to identify the best predictors.
- Visualize trends and compare **actual vs predicted production**.


##  Dataset
The dataset contains:
- **Year** – Year of observation  
- **District** – Agricultural district (e.g., Anuradhapura, Polonnaruwa)  
- **Season** – Yala or Maha  
- **Rainfall** – Total rainfall (mm)  
- **Temperature** – Average temperature (°C)  
- **Humidity** – Average relative humidity (%)  
- **Production** – Total paddy production (metric tons)  


##  Tools & Libraries
- **Language:** R  
- **Libraries:** tidyverse, readxl, corrplot, car, gridExtra, broom, purrr, caret, scales, kableExtra, ggplot2  



##  Methodology
1. **Data Loading & Preprocessing**
   - Read Excel dataset.
   - Handle missing values.
   - Convert categorical variables (`District`, `Season`) into factors.
   
2. **Exploratory Data Analysis**
   - Summary statistics for all variables.
   - Correlation analysis between yield and weather variables.
   - Visualize trends for rainfall, temperature, and humidity.

3. **Model Development**
   - **Interaction model** including both weather and categorical factors.
   - Separate **multiple linear regression models** for:
     - **Yala Season**
     - **Maha Season**
   - Try multiple model variations with different predictor combinations.
   - Check **multicollinearity** using VIF.

4. **Model Selection**
   - Compare models using:
     - Adjusted R²
     - AIC
     - Residual Standard Error
     - Number of significant predictors
   - Select best-performing model for each season.

5. **Prediction & Validation**
   - Split data into 70% training / 30% testing.
   - Predict paddy yield for the test set.
   - Compare **Actual vs Predicted** values with line plots.

6. **Visualization**
   - Trend plots for rainfall, temperature, and humidity over the years per district.
   - Actual vs predicted production for Yala and Maha seasons.


##  Results
- Built **season-specific regression models** to account for climate pattern differences.
- Identified key predictors for each season.
- Visualized prediction performance and weather trends.
- Provided insights that can assist in **agricultural planning**.



## Limitations
- Limited to available historical data; may not account for all socio-economic factors.
- Assumes linear relationships between predictors and yield.
- Model accuracy may vary with unusual weather patterns.


