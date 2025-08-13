getwd()

#Load Packages
library(tidyverse)
library(readxl)
library(corrplot)
library(dplyr)
library(car)
library(gridExtra)
library(broom)
library(purrr)
library(knitr)
library(kableExtra)
library(caret)
library(scales) 

# Load data
data <- read_excel("DATA.xlsx")
view(data)
str(data)
summary(data)

# Check for missing values
colSums(is.na(data))

#Convert categorical variables to factors(District and Season)
data$District <- as.factor(data$District)
data$Season <- as.factor(data$Season)

# Correlation
cor(data[, c("Production", "Rainfall", "Temperature", "Humidity")])

# Correlation plot for numeric variables
num_data <- data %>% select(Production, Rainfall, Temperature, Humidity)
cor_matrix <- cor(num_data)
corrplot(cor_matrix, method = "number")

#model
model_interaction <- lm(Production ~ Rainfall + Temperature + Humidity + District + Season +  
                          Rainfall:Season + Temperature:District, data = data) 
summary(model_interaction)

#Regression Model for each yala and maha Season
yala_data <- data %>% filter(Season == "Yala")
maha_data <- data %>% filter(Season == "Maha")
#view(yala_data)
#view(maha_data)

summary(yala_data)
summary(maha_data)

cor(yala_data[, c("Production", "Rainfall", "Temperature", "Humidity")])
cor(maha_data[, c("Production", "Rainfall", "Temperature", "Humidity")])


#Split the Data for Each Season (70% Train, 30% Test)
# For Yala Season
set.seed(123)
train_index_yala <- createDataPartition(yala_data$Production, p = 0.7, list = FALSE)
train_yala <- yala_data[train_index_yala, ]
test_yala <- yala_data[-train_index_yala, ]

print(test_yala$Year)
print(test_maha$Year)
# For Maha Season
set.seed(123)
train_index_maha <- createDataPartition(maha_data$Production, p = 0.7, list = FALSE)
train_maha <- maha_data[train_index_maha, ]
test_maha <- maha_data[-train_index_maha, ]

cor(train_yala[,c("Production", "Rainfall", "Temperature", "Humidity")])
cor(train_maha[,c("Production", "Rainfall", "Temperature", "Humidity")])

# Yala model
yala_model_1 <- lm(Production ~ Rainfall + Temperature + Humidity + District, data = train_yala)
yala_model_2 <- lm(Production ~  Humidity+District,data = train_yala)
yala_model_3 <- lm(Production ~ Rainfall + Humidity,data = train_yala)
yala_model_4 <- lm(Production ~ Rainfall*Temperature+Temperature*Humidity+Rainfall*Humidity,data = train_yala)
yala_model_interaction <- lm(Production ~ Rainfall + Temperature+Humidity+District+Rainfall*Temperature+Temperature*Humidity+Rainfall*Humidity,data = train_yala)
yala_model_interaction_significant <- lm(Production ~  Temperature+Humidity+District+Temperature*Humidity,data = train_yala)


summary(yala_model_1)
summary(yala_model_2)
summary(yala_model_3)
summary(yala_model_4)
summary(yala_model_interaction)
summary(yala_model_interaction_significant)

vif(yala_model_1)
vif(yala_model_2)
vif(yala_model_3)
vif(yala_model_4)
vif(yala_model_interaction,type="predictor")
vif(yala_model_interaction_significant,type ="predictor")


# Maha model
maha_model_1 <- lm(Production ~ Rainfall + Temperature + Humidity + District, data = train_maha)
maha_model_2 <- lm(Production ~  Temperature + Humidity + District, data = train_maha)
maha_model_3 <- lm(Production ~  Temperature + Humidity*Temperature + District, data = train_maha)
maha_model_4 <- lm(Production ~ Rainfall+ Temperature + Humidity + District+Temperature:Humidity, data = train_maha)
maha_model_5 <- lm(Production ~ poly(Temperature, 2, raw = TRUE) + poly(Humidity, 2, raw = TRUE) + District,data = train_maha)
maha_model_interaction <- lm(Production ~  Rainfall+Temperature + Humidity + District++Rainfall:Temperature+Temperature:Humidity+Humidity:Rainfall, data = train_maha)
maha_model_6 <- lm(Production ~ Humidity + District,data = train_maha)




maha_model_NO_temp <- lm(Production ~ Rainfall + Humidity + District, data = train_maha)


summary(maha_model_1)
summary(maha_model_2)
summary(maha_model_3)
summary(maha_model_4)
summary(maha_model_5)
summary(maha_model_6)
summary(maha_model_interaction)
summary(maha_model_NO_temp)

vif(maha_model_1)
vif(maha_model_2)
vif(maha_model_3,type ="predictor")
vif(maha_model_4,type="predictor")
vif(maha_model_5,type="predictor")
vif(maha_model_interaction,type ="predictor")
vif(maha_model_6)
vif(maha_model_NO_temp)


#Table
models <- list(
  yala_model_1 = yala_model_1,
  yala_model_2 = yala_model_2,
  yala_model_3 = yala_model_3,
  yala_model_4 = yala_model_4,
  yala_model_interaction = yala_model_interaction,
  yala_model_interaction_significant = yala_model_interaction_significant,
  
  maha_model_1 = maha_model_1,
  maha_model_2 = maha_model_2,
  maha_model_3 = maha_model_3,
  maha_model_4 = maha_model_4,
  maha_model_5 = maha_model_5,
  maha_model_6 = maha_model_6,
  maha_model_interaction = maha_model_interaction,
  maha_model_NO_temp = maha_model_NO_temp
)

get_model_summary <- function(model){
  s <- summary(model)
  data.frame(
    R_squared = s$r.squared,
    Adj_R_Squared = s$adj.r.squared,
    Residual_SE =s$sigma,
    AIC =AIC(model),
    Significant_predictors = sum(coef(s)[, "Pr(>|t|)"]<0.05)
  )
  
}

comparison_table <- map_df(models,get_model_summary,.id="Model")

comparison_table<- comparison_table %>% arrange(desc(Adj_R_Squared))

comparison_table %>% 
  kable("html",digits =3,caption = "Model Comparison Table") %>%
  kable_styling(bootstrap_options = c("striped","hover","condensed","bordered"),
                full_width = F,
                position = "center")


# Predict on the Test Set
#yala Prediction
test_yala$Predicted <- predict(yala_model_interaction_significant,newdata=test_yala)

#maha Prediction
test_maha$Predicted <- predict(maha_model_2,newdata = test_maha)


# Draw Line graph
# Pivot data to long format
yala_long <- test_yala %>%
  select(Year, Production, Predicted) %>%
  pivot_longer(cols = c(Production, Predicted), names_to = "Type", values_to = "Value")

# Line plot
line_graph_yala <- ggplot(yala_long, aes(x = Year, y = Value, color = Type, group = Type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(title = "Yala Season: Actual vs Predicted Production by Year",
       x = "Year",
       y = "Total Paddy Production (Metric Ton)") +
  scale_color_manual(values = c("Production" = "green", "Predicted" = "orange")) +
  theme_minimal() +
  theme(
    text = element_text(family = "Arial", face = "bold"),
    legend.box.background = element_rect(colour = "black"),
    legend.position = "right",
    panel.grid.major = element_line(size = 0.4, colour = "grey80"),  # grid highlight
    panel.grid.minor = element_line(size = 0.4, colour = "grey80"),
    axis.line = element_line(color = "grey80")# optional small grids
  )

print(line_graph_yala)


# Pivot data
maha_long <- test_maha %>%
  select(Year, Production, Predicted) %>%
  pivot_longer(cols = c(Production, Predicted), names_to = "Type", values_to = "Value")

# Line plot
line_graph_maha <- ggplot(maha_long, aes(x = Year, y = Value, color = Type, group = Type)) +
  geom_line(size = 1) +
  geom_point(size = 2) +
  labs(title = "Maha Season: Actual vs Predicted Production by Year",
       x = "Year",
       y = "Total Paddy Production (Metric Ton)") +
  scale_color_manual(values = c("Production" = "green", "Predicted" = "orange")) +
  scale_y_continuous(labels = label_number()) +
  theme_minimal() +
  theme(
    text = element_text(family = "Arial", face = "bold"),
    legend.box.background = element_rect(colour = "black"),
    legend.position = "right",
    panel.grid.major = element_line(size = 0.4, colour = "grey80"),
    panel.grid.minor = element_line(size = 0.4, colour = "grey80"),
    axis.line = element_line(color = "grey80")
  )

print(line_graph_maha)

library(tidyr)
library(ggplot2)
library(dplyr)

# Convert District and Season to factor (you already did this)
data$District <- as.factor(data$District)
data$Season <- as.factor(data$Season)

# Pivot weather variables to long format
weather_long <- data %>%
  select(Year, District, Season, Rainfall, Temperature, Humidity) %>%
  pivot_longer(cols = c(Rainfall, Temperature, Humidity),
               names_to = "Weather_Factor",
               values_to = "Value")


weather_factors <- unique(weather_long$Weather_Factor)

seasons <- c("Yala", "Maha")

for (season in seasons) {
  cat("Plotting for season:", season, "\n")
  
  season_data <- weather_long %>% filter(Season == season)
  
  for (wf in weather_factors) {
    p <- season_data %>%
      filter(Weather_Factor == wf) %>%
      ggplot(aes(x = Year, y = Value, color = District)) +
      geom_line(size = 1) +
      geom_point() +
      labs(title = paste(wf, "over Years in", season, "Season by District"),
           x = "Year",
           y = wf,
           color = "District") +
      scale_color_manual(values = c("Anuradhapura" = "darkgreen", "Polonnaruwa" = "darkred")) +
      theme_minimal() +
      theme(legend.position = "bottom")
    
    print(p)
  }
}

