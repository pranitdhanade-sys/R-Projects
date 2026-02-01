library(tidyverse)
library(caret)
library(corrplot)
library(Metrics)

housing <- read.csv("housing.csv")

dim(housing)
str(housing)
summary(housing)
head(housing)

summary(is.na(housing))
summary(duplicated(housing))
summary(housing$price)

file_na <- function(column){
    if(is.numeric(column)){
        column[is.na(column)] <- median(column, na.rm = TRUE)
    }else{
        column[is.na(column)] <- as.character(getmode(column))
    }
    return(column)
}


housing_clean <- housing %>% mutate(across(everything(), fill_na))

colSums(is.na(housing_clean))

numeric_data <- housing_clean %>% select(where(is.numeric))

cor_matrix <- cor(numeric_data)
corrplot(cor_matrix,
    method = "color",
    t1.cex = 0.8, 
    number.cex = 0.7)

sort(cor_matrix["price", ], decreasing = TRUE)[1:10]
selected_features <- c("price", "sqft_living", "grade", "sqft_above", "bathrooms", "view", "sqft_living15", "bedrooms")
housing_selected <- housing_clean %>% select(all_of(selected_features))

data_model <- housing_selected %>%
    filter(price <= 1000000)

set.seed(123)
train_index <- createDataPartition(data_model$price,p=0.8,list=FALSE)
train_data <- data_model[train_index, ]
test_data <- data_model[-train_index, ]

model_lm <- lm(price ~ ., data = train_data)
summary(model_lm)
predictions <- predict(model_lm, newdata = test_data)
rmse_value <- rmse(test_data$price, predictions)
cat("RMSE on test data:", rmse_value, "\n")
plot(test_data$price, predictions,
    xlab = "Actual Prices",
    ylab = "Predicted Prices",
    main = "Actual vs Predicted Prices")
abline(0, 1, col = "red")
getmode <- function(v) {
    uniqv <- unique(v)
    uniqv[which.max(tabulate(match(v, uniqv)))]
}

ggplot <- ggplot(data = NULL, aes(x = test_data$price, y = predictions)) +
    geom_point(color = "blue", alpha = 0.5) +
    geom_abline(slope = 1, intercept = 0, color = "red", linetype = "dashed") +
    labs(title = "Actual vs Predicted Prices",
         x = "Actual Prices",
         y = "Predicted Prices") +
    theme_minimal()