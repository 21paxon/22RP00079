install.packages(c("e1071", "caTools", "caret"), lib = tempdir())
library(e1071)
library(caTools)
library(caret)
library(readr) 
#TAsk onee Import and inso
data <- read_csv("Bank_data.csv")#dataset loaded successfull

print(data)

print(head(data))

dim(data)

str(data)
# Summary statistics
summary(data)

#Task2

#Remove unnecessary index column
data <- data[, !names(data) %in% c("X", "Unnamed: 0")]

#Encode y: no = 0 and yes = 1
data$y <- ifelse(
  tolower(trimws(as.character(data$y))) == "yes",
  1,
  0
)

# Convert y into a factor
data$y <- factor(data$y, levels = c(0, 1))

# Display target variable distribution
cat("\nTARGET VARIABLE DISTRIBUTION:\n")
print(table(data$y))

# (c) Check missing values
cat("\nMISSING VALUES PER COLUMN:\n")
print(colSums(is.na(data)))

cat("\nTOTAL MISSING VALUES:\n")
print(sum(is.na(data)))

# Stop if missing values exist
if (anyNA(data)) {
  stop("Missing values found. Clean the data before proceeding.")
}

 
#Task 3
# Set seed for reproducibility
set.seed(0)
# Split dataset into 80% training and 20% testing
split <- sample.split(data$y, SplitRatio = 0.8)

# Create training dataset
training_set <- subset(data, split == TRUE)

# Create testing dataset
testing_set <- subset(data, split == FALSE)

# Display training dataset size
cat("\nTRAINING DATASET SIZE:\n")
print(dim(training_set))

# Display testing dataset size
cat("\nTESTING DATASET SIZE:\n")
print(dim(testing_set))

#Task 4
# Select the six predictors
predictors <- c(
  "interest_rate",
  "credit",
  "march",
  "may",
  "previous",
  "duration"
)

# Calculate mean from training data only
training_mean <- sapply(
  training_set[, predictors, drop = FALSE],
  mean
)

# Calculate standard deviation from training data only
training_sd <- sapply(
  training_set[, predictors, drop = FALSE],
  sd
)

# Prevent division by zero if a predictor has zero SD
training_sd[training_sd == 0] <- 1

# Scale training predictors
training_scaled <- as.data.frame(
  scale(
    training_set[, predictors, drop = FALSE],
    center = training_mean,
    scale = training_sd
  )
)

# Scale testing predictors using training mean and SD
testing_scaled <- as.data.frame(
  scale(
    testing_set[, predictors, drop = FALSE],
    center = training_mean,
    scale = training_sd
  )
)

# Add target variable to scaled datasets
training_scaled$y <- training_set$y
testing_scaled$y <- testing_set$y

# Display first six scaled observations
cat("\nSCALED TRAINING DATA:\n")
head(training_scaled)

#Task 5 
svm_model <- svm(
  y ~ .,
  data = training_scaled,
  kernel = "linear"
)

# Display the trained model
cat("\nTRAINED LINEAR SVM MODEL:\n")
print(svm_model)

#Task 6 Evaluate model on the test set

# Predict using the 20% testing dataset
predictions <- predict(
  svm_model,
  newdata = testing_scaled[, predictors, drop = FALSE]
)

# Generate confusion matrix
conf_matrix <- confusionMatrix(
  data = predictions,
  reference = testing_scaled$y,
  positive = "1"
)

# Display confusion matrix
cat("\nQ6: CONFUSION MATRIX:\n")
print(conf_matrix)

# Calculate Accuracy
accuracy <- conf_matrix$overall["Accuracy"]

# Calculate Recall
recall <- conf_matrix$byClass["Sensitivity"]

# Calculate F1 Score
f1 <- conf_matrix$byClass["F1"]

# Display performance metrics
cat("\nQ6: MODEL PERFORMANCE:\n")
cat("Accuracy:", round(accuracy, 4), "\n")
cat("Recall:", round(recall, 4), "\n")
cat("F1 Score:", round(f1, 4), "\n")

#Task 7 Final test with new data

# Import the new testing dataset
data_new <- read.csv("Bank_data_testing.csv")

# Remove unnecessary index column
data_new <- data_new[
  , !names(data_new) %in% c("X", "Unnamed: 0")
]

# Check that all required predictors exist
required_columns <- c(predictors, "y")

if (!all(required_columns %in% names(data_new))) {
  stop("The new testing dataset must contain six predictors and y.")
}

# Encode target variable: no = 0 and yes = 1
data_new$y <- ifelse(
  tolower(trimws(as.character(data_new$y))) == "yes",
  1,
  0
)

# Convert target into a factor
data_new$y <- factor(data_new$y, levels = c(0, 1))

# Check missing values
cat("\nNEW DATA MISSING VALUES:\n")
print(colSums(is.na(data_new)))

if (anyNA(data_new)) {
  stop("Missing values found in the new testing dataset.")
}

# Scale new data using ORIGINAL training mean and SD
new_scaled <- as.data.frame(
  scale(
    data_new[, predictors, drop = FALSE],
    center = training_mean,
    scale = training_sd
  )
)

# Add target variable
new_scaled$y <- data_new$y

# Predict on the new dataset
new_predictions <- predict(
  svm_model,
  newdata = new_scaled[, predictors, drop = FALSE]
)

# Generate confusion matrix
new_conf_matrix <- confusionMatrix(
  data = new_predictions,
  reference = new_scaled$y,
  positive = "1"
)

# Displayed new  confusion matrix
cat("\nQ7: FINAL TEST CONFUSION MATRIX:\n")
print(new_conf_matrix)

# i also Calculated new  Accuracy
new_accuracy <- new_conf_matrix$overall["Accuracy"]

# i Calculated new Recall
new_recall <- new_conf_matrix$byClass["Sensitivity"]

# Calculate F1 Score
new_f1 <- new_conf_matrix$byClass["F1"]

# Displayed final performance
cat("\nQ7: FINAL MODEL PERFORMANCE:\n")
cat("Accuracy:", round(new_accuracy, 4), "\n")
cat("Recall:", round(new_recall, 4), "\n")
cat("F1 Score:", round(new_f1, 4), "\n")


#Task8 accuracy without package
# Calculate accuracy using base R only
base_accuracy <- sum(
  new_predictions == new_scaled$y
) / length(new_scaled$y)

# Display accuracy
cat("\nQ8: BASE R ACCURACY:\n")
cat("Accuracy:", round(base_accuracy, 4), "\n")

