# Load required library for data handling (base R has read.csv, but tidyverse optional for extras)
# No additional installs needed

# Load the full Pima Indians Diabetes dataset from public URL and assign column names
url <- "https://raw.githubusercontent.com/jbrownlee/Datasets/master/pima-indians-diabetes.data.csv"
data <- read.csv(url, header = FALSE)

# Assign standard column names (matching UCI)
colnames(data) <- c("Pregnancies", "Glucose", "BloodPressure", "SkinThickness", 
                    "Insulin", "BMI", "DiabetesPedigreeFunction", "Age", "Outcome")

# View first few rows to confirm (optional)
head(data)

# Fit logistic regression: Outcome ~ predictors (binary: 1=diabetes, 0=no)
model <- glm(Outcome ~ Pregnancies + Glucose + BloodPressure + SkinThickness + 
               Insulin + BMI + DiabetesPedigreeFunction + Age, 
             data = data, family = binomial(link = "logit"))

# Print model summary (coefficients, std errors, z-values, p-values)
print(summary(model))

# Predict probabilities and classify (threshold 0.5)
preds <- predict(model, type = "response")
predicted <- ifelse(preds > 0.5, 1, 0)

# Compute accuracy
accuracy <- mean(predicted == data$Outcome)
cat("Accuracy:", round(accuracy, 2), "\n")

# Print coefficients for explainability
cat("Coefficients:\n")
print(coef(model))