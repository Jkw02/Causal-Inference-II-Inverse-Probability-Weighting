library(haven)
library(geepack)

dataset <- read_dta("bariatric_surgery.dta")
dataset$id <- 1:nrow(dataset)
dataset$education <- as.factor(dataset$education)

#No Bariatric Surgery (Group 0) 
no_surgery <- dataset[dataset$bariatric == 0, ]
cat("Age (Mean, SD):", mean(no_surgery$age), sd(no_surgery$age), "\n")
cat("BMI (Mean, SD):", mean(no_surgery$bmi), sd(no_surgery$bmi), "\n")
cat("BMI Change (Mean, SD):", mean(no_surgery$bmi_change), sd(no_surgery$bmi_change), "\n")
cat("Sex (% women):\n")
print(prop.table(table(no_surgery$sex)))
cat("Education (%):\n")
print(prop.table(table(no_surgery$education)))
cat("Prevalent CVD (%):\n")
print(prop.table(table(no_surgery$CVD)))
cat("Use of Diuretics (%):\n")
print(prop.table(table(no_surgery$diuretics)))

#Bariatric Surgery (Group 1) 
surgery <- dataset[dataset$bariatric == 1, ]
cat("Age (Mean, SD):", mean(surgery$age), sd(surgery$age), "\n")
cat("BMI (Mean, SD):", mean(surgery$bmi), sd(surgery$bmi), "\n")
cat("BMI Change (Mean, SD):", mean(surgery$bmi_change), sd(surgery$bmi_change), "\n")
cat("Sex (% women):\n")
print(prop.table(table(surgery$sex)))
cat("Education (%):\n")
print(prop.table(table(surgery$education)))
cat("Prevalent CVD (%):\n")
print(prop.table(table(surgery$CVD)))
cat("Use of Diuretics (%):\n")
print(prop.table(table(surgery$diuretics)))

#Mean BMI Change
cat("i. Whole sample (Mean, SD):", mean(dataset$bmi_change), sd(dataset$bmi_change), "\n")
cat("ii. Bariatric surgery (Mean, SD):", mean(surgery$bmi_change), sd(surgery$bmi_change), "\n")
cat("iii. No bariatric surgery (Mean, SD):", mean(no_surgery$bmi_change), sd(no_surgery$bmi_change), "\n")

# Propensity Score Model
ps_model <- glm(
  formula = bariatric ~ sex + age + I(age^2) + education + CVD + diuretics + bmi,
  family = binomial(),
  data = dataset
)
summary(ps_model)

#Calculate IPW 
dataset$ps <- predict(ps_model, type = "response")
dataset$w <- ifelse(dataset$bariatric == 1, 1 / dataset$ps, 1 / (1 - dataset$ps))
cat("Summary of IPW weights:\n")
summary(dataset$w)

#Estimate Effect using IPW 
ipw_model <- geeglm(
  formula = bmi_change ~ bariatric,
  data = dataset,
  weights = w,
  id = id,
  corstr = "independence"
)
summary(ipw_model)

#Estimate Effect using Outcome Regression
or_model <- lm(
  formula = bmi_change ~ bariatric + sex + age + I(age^2) + education + CVD + diuretics + bmi,
  data = dataset
)
summary(or_model)
confint(or_model, "bariatric")
