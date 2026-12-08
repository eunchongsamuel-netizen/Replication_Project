# Replication Part 3: Diagnosis and Assessment
# Myrick and Wang (2026)

#Packages
library(lmtest)
library(sandwich)

# Load the authors' data
d <- read.csv("data/raw/reputation_us_china_data.csv")

# Create working copy
d2 <- d

### Code demographic controls (used in regression analysis)--------------------
d2$female = ifelse(d2$sex=="Female", 1, 0)
d2$female = ifelse(d2$sex=="", NA, d2$female)

d2$age = as.numeric(d2$age)

d2$age1834 = ifelse(d2$age > 100 | d2$age < 18, NA, d2$age)
d2$age1834 = ifelse(d2$age1834 > 17 & d2$age1834 < 35, 1, 0)
d2$age1834 = ifelse(is.na(d2$age)==TRUE, NA, d2$age1834)
d2$age3554 = ifelse(d2$age > 100 | d2$age < 18, NA, d2$age)
d2$age3554 = ifelse(d2$age3554 > 34 & d2$age3554 < 55, 1, 0)
d2$age3554 = ifelse(is.na(d2$age)==TRUE, NA, d2$age3554)
d2$age55plus = ifelse(d2$age > 100 | d2$age < 18, NA, d2$age)
d2$age55plus = ifelse(d2$age55plus > 54, 1, 0)
d2$age55plus = ifelse(is.na(d2$age)==TRUE, NA, d2$age55plus)

d2$han = ifelse(d2$ethnicity=="Han", 1, 0)
d2$han = ifelse(d2$ethnicity=="", NA, d2$han)
d2$urban_bi = ifelse(d2$urban == "Urban", 1, 0)
d2$urban_bi = ifelse(d2$urban == "", NA, d2$urban_bi)
d2$college_higher = ifelse(d2$education == "College (including Junior College)" |
                             d2$education == "Doctoral" |
                             d2$education == "Master", 1, 0)
d2$college_higher = ifelse(d2$education == "", NA, d2$college_higher)

d2$eastchina<- ifelse(d2$region=="East China (Shanghai, Jiangsu, Zhejiang, Anhui, Fujian, Jiangxi, Shandong)", 1, 0)
d2$eastchina<- ifelse(d2$region=="", NA, d2$eastchina)

# Code Taiwan assertiveness outcome from -2 to +2
d2$china_taiwan_num <- ifelse(d2$china_taiwan=="Much less assertive", -2, NA)
d2$china_taiwan_num <- ifelse(d2$china_taiwan=="Somewhat less assertive", -1, d2$china_taiwan_num)
d2$china_taiwan_num <- ifelse(d2$china_taiwan=="About the same", 0, d2$china_taiwan_num)
d2$china_taiwan_num <- ifelse(d2$china_taiwan=="Somewhat more assertive", 1, d2$china_taiwan_num)
d2$china_taiwan_num <- ifelse(d2$china_taiwan=="Much more assertive", 2, d2$china_taiwan_num)

# Code reputation treatment: Strong = 0, Weak = 1
d2$reputation_treatment <- ifelse(d2$t_credibility=="Strong", 0, 1)

# Check for missing data
colSums(is.na(d2))

# Create complete-case dataset for Model 2
cc <- na.omit(d2[, c("china_taiwan_num",
                     "reputation_treatment",
                     "female",
                     "age3554",
                     "age55plus",
                     "han",
                     "urban_bi",
                     "college_higher",
                     "eastchina")])
nrow(d2)
nrow(cc)

# Describe the outcome variable
summary(d2$china_taiwan_num)

hist(d2$china_taiwan_num,
     main = "Distribution of Taiwan Assertiveness",
     xlab = "Taiwan Assertiveness (-2 to +2)")

# Describe the key independent variable
table(d2$reputation_treatment)

hist(d2$reputation_treatment,
     main = "Distribution of Reputation Treatment",
     xlab = "Reputation Treatment (0 = Strong, 1 = Weak)")

# Plot key independent variable against outcome
plot(d2$reputation_treatment, d2$china_taiwan_num,
     xlab = "Reputation Treatment (0 = Strong, 1 = Weak)",
     ylab = "Taiwan Assertiveness (-2 to +2)",
     main = "Reputation Treatment and Taiwan Assertiveness")

# Reproduce original Model 2
m2 <- lm(china_taiwan_num ~ reputation_treatment +
           female + age3554 + age55plus + han +
           urban_bi + college_higher + eastchina,
         data = cc)

summary(m2)

#four standard plots 
par(mfrow = c(2, 2))
plot(m2)

par(mfrow = c(1, 1))

# Residuals vs. key independent variable
plot(cc$reputation_treatment, resid(m2),
     xlab = "Reputation Treatment",
     ylab = "Residuals",
     main = "Residuals vs. Reputation Treatment")

abline(h = 0, col = "red", lwd = 2)

lines(lowess(cc$reputation_treatment, resid(m2)),
      col = "blue", lwd = 3)

#Diagnostic 1
# Check for influential observations
max(cooks.distance(m2))
cd <- cooks.distance(m2)

sort(cd, decreasing = TRUE)[1:10]

4 / nobs(m2)
plot(m2, which = 5)

#Diganostic 2-heteroskedascity
# Tip. Residuals vs. fitted plot shows no obvious strong heteroskedasticity
coeftest(m2, vcov = vcovHC(m2, type = "HC1"))

# Part 2 specification probe: income

# Code income as a categorical variable
d2$income_cat <- d2$income
d2$income_cat[d2$income_cat == ""] <- NA
d2$income_cat[d2$income_cat == "Prefer not to answer"] <- NA
d2$income_cat <- as.factor(d2$income_cat)

# Check income categories and missing values
table(d2$income_cat, useNA = "ifany")

# Create complete-case dataset including income
cc_income <- na.omit(d2[, c("china_taiwan_num",
                            "reputation_treatment",
                            "female",
                            "age3554",
                            "age55plus",
                            "han",
                            "urban_bi",
                            "college_higher",
                            "eastchina",
                            "income_cat")])

nrow(cc_income)

# Original Model 2 on the same cases
m2_same <- lm(china_taiwan_num ~ reputation_treatment +
                female + age3554 + age55plus + han +
                urban_bi + college_higher + eastchina,
              data = cc_income)

# Specification probe: add income
m2_income <- lm(china_taiwan_num ~ reputation_treatment +
                  female + age3554 + age55plus + han +
                  urban_bi + college_higher + eastchina +
                  income_cat,
                data = cc_income)

# Compare results
summary(m2_same)
summary(m2_income)

# 95% confidence intervals for the treatment estimate
confint(m2_same, "reputation_treatment")
confint(m2_income, "reputation_treatment")