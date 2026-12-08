# Replication of Myrick and Wang (2026)
# Part 1: Reproduce main OLS result
# Figure 3B / Table A3, Model 2

# Import authors' raw data
d <- read.csv("data/raw/reputation_us_china_data.csv")

# Create working copy
d2 <- d

#### Code demographic controls (used in regression analysis)--------------------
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

# Reproduce Figure 3B / Table A3, Model 2
m2 <- lm(china_taiwan_num ~ reputation_treatment +
           female + age3554 + age55plus + han +
           urban_bi + college_higher + eastchina,
         data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m2)

nrow(d2)

table(d2$reputation_treatment, useNA = "ifany")

summary(d2$china_taiwan_num)

table(d2$china_taiwan_num, useNA = "ifany")