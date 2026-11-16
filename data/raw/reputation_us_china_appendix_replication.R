### Replication Code for:
### Myrick, Rachel and Chen Wang. "Today Ukraine, Tomorrow Taiwan? Assessing U.S. 
### Reputation and Deterrence across International Crises." International Studies Quarterly.

#### Load packages -------------------------------------------------------------
package<- list("foreign", "MASS", "stargazer", "pastecs", "dplyr", "tidyr",
               "rmarkdown", "knitr", "ggplot2", "pscl", "ggthemes", "margins",
               "lubridate", "countrycode", "reshape", "stringr", "sandwich",
               "lmtest", "readxl", "cowplot", "latex2exp", "readstata13",
               "Zelig", "car", "writexl", "vtable", "ggpubr",
               "rstatix", "ggridges", "gridExtra", "sampleSelection",
               "treemapify", "modelsummary", "vtable")

lapply(package, FUN = function(X) {
  do.call("require", list(X)) 
})
################################################################################

#### Import data ---------------------------------------------------------------

## change the working directory
  #setwd('/Users/cw/Library/CloudStorage/OneDrive-UniversityofIdaho/Research Papers/Reputation Ukraine and Taiwan/data analysis')
  #setwd('~/Dropbox/Documents/Research/Reputation US-China/ISQ Replication Materials/')

d<- read.csv("reputation_us_china_data.csv")
names(d)

d2 = d

################################################################################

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
################################################################################

#### Table A1: Summary Statistics of Manipulation Check-------------------------

  ## Note: "Don't Know" responses are coded as as NA
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Very strong", 4, NA)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Somewhat strong", 3, d2$manipulation_check_num)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Somewhat weak", 2, d2$manipulation_check_num)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Very weak", 1, d2$manipulation_check_num)

sumstat<- select(d2,  manipulation_check_num, credibility_opinion, t_credibility)
st(sumstat, group="t_credibility", group.test = FALSE, digits=2, out="latex")

################################################################################

#### Table A2: Has the U.S. response to Russia been strong or weak? ------------------------------

# Manipulation check with logistic regression model

d2$manipulation_check_bi1<- ifelse(d2$credibility_opinion=="Very strong" | d2$credibility_opinion=="Somewhat strong", 1, 0)
d2$manipulation_check_bi1<- ifelse(d2$credibility_opinion=="I don't know", NA, d2$manipulation_check_bi1)
d2$manipulation_check_bi1<- ifelse(d2$credibility_opinion=="", NA, d2$manipulation_check_bi1) 

## Make the treatment variable numeric (Weak Frame is 1 and Strong Frame is 0)

d2$t_credibility_num<- ifelse(d2$t_credibility=="Strong", 0, 1)

m_check = glm(manipulation_check_bi1 ~ t_credibility_num, data =d2, family = binomial(link = "logit"))
summary(m_check)

# Create Table A.2 

stargazer(m_check, title = "Has the U.S. response to Russia been strong or weak?",
          dep.var.labels = "Very strong/Somewhat strong",
          covariate.labels = "Weak Frame",
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l")

################################################################################

#### Table A3: Test of CCRD Hypothesis------------------------------------------

d2$reputation_treatment<- ifelse(d2$t_credibility=="Strong", 0, 1)

d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Much less assertive", -2, NA)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Somewhat less assertive", -1, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="About the same", 0, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Somewhat more assertive", 1, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Much more assertive", 2, d2$china_taiwan_num)

d2$china_taiwan_bi<- ifelse(d2$china_taiwan_num>0, 1, 0)
d2$china_taiwan_bi<- ifelse(is.na(d2$china_taiwan_num)==TRUE, NA, d2$china_taiwan_bi)

m1<- lm(china_taiwan_num ~ reputation_treatment, 
        data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m1)

m2<- lm(china_taiwan_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m2)

m3<- glm(china_taiwan_bi ~ reputation_treatment, 
         data =d2[which(is.na(d2$china_taiwan_num)==FALSE),],
         family = "binomial")
summary(m3)

m4<- glm(china_taiwan_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(is.na(d2$china_taiwan_num)==FALSE),],
         family = "binomial")
summary(m4)

stargazer(m1, m2, m3, m4,
          covariate.labels = c("Weak Frame", "Female", "Age (35-54)",
                               "Age (55+)", "Han", "Urban", "College", "East China"),
          omit.stat = c("rsq", "adj.rsq", "ser", "f"), 
          dep.var.caption  = "DV: Assertiveness Towards Taiwan",
          dep.var.labels   = c("5 pt DV (OLS)", "Binary DV (Logit)"), 
          model.names = FALSE,
          title = "Test of Transferability of Reputation (ToR) Hypothesis",
          no.space = TRUE,
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l")

################################################################################

#### Table A4: Test of Assumption 1 (Reputation Formation)----------------------

d2$us_resolve_num<- ifelse(d2$us_resolve=="Very unlikely", 1, NA)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Somewhat unlikely", 2, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="I don't know", -99, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Somewhat likely", 3, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Very likely", 4, d2$us_resolve_num)

d2$us_resolve_bi<- ifelse(d2$us_resolve_num>2, 1, 0)
d2$us_resolve_bi<- ifelse(is.na(d2$us_resolve_num)==TRUE, NA, d2$us_resolve_bi)

d2$us_reliable_num<- ifelse(d2$us_reliable=="Very unreliable", 1, NA)
d2$us_reliable_num<- ifelse(d2$us_reliable=="Somewhat unreliable", 2, d2$us_reliable_num)
d2$us_reliable_num<- ifelse(d2$us_reliable=="I don't know", -99, d2$us_reliable_num)
d2$us_reliable_num<- ifelse(d2$us_reliable=="Somewhat reliable", 3, d2$us_reliable_num)
d2$us_reliable_num<- ifelse(d2$us_reliable=="Very reliable", 4, d2$us_reliable_num)

d2$us_reliable_bi<- ifelse(d2$us_reliable_num>2, 1, 0)
d2$us_reliable_bi<- ifelse(is.na(d2$us_reliable_num)==TRUE, NA, d2$us_reliable_bi)

m1<- lm(us_resolve_num ~ reputation_treatment, 
        data = d2[which(d2$us_resolve_num>0),])
summary(m1)

m2<- lm(us_resolve_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_resolve_num>0),])
summary(m2)

m3<- glm(us_resolve_bi ~ reputation_treatment, 
         data = d2[which(d2$us_resolve_num>0),],
         family = "binomial")
summary(m3)

m4<- glm(us_resolve_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_resolve_num>0),],
         family = "binomial")
summary(m4)

m5<- lm(us_reliable_num ~ reputation_treatment, 
        data = d2[which(d2$us_reliable_num>0),])
summary(m5)

m6<- lm(us_reliable_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_reliable_num>0),])
summary(m6)

m7<- glm(us_reliable_bi ~ reputation_treatment, 
         data = d2[which(d2$us_reliable_num>0),],
         family = "binomial")
summary(m7)

m8<- glm(us_reliable_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_reliable_num>0),],
         family = "binomial")
summary(m8)

stargazer(m1,m2,m3,m4,m5, m6, m7, m8,
          covariate.labels = c("Weak Frame", "Female", "Age (35-54)",
                               "Age (55+)", "Han", "Urban", "College", "East China"),
          omit.stat = c("rsq", "adj.rsq", "ser", "f"), 
          dep.var.labels   = c("4 pt DV (OLS)", "Binary DV (Logit)","4 pt DV (OLS)", "Binary DV (Logit)"), 
          model.names = FALSE,
          title = "Test of Assumption 1 (Resolve)",
          no.space = TRUE,
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l")
################################################################################

#### Table A5: Test of Assumption 2 (Transfer of Reputation)--------------------

d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Very unlikely", 1, NA)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Somewhat unlikely", 2, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="I don't know", -99, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Somewhat likely", 3, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Very likely", 4, d2$us_taiwan_defend_num)

d2$us_defend_bi<- ifelse(d2$us_taiwan_defend_num>2, 1, 0)
d2$us_defend_bi<- ifelse(is.na(d2$us_taiwan_defend_num)==TRUE, NA, d2$us_defend_bi)

d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Very unlikely", 1, NA)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Somewhat unlikely", 2, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="I don't know", -99, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Somewhat likely", 3, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Very likely", 4, d2$us_taiwan_punish_num)

d2$us_punish_bi<- ifelse(d2$us_taiwan_punish_num>2, 1, 0)
d2$us_punish_bi<- ifelse(is.na(d2$us_taiwan_punish_num)==TRUE, NA, d2$us_punish_bi)

m1<- lm(us_taiwan_defend_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_defend_num>0),])
summary(m1)

m2<- lm(us_taiwan_defend_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_defend_num>0),])
summary(m2)

m3<- glm(us_defend_bi ~ reputation_treatment, 
         data = d2[which(d2$us_taiwan_defend_num>0),],
         family = "binomial")
summary(m3)

m4<- glm(us_defend_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_defend_num>0),],
         family = "binomial")
summary(m4)

m5<- lm(us_taiwan_punish_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_punish_num>0),])
summary(m5)

m6<- lm(us_taiwan_punish_num ~ reputation_treatment+
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_punish_num>0),])
summary(m6)


m7<- glm(us_punish_bi ~ reputation_treatment, 
         data = d2[which(d2$us_taiwan_punish_num>0),],
         family = "binomial")
summary(m7)

m8<- glm(us_punish_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_punish_num>0),],
         family = "binomial")
summary(m8)

stargazer(m1, m2, m3, m4, m5, m6, m7, m8, 
          covariate.labels = c("Weak Frame", "Female", "Age (35-54)",
                               "Age (55+)", "Han", "Urban", "College", "East China"),
          omit.stat = c("rsq", "adj.rsq", "ser", "f"), 
          dep.var.labels   = c("4 pt DV (OLS)", "Binary DV (Logit)", "4 pt DV (OLS)", "Binary DV (Logit)"), 
          model.names = FALSE,
          title = "Test of Assumption 2 (Situational Comparability)",
          no.space = TRUE,
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l")

################################################################################

#### Table A7: Test of Assumption 2 for Respondents in ‘Similarity’ and ‘Different’ Group------

d2$similarity<- ifelse(d2$ukr_taiwan=="Different", 0, NA)
d2$similarity<- ifelse(d2$ukr_taiwan=="Similar", 1, d2$similarity)
d2$similarity<- ifelse(d2$ukr_taiwan=="I don't know", 2, d2$similarity)

a1<- lm(us_resolve_num ~ reputation_treatment, 
       data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),])
summary(a1)

a2<- lm(us_resolve_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),])
summary(a1)

a3<- lm(us_taiwan_defend_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),])
summary(a3)

a4<- lm(us_taiwan_defend_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),])
summary(a4)

a5<- lm(us_taiwan_punish_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_punish_num>0 & d2$similarity==1),])
summary(a5)

a6<- lm(us_taiwan_punish_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_punish_num>0 & d2$similarity==1),])
summary(a6)

a7<- lm(us_resolve_num ~ reputation_treatment, 
        data = d2[which(d2$us_resolve_num>0 & d2$similarity==0),])
summary(a7)

a8<- lm(us_resolve_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_resolve_num>0 & d2$similarity==0),])
summary(a8)

a9<- lm(us_taiwan_defend_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==0),])
summary(a9)

a10<- lm(us_taiwan_defend_num ~ reputation_treatment +
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==0),])
summary(a10)

a11<- lm(us_taiwan_punish_num ~ reputation_treatment, 
         data = d2[which(d2$us_taiwan_punish_num>0 & d2$similarity==0),])
summary(a11)

a12<- lm(us_taiwan_punish_num ~ reputation_treatment +
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_punish_num>0 & d2$similarity==0),])
summary(a12)

stargazer(a1, a2, a3, a4, a5, a6,a7,a8,a9,a10,a11,a12,
          title = "Test of Assumptions 2 for Respondents in `Similarity' and `Different' Group",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina"),
          covariate.labels = c("Weak Frame","Constant"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes",
                             "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.labels = c("US Resolve", "US Defend Taiwan", "US Punish China",
                             "US Resolve", "US Defend Taiwan", "US Punish China"),
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l"
)
################################################################################

#### Table A8: Test of Assumption 3 for Respondents in ‘Similar’ Group----------

a1<- lm(us_resolve_num ~ reputation_treatment, 
        data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),])
summary(a1)

a2<- lm(us_resolve_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),])
summary(a2)

a3<- lm(us_taiwan_defend_num ~ reputation_treatment, 
        data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),])
summary(a3)


a4<- lm(us_taiwan_defend_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),])
summary(a4)


a5<- lm(china_taiwan_num ~ reputation_treatment, 
        data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$similarity==1),])
summary(a5)

a6<- lm(china_taiwan_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$similarity==1),])
summary(a6)


a7<- glm(us_resolve_bi ~ reputation_treatment, 
         data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),],
         family="binomial")
summary(a7)

a8<- glm(us_resolve_bi ~ reputation_treatment +
            female + age3554 + age55plus + han + 
            urban_bi + college_higher + eastchina, 
          data = d2[which(d2$us_resolve_num>0 & d2$similarity==1),],
          family="binomial")
summary(a8)

a9<- glm(us_defend_bi ~ reputation_treatment, 
          data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),],
          family="binomial")
summary(a9)

a10<- glm(us_defend_bi ~ reputation_treatment +
            female + age3554 + age55plus + han + 
            urban_bi + college_higher + eastchina, 
          data = d2[which(d2$us_taiwan_defend_num>0 & d2$similarity==1),],
          family="binomial")
summary(a10)

a11<- glm(china_taiwan_bi ~ reputation_treatment, 
          data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$similarity==1),],
          family="binomial")
summary(a11)

a12<- glm(china_taiwan_bi ~ reputation_treatment +
            female + age3554 + age55plus + han + 
            urban_bi + college_higher + eastchina, 
          data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$similarity==1),],
          family="binomial")
summary(a12)



stargazer(a1, a2, a3, a4, a5, a6, a7, a8, a9, a10, a11, a12,
          title = "Test of Assumption 3 for Respondents in `Similar' Group",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina"),
          covariate.labels = c("Weak Frame","Constant"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes",
                             "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.labels = c("US Resolve", "US Defend Taiwan", "Assertiveness Towards Taiwan",
                             "US Resolve", "US Defend Taiwan", "Assertiveness Towards Taiwan"),
          star.char = c("+", "*", "**", "***"),
          star.cutoffs = c(.1, .05, .01, .001),
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          notes.append = FALSE,         # <<< suppress default note
          notes.align = "l"
)
################################################################################

#### Table A9: IV Regression (Second Stage): Test of Assumption 3---------------

library(AER)
library(ivreg)

summary(lm(china_taiwan_num ~ us_taiwan_defend_num, 
           data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$us_taiwan_defend_num>0),]))

ivreg1 = ivreg(china_taiwan_num ~ us_taiwan_defend_num | t_credibility, 
               data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$us_taiwan_defend_num>0),])

ivreg2 = ivreg(china_taiwan_num ~ us_taiwan_defend_num + female + age3554 + age55plus + han + 
                 urban_bi + college_higher + eastchina | t_credibility + female + age3554 + age55plus + han + 
                 urban_bi + college_higher + eastchina, 
               data = d2[which(is.na(d2$china_taiwan_num)==FALSE & d2$us_taiwan_defend_num>0),])


stargazer(ivreg1, ivreg2, 
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina"),
          covariate.labels = c("US Defend Taiwan","Constant"),
          omit.stat = c("rsq", "adj.rsq", "ser", "f"), 
          add.lines = list(c("Controls", "No", "Yes")),
          dep.var.caption  = "DV: Assertiveness Towards Taiwan",
          model.names = FALSE,
          title = "IV Regression (Second Stage): Test of Assumption 3",
          no.space = TRUE)

################################################################################

#### Table A10: CCRD: Heterogeneity by Previous Experience in the U.S.----------
d2$us_travel_any = ifelse(d2$us_travel=="Yes", 1, 0)
d2$us_travel_any<- ifelse(d2$us_travel=="", NA, d2$us_travel_any)

m1_ustravel <- lm(china_taiwan_num ~ us_travel_any* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_ustravel  <- lm(china_taiwan_num ~ us_travel_any* reputation_treatment  + female + age3554 + 
                     age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_ustravel)
summary(m2_ustravel)

d2$us_time_significant = ifelse(d2$us_time=="1-3 years" |
                                  d2$us_time == "More than 3 years", 1, 0)
d2$us_time_significant<- ifelse(d2$us_time=="", NA, d2$us_time_significant)


m1_ussignificant <- lm(china_taiwan_num ~ us_time_significant* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_ussignificant  <- lm(china_taiwan_num ~ us_time_significant* reputation_treatment  + female + age3554 + 
                          age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_ussignificant)
summary(m2_ussignificant)


stargazer(m1_ustravel, m2_ustravel, m1_ussignificant, m2_ussignificant,
          title = "ToR Hypothesis: Heterogeneity by US Travel",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina", "Constant"),
          order = c("reputation_treatment"),
          covariate.labels = c("Weak Frame (WF)", "Any US Travel*WF",
                               "Significant US Travel*WF", "Any US Travel", "Significant US Travel"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.caption = "DV: Assertiveness Towards Taiwan (5 pt scale)",
          star.char = c("+", "*", "**", "***"), 
          star.cutoffs = c(0.1, 0.05, 0.01, 0.001),
          notes.align = "r",
          notes.append = FALSE,
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          dep.var.labels.include = FALSE,
          no.space = TRUE)
################################################################################

#### Table A11: CCRD: Heterogeneity by News Sources & Interests-----------------

# High Interest in International Affairs
# 1 = 30 minutes or more each day on reading about foreign affairs

d2$high_interest = ifelse(d2$intaffairs == "30 minutes to an hour" |
                            d2$intaffairs == "More than an hour", 1, 0)
d2$high_interest<- ifelse(d2$intaffairs=="", NA, d2$high_interest)

m1_highin <- lm(china_taiwan_num ~ reputation_treatment*high_interest, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_highin <- lm(china_taiwan_num ~ reputation_treatment*high_interest  + female + age3554 + 
                        age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_highin)
summary(m2_highin)

# Access to International Internet
# 1 = respondent gets news from “International Internet” 

d2$int_internet = ifelse(grepl("International internet", d2$intaffairs_source)==TRUE, 1, 0)
d2$int_internet<- ifelse(d2$intaffairs_source=="", NA, d2$int_internet)

m1_net <- lm(china_taiwan_num ~ reputation_treatment*int_internet, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_net <- lm(china_taiwan_num ~ reputation_treatment*int_internet + female + age3554 + 
                       age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_net)
summary(m2_net)

# Internet Primary News Source
# 1 = respondent gets news the most from either "Domestic Internet" or "International Internet"

d2$net_primary = ifelse(grepl("International internet", d2$intaffairs_primary)==TRUE |
                               grepl("Domestic internet", d2$intaffairs_primary)==TRUE, 1, 0)
d2$net_primary<- ifelse(d2$intaffairs_primary=="", NA, d2$net_primary)


m1_primary <- lm(china_taiwan_num ~ reputation_treatment*net_primary, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_primary <- lm(china_taiwan_num ~ reputation_treatment*net_primary  + female + age3554 + 
                           age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_primary)
summary(m2_primary)


stargazer(m1_highin, m2_highin, m1_net, m2_net, 
          m1_primary, m2_primary, 
          title = "CCRD Hypothesis: Heterogeneity by News Sources and Interests",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina", "Constant"),
          order = c("reputation_treatment"),
          covariate.labels = c("Weak Frame (WF)", "High Int. News Interest*WF",
                               "Access to Int. Internet*WF", "Internet Primary News Source*WF",
                               "High Int. News Interest", "Access to International Internet", 
                               "Internet Primary News Source"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.caption = "DV: Assertiveness Towards Taiwan (5 pt scale)",
          star.char = c("+", "*", "**", "***"), 
          star.cutoffs = c(0.1, 0.05, 0.01, 0.001),
          notes.align = "r",
          notes.append = FALSE,
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          dep.var.labels.include = FALSE,
          no.space = TRUE)
################################################################################

#### Table A12: CCRD: Heterogeneity by Political Views--------------------------
# Communist Party Membership
# 1 = respondent reports belonging to the Communist Party

d2$ccp_member = ifelse(d2$ccp=="Yes", 1, 0)
d2$ccp_member = ifelse(d2$ccp == "Prefer not to answer", NA, d2$ccp_member)
d2$ccp_member = ifelse(d2$ccp == "", NA, d2$ccp_member)

m1_ccp<- lm(china_taiwan_num ~ ccp_member* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_ccp<- lm(china_taiwan_num ~ ccp_member* reputation_treatment  + female + age3554 + 
              age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_ccp)
summary(m2_ccp)

# Political Ideology 
# 5-point Likert from 1 (Very Liberal) to 5 (Very Conservative)

d2$pol_views_scale = ifelse(d2$pol_views=="Liberal", 1, NA)
d2$pol_views_scale = ifelse(d2$pol_views=="Somewhat liberal", 2, d2$pol_views_scale)
d2$pol_views_scale = ifelse(d2$pol_views=="Moderate", 3, d2$pol_views_scale)
d2$pol_views_scale = ifelse(d2$pol_views=="Somewhat conservative", 4, d2$pol_views_scale)
d2$pol_views_scale = ifelse(d2$pol_views=="Very conservative", 5, d2$pol_views_scale)
d2$pol_views_scale = ifelse(d2$pol_views=="Don't know" | d2$pol_views == "Prefer not to  answer", NA, d2$pol_views_scale)
d2$pol_views_scale = as.numeric(d2$pol_views_scale)

m1_polviews<- lm(china_taiwan_num ~ pol_views_scale* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_polviews<- lm(china_taiwan_num ~ pol_views_scale* reputation_treatment  + female + age3554 + 
                   age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_polviews)
summary(m1_polviews)

# Hawkishness
# 1 = respondent reports that China uses military force "too little"

d2$hawkish_bi = ifelse(d2$hawkish == "Too little", 1, 0)
d2$hawkish_bi = ifelse(d2$hawkish == "Prefer not to answer" |
                         d2$hawkish == "Don't know", NA, d2$hawkish_bi)
d2$hawkish_bi = ifelse(d2$hawkish=="", NA, d2$hawkish_bi)

m1_hawkish<- lm(china_taiwan_num ~ hawkish_bi* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_hawkish<- lm(china_taiwan_num ~ hawkish_bi* reputation_treatment  + female + age3554 + 
                  age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_hawkish)
summary(m2_hawkish)


stargazer(m1_ccp, m2_ccp, m1_polviews, m2_polviews, m1_hawkish, m2_hawkish,
          title = "ToR Hypothesis: Heterogeneity by Political Views",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "college_higher", "eastchina", "Constant"),
          order = c("reputation_treatment"),
          covariate.labels = c("Weak Frame (WF)", "Communist Party*WF",
                               "Political Ideology*WF", "Hawkish*Treatment", "Communist Party", "Political Ideology", "Hawkish"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.caption = "DV: Assertiveness Towards Taiwan (5 pt scale)",
          star.char = c("+", "*", "**", "***"), 
          star.cutoffs = c(0.1, 0.05, 0.01, 0.001),
          notes.align = "r",
          notes.append = FALSE,
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          dep.var.labels.include = FALSE,
          no.space = TRUE)
################################################################################

#### Table A13: CCRD: Heterogeneity by Elite Proxies----------------------------
# College Education proxy
m1_highedu<- lm(china_taiwan_num ~ college_higher* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m1_highedu)
m2_highedu<- lm(china_taiwan_num ~ college_higher* reputation_treatment  + female + age3554 + 
                  age55plus + han + urban_bi  + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m2_highedu)

# Income proxy
d2$income_num<- ifelse(d2$income=="Less than 10,000 CNY", 1, NA)
d2$income_num<- ifelse(d2$income=="10,000 CNY - 50,000 CNY", 2, d2$income_num)
d2$income_num<- ifelse(d2$income=="50,000 CNY - 100,000 CNY", 3, d2$income_num)
d2$income_num<- ifelse(d2$income=="100,000 CNY - 150,000 CNY", 4, d2$income_num)
d2$income_num<- ifelse(d2$income=="150,000 CNY - 200,000 CNY", 5, d2$income_num)
d2$income_num<- ifelse(d2$income=="200,000 CNY - 300,000 CNY", 6, d2$income_num)
d2$income_num<- ifelse(d2$income=="300,000 CNY - 500,000 CNY", 7, d2$income_num)
d2$income_num<- ifelse(d2$income=="500,000 CNY - 1,000,000 CNY", 8, d2$income_num)
d2$income_num<- ifelse(d2$income=="More than 1,000,000 CNY", 9, d2$income_num)


m1_income<- lm(china_taiwan_num ~ income_num* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m1_income)
m2_income<- lm(china_taiwan_num ~ income_num* reputation_treatment  + female + age3554 + 
                 age55plus + han + urban_bi + college_higher  + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m2_income)

# CCP member
d2$ccp_member = ifelse(d2$ccp=="Yes", 1, 0)
d2$ccp_member = ifelse(d2$ccp == "Prefer not to answer", NA, d2$ccp_member)
d2$ccp_member = ifelse(d2$ccp == "", NA, d2$ccp_member)

m1_ccp<- lm(china_taiwan_num ~ ccp_member* reputation_treatment, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
m2_ccp<- lm(china_taiwan_num ~ ccp_member* reputation_treatment  + female + age3554 + 
              age55plus + han + urban_bi + college_higher + eastchina, data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])

summary(m1_ccp)
summary(m2_ccp)

stargazer(m1_highedu, m2_highedu, m1_income, m2_income, m1_ccp, m2_ccp,
          title = "ToR Hypothesis: Heterogeneity by Political Views",
          omit = c("female", "age3554", "age55plus", "han", "urban_bi", "eastchina", "Constant"),
          order = c("reputation_treatment"),
          covariate.labels = c("Weak Frame (WF)", "Higher Education*WF",
                               "Income*WF", "Communist Party*Treatment", "Higher Education", "Income", "Communist Party"),
          omit.stat = c("f", "rsq", "ser"),
          add.lines = list(c("Controls", "No", "Yes", "No", "Yes", "No", "Yes")),
          dep.var.caption = "DV: Assertiveness Towards Taiwan (5 pt scale)",
          star.char = c("+", "*", "**", "***"), 
          star.cutoffs = c(0.1, 0.05, 0.01, 0.001),
          notes.align = "r",
          notes.append = FALSE,
          notes = "$^{+}$p$<$0.1; $^{*}$p$<$0.05; $^{**}$p$<$0.01; $^{***}$p$<$0.001",
          dep.var.labels.include = FALSE,
          no.space = TRUE)
################################################################################

#### Figure A2: Interpretation of Assertive Chinese Foreign Policy--------------

d2$expand_defend<- ifelse(str_detect(d2$assertive_def, "Defend"), 0, NA)
d2$expand_defend<- ifelse(str_detect(d2$assertive_def, "Expand"), 1, d2$expand_defend)

d2$res_act_agg<- ifelse(str_detect(d2$assertive_def, "resolutely"), 0, NA)
d2$res_act_agg<- ifelse(str_detect(d2$assertive_def, "actively"), 1, d2$res_act_agg)
d2$res_act_agg<- ifelse(str_detect(d2$assertive_def, "aggressively"), 2, d2$res_act_agg)

p_interpretation <- ggplot(d2, aes(x=expand_defend, y=res_act_agg)) + 
  geom_point(width=0.5)+
  #stat_summary(fun=mean, geom="point", size=4, color="red")+
  geom_jitter(width=0.3,size=2)+
  theme_bw()+
  ylab("")+
  xlab("")+
  scale_y_continuous(breaks = seq(0,2,by=1), 
                     labels = c("Resolutely", 
                                "Actively",
                                "Aggressively"))+
  scale_x_continuous(breaks = seq(0,1, by=1),
                     labels = c("Defend China's interests",
                                "Expand China's influence"))+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 15, b = 0, l = 0), size=20),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25, face="bold"),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="")

p_interpretation
################################################################################
