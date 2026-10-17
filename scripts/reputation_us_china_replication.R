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
               "treemapify", "modelsummary")

lapply(package, FUN = function(X) {
  do.call("require", list(X)) 
})
################################################################################

#### Import data ---------------------------------------------------------------

## set working directory

  #setwd('/Users/cw/Library/CloudStorage/OneDrive-UniversityofIdaho/Research Papers/Reputation Ukraine and Taiwan/data analysis')
  #setwd('~/Dropbox/Documents/Research/Reputation US-China/ISQ Replication Materials/')

d <- read.csv("data/raw/reputation_us_china_data.csv")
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

#### Figure 2: Manipulation Check ----------------------------------------------

## Note: "Don't Know" responses are coded as as NA
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Very strong", 4, NA)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Somewhat strong", 3, d2$manipulation_check_num)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Somewhat weak", 2, d2$manipulation_check_num)
d2$manipulation_check_num<- ifelse(d2$credibility_opinion=="Very weak", 1, d2$manipulation_check_num)

stat.test<- t_test(manipulation_check_num ~ t_credibility,
                   data=d2[which(is.na(d2$manipulation_check_num)==FALSE),],
                   alternative = c("two.sided"), mu=0,
                   paired=FALSE, var.equal=FALSE, conf.level = 0.95) ## t_test is pipe-friendly and the output can be added to a plot using the ggpubr package 

d2$t_credibility<- as.factor(d2$t_credibility)
## Change the label of Weak and Strong groups
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")

d2$count<- 1
d_bar<- group_by(d2, t_group, credibility_opinion) %>%
  summarise(count=sum(count))
d_bar<- filter(d_bar, credibility_opinion!="" & credibility_opinion!="I don't know")

d_bar$manipulation_check_num<- ifelse(d_bar$credibility_opinion=="Very strong", 4, NA)
d_bar$manipulation_check_num<- ifelse(d_bar$credibility_opinion=="Somewhat strong", 3, d_bar$manipulation_check_num)
d_bar$manipulation_check_num<- ifelse(d_bar$credibility_opinion=="Somewhat weak", 2, d_bar$manipulation_check_num)
d_bar$manipulation_check_num<- ifelse(d_bar$credibility_opinion=="Very weak", 1, d_bar$manipulation_check_num)
d_bar$manipulation_check_num<- as.factor(d_bar$manipulation_check_num)

p1<- ggplot(d_bar, aes(fill=t_group, y=count, x=manipulation_check_num)) + 
  geom_bar(position="dodge", stat="identity")+
  scale_fill_manual("Treatment Group", values=c("grey40","grey"))+
  scale_x_discrete(breaks=c(1,2,3,4),
                   labels=c("Very Weak (1)", 
                            "Somewhat Weak (2)", 
                            "Somewhat Strong (3)", 
                            "Very Strong (4)"))+
  theme_bw()+
  xlab("Assessment of US Response to Russian Aggression")+
  ylab("Number of Respondents")+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 15, b = 0, l = 0), size=20),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25),
        legend.text=element_text(size=25),
        legend.key.size=unit(1.2, "cm"),
        legend.position="right")+
  labs(subtitle = get_test_label(stat.test, detailed = TRUE))
p1

ggsave(filename = "reputation_us_china_figure2.pdf", plot=p1, width=20, height=10, units="in")
ggsave(filename = "reputation_us_china_figure2.png", plot=p1, width=20, height=10, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure2.pdf") ## for Mac
system2("start", "reputation_us_china_figure2.pdf") ## for Windows
################################################################################

#### Figure 3: Test of CCRD Hypothesis (Assertiveness toward Taiwan) -----------

d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Much less assertive", -2, NA)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Somewhat less assertive", -1, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="About the same", 0, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Somewhat more assertive", 1, d2$china_taiwan_num)
d2$china_taiwan_num<- ifelse(d2$china_taiwan=="Much more assertive", 2, d2$china_taiwan_num)

## Figure 3 (A) Box plot
stat.test<- t_test(china_taiwan_num ~ t_credibility,
                   data=d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                   alternative = c("two.sided"), mu=0,
                   paired=FALSE, var.equal=FALSE, conf.level = 0.95) 

d2$t_credibility<- as.factor(d2$t_credibility)
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")

p1 <- ggplot(d2[which(is.na(d2$china_taiwan_num)==FALSE),], aes(x=t_group, y=china_taiwan_num)) + 
  geom_boxplot(width=0.5,color="grey60", fill="grey", alpha=0.2)+
  stat_summary(fun=mean, geom="point", shape=17,size=5, color="black")+
  geom_jitter(width=0.2,size=0.6, color="grey60")+
  theme_bw()+
  ylab("Preference for China's Taiwan Policy")+
  xlab("")+
  scale_y_continuous(breaks = seq(-2,2,by=1), 
                     labels = c("-2", "-1", "0", "1", "2"))+
  scale_x_discrete()+
  ggtitle(get_test_label(stat.test, detailed = TRUE, description = "(A): T test"))+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p1

## Compute the Cohen's d Measure of effect size
cohens_d(china_taiwan_num ~ t_credibility,
         data=d2[which(is.na(d2$china_taiwan_num)==FALSE),],
         paired=FALSE, var.equal=FALSE) 

## Figure 3 (B) Predicted Values from OLS
d2$reputation_treatment<- ifelse(d2$t_credibility=="Strong", 0, 1)

m2<- lm(china_taiwan_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(is.na(d2$china_taiwan_num)==FALSE),])
summary(m2)

set.seed(20251204)
pred1<- mean(predict(m2, type = "response",
                     newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m2, type = "response", 
                     newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI <- data.frame(group = c("Strong Frame", "Weak Frame"),
                 pred = c(pred1, pred2)
)

B <- coef(m2)
V <- vcov(m2)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m2
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI <- mutate(QI, 
             pred.se = pred.se,
             pred.lb = pred.lb,
             pred.ub = pred.ub)



p2 <- ggplot(QI, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Preference for China's \nTaiwan Policy (OLS)")+
  xlab("")+
  ggtitle(paste("(B): ", "Predicted values from OLS regression", sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p2


## Figure 3 (C) Predicted Values from Logit
d2$china_taiwan_bi<- ifelse(d2$china_taiwan_num>0, 1, 0)
d2$china_taiwan_bi<- ifelse(is.na(d2$china_taiwan_num)==TRUE, NA, d2$china_taiwan_bi)

m4<- glm(china_taiwan_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(is.na(d2$china_taiwan_num)==FALSE),],
         family = "binomial")
summary(m4)

pred1<- mean(predict(m4, type = "response", 
                     newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m4, type = "response", 
                     newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI2 <- data.frame(group = c("Strong Frame", "Weak Frame"),
                 pred = c(pred1, pred2)
)

B <- coef(m4)
V <- vcov(m4)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m4
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(is.na(d2$china_taiwan_num)==FALSE),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI2 <- mutate(QI2, 
             pred.se = pred.se,
             pred.lb = pred.lb,
             pred.ub = pred.ub)


p3 <- ggplot(QI2, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Probability of Preferring Somewhat or \nor Much More Assertive Taiwan Policy (Logit)")+
  xlab("")+
  ggtitle(paste("(C): ", "Predicted probability from Logit regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p3

## Combine three figures together
pcomb1<- cowplot::plot_grid(p1, p2, p3, labels = "", ncol = 3,axis = 'l') 
p_figure3<- pcomb1+theme(plot.caption = element_text(size = 25, hjust = 0,vjust = 2, face="italic")) +
  labs(caption = "Note: In y-axis of panel (A) and (B): -2=Much less assertive, -1=Somewhat less assertive, 0=About the same, 1=Somewhat more assertive, 2=Much more assertive.")
p_figure3

ggsave(filename = "reputation_us_china_figure3.pdf", plot=p_figure3, width=30, height=12, units="in")
ggsave(filename = "reputation_us_china_figure3.png", plot=p_figure3, width=30, height=12, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure3.pdf") ## for Mac
system2("start", "reputation_us_china_figure3.pdf") ## for Windows
################################################################################


#### Figure 4: Test of Assumption 1 (US Resolve)--------------------------------

d2$us_resolve_num<- ifelse(d2$us_resolve=="Very unlikely", 1, NA)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Somewhat unlikely", 2, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="I don't know", -99, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Somewhat likely", 3, d2$us_resolve_num)
d2$us_resolve_num<- ifelse(d2$us_resolve=="Very likely", 4, d2$us_resolve_num)

## Figur 4 (A): T test and Box plot
stat.test<- t_test(us_resolve_num ~ t_credibility,
                   data=d2[which(is.na(d2$us_resolve_num)==FALSE & d2$us_resolve_num>0),],
                   alternative = c("two.sided"), mu=0,
                   paired=FALSE, var.equal=FALSE, conf.level = 0.95) 

d2$t_credibility<- as.factor(d2$t_credibility)
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")

p7 <- ggplot(d2[which(is.na(d2$us_resolve_num)==FALSE & d2$us_resolve_num>0),], aes(x=t_group, y=us_resolve_num)) + 
  geom_boxplot(width=0.5,color="grey60", fill="grey", alpha=0.2)+
  stat_summary(fun=mean, geom="point", shape=17,size=5, color="black")+
  geom_jitter(width=0.2,size=0.6, color="grey60")+
  theme_bw()+
  ylab("Assessment of U.S. Resolve \n (likelihood U.S. will stand firm in crisis)")+
  xlab("")+
  scale_y_continuous(breaks = seq(1,4,by=1), 
                     labels = c("1", "2", "3", "4"))+
  scale_x_discrete()+
  ggtitle(get_test_label(stat.test, detailed = TRUE, description = "(A): T test"))+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p7

## Compute the Cohen's d Measure of effect size
cohens_d(us_resolve_num ~ t_credibility,
                   data=d2[which(is.na(d2$us_resolve_num)==FALSE & d2$us_resolve_num>0),],
                   paired=FALSE, var.equal=FALSE) 


## Figure 4 (B) Predicted values from OlS
m6<- lm(us_resolve_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_resolve_num>0),])
summary(m6)

pred1<- mean(predict(m6, type = "response", 
                     newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m6, type = "response", 
                     newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI <- data.frame(group = c("Strong Frame", "Weak Frame"),
                 pred = c(pred1, pred2)
)

B <- coef(m6)
V <- vcov(m6)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m6
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI <- mutate(QI, 
             pred.se = pred.se,
             pred.lb = pred.lb,
             pred.ub = pred.ub)

p8 <- ggplot(QI, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Assessment of U.S. Resolve \n (likelihood U.S. will stand firm in crisis)")+
  xlab("")+
  ggtitle(paste("(B): ", "Predicted values from OLS regression", sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p8


## Figure 4 (C): Predicted values from Logit
d2$us_resolve_bi<- ifelse(d2$us_resolve_num>2, 1, 0)
d2$us_resolve_bi<- ifelse(is.na(d2$us_resolve_num)==TRUE, NA, d2$us_resolve_bi)

m8<- glm(us_resolve_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_resolve_num>0),],
         family = "binomial")
summary(m8)

pred1<- mean(predict(m8, type = "response", 
                     newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m8, type = "response", 
                     newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI2 <- data.frame(group = c("Strong Frame", "Weak Frame"),
                  pred = c(pred1, pred2)
)

B <- coef(m8)
V <- vcov(m8)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m8
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_resolve_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI2 <- mutate(QI2, 
              pred.se = pred.se,
              pred.lb = pred.lb,
              pred.ub = pred.ub)


p9 <- ggplot(QI2, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Probability of Believing that \nthe U.S. will Stand Firm in Crisis")+
  xlab("")+
  ggtitle(paste("(C): ", "Predicted probability from Logit regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p9

pcomb1<- cowplot::plot_grid(p7, p8, p9, labels = "", ncol = 3,axis = 'l') 
p_figure4<- pcomb1+theme(plot.caption = element_text(size = 25, hjust = 0,vjust = 2, face="italic"))+
  labs(caption = "Note: In y-axis of panel (A) and (B), 1=Very unlikely, 2=Somewhat unlikely, 3=Somewhat likely, 4=Very likely")

ggsave(filename = "reputation_us_china_figure4.pdf", plot=p_figure4, width=30, height=12, units="in")
ggsave(filename = "reputation_us_china_figure4.png", plot=p_figure4, width=30, height=12, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure4.pdf") ## for Mac
system2("start", "reputaion_us_china_figure4.pdf") ## for Windows
################################################################################


#### Figure 5: Test of Assumption 2A (US Defense of Taiwan) --------------------
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Very unlikely", 1, NA)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Somewhat unlikely", 2, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="I don't know", -99, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Somewhat likely", 3, d2$us_taiwan_defend_num)
d2$us_taiwan_defend_num<- ifelse(d2$us_taiwan_defend=="Very likely", 4, d2$us_taiwan_defend_num)

## Figure 5 (A): T test and Box Plot
stat.test<- t_test(us_taiwan_defend_num ~ t_credibility,
                   data=d2[which(is.na(d2$us_taiwan_defend_num)==FALSE & d2$us_taiwan_defend_num>0),],
                   alternative = c("two.sided"), mu=0,
                   paired=FALSE, var.equal=FALSE, conf.level = 0.95) ## t_test is pipe-friendly and the output can be added to a plot using the ggpubr package 

d2$t_credibility<- as.factor(d2$t_credibility)
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")

p13 <- ggplot(d2[which(is.na(d2$us_taiwan_defend_num)==FALSE & d2$us_taiwan_defend_num>0),], aes(x=t_group, y=us_taiwan_defend_num)) + 
  geom_boxplot(width=0.5,color="grey60", fill="grey", alpha=0.2)+
  stat_summary(fun=mean, geom="point", shape=17,size=5, color="black")+
  geom_jitter(width=0.2,size=0.6, color="grey60")+
  theme_bw()+
  ylab("Assessment of the Likelihood that \nthe U.S. will Defend Taiwan")+
  xlab("")+
  scale_y_continuous(breaks = seq(1,4,by=1), 
                     labels = c("1", "2", "3", "4"))+
  scale_x_discrete()+
  ggtitle(get_test_label(stat.test, detailed = TRUE, description = "(A): T test"))+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p13

## Compute the Cohen's d Measure of effect size
cohens_d(us_taiwan_defend_num ~ t_credibility,
         data=d2[which(is.na(d2$us_taiwan_defend_num)==FALSE & d2$us_taiwan_defend_num>0),],
         paired=FALSE, var.equal=FALSE) 


## Figure 5 (B): Predicted values of OLS
m6<- lm(us_taiwan_defend_num ~ reputation_treatment +
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_defend_num>0),])
summary(m6)

pred1<- mean(predict(m6, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m6, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI <- data.frame(group = c("Strong Frame", "Weak Frame"),
                 pred = c(pred1, pred2)
)

B <- coef(m6)
V <- vcov(m6)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m6
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI <- mutate(QI, 
             pred.se = pred.se,
             pred.lb = pred.lb,
             pred.ub = pred.ub)



p14 <- ggplot(QI, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Assessment of the Likelihood that \nthe U.S. will Defend Taiwan")+
  xlab("")+
  ggtitle(paste("(B): ", "Predicted values from OLS regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p14


## Figure 5 (C): Predicted values from Logit
d2$us_defend_bi<- ifelse(d2$us_taiwan_defend_num>2, 1, 0)
d2$us_defend_bi<- ifelse(is.na(d2$us_taiwan_defend_num)==TRUE, NA, d2$us_defend_bi)

m8<- glm(us_defend_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_defend_num>0),],
         family = "binomial")
summary(m8)

pred1<- mean(predict(m8, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m8, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI2 <- data.frame(group = c("Strong Frame", "Weak Frame"),
                  pred = c(pred1, pred2)
)

B <- coef(m8)
V <- vcov(m8)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m8
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_defend_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI2 <- mutate(QI2, 
              pred.se = pred.se,
              pred.lb = pred.lb,
              pred.ub = pred.ub)


p15 <- ggplot(QI2, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Probability of Believing that \n the U.S. will Defend Taiwan")+
  xlab("")+
  ggtitle(paste("(C): ", "Predicted probability from Logit regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p15

pcomb1<- cowplot::plot_grid(p13, p14, p15, labels = "", ncol = 3,axis = 'l') 
p_figure5<- pcomb1+theme(plot.caption = element_text(size = 25, hjust = 0,vjust = 2, face="italic"))+
  labs(caption = "Note: In y-axis of panel (A) and (B), 1=Very unlikely, 2=Somewhat unlikely, 3=Somewhat likely, 4=Very likely")

p_figure5

ggsave(filename = "reputation_us_china_figure5.pdf", plot=p_figure5, width=30, height=12, units="in")
ggsave(filename = "reputation_us_china_figure5.png", plot=p_figure5, width=30, height=12, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure5.pdf") ## for Mac
system2("start", "reputation_us_china_figure5.pdf") ## for Windows
################################################################################


#### Figure 6: Test of Assumption 2A (US Punishing China)-----------------------
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Very unlikely", 1, NA)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Somewhat unlikely", 2, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="I don't know", -99, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Somewhat likely", 3, d2$us_taiwan_punish_num)
d2$us_taiwan_punish_num<- ifelse(d2$us_taiwan_punish=="Very likely", 4, d2$us_taiwan_punish_num)


## Figure 6 (A): T test and Box Plot
stat.test<- t_test(us_taiwan_punish_num ~ t_credibility,
                   data=d2[which(is.na(d2$us_taiwan_punish_num)==FALSE & d2$us_taiwan_punish_num>0),],
                   alternative = c("two.sided"), mu=0,
                   paired=FALSE, var.equal=FALSE, conf.level = 0.95) 

d2$t_credibility<- as.factor(d2$t_credibility)
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")

p10 <- ggplot(d2[which(is.na(d2$us_taiwan_punish_num)==FALSE & d2$us_taiwan_punish_num>0),], aes(x=t_group, y=us_taiwan_punish_num)) + 
  geom_boxplot(width=0.5,color="grey60", fill="grey", alpha=0.2)+
  stat_summary(fun=mean, geom="point", shape=17,size=5, color="black")+
  geom_jitter(width=0.2,size=0.6, color="grey60")+
  theme_bw()+
  ylab("Assessment of the Likelihood that the U.S. will \nPunish China for Attacking Taiwan")+
  xlab("")+
  scale_y_continuous(breaks = seq(1,4,by=1), 
                     labels = c("1", "2", "3", "4"))+
  scale_x_discrete()+
  ggtitle(get_test_label(stat.test, detailed = TRUE, description = "(A): T test"))+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text = element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p10


## Figure 6 (B): Predicted values from OLS
m2<- lm(us_taiwan_punish_num ~ reputation_treatment+
          female + age3554 + age55plus + han + 
          urban_bi + college_higher + eastchina, 
        data = d2[which(d2$us_taiwan_punish_num>0),])
summary(m2)

pred1<- mean(predict(m2, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m2, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI <- data.frame(group = c("Strong Frame", "Weak Frame"),
                 pred = c(pred1, pred2)
)

B <- coef(m2)
V <- vcov(m2)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m2
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI <- mutate(QI, 
             pred.se = pred.se,
             pred.lb = pred.lb,
             pred.ub = pred.ub)



p11 <- ggplot(QI, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Assessment of the Likelihood that the U.S. will \nPunish China for Attacking Taiwan")+
  xlab("")+
  ggtitle(paste("(B): ", "Predicted values from OLS regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p11



## Figure 6 (C): Predicted values from Logit
d2$us_punish_bi<- ifelse(d2$us_taiwan_punish_num>2, 1, 0)
d2$us_punish_bi<- ifelse(is.na(d2$us_taiwan_punish_num)==TRUE, NA, d2$us_punish_bi)

m4<- glm(us_punish_bi ~ reputation_treatment+
           female + age3554 + age55plus + han + 
           urban_bi + college_higher + eastchina, 
         data = d2[which(d2$us_taiwan_punish_num>0),],
         family = "binomial")
summary(m4)

pred1<- mean(predict(m4, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                      reputation_treatment=0)), na.rm=TRUE)

pred2<- mean(predict(m4, type = "response", 
                     newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                      reputation_treatment=1)), na.rm=TRUE)

QI2 <- data.frame(group = c("Strong Frame", "Weak Frame"),
                  pred = c(pred1, pred2)
)

B <- coef(m4)
V <- vcov(m4)
sim.coefs <- mvrnorm(1000, mu=B, Sigma=V)

simmodel <- m4
sim.qi <- apply(sim.coefs, 1, FUN=function(y){
  simmodel$coefficients <- y
  pred1<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                        reputation_treatment=0)), na.rm=TRUE)
  
  pred2<- mean(predict(simmodel, type = "response", 
                       newdata = mutate(d2[which(d2$us_taiwan_punish_num>0),],
                                        reputation_treatment=1)), na.rm=TRUE)
  
  return(c(pred1, pred2))
})
sim.qi <- t(sim.qi)

pred.se <- apply(sim.qi, 2, sd)
pred.lb <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .025)
})
pred.ub <- apply(sim.qi, 2, FUN=function(x){
  quantile(x, .975)
})

QI2 <- mutate(QI2, 
              pred.se = pred.se,
              pred.lb = pred.lb,
              pred.ub = pred.ub)


p12 <- ggplot(QI2, aes(x=group, y=pred)) + 
  geom_point(size=5) +
  geom_errorbar(aes(ymin = pred.lb, ymax=pred.ub),size=1.2, width=0.1) +
  theme_bw()+
  ylab("Predicted Probability of Believing that the U.S. will \nPunish China for Attacking Taiwan")+
  xlab("")+
  ggtitle(paste("(C): ", "Predicted probability from Logit regression",sep=""))+
  scale_x_discrete()+
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 10, b = 0, l = 0), size=25, face="bold"),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=20),
        text=element_text(size=25),
        axis.text.x=element_text(size = 30, face="bold"),
        axis.text.y=element_text(size = 25),
        plot.title = element_text(size=25),
        plot.subtitle = element_text(vjust = 0.5),
        legend.text=element_text(size=25),
        legend.key.size=unit(0.8, "cm"),
        legend.position="",
        plot.caption = element_text(size = 20, hjust = 0,vjust = 0, face="italic"),
        plot.margin = unit(c(0.4, 0.4, 0.4, 0.4), "cm"))
p12

pcomb1<- cowplot::plot_grid(p10, p11, p12, labels = "", ncol = 3,axis = 'l') 
p_figure6<- pcomb1+theme(plot.caption = element_text(size = 25, hjust = 0,vjust = 2, face="italic"))+
  labs(caption = "Note: In y-axis of panel (A) and (B), 1=Very unlikely, 2=Somewhat unlikely, 3=Somewhat likely, 4=Very likely")

ggsave(filename = "reputation_us_china_figure6.pdf", plot=p_figure6, width=30, height=12, units="in")
ggsave(filename = "reputation_us_china_figure6.png", plot=p_figure6, width=30, height=12, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure6.pdf") ## for Mac
system2("start", "reputation_us_china_figure6.pdf") ## for Windows
################################################################################


#### Figure 7: Assessments of the Ukraine-Taiwan Comparison (Assumption 2B)-----
d2$t_group<- ifelse(d2$t_credibility=="Strong", "Strong Frame", "Weak Frame")


d2$similarity<- ifelse(d2$ukr_taiwan=="Different", 0, NA)
d2$similarity<- ifelse(d2$ukr_taiwan=="Similar", 1, d2$similarity)
d2$similarity<- ifelse(d2$ukr_taiwan=="I don't know", 2, d2$similarity)

d2$count<- 1
dc<- group_by(d2, t_group, ukr_taiwan) %>%
  summarise(value=sum(count))

dc$ukr_taiwan<- ifelse(dc$ukr_taiwan=="", "No Response (NA)", dc$ukr_taiwan)

dc$group_total<- rep(c(rowsum(dc$value, rep(1:2, each=4))[1], 
                       rowsum(dc$value, rep(1:2, each=4))[2]),
                     each=4)

dc$ukr_taiwan<- as.factor(dc$ukr_taiwan)

dc$percent<- dc$value/dc$group_total

dc$category<- as.factor(c(4,1,3,2,4,1,3,2))

p_compare<- ggplot(dc, aes(fill=category, y=percent, x=t_group)) + 
  geom_bar(position="dodge", stat="identity", width = 0.5)+
  scale_fill_manual(values =c("grey70", "grey40", "grey30", "grey5"),
                    labels=c("Different", "Similar", "Don't Know", "NA"))+
  xlab("")+
  ylab("Proportion of Respondents")+
  labs(fill='Scenarios Are...')+ theme_classic() +
  theme(axis.title.y = element_text(margin = margin(t = 30, r = 15, b = 0, l = 0), size=30),
        axis.title.x = element_text(margin = margin(t = 20, r = 0, b = 0, l = 0), size=30),
        text = element_text(size=25, face = "bold"),
        legend.text=element_text(size=20, face="plain"),
        legend.title = element_text(size=20, face="bold"),
        legend.key.size=unit(1, "cm"),
        legend.position="right") 
p_compare

ggsave(filename = "reputation_us_china_figure7.pdf", plot=p_compare, width=20, height=12, units="in")
ggsave(filename = "reputation_us_china_figure7.png", plot=p_compare, width=20, height=12, units="in")

## To view the figure in PDF format
system2("open", "reputation_us_china_figure7.pdf") ## for Mac
system2("start", "reputation_us_china_figure7.pdf") ## for Windows
################################################################################

#### Table 1: Perceived Differences and Similarities Across Crisis Scenarios----
do<- read.csv("open_end_response_coding.csv")
names(do)

do$count<-1

do$drop<- ifelse( (do$ukr_taiwan=="Different" & do$No_specification==1) | 
                   (do$ukr_taiwan=="Different" & is.na(do$ukr_different)==TRUE) |
                   (do$ukr_taiwan=="Different" & do$Low_quality==1),1,0
                 )

do$drop<- ifelse( (do$ukr_taiwan=="Similar" & do$No_specification==1) | 
                    (do$ukr_taiwan=="Similar" & is.na(do$ukr_similar)==TRUE) |
                    (do$ukr_taiwan=="Similar" & do$Low_quality==1),1,do$drop
)

doc<- group_by(do, ukr_taiwan) %>%
  summarise(power=sum(Power, na.rm=TRUE),
            geop=sum(Strategic_value, na.rm=TRUE),
            us=sum(US_involvement, na.rm=TRUE),
            sovg=sum(Sovereignty, na.rm=TRUE),
            dp=sum(Domestic_politics, na.rm=TRUE),
            gp=sum(Great_power_politics, na.rm=TRUE),
            ic=sum(International_community, na.rm=TRUE),
            his=sum(History, na.rm=TRUE),
            identity=sum(Ethno_identity, na.rm=TRUE),
            nos=sum(No_specification, na.rm=TRUE),
            other=sum(Others, na.rm=TRUE),
            lq=sum(Low_quality, na.rm=TRUE),
            drop=sum(drop, na.rm=TRUE),
            total=sum(count, na.rm=TRUE))

doc<- filter(doc, ukr_taiwan=="Similar" | ukr_taiwan=="Different")
names(doc)

doc$total<- doc$total-doc$drop
doc<- select(doc, -lq, -nos, -drop)
doc<- mutate(doc, across(2:12, ~./doc$total))

doc<- gather(doc, topic, percentage, 2:11, factor_key = TRUE)


doc<- doc[order(doc$ukr_taiwan),]
doc$order<- rep(1:10, times=2)

doc$percent<- doc$percentage*100

names(doc)

topic_labels <- tribble(
  ~topic,     ~Topics_pretty,
  "power",    "Balance of power",
  "dp",       "Domestic politics of challenger",
  "identity", "Ethnic identity",
  "geop",     "Geopolitical factors",
  "gp",       "Great power competition",
  "his",      "History",
  "ic",       "International community",
  "sovg",     "Sovereignty/Territorial integrity",
  "us",       "U.S. involvement",
  "other",    "Others"
)

topic_order <- topic_labels$Topics_pretty  

tab <- doc |>
  select(ukr_taiwan, topic, percent) |>
  left_join(topic_labels, by = "topic") |>
  select(Topics_pretty, ukr_taiwan, percent) |>
  pivot_wider(
    names_from  = ukr_taiwan,
    values_from = percent
  ) |>
  mutate(
    Topics_pretty = factor(Topics_pretty, levels = topic_order)
  ) |>
  arrange(Topics_pretty)

## Identify max values for bolding (one per column)
max_diff <- max(tab$Different, na.rm = TRUE)
max_sim  <- max(tab$Similar,  na.rm = TRUE)

tab_fmt <- tab |>
  mutate(
    # format as XX.XX\%
    Different = if_else(
      Different == max_diff,
      sprintf("\\textbf{%.2f\\%%}", Different),
      sprintf("%.2f\\%%", Different)
    ),
    Similar = if_else(
      Similar == max_sim,
      sprintf("\\textbf{%.2f\\%%}", Similar),
      sprintf("%.2f\\%%", Similar)
    )
  )

View(tab_fmt)

# Produce LaTeX tabular code (body)
tab_latex <- kbl(
  tab_fmt,
  format    = "latex",
  booktabs  = FALSE,
  escape    = FALSE,  # to keep \textit and \textbf
  col.names = c("Topics",
                "Proportion of ``Different\" Responses",
                "Proportion of ``Similar\" Responses")
)

cat(tab_latex)
################################################################################