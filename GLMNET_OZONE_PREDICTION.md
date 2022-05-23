Welcome to the GLMNET_OZONE_PREDICTION wiki!
---
title: "This project deals with a ozone prediction in the atmosphere using a machine learning algorithm GLMNET (Generalized Linear Regression Elastic Net model)."
author: "Obunadike Callistus"
date: "`r format(Sys.time(), '%B %d, %Y')`"
output:
  pdf_document:
    fig_caption: yes
    keep_tex: yes
    latex_engine: pdflatex
    number_sections: yes
    toc: yes
    toc_depth: 4
  word_document:
    toc: yes
    toc_depth: '4'
header-includes:
- \usepackage{amsmath}
- \usepackage{amssymb}
- \usepackage{amsfonts}
- \usepackage{subfig}
- \usepackage{graphicx}
- \usepackage{amsthm}
- \usepackage{fancyhdr}
- \pagestyle{fancy}
- \fancyhf{}
- \rhead{MATH 5310/4310-- Machine Learning}
- \lhead{Project III}
- \cfoot{\thepage}
- \usepackage{algorithm}
- \usepackage[noend]{algpseudocode}
geometry: margin=1in
spacing: single
fontsize: 12pt
---

```{r setup, include=FALSE}
knitr::opts_chunk$set(echo = TRUE)
```

###Q1 DATA COLLECTION AND PRINTING FIRST FIVE AND LAST FIVE LINES##
```{r, message=F, warning=F}
setwd("C:/Users/mtmyn/Desktop/Fall Semester 2021/Math 5310 Machine Learning/Final Project")
ozone <- read.csv("ozone-data.csv",header=T)
dim(ozone)
head(ozone,5)
tail(ozone,5)
```
From the above result, the dimension shows 973 data points (Rows) and 14 variables (Columns). While the first 5 and last  5 rows of the data set are shown above.

###Q2 DATA PREPARATION###
###Q2a CHECKING FOR MISSING VARIABLES###
```{r, message=F, warning=F}
data <- ozone
vnames <- colnames(data)
n <- nrow(data)
out <- NULL
for (j in 1:ncol(data)){
  vname <- colnames(data)[j]
  x <- as.vector(data[,j])
  n1 <- sum(is.na(x), na.rm=TRUE)  # NA
  n2 <- sum(x=="NA", na.rm=TRUE) # "NA"
  n3 <- sum(x==" ", na.rm=TRUE)  # missing
  nmiss <- n1 + n2 + n3
  nmiss <- sum(is.na(x))
  ncomplete <- n-nmiss
  out <- rbind(out, c(col.num=j, v.name=vname, mode=mode(x), n.level=length(unique(x)),
                      ncom=ncomplete, nmiss= nmiss, miss.prop=nmiss/n))
}
out <- as.data.frame(out)
row.names(out) <- NULL
out
```
The results from the analysis shows that there is no missing values in the data set. All the variable types are continuous with the exception of target variable which is binary (Categorical).

```{r, message=F, warning=F}
for (j in 1:NCOL(data)){
  print(colnames(data)[j])
  print(table(data[,j], useNA="ifany"))
}
boxplot(ozone$OxidesofNitrogen,ozone$NitrogenDioxide,ozone$SolarRadiation,
        ozone$Std.Dev.WindDirection,names = c("OxideNitrogen","NitrogenDiOx",
          "SolarRadiation","Std_Dev_Wind_Dir"),col=c("blue","red","green",
                "yellow"),main="distribution of selected features")

```
From the distribution of the selected features, most of the features contain outliers with the exception of "Std.Dev.WindDirection"and "SolarRadiation".See boxplot above for more detail.

##Q2b Exploratory Data Analysis############
```{r, message=F, warning=F}
ozoneRate <- ozone$Ozone
ozoneRate <- ifelse(ozoneRate==1, "High ozone", "low ozone")
tab <- table(ozoneRate,useNA="no")
barplot(tab,names.arg=row.names(tab),col=c("blue","yellow"),ylab="Frequency",
        xlab ="Ozone rate",main="Frequency distribution of ozone rate")
```
Based on the Plot above, the frequency of a day with low ozone is > the frequency of a day with high ozone.

##Ozone and Solar Radiation##
```{r,message=F, warning=T}
boxplot<-boxplot(ozone$SolarRadiation~ozoneRate,xlab="Ozone rate", ylab="Solar 
                 Radiation",main="Box plot showing solar radiation of Ozone rate",
                 col=c("blue","yellow"))
```
The effect of solar radiation difference used in determining the ozone rate of a particular day is shown in the above boxplot.

```{r,message=F, warning=T}
hist(ozone$SolarRadiation,main="Solar Radiation Histogram",xlab="Solar Radiation")
```
The solar radiation histogram is right-skewed. Thus it indicates that the distribution of the Solar Radiation is not normal. Subsequently, we would test for normality test.

```{r, message=F, warning=F}
library(nortest)
ad.test(ozone$SolarRadiation)
shapiro.test(ozone$SolarRadiation)
```
The normality test shows that the  p-value of Anderson-Darling and Shapiro test are < alpha level (0.05), which signifies that the distribution is not normal. Since the  assumption of t-test is violated, we apply wilcoxon rank sum test (non-parametric alternative test ) to examine the association between Solar Radiation on Ozone rate.

```{r, message=F, warning=F}
wilcox.test(ozone$SolarRadiation~ozoneRate, data=data, alternative = "two.sided"
            ,na.action = na.omit)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that there is significance relationship between Ozone rate and Solar radiation.
 
                            ##Ozone and Nitric Oxide##
```{r,message=F, warning=T}
boxplot<-boxplot(ozone$NitricOxide~ozoneRate,xlab="Ozone rate", ylab="Nitric Oxide",
                main="Box plot of Nitric oxide Vs Ozone rate",col=c("blue","yellow"))
```
The differences in the effect of Nitric Oxide in determining the ozone rate of a particular day is shown in the above boxplot.


```{r,message=F, warning=T}
hist(ozone$NitricOxide,main="Nitric Oxide Histogram",xlab="Nitric Oxide")
```
The Nitric Oxide  histogram is right-skewed. Thus it indicates that the distribution of the Nitric Oxide  is not normal. Subsequently, we would test for normality test.

```{r, message=F, warning=F}
library(nortest)
ad.test(ozone$NitricOxide)
shapiro.test(ozone$NitricOxide)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that the distribution is not normal. 
Since the  assumption of t-test is violated, we apply wilcoxon rank sum test (non-parametric alternative test ) to examine the association between Nitric Oxide on Ozone rate.

```{r, message=F, warning=F}
wilcox.test(ozone$NitricOxide~ozoneRate, data=ozone, alternative = "two.sided",na.action = na.omit)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that there is significance relationship between Nitric Oxide and Ozone rate.

                       ##Ozone and NitrogenDiOxide##
```{r,message=F, warning=T}
wilcox.test(ozone$NitrogenDioxide~ozoneRate, data=ozone, alternative = "two.sided",na.action = na.omit)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that there is significance relationship between NitrogenDioxide and Ozone rate.


```{r,message=F, warning=T}
hist(ozone$NitrogenDioxide,main="NitrogenDioxide Histogram",xlab="NitrogenDioxide")
```
The NitrogenDiOxide histogram is right-skewed. Thus it indicates that the distribution of the NitrogenDiOxide is not normal. Subsequently, we would test for normality test.

```{r, message=F, warning=F}
ad.test(ozone$NitrogenDioxide)
shapiro.test(ozone$NitrogenDioxide)
```
The p-value of the both test above which is < alpha (0.05),thus it indicates that the distribution is not normal. Since the  assumption of t-test is violated, we apply wilcoxon rank sum test (non-parametric alternative test ) to examine the association between NitrogenDiOxide on Ozone rate.

```{r, message=F, warning=F}
wilcox.test(ozone$NitricOxide~ozoneRate, data=ozone, alternative = "two.sided",na.action = na.omit)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that there is significance relationship between NitricOxide and Ozone rate.

                             ##Ozone on PM10##
```{r,message=F, warning=T}
boxplot<-boxplot(ozone$PM10~ozoneRate,xlab="Ozone rate", ylab="PM10",
                 main="PM10 on Ozone rate Box plot",col=c("blue","yellow"))
```
The differences in the effect of PM10 in determining the ozone rate of a particular day is shown in the above boxplot.


```{r,message=F, warning=T}
hist(ozone$PM10,main="PM10 Histogram",xlab="PM10")
```
The PM10  histogram is right-skewed. Thus it indicates that the distribution of the PM10  is not normal. Subsequently, we would test for two normality test.

```{r, message=F, warning=F}
library(nortest)
ad.test(ozone$PM10)
shapiro.test(ozone$PM10)
```
The p-value of the both test above which is < alpha (0.05),thus it indicates that the distribution is not normal. Since the  assumption of t-test is violated, we apply wilcoxon rank sum test (non-parametric alternative test ) to examine the association between PM10 on Ozone rate.

```{r, message=F, warning=F}
wilcox.test(ozone$PM10~ozoneRate, data=ozone, alternative = "two.sided",na.action = na.omit)
```
The p-value of the test above which is < alpha (0.05),thus it indicates that there is significance relationship between PM10 and Ozone rate.

###Q2c DATA PARTITIONING INTO THREE PARTS;training data (D1),validation data (D2),and test data (D3)#####
```{r, message=F, warning=F}
dat <- as.data.frame(ozone)
set.seed(123)
n <- nrow(dat)
data.split <- sample(x=1:3, size = n, replace =TRUE, prob=c(0.5, 0.25,0.25))
D1 <- dat[data.split ==1, ]
D2<- dat[data.split == 2, ]
D3<- dat[data.split == 3, ]

D1.x <- model.matrix(as.formula(factor(Ozone)~.), data= D1)[, -1]
D2.x <- model.matrix(as.formula(factor(Ozone)~.), data= D2)[, -1]
D3.x <- model.matrix(as.formula(factor(Ozone)~.), data= D3)[, -1]

D1.y <- D1$Ozone
D2.y <- D2$Ozone
D3.y <- D3$Ozone
```
Note: "D1.x" = Dataset for training input.
      "D1.y" = Dataset for training output.
      "D2.x" = Dataset for validating input.
      "D2.y" = Dataset for validating output. 
      "D3.x" = Dataset for testing input.
      "D3.y" = Dataset for testing output.
      
###Q3 MODEL BUILDING####
```{r, message=F, warning=F}
library(mlbench)
library(caret)  
library(glmnet)
Lambda <- seq(0.0001, 0.5, length.out = 200)
L <- length(Lambda)
OUT <- matrix (0, L, 3)
library(glmnet)
for (i in 1:L){
  fit <- glmnet(x=D1.x, y=D1.y, family ="binomial", alpha = 1,
                lambda=Lambda[i], standardize= T, thresh = 1e-07, maxit=1000)
  pred <- predict(fit, newx=D2.x, s=Lambda[i], type="response")
  miss.rate <- mean(D2.y != (pred > 0.5))
  mse <- mean((D2.y - pred)^2)
  OUT[i, ] <- c(Lambda[i], miss.rate, mse)
}
head(OUT)
``` 


```{r, message=F, warning=F}
lambda.best <- OUT[which.min(OUT[, 3]), 1]
lambda.best
```
From the Mean Square Error, our best Lambda (Tuning parameter) is 0.00261206.

```{r, message=F, warning=F}
plot(OUT[, 1], OUT[,3], type = "b", col = "red", ylab = "MSE",xlab="Lambda",
     main="Tuning parameter(Lambda) vs MSE")
```
The plot above indicates that as the tuning parameter increases, the Mean Square Error increases as well. So, we need to keep our Lambda very minimal in other to obtain low  Mean Square Error. Although when the lambda is 0.3 the MSE becomes a constant.

                             
###Q3a Final Model###
We fit the final model using  Lasso Logistic regression model using the Training and Validation data combined together because we already got our best lambda. 
```{r, message=F, warning=F}
D1.D2.x=rbind(D1.x,D2.x)
D1.D2.y=c(D1.y,D2.y)
fit.best <- glmnet (x=D1.D2.x, y=D1.D2.y, family ="binomial", alpha=1,  #LASSO
                    lambda = lambda.best, standardize = T, thresh = 1e-07,maxit=1000)
names(fit.best)
fit.best$beta 
```
After our model was fit, with the best lambda, the most vital variables are:  NitricOxide, OxidesofNitrogen, WindSpeed, ResultantWindDirection, MaximumWindGust, Std.Dev.WindDirection, DewPointTemperature, RelativeHumidity, SolarRadiation, PM10. OddRatio of the predictor variable NitricOxide, OxidesofNitrogen, SolarRadiation 

```{r, message=F, warning=F}
oddRatio_nitricOxide= exp(fit.best$beta[1])
oddRatio_nitricOxide
oddRatio_OxidesofNitrogen=exp(fit.best$beta[3])
oddRatio_OxidesofNitrogen
oddRatio_SolarRadiation = exp(fit.best$beta[12])
oddRatio_SolarRadiation
```
The -ve coefficients of NitricOxide indictaes that a slight increase in  NitricOxide multiply the odd ratio by a number < one which effectively increase the probability of the output being labeled as low Ozone rate (0).  The -ve coefficients of OxidesofNitrogen indictaes that  a slight increase in OxidesofNitrogen multiply the odd ratio by a number <  one which effectively increase the probability of the output being labeled as low Ozone rate (0).The +ve coefficients of SolarRadiation suggest that a unit increase in variable SolarRadiation multiply the odd ratio by a number > one which effectively increase the probability of the output being labeled as high Ozone rate (1). 

###Q4 MODEL EVALUATION###
```{r, message=F, warning=F}
pred <- predict(fit.best, newx = D3.x, s =lambda.best, type="response")
library(cvAUC)
yobs <- D3.y
AUC <- ci.cvAUC(predictions = pred, labels =yobs, folds=1:NROW(D3),
                confidence = 0.95)
auc.ci <- round(AUC$ci, digits = 3)
AUC
auc.ci
```
AUC of 0.96682 implies that our best fitted model has 96.7% accuracy to predict if the ozone rate is either high or low for a particular day. The C.I also indicate the true AUC falls within the interval (0.945 ,0.988). Therefore we are 95% confident that our AUC is accurate.

```{r, message=F, warning=F}
library(verification)
mod.glm <- verify(obs = yobs, pred = pred)
roc.plot(mod.glm, plot.thres=NULL)
text(x=0.7, y=0.2, paste("Area under ROC = \n", round(AUC$cvAUC, digits = 3),
                         "\n with 95% \nCI (",
  auc.ci[1], ",", auc.ci[2], ").", sep = " "), col="blue", cex =1.2)
```
The ROC curve above  shows the trade-off between sensitivity (or TPR) and False Positive Rate (1 – Specificity). It further indicates that the model performs better against the bench mark (50%) with total area of 0.967(96.7%).

```{r, message=F, warning=F}
miss.rate <- mean(D3.y != (pred > 0.5))
mse <- mean((D3.y - pred)^2)
miss.rate
mse
```
The MSE of the final fitted model is 0.06484241 and Miss classification rate is 0.08403361. With a low MSE and Miss Classification rate we can say that our model accuracy is high.

```{r, message=F, warning=F}
library(caret)
pred1 <- ifelse(pred>0.5, 1, 0)
confusionMatrix(factor(pred1), factor(D3.y))
```
The Sensitivity or Recall (TP rate) of 0.9051 (90.5%) indicates that the model has a higher % of detecting Low Ozone rate of a particular day. The Specificity(TN rate) of 0.9307 (93.07%) indicates that the model has a higher % of detecting high  Ozone rate of a particular day. Therefore, our fitted Model has an accuracy of 91.6% with respect to performance and a precision of 94.7% which implies that our Model has a low FP rate.


###CONCLUSION###
In conclusion we noticed that our fitted model has an accuracy of 91.6% with a low MSE value of 0.06484241 and Misclassification rate of 0.084403361 after our logistic model was penalized using lasso regularization.



