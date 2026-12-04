library(magrittr)
library(tidyr)
library(dplyr)

CH_GPS <- read.csv("C_H_Raw Data.csv", na.string="-")
colnames(CH_GPS) <- c("Sex","Origin","Arm","Response","ExtSex","ExtOrigin")
mtm <- subset(CH_GPS,Sex=="M" & ExtSex=="M", select=Sex:ExtOrigin)
mtf <- subset(CH_GPS,Sex=="M" & ExtSex=="F", select=Sex:ExtOrigin)
ftm <- subset(CH_GPS,Sex=="F" & ExtSex=="M", select=Sex:ExtOrigin)
ftf <- subset(CH_GPS,Sex=="F" & ExtSex=="F", select=Sex:ExtOrigin)

## All males to males
x_mtm <- sum(na.omit(mtm$Response))
n_mtm <- length(na.omit(mtm$Response))
mtm_res <- binom.test(x_mtm,n_mtm,p=0.5,alternative = "t",conf.level=0.95)

## All males to females
x_mtf <- sum(na.omit(mtf$Response))
n_mtf <- length(na.omit(mtf$Response))
mtf_res <- binom.test(x_mtf,n_mtf,p=0.5,alternative = "t",conf.level=0.95)

## All females to males
x_ftm <- sum(na.omit(ftm$Response))
n_ftm <- length(na.omit(ftm$Response))
ftm_res <- binom.test(x_ftm,n_ftm,p=0.5,alternative = "t",conf.level=0.95)

## All females to females
x_ftf <- sum(na.omit(ftf$Response))
n_ftf <- length(na.omit(ftf$Response))
ftf_res <- binom.test(x_ftf,n_ftf,p=0.5,alternative = "t",conf.level=0.95)

#Table
Assay <- c("Males to males", "Males to females","Females to males", "Females to females")
Responses <- c(x_mtm,x_mtf,x_ftm,x_ftf)
n <- c(n_mtm,n_mtf,n_ftm,n_ftf)
perc_resp <- round(Responses/n*100,2)
p_values <- round(c(mtm_res$p.value, mtf_res$p.value, ftm_res$p.value,ftf_res$p.value),4)
total_results <- data.frame(Assay,Responses,n,perc_resp,p_values)