
DT <- readXL("C:/Users/Rich/Documents/R/GCH/Ch4PR.xlsx", rownames=FALSE, 
  header=TRUE, na="", sheet="Sheet1", stringsAsFactors=TRUE)
summary(DT)
with(DT, tapply(Data, Sex, median, na.rm=TRUE))
wilcox.test(Data ~ Sex, alternative="two.sided", data=DT)
with(DT, tapply(Data, Sex, median, na.rm=TRUE))
wilcox.test(Data ~ Sex, alternative="greater", data=DT)
AnovaModel.1 <- lm(Data ~ Sex*Treat, data=DT, contrasts=list(Sex 
  ="contr.Sum", Treat ="contr.Sum"))
Anova(AnovaModel.1)
with(DT, (tapply(Data, list(Sex, Treat), mean, na.rm=TRUE))) # means
with(DT, (tapply(Data, list(Sex, Treat), sd, na.rm=TRUE))) # std. deviations
xtabs(~ Sex + Treat, data=DT) # counts
GLM.2 <- glm(Data ~ Sex:Treat -1 + Sex *Treat, family=poisson(sqrt), data=DT)
summary(GLM.2)
GLM.3 <- glm(Data ~ Treat -1 + Treat:Sex, family=poisson(sqrt), data=DT)
summary(GLM.3)
outlierTest(GLM.3)
vif(GLM.3)
round(cov2cor(vcov(GLM.3)), 3) # Correlations of parameter estimates
plot(allEffects(GLM.3))

