aa<- read.csv("mydata.csv",row.names = 1,sep=",",header = T)
str(aa)
library(VIM)
aggr(aa) #查看缺失值
aa$group<-NULL
aa$transfer<-factor(aa$transfer)
aa$gender<-factor(aa$gender)
aa$nerve<-factor(aa$nerve)
aa$cancer_embolus<-factor(aa$cancer_embolus)
aa$Tnm<-factor(aa$Tnm)
aa$tNm<-factor(aa$tNm)


if(!require("pROC",quietly = TRUE)){install.packages("pROC")}
if(!require("rmda",quietly = TRUE)){install.packages("rmda")}
if(!require("nomogramFormula",quietly = TRUE)){install.packages("nomogramFormula")}

library(VIM)#缺失值可视化
library(rms)#拟合模型
library(nomogramFormula)#计算列线图得分
library(pROC)#绘制ROC曲线，计算AUC和95%置信区间
library(rmda)#临床决策曲线和临床影响曲线

#数据备份
aa_copy<-aa

#打包数据
dd=datadist(aa)
option<-options(datadist="dd")

colnames(aa)
formula<-as.formula(transfer~age+nerve+cancer_embolus+LNR
                    +size+Tnm+degree+liver+wbc+rbc+hb+fl+cea+ca125+alt+ast+ALP+ChE)

model<-lrm(formula,data=aa_copy,x=TRUE,y=TRUE)
model

OR<- exp(model$coefficients)
OR

nomogram_1<-nomogram(model,fun=function(x)1/(1+exp(-x)),lp=F,fun.at=c(0.1,0.3,0.5,0.7,0.9),funlabel = "Risk")
plot(nomogram_1) #可视化

train_pred <- predict(model,
                      newdata=aa,
                      type = "fitted")

train_roc <- roc(aa$transfer,train_pred)
# 计算AUC及95%CI
auc(train_roc)# AUC
ci(train_roc) #AUC95%CI
# Area under the curve: 0.7851
# 95% CI: 0.7335-0.8368 (DeLong)
plot(train_roc)
