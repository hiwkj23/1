cc<- read.csv("cc.csv",sep=",",header = T)
cc_copy<-cc
write.csv(traincp, file = "train.csv", row.names = F)
write.csv(testcp, file = "test.csv", row.names = F)
train<- read.csv("train.csv",sep=",",header = T)
traincp<-train
train$group <- "train"
test<- read.csv("test.csv",sep=",",header = T)
library(mice)
library(autoReg)
library(rms)
library(caret)
library(pROC)
library(rmda)
library(dplyr)
library(rrtable)
library("compareGroups")#基线图
library(autoReg)
library(tidyverse)
library(moonBook)
library(survival)
                                              
library(caret)
dataset<-cc
# 划分数据集为训练集和测试集
set.seed(2024)
trainIndex <- createDataPartition(dataset$Liver.metastases, p = 0.7, list = FALSE)
train <- dataset[trainIndex, ]
test <- dataset[-trainIndex, ]
nrow(train)
nrow(test)
train
train$group <- "train"
test$group <- "test"
total <- rbind(train,test)

traincp<-train
testcp<-test
tt<-total

train<-traincp
test<-testcp



#选取T分期为1的
outcp<-out
out<-outcp
out<-as.data.frame(out)
train12<-subset(traincp,traincp$Gender==1 )
train34<-subset(traincp,traincp$Gender==0 )

test12<-subset(testcp,testcp$Gender==1 )
test34<-subset(testcp,testcp$Gender==0 )

out12<-subset(outcp,traincp$Gender==1 )
out34<-subset(outcp,traincp$Gender==0 )

train12$Liver.metastases <-factor(train12$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
train12$Gender<-factor(train12$Gender,levels = c(0,1),labels=c("Female","Male"))
train12$Location<-factor(train12$Location,levels = c(0,1),labels=c("Left","Right"))
train12$Tumor.embolus <-factor(train12$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
train12$T.stage<-factor(train12$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
train12$N.stage <-factor(train12$N.stage ,levels = c(0,1),labels=c("N0","N1"))
train12$Differentiation<-factor(train12$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

train34$Liver.metastases <-factor(train34$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
train34$Gender<-factor(train34$Gender,levels = c(0,1),labels=c("Female","Male"))
train34$Location<-factor(train34$Location,levels = c(0,1),labels=c("Left","Right"))
train34$Tumor.embolus <-factor(train34$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
train34$T.stage<-factor(train34$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
train34$N.stage <-factor(train34$N.stage ,levels = c(0,1),labels=c("N0","N1"))
train34$Differentiation<-factor(train34$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

test12$Liver.metastases <-factor(test12$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
test12$Gender<-factor(test12$Gender,levels = c(0,1),labels=c("Female","Male"))
test12$Location<-factor(test12$Location,levels = c(0,1),labels=c("Left","Right"))
test12$Tumor.embolus <-factor(test12$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
test12$T.stage<-factor(test12$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
test12$N.stage <-factor(test12$N.stage ,levels = c(0,1),labels=c("N0","N1"))
test12$Differentiation<-factor(test12$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

test34$Liver.metastases <-factor(test34$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
test34$Gender<-factor(test34$Gender,levels = c(0,1),labels=c("Female","Male"))
test34$Location<-factor(test34$Location,levels = c(0,1),labels=c("Left","Right"))
test34$Tumor.embolus <-factor(test34$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
test34$T.stage<-factor(test34$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
test34$N.stage <-factor(test34$N.stage ,levels = c(0,1),labels=c("N0","N1"))
test34$Differentiation<-factor(test34$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

str(tt)
str(total)
tt<-total
tt$Liver.metastases <-factor(tt$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
tt$Gender<-factor(tt$Gender,levels = c(0,1),labels=c("Female","Male"))
tt$Location<-factor(tt$Location,levels = c(0,1),labels=c("Left","Right"))
tt$Tumor.embolus <-factor(tt$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
tt$T.stage<-factor(tt$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
tt$N.stage <-factor(tt$N.stage ,levels = c(0,1),labels=c("N0","N1"))
tt$Differentiation<-factor(tt$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

str(out)


totalplus<-rbind(tt,out)

library("compareGroups")#基线图
  base_tab1 <- descrTable(group ~ .,data = tt,method = c(Liver.metastases=NA,Gender=NA,Age = NA, BMI=NA,Location=NA,Tumor.embolus=NA,Size=NA,T.stage=NA,N.stage=NA,Differentiation=NA,Wbc=NA,Rbc=NA,Hb=NA,Plt=NA,N=NA,L=NA,Rdw =NA,Ca199 =NA,Cea=NA,Afp=NA,Ca125=NA,Alb=NA,Alt=NA,AST=NA,ChE=NA,D2=NA))
print(base_tab1)
export2csv(base_tab1,file = "tab.csv")                    

testcp<-test
traincp<-train

tt$Transfer <-factor(tt$Transfer,levels = c(0,1),labels=c("No","Yes"))
tt$Gender<-factor(tt$Gender,levels = c(0,1),labels=c("Female","Male"))
tt$Location<-factor(tt$Location,levels = c(0,1),labels=c("Left","Right"))
tt$Tumor.embolus <-factor(tt$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
tt$T.stage<-factor(tt$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
tt$N.stage <-factor(tt$N.stage ,levels = c(0,1),labels=c("N0","N1"))
tt$Differentiation<-factor(tt$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))


base_tab <- descrTable(transfer ~ .-group ,data = test,method = c(transfer=NA,gender=NA,age = NA, BMI=NA,location=NA,nerve=NA,size=NA,Tnm=NA,tNm=NA,degree=NA,wbc=NA,rbc=NA,hb=NA,plt=NA,N=NA,L=NA,fl=NA,ca199=NA,cea=NA,afp=NA,ca125=NA,Alb=NA,alt=NA,ast=NA,ChE=NA,D2=NA))
print(base_tab)


str(train)
train$Liver.metastases <-factor(train$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
train$Gender<-factor(train$Gender,levels = c(0,1),labels=c("Female","Male"))
train$Location<-factor(train$Location,levels = c(0,1),labels=c("Left","Right"))
train$Tumor.embolus <-factor(train$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
train$T.stage<-factor(train$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
train$N.stage <-factor(train$N.stage ,levels = c(0,1),labels=c("N0","N1"))
train$Differentiation<-factor(train$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))
base_tab <- descrTable(Liver.metastases ~ .-group,data = train,method = c(Gender=NA,Age = NA, BMI=NA,Location=NA,Tumor.embolus=NA,Size=NA,T.stage=NA,N.stage=NA,Differentiation=NA,Wbc=NA,Rbc=NA,Hb=NA,Plt=NA,N=NA,L=NA,Rdw =NA,Ca199 =NA,Cea=NA,Afp=NA,Ca125=NA,Alb=NA,Alt=NA,Ast=NA,ChE=NA,D2=NA))
print(base_tab)
export2csv(base_tab,file = "tab3.csv")  

test$Liver.metastases <-factor(test$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
test$Gender<-factor(test$Gender,levels = c(0,1),labels=c("Female","Male"))
test$Location<-factor(test$Location,levels = c(0,1),labels=c("Left","Right"))
test$Tumor.embolus <-factor(test$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
test$T.stage<-factor(test$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
test$N.stage <-factor(test$N.stage ,levels = c(0,1),labels=c("N0","N1"))
test$Differentiation<-factor(test$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))
base_tab <- descrTable(Liver.metastases ~ .-group,data = test,method = c(Gender=NA,Age = NA, BMI=NA,Location=NA,Tumor.embolus=NA,Size=NA,T.stage=NA,N.stage=NA,Differentiation=NA,Wbc=NA,Rbc=NA,Hb=NA,Plt=NA,N=NA,L=NA,Rdw =NA,Ca199 =NA,Cea=NA,Afp=NA,Ca125=NA,Alb=NA,Alt=NA,Ast=NA,ChE=NA,D2=NA))
print(base_tab)
export2csv(base_tab,file = "tab4.csv") 

out<-as.data.frame(out)
str(out)
out$Liver.metastases <-factor(out$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
out$Gender<-factor(out$Gender,levels = c(0,1),labels=c("Female","Male"))
out$Tumor.embolus <-factor(out$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
out$T.stage<-factor(out$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
out$N.stage <-factor(out$N.stage ,levels = c(0,1),labels=c("N0","N1"))
out$Differentiation<-factor(out$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

out12$Liver.metastases <-factor(out12$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
out12$Gender<-factor(out12$Gender,levels = c(0,1),labels=c("Female","Male"))
out12$Tumor.embolus <-factor(out12$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
out12$T.stage<-factor(out12$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
out12$N.stage <-factor(out12$N.stage ,levels = c(0,1),labels=c("N0","N1"))
out12$Differentiation<-factor(out12$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

out34$Liver.metastases <-factor(out34$Liver.metastases,levels = c(0,1),labels=c("No","Yes"))
out34$Gender<-factor(out34$Gender,levels = c(0,1),labels=c("Female","Male"))
out34$Tumor.embolus <-factor(out34$Tumor.embolus,levels = c(0,1),labels=c("No","Yes"))
out34$T.stage<-factor(out34$T.stage,levels = c(1,2),labels=c("T1-2","T3-4"))
out34$N.stage <-factor(out34$N.stage ,levels = c(0,1),labels=c("N0","N1"))
out34$Differentiation<-factor(out34$Differentiation,levels=c(1,2),labels=c("G1-2","G3-4"))

base_tab <- descrTable(Liver.metastases ~  .,data =out,method = c(Liver.metastases=NA,Gender=NA,Age = NA, Tumor.embolus=NA,Size =NA,T.stage=NA, N.stage =NA,Differentiation=NA,Rdw=NA,Ast=NA))
print(base_tab)
export2csv(base_tab,file = "outtable.csv") 





#分层
tab<-descrTable( Transfer ~ .-group,data = tt,method = c(Gender=NA,Age = NA, BMI=NA,Location=NA,Tumor.embolus=NA,Size=NA,T.stage=NA,N.stage=NA,Differentiation=NA,Wbc=NA,Rbc=NA,Hb=NA,Plt=NA,N=NA,L=NA,Rdw =NA,Ca199 =NA,Cea=NA,Afp=NA,Ca125=NA,Alb=NA,Alt=NA,Ast=NA,ChE=NA,D2=NA))
be<-strataTable(tab, "group")
be


str(train)
library(autoReg)
glm1 <- glm(Liver.metastases~Gender+Age+BMI+Location+Tumor.embolus+Size+T.stage+N.stage+Differentiation+Wbc+Rbc+Hb+Plt+N+L+Rdw+Ca199+Cea+Afp+Ca125+Alb+Alt+Ast+ChE+D2, data=train, family="binomial")
autoReg(glm1, uni=T, final=F,threshold=0.05) %>% 
  myft()
table2pptx(auto)

install.packages("rrtable") #导出表格
library(rrtable)
table2docx(auto) #导入到word
table2pptx(auto)  #导出到ppt，可编辑数据
modelPlot(glm1,change.pointsize = T)

glmT <- glm(Liver.metastases~Age+Tumor.embolus+Size+T.stage+N.stage+Differentiation+Rdw+Ca125+Ast+Alt, data=train, family="binomial")
modelPlot(glmT,change.pointsize = T)
summary(glmT)
p1=modelPlot(glmT)
rrtable::plot2pptx(print(p1))
vif(glmT)

#相关性分析
library(corrgram)
xgx<- read.csv("相关性分析.csv",sep=",",header = T)
xgxcp<-xgx
xgx<-xgxcp
corrgram(xgx[,c(2:9)],upper.panel = panel.cor)
str(vif)
library(ggplot2)
vif<-as.data.frame(VIF)

library(gridExtra)

ggplot(vif,aes(reorder(characteristics,VIF),VIF))+
  geom_col(aes(fill=VIF))+
  coord_flip()
ggplot()+geom_bar(data=vif,aes(x=characteristics,y=VIF,fill="VIF"),stat="identity")+
  geom_bar(stat="identity",position = "dodge",
           data=vif,aes(x=characteristics,y=Tolerance,fill="Tolerance"))+coord_flip() 

ggplot(vif,aes(reorder(characteristics,VIF),VIF))+geom_col(aes(fill=VIF))+coord_flip()+ggplot(vif,aes(reorder(characteristics,Tolerance),Tolerance))+geom_col(aes(fill=Tolerance))+coord_flip() 

ggplot()+geom_col(data=vif,aes(characteristics,VIF,fill="VIF"))+
  geom_col(position = "dodge",
           data=vif,aes(characteristics,y=Tolerance,fill="Tolerance"))+coord_flip() 

ggplot(vif,aes(characteristics,Tolerance))+
  geom_col(aes(fill=Tolerance))+
  coord_flip()  

combined_plot <- arrangeGrob(p1, p2, ncol=1)

# 显示合并后的柱状图
ggdraw() + drawPlot(combined_plot)
  
ggplot(vif,aes(characteristics,Tolerance))+
  geom_col(aes(fill=Tolerance))+
  coord_flip()


###################################
glmTT <- glm(Liver.metastases~Age +Tumor.embolus +Size+T.stage +N.stage +Differentiation+Rdw+Ast, data=train, family="binomial")
autoReg(glmTT) %>% 
myft()
vif(glmTT)

glmTest <- glm(Liver.metastases~Age +Tumor.embolus +Size+T.stage +N.stage +Differentiation+Rdw+Ast, data=test, family="binomial")

modelPlot(glmTT,change.pointsize = T)

glmout <- glm(Liver.metastases~Age +Tumor.embolus +Size+T.stage +N.stage +Differentiation+Rdw+Ast, data=out, family="binomial")

modelPlot(glmTT,change.pointsize = T)

summary(glmout)


glmTTT <- glm(transfer~age+nerve+size+Tnm+tNm+L+cea+ca125+ast+ChE, data=train, family="binomial")
autoReg(glmTTT) %>% 
  myft()
modelPlot(glmTTT,change.pointsize = T)


library("ResourceSelection")
train$Liver.metastases <- as.numeric(train$Liver.metastases)-1
test$Liver.metastases <- as.numeric(test$Liver.metastases)-1
train$Pred_int<-predict(glmTT,newdata = train, type = "response")
test$Pred_int<-predict(glmTT,newdata = test, type = "response")
out$Pred_int<-predict(glmTT,newdata = out, type = "response")



hoslem.test(train$Liver.metastases,train$Pred_int, g=10)
hoslem.test(test$Liver.metastases,test$Pred_int, g=10)
hoslem.test(out$Liver.metastases,out$Pred_int, g=10)

library(rms)
d <- datadist(train)
options(datadist="d")
fit1 <- lrm(Liver.metastases~Age +Tumor.embolus +Size+T.stage +N.stage +Differentiation+Rdw+Ast, data = train,x=TRUE,y=TRUE)
fit1


summary(fit1)
vif(fit1)
cor(traincp)
library(corrplot)
corrplot(traincp,method="number")
traincpp<-traincp
traincp$group<-NULL
nomogram <- nomogram(fit1, maxscale=100, fun = function(x)1/(1+exp(-x)),funlabel="Risk of Event",conf.int=F,lp=F,fun.at = c(0.1,0.2,0.3,0.4,0.5,0.6,0.7,0.8,0.9,0.99)) # 逻辑回归计算公式
plot(nomogram)# 绘制列线图

#更有颜值的列线图
install.packages("regplot")
  library(regplot)
  regplot(fit1, plots=c("density","boxes") ,observation=F,points=TRUE,rank = "range", droplines=TRUE,title = "Diagnostic Nomogram of CRLM")



str(train)
install.packages("DynNom") #动态nomo图
library(DynNom)
DynNom(glmTT,train)
DNbuilder(glmTT)
library(rsconnect)

#lasso回归
library(glmnet)
str(traincp)
y<- as.matrix(train[,1])
x<-as.matrix(train[,2:26])
library(glmnet)
y<- as.matrix(traincp[,1])
x<-as.matrix(traincp[,2:26])
colMeans(x)
apply(x,2,sd)
x = scale(x,center = T,scale = T)
lasso1<-glmnet(x,y,family = "binomial",intercept=F,alpha = 1)
print(lasso1)
plot(lasso1,xvar="lambda",label=F)

mod_cv <- cv.glmnet(x,y,family="binomial",alpha=1,nfolds = 10,type.measure = "mse")
plot(mod_cv)

print(paste(mod_cv$lambda.1se,
            log(mod_cv$lambda.1se)))


best_lambda <- mod_cv$lambda.min
best_model <- glmnet(x, y, alpha = 1, lambda = best_lambda)
coef(best_model)


train$Liver.metastases <- as.numeric(train$Liver.metastases)+1

train_pred <- predict(fit1,# 训练集预测
                      newdata=train,
                      type = "fitted")
test_pred <- predict(fit1, # 测试集预测
                     newdata=test,
                     type = "fitted")
out_pred <- predict(fit1, # 测试集预测
                     newdata=out,
                     type = "fitted")
out12_pred <- predict(fit1, # 测试集预测
                    newdata=out12,
                    type = "fitted")
out34_pred <- predict(fit1, # 测试集预测
                    newdata=out34,
                    type = "fitted")
train12_pred <- predict(fit1,
                      newdata=train12,
                      type = "fitted")
train34_pred <- predict(fit1,
                      newdata=train34,
                      type = "fitted")
test12_pred <- predict(fit1,
                        newdata=test12,
                        type = "fitted")
test34_pred <- predict(fit1,
                        newdata=test34,
                        type = "fitted")

str(train)
#计算AUC并向图中添加AUC
text(0.8,0.15, labels = 'AUC:0.7314',font = 1) 
#0.8,0.15：设置添加的文本位置，0.8代表X轴位置，0.15代表Y轴位置
#labels = 'AUC:0.7314'：设置添加的文本内容
#font = 1：设置字体类型（正常，粗体，斜体，粗斜体）

#设置标题
title(main = "单指标")

train_sub<-subset(train,train$Tnm==1 ) #选取T=1的患者数据
str(train)
train_roc <- roc (train$Liver.metastases,train_pred,ci=T)
test_roc <- roc (test$Liver.metastases,test_pred,ci=T)
out_roc <- roc (out$Liver.metastases,out_pred,ci=T)
out12_roc <- roc (out12$Liver.metastases,out12_pred,ci=T)
out34_roc <- roc (out34$Liver.metastases,out34_pred,ci=T)
train_sub_roc<-roc (train_sub$Liver.metastases,train_sub_pred)
train12_roc <- roc (train12$Liver.metastases,train12_pred,ci=T)
train34_roc <- roc (train34$Liver.metastases,train34_pred,ci=T)
test12_roc <- roc (test12$Liver.metastases,test12_pred,ci=T)
test34_roc <- roc (test34$Liver.metastases,test34_pred,ci=T)
# 计算AUC及95%CI
auc(train_roc)# AUC
ci(train_roc) #AUC95%CI
trainbot<-print(paste0("AUC at All: ",sprintf("%0.3f",train_roc$ci)[2],
             " (",sprintf("%0.3f",train_roc$ci)[1]," - ",
             sprintf("%0.3f",train_roc$ci)[3],")"),quote=F)
male<-print(paste0("AUC at male: ",sprintf("%0.3f",train12_roc$ci)[2],
                       " (",sprintf("%0.3f",train12_roc$ci)[1]," - ",
                       sprintf("%0.3f",train12_roc$ci)[3],")"),quote=F)
female<-print(paste0("AUC at female: ",sprintf("%0.3f",train34_roc$ci)[2],
                   " (",sprintf("%0.3f",train34_roc$ci)[1]," - ",
                   sprintf("%0.3f",train34_roc$ci)[3],")"),quote=F)

plot(train_roc,col="DodgerBlue",print.auc=F,print.thres=F,legacy.axes=T,lty=1,lwd=2)
plot(train12_roc,add=T,col="LightSeaGreen",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
plot(train34_roc,add=T,col="DarkOrange",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
legend("bottomright",c(trainbot,male,female),col=c("DodgerBlue","LightSeaGreen","DarkOrange"),lty=1,lwd=2,
       bty="n")

testbot<-print(paste0("AUC at All: ",sprintf("%0.3f",test_roc$ci)[2],
                       " (",sprintf("%0.3f",test_roc$ci)[1]," - ",
                       sprintf("%0.3f",train_roc$ci)[3],")"),quote=F)
male<-print(paste0("AUC at male: ",sprintf("%0.3f",test12_roc$ci)[2],
                   " (",sprintf("%0.3f",test12_roc$ci)[1]," - ",
                   sprintf("%0.3f",test12_roc$ci)[3],")"),quote=F)
female<-print(paste0("AUC at female: ",sprintf("%0.3f",test34_roc$ci)[2],
                     " (",sprintf("%0.3f",test34_roc$ci)[1]," - ",
                     sprintf("%0.3f",test34_roc$ci)[3],")"),quote=F)
plot(test_roc,col="DodgerBlue",print.auc=F,print.thres=F,legacy.axes=T,lty=1,lwd=2)
plot(test12_roc,add=T,col="LightSeaGreen",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
plot(test34_roc,add=T,col="DarkOrange",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
legend("bottomright",c(testbot,male,female),col=c("DodgerBlue","LightSeaGreen","DarkOrange"),lty=1,lwd=2,
       bty="n")





outbot<-print(paste0("AUC at All: ",sprintf("%0.3f",out_roc$ci)[2],
                      " (",sprintf("%0.3f",out_roc$ci)[1]," - ",
                      sprintf("%0.3f",out_roc$ci)[3],")"),quote=F)
male<-print(paste0("AUC at male: ",sprintf("%0.3f",out12_roc$ci)[2],
                   " (",sprintf("%0.3f",out12_roc$ci)[1]," - ",
                   sprintf("%0.3f",out12_roc$ci)[3],")"),quote=F)
female<-print(paste0("AUC at female: ",sprintf("%0.3f",out34_roc$ci)[2],
                     " (",sprintf("%0.3f",out34_roc$ci)[1]," - ",
                     sprintf("%0.3f",out34_roc$ci)[3],")"),quote=F)
plot(out_roc,col="DodgerBlue",print.auc=F,print.thres=F,legacy.axes=T,lty=1,lwd=2)
plot(out12_roc,add=T,col="LightSeaGreen",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
plot(out34_roc,add=T,col="DarkOrange",print.auc=F,print.thres=F,lty=1,legacy.axes=T,lwd=2)
legend("bottomright",c(outbot,male,female),col=c("DodgerBlue","LightSeaGreen","DarkOrange"),lty=1,lwd=2,
       bty="n")

plot(train_roc,
     print.auc=TRUE, #设置是否添加AUC值标签
     auc.polygon=T, #设置是否添加AUC值面积多边形
     grid=c(0.1, 0.2), #设置是否添加网格线
     grid.col=c("green","red"), ##设置网格线颜色
     col="red",#设置ROC曲线颜色
     max.auc.polygon=TRUE, #设置是否添加最大AUC值面积多边形
     legacy.axes=T, #x轴格式更改
     auc.polygon.col="skyblue", #设置AUC值面积多边形的填充色
     print.thres=T, #是否添加截点和95%CI，
     print.thres.col="black",#设置阈值的颜色
     main="ROC curve of train")#图的主标题

test_roc <- roc (test$transfer,test_pred)
plot(test_roc,
     print.auc=TRUE, #设置是否添加AUC值标签
     auc.polygon=T, #设置是否添加AUC值面积多边形
     grid=c(0.1, 0.2), #设置是否添加网格线
     grid.col=c("green","red"), ##设置网格线颜色
     col="red",#设置ROC曲线颜色
     max.auc.polygon=TRUE, #设置是否添加最大AUC值面积多边形
     legacy.axes=T, #x轴格式更改
     auc.polygon.col="skyblue", #设置AUC值面积多边形的填充色
     print.thres=T, #是否添加截点和95%CI，
     print.thres.col="black",#设置阈值的颜色
     main="ROC curve of test")#图的主标题 

out_roc <- roc (out$transfer,out_pred)
plot(out_roc,
     print.auc=TRUE, #设置是否添加AUC值标签
     auc.polygon=T, #设置是否添加AUC值面积多边形
     grid=c(0.1, 0.2), #设置是否添加网格线
     grid.col=c("green","red"), ##设置网格线颜色
     col="red",#设置ROC曲线颜色
     max.auc.polygon=TRUE, #设置是否添加最大AUC值面积多边形
     legacy.axes=T, #x轴格式更改
     auc.polygon.col="skyblue", #设置AUC值面积多边形的填充色
     print.thres=T, #是否添加截点和95%CI，
     print.thres.col="black",#设置阈值的颜色
     main="ROC curve of External validation group")#图的主标题 

#训练集校准曲线
train_cal  <- calibrate(fit1,method = "boot",B=1000,data=train)
plot(train_cal,xlim=c(0,1.0),ylim=c(0,1.0))
library(rms)
train_pred <- predict(fit1,# 训练集预测
                      newdata=train,
                      type = "fitted")
plot(train_cal,xlab="Predicted Probability",ylab="Observed Probability",legend=FALSE)
lines(train_cal[,c("predy","calibrated.orig")],type="l",lwd=2,pch=20,col="green")
lines(train_cal[,c("predy","calibrated.corrected")],type="l",lwd=3,pch=20,col="blue")
abline(0,1,lwd=2,pch=20,col="red")#绘制对角线
legend("bottomright",c("Apparent","Bias-corrected","Ideal"),col=c("green","blue","red"),lty=1,lwd=2,bty = "n",cex=0.8)

plot(test_cal,xlab="Predicted Probability",ylab="Observed Probability",legend=FALSE)
lines(test_cal[,c("predy","calibrated.orig")],type="l",lwd=2,pch=20,col="green")
lines(test_cal[,c("predy","calibrated.corrected")],type="l",lwd=3,pch=20,col="blue")
abline(0,1,lwd=2,pch=20,col="red")#绘制对角线
legend("bottomright",c("Apparent","Bias-corrected","Ideal"),col=c("green","blue","red"),lty=1,lwd=2,bty = "n",cex=0.8)




if(!require("ResourceSelection")) install.packages("ResourceSelection")
if(!require("rms")) install.packages("rms")
library("ResourceSelection")
library("rms")
#HL检验，即模型拟合度优度检验
out$pred <- out_pred
hoslem.test(train$transfer,train$pred, g=10)
hoslem.test(out$Liver.metastases,out$pred, g=10)
#测试集校准曲线
install.packages("rms")
library(rms)
test_fit <- lrm(Liver.metastases~test_pred,
                data = test,
                x=TRUE,y=TRUE)
test_cal <- calibrate(test_fit,
                      data=test,
                      B=1000)
plot(test_cal,xlab="Predicted Probability",ylab="Observed Probability",legend=FALSE)
lines(test_cal[,c("predy","calibrated.orig")],type="l",lwd=2,pch=20,col="green")
lines(test_cal[,c("predy","calibrated.corrected")],type="l",lwd=3,pch=20,col="blue")
abline(0,1,lwd=2,pch=20,col="red")#绘制对角线
legend("bottomright",c("Apparent","Bias-corrected","Ideal"),col=c("green","blue","red"),lty=1,lwd=2,bty = "n",cex=0.8)

out_fit <- lrm(Liver.metastases~out_pred,
                data = out,
                x=TRUE,y=TRUE)
out_cal <- calibrate(out_fit,
                      data=out,
                      B=1000)
plot(out_cal,xlab="Predicted Probability",ylab="Observed Probability",legend=FALSE)
lines(out_cal[,c("predy","calibrated.orig")],type="l",lwd=2,pch=20,col="green")
lines(out_cal[,c("predy","calibrated.corrected")],type="l",lwd=3,pch=20,col="blue")
abline(0,1,lwd=2,pch=20,col="red")#绘制对角线
legend("bottomright",c("Apparent","Bias-corrected","Ideal"),col=c("green","blue","red"),lty=1,lwd=2,bty = "n",cex=0.8)


#训练集上的DCA曲线
train$pred <- train_pred
train$Liver.metastases <- as.numeric(train$Liver.metastases)-1
library(rmda)
train_dc <- decision_curve(Liver.metastases~pred,
                           data = train)
plot_decision_curve(train_dc,
                    curve.names = "Model",
                    confidence.intervals = FALSE)




#绘制临床影响曲线
library(rmda)
plot_clinical_impact(train_dc,
                     confidence.intervals = FALSE)

#测试集中的DCA曲线

test$pred <- test_pred

test$transfer <- as.numeric(test$transfer)-1
test_dc <- decision_curve(Liver.metastases~pred,
                          data = test)
plot_decision_curve(test_dc,
                    curve.names = "Model",
                    confidence.intervals = FALSE)

plot_clinical_impact(test_dc,
                     confidence.intervals = FALSE)

#外部测试集中的DCA曲线

out$pred <- out_pred
out_dc <- decision_curve(Liver.metastases~pred,
                          data = out)
plot_decision_curve(out_dc,
                    curve.names = "Model",
                    confidence.intervals = FALSE)

plot_clinical_impact(out_dc,
                     confidence.intervals = FALSE)
     