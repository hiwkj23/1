install.packages('glmnet')
library(glmnet)



str(aa_copy)
y<- as.matrix(aa_copy[,1])
x<-as.matrix(aa_copy[,2:47])
# lasso回归必须纳入矩阵

colMeans(x)
apply(x,2,sd)

x = scale(x,center = T,scale = T)


lasso1<-glmnet(x,y,family = "binomial",intercept=F,alpha = 1)


print(lasso1)
plot(lasso1,xvar="lambda",label=F)

mod_cv <- cv.glmnet(x,y,family="binomial",alpha=1,nfolds = 10,type.measure = "mse")
plot(mod_cv)

print(paste(mod_cv$lambda.min,
            log(mod_cv$lambda.min)))
print(paste(mod_cv$lambda.1se,
            log(mod_cv$lambda.1se)))

best_lambda <- mod_cv$lambda.min
best_lambda

print(paste(mod_cv$lambda.min,
              +             log(mod_cv$lambda.min)))

print(paste(mod_cv$lambda.1se,
            +             log(mod_cv$lambda.1se)))

best_model <- glmnet(x, y, alpha = 1, lambda = best_lambda)
coef(best_model)


predict(best_model, s = best_lambda, newx = new)


total<-totalcp
total$gender<-NULL
total$BMI<-NULL
total$location<-NULL
total$wbc<-NULL
total$rbc<-NULL
total$hb<-NULL
total$N<-NULL
total$L<-NULL
total$ca199<-NULL
total$cea<-NULL
total$afp<-NULL
total$ca125<-NULL
total$D2<-NULL
totalF <- rbind(total,out) 
str(total)
str(out)
out<-as.data.frame(out)



out$nerve <-factor(out$nerve,levels = c(0,1),labels=c("未转移","转移"))
out$Tnm<-factor(out$Tnm)
out$tNm<-factor(out$tNm)
out$degree<-factor(out$degree,levels=c(1,2),labels=c("中低分化","高分化"))


train_sub<-subset(train,train$Tnm==1 )
