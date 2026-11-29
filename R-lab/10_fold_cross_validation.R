set.seed(42)
#Perform reproducible 10 fold cross validation
cv_ridge<-cv.glmnet(x,y,aplha=0,nfolds = 10)

#Plot cross validation error
plot(cv_ridge)

#Display the selected lambda values
cv_ridge$lambda.min
cv_ridge$lambda.1se

#Extract coefficients at each selected lambda
coef(cv_ridge,s="lambda.min")
coef(cv_ridge,s="lambda.1se")
#generate fitted values for the same observations
pred_min<-predict(cv_ridge, newx=x,s="lambda.min")
pred_1se<-predict(cv_ridge, newx=x,s="lambda.1se")

head(pred_min)
head(pred_1se)


lasso_model<-glmnet(x,y,alpha=1)
cv_lasso<-cv.glmnet(x,y,alpha=1)
best_lambda_lasso <- cv_lasso$lambda.min

#Get the coefficients at the best lambda
lasso_coefs <-coef(lasso_model, s=best_lambda_lasso)

#Extract the names of predictors with non zero coefficents
selected_predictors<-rownames(lasso_coefs)[which(lasso_coefs!=0)]
selected_predictors<-selected_predictors[-1]#Remove intercept
print(selected_predictors)
reduced_data<-d[, selected_predictors,drop= FALSE]
reduced_data$sbp<-d$sbp
print(reduced_data)
