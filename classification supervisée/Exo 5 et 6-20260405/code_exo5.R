


###############################################################################################
## EXO 5 : comparaison de méthodes
###############################################################################################

rm(list=ls())
load("Desbois_complet.rda")  
head(data)
Etudier la structure de data


# Création d'un échantillon train et d'un échantillon test
set.seed(1)
n <- nrow(data)
p <- ncol(data)-1
test.ratio <- .2 # ratio of test/train samples
n.test <- round(n*test.ratio)
n.test
tr <- sample(1:n,n.test)
data.test <- data[tr,]
data.train <- data[-tr,]



# LDA, QDA ----------------------------------------------------------------------------

## Modèle

## Prédiction

## Table de confusion : utiliser la fonction table pour comparer DIFF de l'échantillon test et ce qui vous avez prédit. 
### Accuracy : il n'y a pas de fonction prédéfinie, mais il suffit de compter le nombre de fois où on a bien prédit.



## courbe ROC  ; voici le code
Avec le package pROC : on represente la sensibilité en fonction de la spécificité (contrairement à ce qui est défini dans le cours ou c'est sensibilité en fonction de 1- spécificité) et l'axe des abscisses est gradué de 1 à 0.

library(pROC)
#proba a posteriori de succes (dans la deuxième colonne) : 
pred_lda <- predict(res_lda,newdata=data.test)$posterior[,2] 

ROC_lda <- roc(data.test$DIFF, pred_lda)
plot(ROC_lda, print.auc=TRUE,  print.auc.y = 0.5)
ROC_lda$auc


##  lda avec selection de modèle : 
library(klaR)
stepwise_lda=stepclass(DIFF~., data=data.train, method="lda", direction="backward")
stepwise_lda
res_stepwise_lda = lda(stepwise_lda$formula, data=data.train)




# CART ------------------------------------------------------------------------------
library(rpart)
library(rpart.plot)




## prédiction :

## Table confusion et accuracy :

## aire sous courbe ROC
pred_cart = predict(arbre.opt, data.test, type="prob")[,2] 
ROC_cart <- roc(data.test$DIFF, pred_cart)
ROC_cart$auc



# Random Forest --------------------------------------------------------------------------

library(randomForest)
fit_RF <- randomForest(DIFF~.,data.train)
fit_RF
plot(fit_RF)


## prédiction :

## Table confusion et accuracy :

## aire sous courbe ROC
pred_RF = predict(fit_RF, data.test, type="prob")[,2] 
ROC_RF <- roc(data.test$DIFF, pred_RF)
ROC_RF$auc




# AdaBoost --------------------------------------------------------------------------
library(gbm)
fit.adaboost=gbm(as.numeric(DIFF)-1 ~., data.train, distribution = "adaboost")
# au lieu de réouvrir le jeu de données, on utilise DIFF en tant que variable qualitative, mais on la transforme en variable quantitative prenant les valeurs 0 et 1.
# vous pouvez vérifier ce que fait :
  #  as.numeric(data.train$DIFF)
  #  as.numeric(data.train$DIFF) -1
fit.adaboost

### Calibrer B=n.tree par cross-validation : 
fit.adaboost=gbm(as.numeric(DIFF)-1 ~., data.train, distribution = "adaboost",cv.folds = 5, shrinkage = 0.01, n.trees=3000)
gbm.perf(fit.adaboost)
B.opt = gbm.perf(fit.adaboost, method="cv")

## prédiction : 
pred_adaboost = predict(fit.adaboost, newdata=data.test, type = "response", n.trees = B.opt)

## Table confusion et accuracy :

## aire sous courbe ROC
ROC_adaboost <- roc(data.test$DIFF, pred_adaboost)
ROC_adaboost$auc

# Regression logistique --------------------------------------------------------------

### Modèle
logit.train <- glm(DIFF ~ ., family = binomial , data=data.train)

# régression logistique Lasso
library(glmnet)
res_Lasso <- glmnet(as.matrix(data.train[,-1]),data.train$DIFF,family='binomial') 
plot(res_Lasso, xvar="norm", label = TRUE)  
   # en abscisse : norme 1 de theta
   # label=TRUE : label the curves with variable sequence numbers.
plot(res_Lasso, xvar = "lambda", sign.lambda = 1, label = TRUE) 
   # en abscisse : log(lambda)
sum(coef(res_Lasso, s=exp(?))!=0)


cvLasso <- cv.glmnet(as.matrix(data.train[,-1]),data.train$DIFF,family="binomial", type.measure = "class") 
plot(cvLasso, sign.lambda = 1)
cvLasso$lambda.min
coef(res_Lasso, s=cvLasso$lambda.min)

#prédiction
class_logit_lasso=predict(cvLasso, newx = as.matrix(data.test[,-1]), s = 'lambda.min', type = "class")

#Table de confusion et accuracy



#courbe ROC
pred_logit_lasso=predict(cvLasso, newx = as.matrix(data.test[,-1]), s = 'lambda.min', type = "response")
#pred_logit_lasso
ROC_logit_lasso = roc( data.test$DIFF, pred_logit_lasso)
ROC_logit_lasso$auc 


# Comparaison --------------------------------------------------------------
result=matrix(NA, ncol=6, nrow=2)
rownames(result)=c('accuracy', 'AUC')
colnames(result)=c('lda', 'qda', 'cart', 'RF', "adaboost", 'logit_lasso')
result[1,]= c(accuracy_lda, accuracy_qda, accuracy_cart, accuracy_RF,accuracy_adaboost, accuracy_logit_lasso)
result[2,]=c(ROC_lda$auc, ROC_qda$auc, ROC_cart$auc, ROC_RF$auc,  ROC_adaboost$auc, ROC_logit_lasso$auc)
result
apply(result,1, which.max )

plot(ROC_lda, xlim=c(1,0))
plot(ROC_qda, add=TRUE, col=2)
plot(ROC_cart, add=TRUE, col=3)
plot(ROC_RF, add=TRUE, col=4)
plot(ROC_adaboost, add=TRUE, col=5)
plot(ROC_logit_lasso, add=TRUE, col=6)
legend('bottom', col=1:5, paste(c('lda', 'qda', 'cart', 'RF', "ada", 'logit_lasso')),  lwd=1)





