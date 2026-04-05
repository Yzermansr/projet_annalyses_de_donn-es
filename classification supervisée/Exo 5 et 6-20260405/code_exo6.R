


###############################################################################################
## EXO 6 : jeu déséquilibré
###############################################################################################

# Les données
library(ISLR)
data=Default
head(data)
str(data)
attach(data)
table(default)



# question 3
library(randomForest)
fit_RF <- randomForest(...)
fit_RF
plot(fit_RF)

Représentation de l’erreur Out of Bag : Les données non utilisées dans les échantillons boostrap sont utilisées pour estimer l’erreur de classification. En noire, erreur de classification totale, en rouge et verte les erreurs de classification pour les 2 classes : vert pour la class Yes et rouge pour la class No. Vérifier que l’erreur OOB pour la classe Yes est très élevée !







# question 4a. Réequilibrer le jeu d'apprentissage : 

library(DMwR)
#install.packages("DMwR_0.4.1.tar.gz", repos= NULL, type="source")
data.train.balanced <- SMOTE(default ~., data.train)
table(data.train.balanced$default)





