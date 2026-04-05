
donnees = read.table("DataLubischew.txt")



## AFD :
library(MASS)
res=lda(Species ~., data=donnees)
res


# graphe des individus dans le premier plan discriminant :
plot(res)

## cercle des corrélations (on n'a plus FactomineR), il faut le recoder : 
#- on calcule les variables discriminantes (équivalent acp : composantes principales ie coordonnées des individus sur chaque axe discriminant). On les obtient avec la fonction predict (voir la suite de l'exo pour l'utilisation de cette fonction)
#- puis on calcule les corrélations entre ces nouvelles variables discriminantes et les anciennes variables.
#- puis on trace le cercle de corrélation.
#Le code est similaire à celui vu en ACP sur le fichier "notes" lorsqu'on a fait l'ACP à la main. 

F12 = predict(res, prior=rep(1/3,3))$x
cercle_correlation=cor(donnees[,1:6],F12)
a=seq(0,2* pi,length=100)
plot(cos(a), sin(a), type='l',lty=3,xlab='Dim 1', ylab='Dim 2',main="Cercle des corrélations" )
arrows(0,0,cercle_correlation[,1],cercle_correlation[,2],col=2)
text(cercle_correlation,labels=colnames(donnees[,1:6]))

#prediction
newdata= data.frame(M1=175,M2=125,M3=51,M4=140,M5=14,M6=104)

K=nlevels(Species)
pred.afd = predict(res, newdata, prior=rep(1,K)/K)  # on precise prior=rep(1,K)/K pour demander à classer le nouvel individu selon la régle géométrique. Sinon, pas défaut, classe un individi selon la règle du MAP.


# classe prédite pour le nouvel individu : 
pred.afd$class

# ses coordonnées sur les axes discriminants : 
pred.afd$x

#on peut donc représenter ce nouvel individu sur le permier plan discriminant : 
plot(res)
points(pred.afd$x, pch=3, col="red")

