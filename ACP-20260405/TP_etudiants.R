
## Jeu de données notes

notes=read.table("notes_ACP.txt")

# centrer à la main :
p=4; n=9
X= matrix(NA, ncol=p, nrow = n)
for (j in 1:p)
{ X[,j]=(notes[,j] - mean(notes[,j])) /  (sd(notes[,j]) * sqrt((n-1)/n)) }


# Représentation des individus dans le premier plan principal
F12 =   X %*% vecteurs_propres[,1:2]
colnames(F12) =   paste("Dim", 1:2)
plot(F12,xlab='Dim1',ylab='Dim2', xlim=c(-4,4), ylim=c(-2,2), type="n")
text(F12,labels=row.names(notes),cex=1.5)   
title(main="représentation des ndividus")
abline(h=0)
abline(v=0)


# Représentation des variables
cercle_correlation=cor(X,F12)
a=seq(0,2* pi,length=100)
plot(cos(a), sin(a), type='l',lty=3,xlab='Dim 1', ylab='Dim
2',main="Cercle des corrélations" )
arrows(0,0,cercle_correlation[,1],cercle_correlation[,2],col=2)
text(cercle_correlation,labels=colnames(notes))




