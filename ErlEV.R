library(tidyverse);library(mvtnorm)



A <- matrix(c(1.5,0.5,0.5,1),ncol=2)

 Y <- rmvnorm(2000,sigma=A)
X <- data.frame(Y)



EV <- eigen(A)

U <- EV$vect

e1 <- U %*% matrix(c(1,0))
e2 <- U %*% matrix(c(0,1))

t(U) %*% A %*% U    %>% round(3)


plot(X2~X1,data=X,asp=1,xlim=c(-2.5,2.5),ylim=c(-2.5,2.5))
abline(v=0,h=0)
arrows(0,0,e1[1],e1[2],col=2,lwd=3)
arrows(0,0,e2[1],e2[2],col=2,lwd=3)


 YY <- data.frame(Y %*% U)  
  
  names(YY)<- c("X1neu" ,"X2neu")
  
  
  plot(X2neu~X1neu,data=YY,asp=1,xlim=c(-2.5,2.5),ylim=c(-2.5,2.5))
  cor(YY)
  