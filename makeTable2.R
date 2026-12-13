library(xtable)
library(ca)

data(smoke)

X <- smoke/sum(smoke)


column.masses <-  colSums(X)
row.masses    <-  rowSums(X)

Y <- cbind(X,row.masses)
Masses <- c(column.masses,1)
 
Z <- rbind(Y,Masses)
dimnames(Z)[[1]] <- c("Senior managers (SM)","Junior managers (JM)"
                      ,"Senior employees (SE)","Junior employees (JE)"
                      ,"Secretaries (SC)","Masses")

dimnames(Z)[[2]][5] <- "Average"

 ZZ <- xtable(Z,digits=3,cation="Marginal and conditional distributions f the smoke dataset, source...."
        ,label="SmokeTable2") 
 ZZZ <- print(ZZ,hline.after=c(-1,0,5,6))
 
