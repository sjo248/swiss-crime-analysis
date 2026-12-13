library(tidyverse)
library(factoextra)
library(FactoMineR)
library(ggplot2)
library(ca)
library(gplots)
library(rgl)
source("make_Kont.R")

A <-read.csv("together.csv", sep= ",", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
sapply(A,is.numeric)
for (i in 6:16) A[,i] <- as.numeric(A[,i])
sapply(A,is.numeric)

## create one variable containing all years

B <- A %>% mutate(Total2009_2019 = X2009 + X2010 + X2011+ X2012+ X2013+ X2014+ X2015+ X2016+ X2017+X2018+ X2019)
B <- B[,c(1:5,17)] 
B <- B[, c(1, 3,4,5,6)]
## Create bigger age groups
C <- B %>% mutate(Age2 = case_when(Age.class %in% c("<10 years","10-14 years","15-17 years","18-19 years")~"lt20",
                                     Age.class %in% c("20-24 years", "25-29 years")~"20_29",
                                     Age.class %in% c("30-34 years", "35-39 years")~"30_39",
                                     Age.class %in% c("40-44 years", "45-49 years" )~"40_49",
                                     Age.class %in% c("50-54 years"  , "55-59 years" )~"50_59",
                                     Age.class %in% c("60-64 years", "65-69 years" , "70-79 years" , "80-89 years" , "90 years and +" )~"gt60"),
                    Group2 = case_when(Residence.status == "Total Swiss defendants"~"swi",
                                       Residence.status == "Total defendants belonging to the asylum population"~"asy",
                                       Residence.status == "Total defendants belonging to the foreign resident population"~"for",
                                       Residence.status == "Total other foreign defendants"~"for"),
                    Offence2 = case_when(Offence == "Total Title one: Life and Limb"~"T1",
                                         Offence == "Total Title two: Property"~"T2",
                                         Offence == "Total Title three: Personal Honour and Breach of Secrecy or Privacy"~"T3",
                                         Offence == "Total Title four: Liberty"~"T4",
                                         Offence == "Total Title five: Sexual Integrity"~"T5",
                                         Offence == "Total Title six: Family"~"T6",
                                         Offence == "Total Title seven: Public Danger"~"T7",
                                         Offence == "Total Title eight: Public health"~"T8",
                                         Offence == "Total Title nine: Public traffic"~"T9",
                                         Offence == "Total Title ten: Counterfeiting of money, official stamps, official marks, weights and measures"~"T10",
                                         Offence == "Total Title eleven: Forgery"~"T11", 
                                         Offence == "Total Title twelve: Public order"~"T12",
                                         Offence == "Total Title thirteen: State and national security"~"T13",
                                         Offence == "Total Title fourteen: Will of the people"~"T14",
                                         Offence == "Total Title fifteen: Offences against official powers"~"T15",
                                         Offence == "Total Title sixteen: Offences detrimental to foreign relations"~"T16",
                                         Offence == "Total Title seventeen: Administration of Justice"~"T17",
                                         Offence == "Total Title eighteen: Official or professional duty"~"T18",
                                         Offence == "Total Title nineteen: Bribery"~"T19",
                                         Offence == "Total Title twenty: Contraventions of Federal Law"~"T20"))

## Create new variable, which combines age and residency group

D <- C %>% group_by(Offence2,Group2,Age2) %>% 
  summarise(Total2 = sum(Total2009_2019)) %>%
  mutate(Age_Group = paste(Group2, Age2, sep= "_"))

E <- D %>% drop_na(Total2) %>% ungroup() %>% select(Offence2, Age_Group, Total2)

F <- spread(E, key= "Age_Group", value="Total2")


## eliminate missing values. NA for correspondence analysis

CH <- F[,c(1,14:19)]



## Dataset2, foreigners without Title 19

CH_foreign <- F %>% filter(!(Offence2 %in% c("T8", "T19")))
CH_foreign <- CH_foreign[, c(1, 8:19)]

## Asylum dataset

ALL <- F %>% filter(!(Offence2 %in% c("T10", "T18", "T19", "T8")))

#* create contingency table

table_CH <- mk_ContTable(CH)
table_CH_foreign <- mk_ContTable(CH_foreign)
table_ALL <- mk_ContTable(ALL)


save("table_CH","table_CH_foreign","table_ALL",file="Crimetogether.RData")
table_Asyl <- table_ALL[, 1:6]

###### 

# 1. convert as table
table_CHa <- as.table(as.matrix(table_CH))
table_CH_foreigna <- as.table(as.matrix(table_CH_foreign))
table_ALLa <- as.table(as.matrix(table_ALL))
table_Asyla <- as.table(as.matrix(table_Asyl))

# 2. Graph

balloonplot(t(table_ALLa), main ="Total of crime committed (inkl. Asylum) by from 2009-2018", xlab ="", ylab="",
            label = FALSE, show.margins = FALSE)


### summary ####
ca <- CA(table_ALL, graph= FALSE)
summary(ca, nbelements= Inf)


### correspondence analysis ##

CALL <- CA(table_ALL, ncp=3, graph= TRUE)


row1_3 <- fviz_ca_row(CALL, col.row="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,3), title= )
row1_2 <- fviz_ca_row(CALL, col.row="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,2))

col1_2 <- fviz_ca_col(CALL, col.col="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))
col1_3 <- fviz_ca_col(CALL, col.col="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,3))



sym12 <- fviz_ca_biplot(CALL, ncp=3, axes=c(1,2), graph= TRUE, title= "Symmetrical biplot plotting dimension 1 and 2", repel= TRUE)

sym13 <- fviz_ca_biplot(CALL, ncp=3, axes=c(1,3), graph= TRUE, title= "Symmterical biplot plotting dimension 1 and 3", repel= TRUE)





asyc <- fviz_ca_biplot(CALL, 
               map ="colprincipal", arrow=c(TRUE, FALSE),
               repel = TRUE)


asyr <- fviz_ca_biplot(CALL, 
                      map ="rowprincipal", arrow=c(FALSE, TRUE),
                      repel = TRUE)





## residuals biplot

library(corrplot)
chisq <- chisq.test(table_ALL)
corrplot(chisq$residuals, is.cor = FALSE)

## contribution balloon plot 
contrib <- 100*chisq$residuals^2/chisq$statistic
round(contrib, 3)
corrplot(contrib, is.cor = FALSE)

#### column and row contribution balloon plot

################## balloon plot row and column contribution


# Grand total
n <- sum(table_ALL)
# Standardized residuals
residuals <- chisq$residuals/sqrt(n)
# Number of dimensions
nb.axes <- min(nrow(residuals)-1, ncol(residuals)-1)
# Singular value decomposition
res.svd <- svd(residuals, nu = nb.axes, nv = nb.axes)
res.svd



sv <- res.svd$d[1:nb.axes] # singular value
u <-res.svd$u
v <- res.svd$v


# Eigenvalues
eig <- sv^2
# Variances in percentage
variance <- eig*100/sum(eig)
# Cumulative variances
cumvar <- cumsum(variance)
eig<- data.frame(eig = eig, variance = variance,
                 cumvariance = cumvar)
head(eig)

# row sum
row.sum <- apply(smoke, 1, sum)
# row mass
row.mass <- row.sum/n
# row coord = sv * u /sqrt(row.mass)
cc <- t(apply(u, 1, '*', sv)) # each row X sv
row.coord <- apply(cc, 2, '/', sqrt(row.mass))
rownames(row.coord) <- rownames(table_ALL)
colnames(row.coord) <- paste0("Dim.", 1:nb.axes)
round(row.coord,3)

# contrib <- row.mass * row.coord^2/eigenvalue
cc <- apply(row.coord^2, 2, "*", row.mass)
row.contrib <- t(apply(cc, 1, "/", eig[1:nb.axes,1])) *100
round(row.contrib, 2)

corrplot(row.contrib, is.cor = FALSE)

# Coordinates of columns
col.sum <- apply(table_ALL, 2, sum)
col.mass <- col.sum/n
# coordinates sv * v /sqrt(col.mass)
cc <- t(apply(v, 1, '*', sv))
col.coord <- apply(cc, 2, '/', sqrt(col.mass))
rownames(col.coord) <- colnames(table_ALL)
colnames(col.coord) <- paste0("Dim", 1:nb.axes)

# contrib <- col.mass * col.coord^2/eigenvalue
cc <- apply(col.coord^2, 2, "*", col.mass)
col.contrib <- t(apply(cc, 1, "/", eig[1:nb.axes,1])) *100
round(col.contrib, 2)

col.coord <- apply(cc, 2, '/', sqrt(col.mass))
rownames(row.coord) <- rownames(table_ALL)
colnames(row.coord) <- paste0("Dim.", 1:nb.axes)
round(row.coord,3)

corrplot(col.contrib, is.cor = FALSE)





##from the summary we see that dimension 3 also explains a lot of variance, maybe we should make a three dimensional biplot. 

plot3d(table_ALL)