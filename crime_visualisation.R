library(tidyverse)
library(factoextra)
library(FactoMineR)
library(ggplot2)
library(ca)
library(gplots)
library(rgl)
source("make_Kont.R")

At <-read.csv("together.csv", sep= ",", fileEncoding = "UTF-8", stringsAsFactors = FALSE)
sapply(At,is.numeric)
for (i in 6:16) At[,i] <- as.numeric(At[,i])
sapply(At,is.numeric)

## create one variable containing all years

Bt <- At %>% mutate(Total2009_2019 = X2009 + X2010 + X2011+ X2012+ X2013+ X2014+ X2015+ X2016+ X2017+X2018+ X2019)
Bt <- Bt[,c(1:5,17)]
Bt <- Bt[, c(1, 3,4,5,6)]
## Create bigger age groups
Ct <- Bt %>% mutate(Age2 = case_when(Age.class %in% c("<10 years","10-14 years","15-17 years","18-19 years")~"lt20",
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

Dt <- Ct %>% group_by(Offence2,Group2,Age2) %>%
  summarise(Total2 = sum(Total2009_2019)) %>%
  mutate(Age_Group = paste(Group2, Age2, sep= "_"))

Et <- Dt %>% drop_na(Total2) %>% ungroup() %>% select(Offence2, Age_Group, Total2)

Ft <- spread(Et, key= "Age_Group", value="Total2")


## eliminate missing values. NA for correspondence analysis

CHt <- Ft[,c(1,14:19)]



## Dataset2, foreigners without Title 19

CH_foreignt <- Ft %>% filter(!(Offence2 %in% c("T8", "T19")))
CH_foreignt <- CH_foreignt[, c(1, 8:19)]

## Asylum dataset

ALLt <- Ft %>% filter(!(Offence2 %in% c("T10", "T18", "T19", "T8")))

#* create contingency table

table_CHt <- mk_ContTable(CHt)
table_CH_foreignt <- mk_ContTable(CH_foreignt)
table_ALLt <- mk_ContTable(ALLt)


save("table_CHt","table_CH_foreignt","table_ALLt",file="Crimet.RData")
table_Asylt <- table_ALLt[, 1:6]

######

# 1. convert as table
table_CHat <- as.table(as.matrix(table_CHt))
table_CH_foreignat <- as.table(as.matrix(table_CH_foreignt))
table_ALLat <- as.table(as.matrix(table_ALLt))
table_Asylat <- as.table(as.matrix(table_Asylt))

# 2. Graph
balloonplot(t(table_CHat), main ="Total of crime committed by swiss from 2009-2019", xlab ="", ylab="",
            label = FALSE, show.margins = FALSE)

balloonplot(t(table_CH_foreignat), main ="Total of crime committed by foreigners and swiss from 2009-2018", xlab ="", ylab="",
            label = FALSE, show.margins = FALSE)

balloonplot(t(table_ALLat), main ="Total of crime committed (inkl. Asylum) by from 2009-2018", xlab ="", ylab="",
            label = FALSE, show.margins = FALSE)


balloonplot(t(table_Asylat), main ="Total of crime committed by asylum seekers from 2009-2018", xlab ="", ylab="",
            label = FALSE, show.margins = FALSE)

### correspondence analysis ##

CALL <- CA(table_ALLt, ncp=3, graph= TRUE)



row1_3 <- fviz_ca_row(CALL, col.row="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,3))
row1_2 <- fviz_ca_row(CA3t, col.row="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,2))

col1_2 <- fviz_ca_col(CA3t, col.col="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"))
col1_3 <- fviz_ca_col(CA3t, col.col="cos2",gradient.cols = c("#00AFBB", "#E7B800", "#FC4E07"), axes= c(1,3))



CA3t <- fviz_ca_biplot(CALL, ncp=3, axes=c(1,2), graph= TRUE, title= "aa", repel= TRUE)

CA3t <- fviz_ca_biplot(CALL, ncp=3, axes=c(1,3), graph= TRUE, title= "aa", repel= TRUE)


cat <- CA(table_ALLt, graph= FALSE)


ass <- fviz_ca_biplot(CA3t,
               map ="colprincipal", arrow=c(TRUE, TRUE),
               repel = TRUE)



summary(cat)



##from the summary we see that dimension 3 also explains a lot of variance, maybe we should make a three dimensional biplot.

plot3d(table_ALLt)
