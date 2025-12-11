
#################################################################################
#  I Jornada Nacional de Educación Estadística                                  #
#  Pontificia Universidad Católica de Valparaíso, Chile. Dic 15-16 2025         #
#                                                                               #
#  Taller: Measuring Attitudes Towards Statistics: Using R for Item Analysis    #
#  Jorge Luis Bazán Pontificia Universidad Católica de Chile jlbazan@uc.cl      #
#  Paula Fariña Universidad Diego Portales paula.farina@mail.udp.cl             #       
#                                                                               #
# Part 4: Comparisons of student attitudes according to different factors       #                                                         #
#                                                                               #
# Data contain answers of 113 respondent to 45 items of the scale of attitudes  #
# toward Statistics from Estrada and Cazorla (Torres et al, 2015)               #       
#                                                                               #
# TORRES AVILÉS, F., APARÍCIO PEREDA, A. S., BAZÁN GUZMÁN, J. L., & ABDOUNUR,   #
# O. J. (2015). Actitudes hacia la estadística en Universitários del Área de    #
# las Ciências de una Universidad Pública de Chile. Educação Matemática Pesquisa# 
# Revista Do Programa De Estudos Pós-Graduados Em Educação Matemática, 17(1),   # 
# 45–73.  https://revistas.pucsp.br/index.php/emp/article/view/19949.           #
#                                                                               #
#################################################################################



# install package ltm, psych, foreign
#install.packages(c("ltm","psych","foreign") 

#read data

require(foreign)  
#wd="C:\\Users\\Jorge Luis\\Copy\\MinicursTRI\\Exemplos\\Graded"
#setwd(wd)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) #For R studio

library(readxl)
AEChilef <- read_excel("AEChilef.xlsx")
str(AEChilef)

#crear las 3 bases de datos a estudiar

#Escala Compuesta
AECOM<-AEChilef[,12:56]
AECOMc<-AECOM[,-c(1,3,17,18)]

#Escala Estrada
AEE<-AEChilef[,12:36]
AEEc<-AEE[,-c(1,3,17,18)]

#Escala Cazorla
AEC<-AEChilef[,37:56]

#Scores CTT
###########
scoreCTT_AEEc  = rowSums(AEEc,  na.rm = TRUE)
scoreCTT_AEC  = rowSums(AEC,  na.rm = TRUE)
scoreCTT_AECOMc = rowSums(AECOMc, na.rm = TRUE)

#ks.test(scale(scoreCTT_AEEc), "pnorm")
#ks.test(scale(scoreCTT_AEC ), "pnorm")
#ks.test(scale(scoreCTT_AECOMc ), "pnorm")
library(psych)
describe(scoreCTT_AEEc) 
describe(scoreCTT_AEC) 
describe(scoreCTT_AECOMc) 

library(nortest)
ad.test(scoreCTT_AEEc)
ad.test(scoreCTT_AEC)
ad.test(scoreCTT_AECOMc)

library(ggpubr)
ggqqplot(scoreCTT_AEEc)
ggqqplot(scoreCTT_AEC)
ggqqplot(scoreCTT_AECOMc)


# SCORES IRT
###########
library(mirt)
AEEc_grm <- mirt(AEEc, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
AEC_grm <- mirt(AEC, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
AECOMc_grm <- mirt(AECOMc, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)

scoreIRT_AEEc  <- fscores(AEEc_grm , method = "EAP", full.scores = TRUE)[,1]
scoreIRT_AEC  <- fscores(AEC_grm , method = "EAP", full.scores = TRUE)[,1]
scoreIRT_AECOMc  <- fscores(AECOMc_grm , method = "EAP", full.scores = TRUE)[,1]

describe(scoreIRT_AEEc) 
describe(scoreIRT_AEC) 
describe(scoreIRT_AECOMc) 


ad.test(scoreIRT_AEEc)
ad.test(scoreIRT_AEC)
ad.test(scoreIRT_AECOMc)

ggqqplot(scoreIRT_AEEc)
ggqqplot(scoreIRT_AEC)
ggqqplot(scoreIRT_AECOMc)



plot(scoreCTT_AEEc, scoreIRT_AEEc)
cor.test(scoreCTT_AEEc, scoreIRT_AEEc)

plot(scoreCTT_AEC, scoreIRT_AEC)
cor.test(scoreCTT_AEC, scoreIRT_AEC)

plot(scoreCTT_AECOMc, scoreIRT_AECOMc)
cor.test(scoreCTT_AECOMc, scoreIRT_AECOMc)

scoresAEEc=cbind(AEEc,scoreCTT_AEEc, scoreIRT_AEEc)
scoresAEEc[c(8,13,53),]

scoresAEC=cbind(AEC,scoreCTT_AEC, scoreIRT_AEC)
scoresAEC[c(5,13,56),]

scoresAECOMc=cbind(AECOMc,scoreCTT_AECOMc, scoreIRT_AECOMc)
scoresAECOMc[c(27,32,55),]

# Comparisons
###########################################################
attach(AEChilef)
Basecompara=cbind(scoreCTT_AEEc, scoreIRT_AEEc,scoreCTT_AEC, scoreIRT_AEC,
                 scoreCTT_AECOMc, scoreIRT_AECOMc)
Basecompara=data.frame(Basecompara)
str(Basecompara)
Basecompara=cbind(Basecompara,sexo,curso)
str(Basecompara)

#Comparison by sexo

t.test(scoreCTT_AEEc ~ sexo, data=Basecompara)
t.test(scoreCTT_AEC ~ sexo, data=Basecompara)
t.test(scoreCTT_AECOMc ~ sexo, data=Basecompara)

t.test(scoreIRT_AEEc ~ sexo, data=Basecompara)
t.test(scoreIRT_AEC ~ sexo, data=Basecompara)
t.test(scoreIRT_AECOMc ~ sexo, data=Basecompara)

library(psych)
describeBy(scoreIRT_AEEc, group = sexo, data=Basecompara)
describeBy(scoreIRT_AEC, group = sexo, data=Basecompara)
describeBy(scoreIRT_AECOMc, group = sexo, data=Basecompara)


#Comparison by Especialidades
library(psych)
summary(aov(scoreCTT_AEEc ~ curso, data=Basecompara))
describeBy(scoreCTT_AEEc, group = curso, data=Basecompara)

summary(aov(scoreCTT_AEC ~ curso, data=Basecompara))
describeBy(scoreCTT_AEC, group = curso, data=Basecompara)

summary(aov(scoreCTT_AECOMc ~ curso, data=Basecompara))
describeBy(scoreCTT_AECOMc, group = curso, data=Basecompara)

#IRT
summary(aov(scoreIRT_AEEc ~ curso, data=Basecompara))
describeBy(scoreIRT_AEEc, group = curso, data=Basecompara)

summary(aov(scoreIRT_AEC ~ curso, data=Basecompara))
describeBy(scoreIRT_AEC, group = curso, data=Basecompara)

summary(aov(scoreIRT_AECOMc ~ curso, data=Basecompara))
describeBy(scoreIRT_AECOMc, group = curso, data=Basecompara)

#Barras de error
library(gplots)
par(mfrow = c(2,2))
plotmeans(scoreIRT_AEEc ~ curso,data=Basecompara)
plotmeans(scoreIRT_AEC ~ curso,data=Basecompara)
plotmeans(scoreIRT_AECOMc ~ curso,data=Basecompara)


# Tarea
##########################################################
#Usando los resultados mostrados en la parte 3 donde se
#identificó que la EAC tiene dos dimensiones, comparar estas
#dimensiones según sexo y especialidad usando los puntajes
#TRI y los puntajes TCT

AEC1 <- AEC[,c(1,2,6,7,8,10,12,13,16,17)]
AEC2 <- AEC[,c(3,4,5,9,11,14,15,18:20)]

AEC1_grm <- mirt(AEC1, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
AEC2_grm <- mirt(AEC2, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)

scoreIRT_AEC1  <- fscores(AEC1_grm , method = "EAP", full.scores = TRUE)[,1]
scoreIRT_AEC2  <- fscores(AEC2_grm , method = "EAP", full.scores = TRUE)[,1]

Basecompara=cbind(Basecompara,scoreIRT_AEC1,scoreIRT_AEC2)


#Comparison by sexo

t.test(scoreIRT_AEC1 ~ sexo, data=Basecompara)
t.test(scoreIRT_AEC2 ~ sexo, data=Basecompara)

library(psych)
describeBy(scoreIRT_AEC1, group = sexo, data=Basecompara)
describeBy(scoreIRT_AEC2, group = sexo, data=Basecompara)


#Comparison by Especialidades
library(psych)
summary(aov(scoreIRT_AEC1 ~ curso, data=Basecompara))
describeBy(scoreIRT_AEC1, group = curso, data=Basecompara)

summary(aov(scoreIRT_AEC2 ~ curso, data=Basecompara))
describeBy(scoreIRT_AEC2, group = curso, data=Basecompara)

