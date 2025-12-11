
#################################################################################
#  STATISTICAL ANALYSIS: ITEM ANALYSIS                       #                                       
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


#read data

require(foreign)  
#wd <- "G:\\Mi unidad\\1 trabajo\\4 Vinculación con el Medio\\1 Congresos\\2025 JNEDES\\preparacion Diapos"
#wd <- "ruta"
#setwd(wd)
setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) #For R studio

library(readxl)
AEChilef <- read_excel("AEChilef.xlsx")
str(AEChilef)

#Escala Cazorla
AEC <- AEChilef[,37:56]
head(AEC)
dim(AEC)

## 2.1 Análisis confiabilidad e ítems de las escala Cazorla
#Classical item analysis 
require(psych)
alpha(AEC)
library(ltm)
cronbach.alpha(AEC)

## 2.3 Análisis de Normalidad de las escala Cazorla
Y<-rowSums(AEC,na.rm=TRUE)
hist(Y)
ncol(AEC)
library(stats)
ks.test(scale(Y), "pnorm")
qqnorm(scale(Y))
qqline(scale(Y), col = 2)
describe(Y)

#------------------------------------------------------------------------------
#------------------------------------------------------------------------------

# Tarea:

#Escala Compuesta
AECOM<-AEChilef[,12:56]
head(AECOM)
dim(AECOM)

#Escala Estrada
AEE<-AEChilef[,12:36]
head(AEE)
dim(AEE)

## 2.1 Análisis de ítems de las escalas originales
#Classical item analysis 
require(psych)
alpha(AECOM)
alpha(AEE)

## 2.2 Análisis de ítems de las escalas corregidas
#Classical item analysis 
AECOMc<-AECOM[,-c(1,3,17,18)]
AEEc<-AEE[,-c(1,3,17,18)]
alpha(AECOMc)
alpha(AEEc)

#Las siguientes partes no se necesitan mostrar porque se prometió
#solamente Análisis de Items

## 2.3 Análisis de Normalidad y confiabilidad de las escalas corregidas

escoreAEEc<-rowSums(AEEc, na.rm=TRUE)
escoreAECOMc<-rowSums(AECOMc,na.rm=TRUE)

hist(escoreAEEc)
hist(escoreAECOMc)

ncol(AEEc)
ncol(AECOMc)

library(ltm)
cronbach.alpha(AEEc)
cronbach.alpha(AECOMc)

library(stats)
ks.test(scale(escoreAEEc), "pnorm")
qqnorm(scale(escoreAEEc))
qqline(scale(escoreAEEc), col = 2)

ks.test(scale(escoreAECOMc), "pnorm")
qqnorm(scale(escoreAEECOMc))
qqline(scale(escoreAEECOMc), col = 2)

describe(escoreAEEc)
describe(escoreAECOMc)


