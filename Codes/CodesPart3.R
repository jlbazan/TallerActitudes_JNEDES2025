#################################################################################
#  STATISTICAL ANALYSIS: GRADED RESPONSE MODEL                       #                                       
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


# install package ltm, psych, readxl, mirt, foreign
#install.packages(c("ltm","psych","readxl","mirt","foreign") 
require(ltm)
require(psych)
library(readxl) 
library(mirt)
require(foreign)  

#read data

setwd(dirname(rstudioapi::getActiveDocumentContext()$path)) #For R studio


AEChilef <- read_excel("AEChilef.xlsx")
str(AEChilef)

#Escala Cazorla
AEC<-AEChilef[,37:56]
head(AEC)
dim(AEC)
#------------------------------------------------------------------------
#------------------------------------------------------------------------
# Evaluacion de la dimensionalidad usando la metodologia en Bazan (2022) 
# En ciertas situaciones se puede asumir unidimensionalidad para modelos 
# IRT a pesar de que haya varios factores
#------------------------------------------------------------------------
metodo.bazan <- function(data,plt){
#------------------------------------------------------------------------
# PASO I: regla de Kaiser
  a <-fa.parallel(data, fa = "fa", n.iter = 100, main = "Análisis Paralelo",plot=plt)
  # La regla de Kaiser sugiere 2 factores.
  nfactors <- length(a$pc.values[a$fa.values])
#------------------------------------------------------------------------
# PASO II: implementación de 3 metodologías
# Metodología 1 
# Análisis IRT Factorial Mínimos cuadrados no ponderados o de mínimos
# residuales con rotación oblimin usando matriz de correlaciones 
# policórica (caso politómicas). Usando la función irt.fa del paquete psych
modelo_m1 <- irt.fa(data,nfactors=nfactors,fm="uls",rotate="oblimin",cor= "poly",plot=plt)
#modelo_m1
#modelo_m1$fa$loadings

#------------------------------------------------------------------------
# Metodología 2
# Análisis de componentes principales usando matriz de correlaciones
# policórica (caso politómicas). Usando la función principal del paquete psych
R_poli <- polychoric(data)   # igual, la matriz está en $rho
modelo_m2 <- principal(r = R_poli$rho,nfactors=nfactors,rotate="varimax",scores=FALSE)
#print(modelo_m2, digits=3,cutoff=0.3, sort = TRUE)

#------------------------------------------------------------------------
# Metodología 3
# Análisis Factorial de Ejes Principales con rotación varimax usando 
#matriz de correlaciones tetracóricas (caso dicotómico), policórica 
# (caso politómicas). Usando la función fa del paquete psych
R_poli <- polychoric(data)$rho
modelo_m3 <- fa(R_poli,nfactors=nfactors,fm="pa",rotate="varimax")
#print(modelo_m3, digits = 3, cutoff = 0.30)

#------------------------------------------------------------------------
# PASO III: Calculo de proporciones
#------------------------------------------------------------------------
L <- modelo_m1$fa$loadings # 1. Extraer matriz de cargas factoriales
L <- as.matrix(L) # 2. Convertir a matriz numérica
cargas_f1 <- L[, 1] # 3. Seleccionar las cargas del primer factor
pct_035 <- mean(cargas_f1 >= 0.35) * 100 # 4. Calcular porcentaje ≥ 0.35
metodo1 <-c(
modelo_m1$fa$TLI,
modelo_m1$fa$rms,
modelo_m1$fa$Vaccounted["Proportion Var", 1],
0,
pct_035)
if(nfactors>1){metodo1[4]  =modelo_m1$fa$Vaccounted["Cumulative Var",2]}
if(nfactors==1){metodo1[4] =modelo_m1$fa$Vaccounted["Proportion Var",1]}
#------------------------------------------------------------------------
L <- modelo_m2$loadings
L <- as.matrix(L) 
cargas_f1 <- L[, 1]
pct_035_m2 <- mean(cargas_f1 >= 0.35) * 100
metodo2 <-c(
  0,
  modelo_m2$rms,
  modelo_m2$Vaccounted["Proportion Var",1] ,
  0,
  pct_035_m2)
if(nfactors>1) {metodo2[4]=modelo_m2$Vaccounted["Cumulative Var",2]}
if(nfactors==1){metodo2[4]=modelo_m2$Vaccounted["Proportion Var",1]}
#------------------------------------------------------------------------
L <- modelo_m3$loadings
L <- as.matrix(L) 
cargas_f1 <- L[, 1]
pct_035_m3 <- mean(cargas_f1 >= 0.35) * 100
metodo3 <-c(
  0,
  modelo_m3$rms,
  modelo_m3$Vaccounted["Proportion Var",1] ,
  0,
  pct_035_m3)
if(nfactors>1){metodo3[4]  =modelo_m3$Vaccounted["Cumulative Var",2]}
if(nfactors==1){metodo3[4] =modelo_m3$Vaccounted["Proportion Var",1]}
#------------------------------------------------------------------------
# PASO IV: Tabla
tabla <- round(rbind(metodo1,metodo2,metodo3),2)
colnames(tabla) <- c("TLI","RMSE","%varExplF1","%varExplSolu","%>0.35")
#------------------------------------------------------------------------
return(tabla)
} # FIN
#------------------------------------------------------------------------
#------------------------------------------------------------------------
#------------------------------------------------------------------------



#------------------------------------------------------------------------
# RESULTADOS UNIDIMENSIONALIDAD:
tabla <- metodo.bazan(AEC,FALSE) # se concluye que hay dos factores
tabla
# subsibidiendo el test es 2 partes
AEC1 <- AEC[,c(1,2,6,7,8,10,12,13,16,17)]
AEC2 <- AEC[,c(3,4,5,9,11,14,15,18:20)]
tabla1 <- metodo.bazan(AEC1,FALSE)
tabla2 <- metodo.bazan(AEC2,FALSE)
tabla1
tabla2
#------------------------------------------------------------------------
#------------------------------------------------------------------------
# Graded Response (Samejima)
#------------------------------------------------------------------------
#------------------------------------------------------------------------
#Parte 1
mod_grm1 <- mirt(AEC1, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
params1 <- coef(mod_grm1, IRTpars = TRUE, simplify = TRUE)$items
params1

mediana.b <- apply(params1[,2:5],1,median)
a <- params1[,1]
plot(mediana.b,a)

theta_scores1 <- fscores(mod_grm1, method = "EAP", full.scores = TRUE)
hist(theta_scores1)
#Parte 1
mod_grm2 <- mirt(AEC2, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
params2 <- coef(mod_grm2, IRTpars = TRUE, simplify = TRUE)$items
params2

mediana.b <- apply(params2[,2:5],1,median)
a <- params2[,1]
plot(mediana.b,a)

theta_scores2 <- fscores(mod_grm2, method = "EAP", full.scores = TRUE)
hist(theta_scores2)

#------------------------------------------------------------------------
#------------------------------------------------------------------------
# Evaluación de la independencia local
#------------------------------------------------------------------------
#------------------------------------------------------------------------

residuals(mod_grm1, type = "Q3", se = TRUE)
residuals(mod_grm2, type = "Q3", se = TRUE)

#------------------------------------------------------------------------
#------------------------------------------------------------------------

# Tarea

#Escala Compuesta
AECOM<-AEChilef[,12:56]
head(AECOM)
dim(AECOM)

#Escala Estrada
AEE<-AEChilef[,12:36]
head(AEE)
dim(AEE)

# Escalas corregidas
AECOMc<-AECOM[,-c(1,3,17,18)]
AEEc<-AEE[,-c(1,3,17,18)]


# RESULTADOS UNIDIMENSIONALIDAD:
tabla <- metodo.bazan(AEEc,FALSE) # se concluye que hay dos factores
tabla <- metodo.bazan(AECOMc,FALSE) # se concluye que hay dos factores


# Graded Response (Samejima)
library(mirt)
mod_grm <- mirt(AEEc, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
params <- coef(mod_grm, IRTpars = TRUE, simplify = TRUE)$items
params
theta_scores <- fscores(mod_grm, method = "EAP", full.scores = TRUE)


mod_grm <- mirt(AECOMc, 1, itemtype = "graded", SE = TRUE, verbose = FALSE)
params <- coef(mod_grm, IRTpars = TRUE, simplify = TRUE)$items
params
theta_scores <- fscores(mod_grm, method = "EAP", full.scores = TRUE)
