library(readxl)
library(ggplot2)
library(GGally)
library(car)
library(tseries)
library(multcomp)
library(tidyverse)
library(dplyr)
library(DHARMa)
library(MASS)
library(patchwork)
library(VGAM)

#creamos la base de datos 
df_RLM<- read_excel("C:/Users/josem/OneDrive/Documentos/Tarea_Seminario_Estadistica/Preg1B.csv.xlsx")
df_RLM$sex <- as.factor(df_RLM$sex)

#creamos una grafica para la observacion de los datos 
x11()
ggpairs(df_RLM, aes(color = sex))


#ajustamos un modelo lm
fit1 <- lm(bpdiast  ~ sex+bmi+age,data = df_RLM)
summary(fit1)

x11()
par(mfrow = c(2,2), mgp = c(2,0.7,0), mar = c(3,3,1.5,1))
plot(fit1, 1) #linealidad
plot(fit1, 3) #homocedasticidad
plot(fit1, 2) #Normalidad

#linealidad con respecto a cada una de las variables
x11()
residualPlots(fit1)
#observamos que age requiere una transformacion, y bmi y sex se encuentra bien.

#Prueba de normalidad
std_resid = broom::augment(fit1)$.std.resid
shapiro.test(std_resid)
nortest::lillie.test(std_resid)
tseries::jarque.bera.test(std_resid)

#Prueba de homocedasticidad

lmtest::bgtest(fit1)
car::ncvTest(fit1)

#Utilizamos box-Tiwell para age para ver si nevesitamos modificar nuestras variables
car::boxTidwell(bpdiast ~ I(age),~ sex+bmi, data= df_RLM)
#Nos sale que necesitamos una transformacion de lambda = - 1.8

#E[y;x] = b0+b1age+b2bmi+b3sexo
#E[y;sexo=hombre] = b0+b3+b1age+b2bmi
#E[y;sexo=mujer] = b0+b1age+b2bmi

# nuevo modelo
fit_bxtd = lm(bpdiast ~ sex+(bmi)+I(age^(-1.8)), data = df_RLM)

x11()
par(mfrow = c(2,2), mgp = c(2,0.7,0), mar = c(3,3,1.5,1))
plot(fit_bxtd, 1) #linealidad
plot(fit_bxtd, 3) #homocedasticidad
plot(fit_bxtd, 2) #Normalidad

x11()
residualPlots(fit_bxtd)

#Prueba de normalidad
std_resid = broom::augment(fit_bxtd)$.std.resid
shapiro.test(std_resid)
nortest::lillie.test(std_resid)
tseries::jarque.bera.test(std_resid)

#Prueba de homocedasticidad

lmtest::bgtest(fit_bxtd)
car::ncvTest(fit_bxtd)

#comparamos los AIC de fit1 y fit_bxtd
AIC(fit1)
AIC(fit_bxtd)
#---------Pregunta 3)-----------
#prueba de hipotesis 1
K = matrix(c(0,0,0,1), ncol= 4, nrow=1, byrow=TRUE)
m = c(0)

summary(glht(fit_bxtd, linfct = K, rhs= m), test= Ftest())
#prueba de hipotesis 2
K = matrix(c(0,0,1,0), ncol= 4, nrow=1, byrow=TRUE)
summary(glht(fit_bxtd, linfct = K, alternative = "greater"))

# 1. Crear un rango continuo para el BMI (por ejemplo, del 15 al 50)
# Puedes ajustar el min y max dependiendo de los datos reales de tu base
rango_bmi <- seq(15, 54, length.out = 100)

# 2. Crear todas las combinaciones que pide tu tarea
# OJO: Cambia "Mujer" y "Hombre" por la forma exacta en la que están en tu base (ej. 1 y 2, o "F" y "M")
nuevos_datos <- expand.grid(
  bmi = rango_bmi,
  age = c(30, 45, 65),
  sex = c("2", "1") 
)

# 3. Predecir la presión diastólica usando tu modelo ajustado
nuevos_datos$bpdiast_pred <- predict(fit_bxtd, newdata = nuevos_datos)


# 4. Crear la gráfica resumen
library(ggplot2)

x11()
ggplot(nuevos_datos, aes(x = bmi, y = bpdiast_pred, color = factor(age), linetype = factor(sex))) +
  geom_line(size = 1) +
  labs(
    title = "Efecto del BMI en la Presión Diastólica por Edad y Sexo",
    x = "Índice de Masa Corporal (BMI)",
    y = "Presión Arterial Diastólica Esperada",
    color = "Edad (años)",
    linetype = "Sexo"
  ) +
  theme_minimal()

#-----------------Ejercicio 2-------------------

#Aqui vamos a crear la malla para nuestros modelos

# Mallas para el valor de potencia o grado:
malla=seq(from = 1, to = 5, by = 1)
(Poli <- cbind("poly", malla))

malla=seq(from = -3, to = 3, by = .5)
(Pot <- cbind("pot", malla))

#Los diferentes distribuciones a utilizar
Distribuciones<- c("gaussian", "Gamma", "inverse.gaussian")

#Las diferentes funciones ligas 
FunLigas <-c("identity", "log", "inverse", "1/mu^2")

# diferentes opciones a probar para el componente lineal:
CompLin<- rbind(Poli, Pot)


# 1. Convertimos CompLin a un tibble para facilitar su manipulación
# (Usamos rename para darle nombres claros a las columnas 1, 2 y 3)
CompLin_df <- as_tibble(CompLin, .name_repair = "minimal") %>%
  set_names(c("tipo", "parametro")) %>%
  mutate(parametro = as.numeric(parametro))

CompLin_bmi <- CompLin_df %>% rename(tipo_bmi = tipo, param_bmi = parametro)
CompLin_age <- CompLin_df %>% rename(tipo_age = tipo, param_age = parametro)

# 2. Generamos la malla con TODAS las combinaciones
resultados <- crossing(
  CompLin_bmi, #Trasnformaciones para bmi
  CompLin_age, #Transforaciones para Age
  distribucion = Distribuciones,
  liga = FunLigas
) %>%
  
  # 3. FILTRADO INTELIGENTE: Reemplazamos la lógica anidada del if/else original.
  # Eliminamos las filas donde la liga es "1/mu^2" pero la distribución NO es "inverse.gaussian".
  filter(!(liga == "1/mu^2" & distribucion != "inverse.gaussian")) %>%
  
  # 4. CREACIÓN DE FÓRMULAS: Usamos case_when para hacerlo vectorizado
  mutate(
    termino_bmi = case_when(
      tipo_bmi == "poly" ~ paste0("poly(bmi,", param_bmi, ", raw=TRUE)"),
      tipo_bmi != "poly" & param_bmi == 0 ~ "I(log(bmi))",
      TRUE ~ paste0("I(bmi^(", param_bmi, "))")
    ), 
    termino_age = case_when(
      tipo_age == "poly" ~ paste0("poly(age,", param_age, ", raw=TRUE)"),
      tipo_age != "poly" & param_age == 0 ~ "I(log(age))",
      TRUE ~ paste0("I(age^(", param_age, "))")
    ),
    formstring = paste("bpdiast ~", termino_bmi, "+", termino_age,"+ sex")
  ) %>%
  
  # 5. EJECUCIÓN DE MODELOS: Usamos pmap para iterar sobre múltiples columnas a la vez/ utilizamos proteccion si llega a fallar un modelo
  mutate(
    modelo = pmap(list(formstring, distribucion, liga), function(f, d, l) {
      
      # Obtenemos la función de distribución a partir del texto
      Dist_func <- get(d)
      
      #Ejecutamos el GLM
      glm(as.formula(f), data = df_RLM, family = Dist_func(link = l))
      
    }),
    
    # 6. EXTRACCIÓN DE MÉTRICAS: Extraemos el AIC y BIC directamente de la columna de modelos
    AIC_val = map_dbl(modelo, ~ if(is.null(.x)) NA_real_ else AIC(.x)), BIC_val = map_dbl(modelo, ~ if(is.null(.x)) NA_real_ else BIC(.x)))

#Elejimos solo 10 modelos con AIC mas grande pequeño
topAIC <- resultados %>%
  arrange(AIC_val)%>%
  head(10)

datos_topAIC <- topAIC %>%
  select(distribucion, liga, AIC_val)
  
#El modelo con menor AIC
glm1 <- lm(bpdiast ~ I(log(bmi))+age+I(age^2)+I(age^3)+I(age^4)+I(age^5)+sex, data = df_RLM)
summary(glm1)
#Graficas para checar supuesto de los GLMs
library(DHARMa)
set.seed(123)
glm1res <- simulateResiduals(fittedModel = glm1)
plot(glm1res)

#prueba de hipotesis 
K = matrix(c(0,1,0,0,0,0,0), ncol= 8, nrow=1, byrow=TRUE)
summary(glht(glm1, linfct = K, alternative = "greater"))
#---------------Ejercicio 3------------

insecticidas <- read_delim("C:/Users/josem/OneDrive/Documentos/Tarea_Seminario_Estadistica/Tarea3.txt",delim = ",")

insecticidas<- insecticidas %>%
        mutate(Propor = Killed/Number)

insecticidas$Insecticide <- as.factor(insecticidas$Insecticide)

#Pregunta i)
x11()
ggplot(insecticidas, aes(x = Deposit, y=Propor, color= Insecticide))+ 
  
  geom_point(size = 3, alpha = 0.8) +
  
  # Etiquetas, títulos y nombres de ejes más descriptivos
  labs(
    title = "Efectividad por tipo de Insecticida",
    subtitle = "Proporción observada en función del depósito",
    x = "Cantidad de Depósito (Deposit)",
    y = "Proporción (Propor)",
    color = "Insecticida" # Limpia el título de la leyenda
  ) +
  
  # Usamos una paleta de colores predefinida más elegante (ej. Set1 o Dark2)
  scale_color_brewer(palette = "Set1") +
  
  # Quitamos el fondo gris para usar un tema minimalista y limpio
  theme_minimal() +
  
  # Ajustes finos para que el título destaque más
  theme(
    plot.title = element_text(face = "bold", size = 14),
    plot.subtitle = element_text(color = "gray30"),
    legend.position = "right" 
  )
#ii-iii)
#Aremos la base de datos agrupados

n <- c(2, 52, 4, 49,18,33,23,19,26,7,32,22,1,53,13,40,19,35,26,28,41,13,37,17,27,27,36,18,45,9,47,7,47,7,49,5)
Y <- factor(c("Yes", "No", "Yes", "No", "Yes", "No", "Yes", "No","Yes", "No", "Yes", "No", "Yes", "No", "Yes", "No","Yes", "No", "Yes", "No", "Yes", "No", "Yes", "No","Yes", "No", "Yes", "No", "Yes", "No", "Yes", "No","Yes", "No", "Yes","No"))
Insecticid <- factor(c("A","A","A","A","A","A","A","A","A","A","A","A","B","B","B","B","B","B","B","B","B","B","B","B","C","C","C","C","C","C","C","C","C","C","C","C"))
Deposid <- c(2, 2,2.64,2.64,3.48,3.48,4.59,4.59,6.06,6.06,8,8,2, 2,2.64,2.64,3.48,3.48,4.59,4.59,6.06,6.06,8,8,2, 2,2.64,2.64,3.48,3.48,4.59,4.59,6.06,6.06,8,8)

DatosAg <- data.frame(n,Y,Insecticid,Deposid)

#Transformando en datos desagrupados
DatosAg <- DatosAg %>% group_by(Y,Insecticid,Deposid) %>%
    do(data.frame(unos= rep(1, .$n)))

#Creamos el GLM

fitlogit=glm(Y~Insecticid*I(log(Deposid)), family = binomial(link="logit"), data=DatosAg)
summary(fitlogit)

fitprob=glm(Y~Insecticid*I(log(Deposid)), family = binomial(link="probit"),data=DatosAg)
summary(fitprob)

fitcll=glm(Y~Insecticid*I(log(Deposid)), family = binomial(link="cloglog"), data=DatosAg)
summary(fitcll)

#Creamos un GLM pero incrementando Insecticid*(log(Deposid))^2

fitlogit2=glm(Y~Insecticid*poly((log(Deposid)),2,raw = TRUE), family = binomial(link="logit"), data=DatosAg)
summary(fitlogit2)

fitprob2=glm(Y~Insecticid*poly((log(Deposid)),2,raw = TRUE), family = binomial(link="probit"),data=DatosAg)
summary(fitprob2)

fitcll2=glm(Y~Insecticid*poly((log(Deposid)),2,raw = TRUE), family = binomial(link="cloglog"), data=DatosAg)
summary(fitcll2)

#Prueba de supuestos
set.seed(123)
fit2res <- simulateResiduals(fittedModel = fitcll2)

X11()
plot(fit2res)

#Prueba similar a la prueba F
#H0: beta1=0, beta2=0, beta3=0, beta4=0 y beta5=0
K=matrix(c(0,1,0,0,0,0, 
           0,0,1,0,0,0,
           0,0,0,1,0,0,
           0,0,0,0,1,0,
           0,0,0,0,0,1), ncol=6, nrow=5, byrow=TRUE)
m=c(0,0,0,0,0)
summary(glht(fitlogit, linfct=K, rhs=m), test=Chisqtest())

#Respuesta de la pregunta iV)
#a)

# 2. Crear un nuevo conjunto de datos para las líneas del modelo
# Generamos un rango de edades suave (100 puntos entre la edad mínima y máxima)
Depositseq <- seq(2, 8, length.out = 100)

# Cruzamos las edades con las ciudades que tienes en tus datos
tipoInsec <- unique(insecticidas$Insecticide) 
datos_pred <- expand.grid(Deposid = Depositseq, Insecticid = tipoInsec)

# 3. Calcular las predicciones del modelo
# type = "response" revierte la transformación logarítmica y nos da el valor esperado
datos_pred$datos_predict <- predict(fitcll2, newdata = datos_pred, type = "response")

# 4. Construir la gráfica
x11()
ggplot() +
  # Capa 1: Puntos de los datos reales
  geom_point(data = insecticidas, 
             aes(x = Deposit, y = Propor, color = Insecticide), 
             alpha = 0.5, size = 2) +
  
  # Capa 2: Líneas continuas de tu modelo fitcll2
  geom_line(data = datos_pred, 
            aes(x = Deposid, y = datos_predict, color = Insecticid), 
            linewidth = 1.2) +
  
  # Estética y etiquetas
  labs(
    title = "Efectividad por tipo de Insecticida",
    subtitle = "Proporción observada en función del depósito",
    x = "Cantidad de Depósito (Deposit)",
    y = "Proporción (Propor)",
    color = "Insecticida" # Limpia el título de la leyenda
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")


#b)
# Transformar el 70% (0.7) usando la función de enlace cloglog
# Si llegaras a regresar a link="logit", esto cambiaría a: log(0.7 / (1 - 0.7))
g_07 <- log(-log(1 - 0.70))

# Extraer todos los coeficientes del modelo (tus Betas)
betas <- coef(fitcll2)

b0 <- betas["(Intercept)"]
b1 <- betas["InsecticidB"]
b2 <- betas["InsecticidC"]
b3 <- betas["poly((log(Deposid)), 2, raw = TRUE)1"]
b4 <- betas["poly((log(Deposid)), 2, raw = TRUE)2"]
b5 <- betas["InsecticidB:poly((log(Deposid)), 2, raw = TRUE)1"]
b6 <- betas["InsecticidC:poly((log(Deposid)), 2, raw = TRUE)1"]
b7 <- betas["InsecticidB:poly((log(Deposid)), 2, raw = TRUE)2"]
b8 <- betas["InsecticidC:poly((log(Deposid)), 2, raw = TRUE)2"]

# Crear una función para resolver la ecuación cuadrática: ax^2 + bx + c = 0
resolver_dosis <- function(a, b, c) {
  discriminante <- (b^2) - (4 * a * c)
  
  if (discriminante < 0) {
    return(NA) # Si es negativo, no hay solución real
  }
  
  # Calculamos las dos posibles raíces (esto nos da log(Deposid))
  x1 <- (-b + sqrt(discriminante)) / (2 * a)
  x2 <- (-b - sqrt(discriminante)) / (2 * a)
  
  # Le aplicamos la exponencial para regresar a los mg de la Dosis
  dosis1 <- exp(x1)
  dosis2 <- exp(x2)
  
  # Una cuadrática da dos cortes. Nos interesa la dosis positiva más lógica 
  # dentro de nuestro rango de datos experimentales. Tomamos la menor válida.
  dosis_validas <- c(dosis1, dosis2)
  dosis_final <- min(dosis_validas[dosis_validas > 0])
  
  return(dosis_final)
}

# Calcular la dosis para cada insecticida usando tu álgebra
# Igualamos a cero pasando g(0.7) restando del lado derecho: c = (Constante) - g(0.7)

# Insecticida A
a_A <- b4
b_A <- b3
c_A <- b0 - g_07
Dosis_A <- resolver_dosis(a_A, b_A, c_A)

# Insecticida B
a_B <- b4 + b7
b_B <- b3 + b5
c_B <- (b0 + b1) - g_07
Dosis_B <- resolver_dosis(a_B, b_B, c_B)

# Insecticida C
a_C <- b4 + b8
b_C <- b3 + b6
c_C <- (b0 + b2) - g_07
Dosis_C <- resolver_dosis(a_C, b_C, c_C)

# Imprimir los resultados finales
resultados_b <- data.frame(
  Insecticida = c("A", "B", "C"),
  Dosis_Min_70 = c(Dosis_A, Dosis_B, Dosis_C)
)

print(resultados_b)

#c)
#Prueba similar a la prueba F
#H0: probabilidad de C>A y probabilidad C>B
K=matrix(c(0,0,1,0,0,0,log(Dosis_C),0,(log(Dosis_C)^2), 
           0,-1,1,0,0,-log(Dosis_C),log(Dosis_C),-(log(Dosis_C)^2),(log(Dosis_C)^2)), ncol=9, nrow=2, byrow=TRUE)
summary(glht(fitcll2, linfct=K, alternative = "greater"))
#rechazamos la hipotesis nula es decir que el insecticida C es mayor

#d)
K=matrix(c(0,1,0,0,0,0,0,0,0, 
           0,0,0,0,0,1,0,0,0, 
           0,0,0,0,0,0,0,1,0), ncol=9, nrow=3, byrow=TRUE)
m=c(0,0,0)
summary(glht(fitcll2, linfct=K, rhs= m))
#No se rechaza la hipotesis nula son iguales

#Tengo dudas en el en las pruebas de hipotesis
#--------------- Ejercicio 4--------------------  

datosConteo <- read_delim("C:/Users/josem/OneDrive/Documentos/Tarea_Seminario_Estadistica/datos_ejercicio_4.txt")

#creamos un termino offset
datosConteo$logn = log(datosConteo$n)
datosConteo$city = as.factor(datosConteo$city)

#i)
#Hacemos una pequeña grafica
x11()
ggplot(datosConteo, aes(x= age.Num, y= cases/n, color= city))+geom_point() 
#comentario importante es que aqui modelamos la tasa o graficamos la tasa numero de casos en el total de personas que estuvieron en riesgo

#ii)
#Ajustamos modelos presentados en la pregunta

# 1- Modelo Poisson. Componente lineal con interacciones entre la variable age.Num y city.
Poisson1 <- glm(cases ~ city*age.Num + offset(logn), family = poisson(link = "log"), data = datosConteo) 
summary(Poisson1)

# 2.-Modelo Poisson. Componente lineal con interacciones entre la variable age.Num1/2 y city.
Poisson2 <- glm(cases ~ city*I(sqrt(age.Num)) + offset(logn), family = poisson(link = "log"), data = datosConteo) 
summary(Poisson2)

# 3.-Modelo Poisson. Componente lineal con interacciones entre la variable ln(age.Num) y city.
Poisson3 <- glm(cases ~ city*I(log(age.Num)) + offset(logn), family = poisson(link = "log"), data = datosConteo) 
summary(Poisson3)

# 4.-Modelo Binomial Negativo. Componente lineal con interacciones entre la variable age.Num y city.
Binneg1 <- glm.nb(cases ~ city*age.Num + offset(logn), data = datosConteo, link= "log") 
summary(Binneg1)
# 5.-Modelo Binomial Negativo. Componente lineal con interacciones entre la variable age.Num1/2 y city.
Binneg2 <- glm.nb(cases ~ city*I(sqrt(age.Num)) + offset(logn), data = datosConteo, link= "log") 
summary(Binneg2)
# 6.-Modelo Binomial Negativo. Componente lineal con interacciones entre la variable ln(age.Num) y city.
Binneg3 <- glm.nb(cases ~ city*I(log(age.Num)) + offset(logn), data = datosConteo, link= "log") 
summary(Binneg3)

#creamos un data Frame con los valores del AIC de cada modelo
AICmodelo <- data.frame(Modelo = c("Poisson con interaciones simples", "Poisson con interaciones con ln(age.Num)", "Poisson con interacciones age.Num^1/2","Binomial Negativa con interaciones simples", "Binomial Negativa con interaciones con ln(age.Num)", "Binomial Negativa con interacciones age.Num^1/2"),ValorAIC = c(AIC(Poisson1),AIC(Poisson2), AIC(Poisson3),AIC(Binneg1),AIC(Binneg2),AIC(Binneg3)))

#Prueba de supuestos del Binneg3
X11()
plot(simulateResiduals(fittedModel = Binneg3))

#iii)
#I Argumentar si es posible concluir que a mayor edad es mayor la incidencia de la enfermedad
#Aremos una prueba de hipotesis para saber si la edad tiene efecto en almenos una ciudad
#Planteamos beta3 = beta4 = beta5 = 0 en una prueba simultanea
K=matrix(c(0,0,0,1,0,0, 
           0,0,0,0,1,0, 
           0,0,0,0,0,1), ncol=6, nrow=3, byrow=TRUE)
m=c(0,0,0)
summary(glht(Binneg3, linfct=K, rhs= m), test=Chisqtest())
#se rechaza Ho por lo que almenos una ciudad la edad tiene efecto

#Ahora aremos un prueba de hipotesis simultanea para responder la pregunta, si es posible concluir que a mayor edad es mayor la incidencia de la enfermedad.
#Ha: beta3>0, beta3+beta4>0, beta3+beta5 >0 
K=matrix(c(0,0,0,1,0,0, 
           0,0,0,1,1,0, 
           0,0,0,1,0,1), ncol=6, nrow=3, byrow=TRUE)
summary(glht(Binneg3, linfct=K, alternative = "greater"))
#como se rechaza H0 podemos concluir que beta3>0, beta3+beta4>0, beta3+beta5 >0
#por lo que podemos afirmar que a mayor edad es mayor la incidencia de la enfermedad

#II)
#Tenemos que hacer una prueba de hipotesis simultanea
#H0: beta1=0, beta2=0, beta4=0 y beta5=0
K=matrix(c(0,1,0,0,0,0, 
           0,0,1,0,0,0, 
           0,0,0,0,1,0,
           0,0,0,0,0,1), ncol=6, nrow=4, byrow=TRUE)
m=c(0,0,0,0)
summary(glht(Binneg3, linfct=K, rhs= m), test=Chisqtest())

#Grafica

# 1. Calcular la tasa de incidencia real en tus datos originales
datosConteo$tasa_real <- datosConteo$cases / datosConteo$n

# 2. Crear un nuevo conjunto de datos para las líneas del modelo
# Generamos un rango de edades suave (100 puntos entre la edad mínima y máxima)
edades_seq <- seq(min(datosConteo$age.Num), max(datosConteo$age.Num), length.out = 100)

# Cruzamos las edades con las ciudades que tienes en tus datos
ciudades <- unique(datosConteo$city)
datos_pred <- expand.grid(age.Num = edades_seq, city = ciudades)

# Aplicamos el truco del offset: fijamos logn = 0 para obtener la tasa por persona
datos_pred$logn <- 0

# 3. Calcular las predicciones del modelo
# type = "response" revierte la transformación logarítmica y nos da el valor esperado
datos_pred$tasa_predicha <- predict(Binneg3, newdata = datos_pred, type = "response")

# 4. Construir la gráfica
x11()
ggplot() +
  # Capa 1: Puntos de los datos reales
  geom_point(data = datosConteo, 
             aes(x = age.Num, y = tasa_real, color = city), 
             alpha = 0.5, size = 2) +
  
  # Capa 2: Líneas continuas de tu modelo Binneg3
  geom_line(data = datos_pred, 
            aes(x = age.Num, y = tasa_predicha, color = city), 
            linewidth = 1.2) +
  
  # Estética y etiquetas
  labs(title = "Modelo de Incidencia de la Enfermedad",
       subtitle = "Puntos = Datos observados | Líneas = Modelo ajustado (Binomial Negativa)",
       x = "Edad (age.Num)",
       y = "Tasa de Incidencia (Casos / Población en riesgo)",
       color = "Ciudad") +
  theme_minimal() +
  theme(legend.position = "bottom")

#---------------Ejercicio 5--------------

#Preparamos la base de datos
datosCategoricos <- read_delim("C:/Users/josem/OneDrive/Documentos/Tarea_Seminario_Estadistica/datos_ejercicio_5.txt")

datosCategoricos <- datosCategoricos %>%
  select(apply, pared, public, gpa)

datosCategoricos$apply = as.factor(datosCategoricos$apply)
datosCategoricos$pared = as.factor(datosCategoricos$pared)
datosCategoricos$public = as.factor(datosCategoricos$public)

#i) 
#Creamos la grafica
#Calculamos la frecuencias relativas de cada estudiante
frecuencias_relativas <- datosCategoricos %>%
  group_by(apply,pared,public)%>%
  summarise(NPersonas = n(), .groups = "drop")%>%
  mutate(FRelativas = NPersonas/400)

#Renombramos las variables tipo factor
frecuencias_relativas <- frecuencias_relativas %>%
  mutate(public = factor(public, levels = c("0", "1"), labels = c("private","public")), pared = factor(pared, levels = c("0","1"), labels = c("No", "Si")), apply = factor(apply, levels = c("unlikely", "somewhat likely", "very likely")))

#Creamos un grafico
x11()
ggplot(frecuencias_relativas, aes(x = pared, y=FRelativas, fill = apply))+
  
  geom_bar(stat = "identity", position = "dodge")+
  
  #creamos una subgrafica
  facet_wrap(~public)+
  
  #Etiquetas
  labs(title = "Interés en Estudios de Posgrado según Tipo de Universidad y Educación Parental",
       x = "Alguno de sus padres estudio un Posgrado",
       y = "Frecuencia Relativa",
       fill = "Tipo de Universidad") +
  theme_minimal()

#ii)
#Crearemos un boxplot y un histograma
x11()
ggplot(datosCategoricos, aes(y = gpa, fill = apply)) +
  geom_boxplot(color = "black", alpha = 0.8) + 
  theme_minimal() +
  labs(
    title = "Distribución de GPA por categoría",
    y = "GPA"
  )

#iii)
#Creamos un modelo multinomial con muchas con todas las interaciones gpa, public y pared
multi_interaciones <- vglm(apply ~ pared*public*gpa, family = multinomial(refLevel = "unlikely"), data = datosCategoricos)

#Creamos un modelo que no contenga ninguna interaccion
multi_no_interacciones <- vglm(apply ~ pared+public+gpa, family = multinomial(refLevel = "unlikely"), data = datosCategoricos)
  
#Creamos un modelo que solo sea el intercepto
multi_intersep <- vglm(apply ~ 1, family = multinomial(refLevel = "unlikely"), data = datosCategoricos)

#Hacemos una prueba de hipotesis para ver si podemos utilizar el modelo completo (como la prueba F)
anova(multi_interaciones, multi_intersep, type = "I")
#Se rechanza Ho por lo que si debemos utilizar el modelo completo

#Hacemos la prueba de hipotesis si debemos ocupar el modelo reducido o el completo
anova(multi_interaciones,multi_no_interacciones, type = "I")
#No podemos ver que no hay evidencia en contra de utilizar el modelo interacciones

#Verificamos el supuesto de la prueba F asociado al de la tabla anova
anova(multi_intersep, multi_no_interacciones, type = "I")
#podemos trabajar con el modelo reducido

#Calculamos el AIC de los dos modelos
AIC(multi_interaciones)
AIC(multi_no_interacciones)
#Falta por hacer una tablita

#iV)
#modelo sin probabilidades proporcionales
multi_nopro <- vglm(apply ~ pared+public+gpa, family = cumulative(parallel = FALSE), data = datosCategoricos)

#modelo con probabilidades proporcionales 
multi_pro <- vglm(apply ~ pared+public+gpa, family = cumulative(parallel = FALSE), data = datosCategoricos)


#Calculamos los AIC de cada uno
AIC(multi_nopro)
AIC(multi_pro)
#Falta por hacer una tablita
#Falta verificacion de supuestos

#v)

# 1.- Crear una secuencia de valores para el GPA (ej. de 2.0 a 4.0)
rango_gpa <- seq(from = 2.0, to = 4.0, length.out = 100)

# 2.- Armar el nuevo set de datos fijando las otras variables.
# Supongamos que queremos fijar: padres SIN posgrado ("0") y universidad PRIVADA ("0")
datos_fijos <- data.frame(
  gpa = rango_gpa,
  pared = factor("0", levels = levels(datosCategoricos$pared)),   # Ajusta "0" al texto exacto de tus niveles
  public = factor("0", levels = levels(datosCategoricos$public))  # Ajusta "0" al texto exacto de tus niveles
)

# 3.-Calcular las probabilidades predichas
# Al poner type = "response", R nos devolverá 3 columnas (una probabilidad por cada nivel)
probabilidades <- predict(multi_pro, newdata = datos_fijos, type = "response")

# 4. Unir nuestro GPA con sus probabilidades
datos_grafica <- cbind(datos_fijos, probabilidades)

# 5. Convertir los datos de formato "ancho" a "largo" para que ggplot los entienda
datos_largos <- datos_grafica %>%
  pivot_longer(
    cols = c("unlikely", "somewhat likely", "very likely"), # Las 3 columnas generadas
    names_to = "Nivel_Apply", 
    values_to = "Probabilidad"
  ) %>%
  # Aseguramos el orden del factor 
  mutate(Nivel_Apply = factor(Nivel_Apply, levels = c("unlikely", "somewhat likely", "very likely")))

# 6. Graficar las probabilidades
x11()
ggplot(data = datos_largos, aes(x = gpa, y = Probabilidad, color = Nivel_Apply)) +
  geom_line(size = 1.2) + # Líneas un poco más gruesas
  
  # Usamos una paleta de colores intuitiva (ej. rojo para unlikely, verde para very likely)
  scale_color_manual(values = c("unlikely" = "#E41A1C", 
                                "somewhat likely" = "#377EB8", 
                                "very likely" = "#4DAF4A")) +
  
  # Títulos y etiquetas
  labs(
    title = "Probabilidad de Aplicar a Posgrado según Promedio (GPA)",
    subtitle = "Escenario fijo: Padres sin posgrado | Universidad Privada",
    x = "Promedio Actual (GPA)",
    y = "Probabilidad Predicha",
    color = "Interés en Aplicar"
  ) +
  theme_minimal() +
  theme(legend.position = "bottom")
