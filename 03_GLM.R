###Sesion 03: GLM###

##Establecer directorio de trabajo##
setwd("C:/Users/USER/Desktop/ADE2025/03_GLM")

##Cargar librerias##
library(readxl)
library(ggplot2)
library(mvabund)
library(tidyverse)
library(car)

##Cargar datos##
cistanthe <- read_excel("BD_glm.xlsx", sheet="Cistanthe")
microlophus <- read_excel("BD_glm.xlsx", sheet="Microlophus")
roble <- read_excel("BD_glm.xlsx", sheet="Roble")

##Familias de distribucion##
#binomial:          datos binarios
#poisson:           datos discretos (conteos) donde varianza = media
#gaussian:          datos continuos en general
#gamma:             datos continuos positivos sin ceros

##Datos binarios##
hist(microlophus$Prevalencia)

microlophus$Temporada <- as.factor(microlophus$Temporada)
microlophus$Sexo <- as.factor(microlophus$Sexo)

glm_bin <- glm(Prevalencia~Temporada+Sexo+LHC, family=binomial, data =microlophus)
summary(glm_bin)


ggplot(microlophus, aes(x=Temporada, y=Prevalencia, fill=Temporada)) +
  stat_summary(fun.data=mean_sdl, geom="bar", position="dodge") +
  stat_summary(fun.data=mean_cl_boot, geom="errorbar", position=position_dodge(width=0.9), width=0.3) +
  theme_minimal()


data_microlophus <- expand.grid(LHC=seq(min(microlophus$LHC), max(microlophus$LHC), length.out=100), 
                        Temporada=levels(microlophus$Temporada), 
                        Sexo=levels(microlophus$Sexo))

data_microlophus$pred <- predict(glm_bin, newdata=data_microlophus, type="response")

ggplot(data_microlophus, aes(x=LHC, y=pred, color=Temporada, linetype=Sexo)) +
  geom_line(size=1) +
  theme_minimal()

###Datos discretos#
hist(microlophus$parasitos)
shapiro.test(microlophus$parasitos)

glm_disc <- manyglm(parasitos~Temporada+Sexo+LHC, family="poisson", data=microlophus)
summary(glm_disc)
AIC(glm_disc)

ggplot(microlophus, aes(x=LHC, y=parasitos, shape=Temporada, color=Temporada)) +
  geom_point(size=2, shape=16) +
  geom_smooth(method="lm", aes(fill=Temporada),alpha=0.3, se=F) +
  theme_minimal()


##datos mixtos##
cistanthe$Sitios <- as.factor(cistanthe$Sitios)
hist(cistanthe$Frutos)
shapiro.test(cistanthe$Frutos)

glm_mix <- glm(Frutos~Sitios+altura+hojas+grosor_h+fvm+SLA+dens_est+clorof+betacian, family="gaussian", data=cistanthe)
summary(glm_mix)

ggplot(cistanthe, aes(x=altura, y=Frutos)) +
  geom_point(size=2, shape=16, alpha=0.5, color="blue") +
  geom_smooth(method="lm", color="red", fill="red", alpha=0.3) +
  theme_minimal()

ggplot(cistanthe, aes(x=hojas, y=Frutos)) +
  geom_point(size=2, shape=16, alpha=0.5, color="blue") +
  geom_smooth(method="lm", color="red", fill="red", alpha=0.3) +
  theme_minimal()

ggplot(cistanthe, aes(x=fvm, y=Frutos)) +
  geom_point(size=2, shape=16, alpha=0.5, color="blue") +
  geom_smooth(method="lm", color="red", fill="red", alpha=0.3) +
  theme_minimal()

ggplot(cistanthe, aes(x=SLA, y=Frutos)) +
  geom_point(size=2, shape=16, alpha=0.5, color="blue") +
  geom_smooth(method="lm", color="red", fill="red", alpha=0.3) +
  theme_minimal()

##analisis de covarianza o ANCOVA##
roble$Treatment <- as.factor(roble$Treatment)
roble$Groups <- as.factor(roble$Groups)

ancova <- aov(BAI2010~Treatment*Groups+BA2010, data=roble)
summary(ancova)

ggplot(roble, aes(x=Treatment, y=BAI2010, fill=Treatment)) +
  stat_summary(fun.data=mean_sdl, geom="bar", position="dodge") +
  stat_summary(fun.data=mean_cl_boot, geom="errorbar", position=position_dodge(width=0.9), width=0.3) +
  theme_minimal()

ggplot(roble, aes(x=BA2010, y=BAI2010, shape=Treatment, color=Treatment)) +
  geom_point(size=2, shape=16) +
  geom_smooth(method="lm", aes(fill=Treatment),alpha=0.3, se=F) +
  theme_minimal()

shapiro.test(x=roble$BAI2010)
shapiro.test(x=ancova$residuals)
leveneTest(BAI2010~Treatment*Groups, data=roble)

