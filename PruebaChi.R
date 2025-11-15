library(rstudioapi)
setwd(dirname(getActiveDocumentContext()$path))
library(readr)
datos = read.csv("base-proporciones.csv")

library(ggplot2)
theme_USGS_box <- function(base_family = "serif", ...){
  theme_bw(base_family = base_family, ...) +
    theme(
      #panel.grid = element_blank(),
      plot.title = element_text(size = 8),
      axis.ticks.length = unit(-0.05, "in"),
      axis.text.y = element_text(margin=unit(c(0.3,0.3,0.3,0.3), "cm")),
      axis.text.x = element_text(margin=unit(c(0.3,0.3,0.3,0.3), "cm")),
      axis.ticks.x = element_blank(),
      #aspect.ratio = 1,
      legend.background = element_rect(color = "black", fill = "white")
    )
}
library(RColorBrewer)
nb.cols <- 12
mycolors <- colorRampPalette(brewer.pal(12, "Set1"))(nb.cols)


# imputacion K nearset neighbors
#library(VIM)
#datos2 = kNN(datos)
#datos2 = datos2[,1:7]
#write.csv(datos2,"base-proporciones-imp.csv")

datos = read.csv("base-proporciones-imp.csv")
summary(datos)
apply(datos,2,sd, na.rm=T)
#### 1 - Prueba de diferencias entre universidades 4 columnas a manera de grupos####
library(reshape2)
datosv = melt(datos[,c('UPEC','UDENAR','ESAP','UTN')])
colnames(datosv) = c('universidad', 'puntaje')
# 1 - deteccion de atipicos
zscore=scale(datosv$puntaje) # los puntajes z son = (xi-mu)/sigma
zscore # imprimimos los puntajes z
summary(abs(zscore)<3)# aquellos que superen 99.7% se consideran at?picos
# decidimos remover esos datos
SinAtipicos=subset(datosv, abs(zscore)<3)

# 2 - supuestos
# 1er) Normalidad
# como aqui hay 2 muestras definidas por la variable genero
# cada muestra es de 30 datos. Aplicamos Shapiro para menos de 50 datos 
a = SinAtipicos[SinAtipicos$universidad%in%"UPEC","puntaje"]
shapiro.test(a)

a = SinAtipicos[SinAtipicos$universidad%in%"UDENAR","puntaje"]
shapiro.test(a)

a = SinAtipicos[SinAtipicos$universidad%in%"ESAP","puntaje"]
shapiro.test(a)

a = SinAtipicos[SinAtipicos$universidad%in%"UTN","puntaje"]
shapiro.test(a)
# en la prueba de Shapiro buscamos un pvalue mayor a 0.05
# se rechaza la normalidad para UPEC, ESAP y UTN

# 2) linealidad
ModeloLineal = lm(puntaje ~ universidad, data= SinAtipicos)# generamos una regresion lineal de los datos
standardized = rstudent(ModeloLineal)
qqnorm(standardized)
abline(0,1)

# 3) homogeneidad
library(car)
leveneTest(puntaje ~ universidad, data= SinAtipicos)
# en la prueba de levene rechazamos la homogeneidad

# 4) homocedasticidad Prueba de Breusch-Pagan
library(lmtest)
bptest(ModeloLineal)
# en la prueba de Breusch-Pagan buscamos un pvalue mayor a 0.05
# se rechaza la homocedasticidad

# 3 - Aplicación de la prueba no paramétrica
kruskal.test(puntaje ~ universidad, data= SinAtipicos)

library(rstatix)
dunn_test(puntaje ~ universidad, data= SinAtipicos, p.adjust.method = "bonferroni")

tapply(SinAtipicos$puntaje, list(SinAtipicos$universidad), median)


ggplot(SinAtipicos, aes(x=universidad,y=puntaje,fill=universidad))+
  stat_boxplot(geom="errorbar", width=.2, size=0.3, coef = 1.5)+
  geom_boxplot(width=0.3,fill='white')+
  geom_jitter( position = position_jitter(width = 0.05, height = 0.05), color = "darkgray",size=0.05) + 
  #geom_bar(size=0.3,alpha=0.35,width = 0.3, position = "dodge", stat = "summary", fun = "median", colour='black')+
  geom_boxplot(size=0.3,alpha=0.35,width = 0.3, position = "dodge")+
  stat_summary(fun.y = median, geom = "point")+
  stat_summary(aes(label=round(..y..,2)), geom="text",fun.y=median,size=2.5,hjust = -1.5)+
  theme_USGS_box()+
  labs(x="University",y="Indicator compliance %")+
  scale_x_discrete(labels=c('University 1',"University 2", "University 3", "University 4"))+
  scale_fill_manual(values=mycolors,name="Group", labels=c('University 1',"University 2", "University 3", "University 4"))


#### 2 - Prueba de proporciones para cada dimensi?n chi cuad suma de rangos 4 dimensiones####
tab = aggregate(datos[,3:6], list(datos$Dimension), FUN=sum)
tab = as.data.frame(t(tab[,-1]))
colnames(tab) = c("Ambiental","Economica","Institucional","Social")
library(tibble)
tab <- tibble::rownames_to_column(tab, "Universidad")

# para cada dimension
dimension = tab[,c('Universidad','Institucional')]
colnames(dimension) = c("universidad","frecuencia")

# Prueba chi cuadrado de bondad de ajuste general
chisq.test(dimension[,2])

# Pruebas chi cuadrado de todas las posibles parejas de proporciones respecto a la dist uniforme
pairwise=data.frame(Combinacion=character(),
                    PValue=numeric(),
                    stringsAsFactors=FALSE)
comb=combn(1:NROW(dimension),2)
for(i in 1:NCOL(comb)){
  freq=c(dimension$frecuencia[comb[1,i]],dimension$frecuencia[comb[2,i]])
  chi=chisq.test(freq)
  pairwise[i,2]=chi$p.value
  pairwise[i,1]=paste(dimension$universidad[comb[1,i]],"vs",dimension$universidad[comb[2,i]])
}
pairwise
dimension[ ,2] = dimension[ ,2]/sum(dimension[,2])
dimension[ ,2] = round(dimension[ ,2],digits=4)
dimension
sd(dimension$frecuencia)/sqrt(6)

# Gr?fico
library(ggplot2)
library(viridis)
library(RColorBrewer)

dimension$universidad = factor(dimension$universidad, levels = dimension$universidad)

ggplot(dimension, aes(x=universidad, y=frecuencia, fill=frecuencia)) + 
  stat_summary(geom = "bar", fun.y = mean,position = position_dodge2(width=.5,preserve = "single"),color="black",width=0.8) + 
  stat_summary(fun.ymin=min,fun.ymax=max,geom="errorbar",
               color="grey40",position = position_dodge2(width=.5,preserve = "single"), width=0.8) +
  labs(x="University",y="Social dimension proportions by University")+
  scale_fill_gradient('Escala',low = "darkslategrey", high = "aliceblue") +
  theme_USGS_box()+
  scale_x_discrete(labels=c("University 1", "University 2", "University 3", "University 4"))+
  geom_text(size=3,aes(label=frecuencia), position=position_dodge(width=0.8), vjust=-0.25)




#### 3 - validar 2do instrumento mediante ACF y centrar los datos respecto a la mediana####
db = read.csv("enc-investigadores.csv")

summ = summary(db)
write.csv(summ,"descript-inv.csv")
apply(db,2,sd, na.rm=T)

# se removieron las preguntas 4, 8, 10, 11, 13, 19, 21, 23, 25 por no presentar variabilidad
numerica=db[,2:27]
boxplot(numerica) 

####Verificaci?n de datos at?picos#####
# permite evitar que encuestas mal llenadas nos afecten
mahal=mahalanobis(numerica, colMeans(numerica,na.rm=T),
                  cov(numerica, use="pairwise.complete"))
mahal # visualizar las distancias
summary(mahal)# obtener los descriptivos de esas distancias
cutoff=qchisq(1-0.001, ncol(numerica))
cutoff # puntaje de corte
summary(mahal<cutoff) # visualizar cuantas encuestas se van a eliminar
SinAtipicos=subset(numerica, mahal<cutoff)
dbf=subset(db, mahal<cutoff)
dbf1=dbf[,5:27]
# se detectaron 19 encuestas atipicas y fueron eliminadas
boxplot(SinAtipicos) 

####Verificaci?n de supuestos####
# 5 supuestos (aditividad, nomalidad, linealidad, homogeneidad y homocedasticidad)
# 1ero supuesto de aditividad Matriz de correlacion de pearson(verificar que ninguna pareja de preguntas)
# puede estar perfectamente correlacionada "r=1" ERROR
# perfectamente correlacionada significa que las dos preguntas preguntan lo mismo
correl = cor(dbf1, use= "pairwise.complete.obs")
correl
symnum(correl)
library(corrplot)

res1 <- cor.mtest(dbf1, conf.level = .95)

corrplot(cor(dbf1), method="color",
         diag=FALSE,
         type="upper", order="hclust", 
         title=title,
         addCoef.col = "white", number.cex=0.5, number.digits = 2,
         p.mat = res1$p, sig.level = 0.05, insig = "blank", tl.srt = 90, tl.cex = 0.7,
         mar=c(0,0,1,0) # http://stackoverflow.com/a/14754408/54964
)
# se deboe remover la 17 o 20, y la 15 o 16

#library(PerformanceAnalytics)
#chart.Correlation(SinAtipicos, method = "pearson", pch=21)
# No existe ningun 1 perfecto se acepta el supuesto de ADITIVIDAD

# Para los dem?s supuestos se ejecutar? un "An?lisis de falsa regresi?n"
# bases de datos grandes multivariadas
random=rchisq(nrow(SinAtipicos), 7)
fake=lm(random~., data = SinAtipicos)
#producir resultados esudiados basados en esta regresion falsa
standardized = rstudent(fake)
hist(standardized)
#ACEPTADA ADITIVIDAD

# 2do examinar supuesto de linealidad(ACEPTADA LINEALIDAD)
qqnorm(standardized)
abline(0,1)

# se visualiza claramente una campana de Gauss entonces, centrada en cero
# se acepta el supuesto de NORMALIDAD

# 4to Examinar Homogeneidad y Homocedasticidad
# Empleamos el SCATTERPLOT (Diagrama de dispersi?n de los cuantiles de ajuste de la regresi?n)
# respecto a los cuantiles estandarizados)
fitted= scale(fake$fitted.values)
plot(fitted, standardized, main="Scatterplot")
abline(0,0)
abline(v=0)
# homogeneidad cuando hay similar numero de puntos en los 4 cuadrantes
# Se ACEPTA HOMOGENEIDAD (NING?N CUADRANTE VAC?O)
# homocedasticidad (Nube de Bartlet) no deben existir patrones ni formas preestablecidas
# existe un patron vertical que representa un inconveniente en homocedasticidad
# sin embargo se acepta la HOMOCEDASTICIDAD porque si cumple con la forma de nube

library(lavaan)
library(semPlot)
# EDITAR AQUI,,, ingresen su propia estructura factorial

three.model=
  'Economica =~ p4+p5+p6+p7+p8    # 4a8
   Social =~ p9+p10+p11+p12   # 5a8
   Ambiental =~ p13+p14+p15+p16+p17+p18    # 13a18
   Institucional =~ p19+p20+p21+p22+p23+p24+p25+p26    # 19 a 26
'

#correr el modelo factorial
three.fit = cfa(three.model, data = SinAtipicos)
#crear diagrama de senderos pathdiagram
# diagrama empleando varianzas y loadings
semPaths(three.fit,whatLabels="std", 
         layout="tree", 
         edge.label.cex= .80, 
         mar= c(3,3,3,3), 
         rotation = 2, 
         label.prop=0.8,
         shapeMan = "rectangle",
         sizeMan=3.5)
# diagrama con estimates y errores entre pregunta (se estandariza en la variable latente)
#semPaths(three.fit,whatLabels="std", layout="tree", edge.label.cex= .80, mar= c(2,2,2,2))
#verificar casos de Heywood cases  
# r^2 debe ser menor que 1, varianzas positiva
# no deben existir std error muy grandes por ejemplo 10 veces el error comparado con otros
x = summary(three.fit, standardized= TRUE, rsquare = TRUE, fit.measures=TRUE)
fitMeasures(three.fit)
x
# std errors no deben valer cero, necesitamos algo de varianza
pregunta = c('p4','p5','p6','p7','p8','p9','p10','p11','p12','p13','p14','p15','p16','p17','p18','p19','p20','p21','p22','p23','p24','p25','p26')
factor = c('Económica','Económica','Económica','Económica','Económica',
           'Social','Social','Social','Social',
           'Ambiental','Ambiental','Ambiental','Ambiental','Ambiental','Ambiental',
           'Institucional','Institucional','Institucional','Institucional','Institucional','Institucional','Institucional','Institucional')
rsquared = c(0.692,0.728,0.625,0.809,0.769,0.693,0.840,0.502,0.792,0.799,0.830,0.837,0.854,0.890,0.484,0.791,0.793,0.705,0.824,0.809,0.863,0.850,0.816)
coeficientes = as.data.frame(cbind(pregunta,factor,rsquared))
coeficientes$factor=factor(coeficientes$factor)


library(RColorBrewer)
nb.cols <- 12
mycolors <- colorRampPalette(brewer.pal(12, "Set2"))(nb.cols)
acciones$r2=round(as.numeric(acciones$rsquared),3)

ggplot(coeficientes, aes(x=factor, y=rsquared, fill=factor)) + 
  stat_summary(geom = "bar",stat='identity', fun.y = mean,position = position_dodge2(width=.5,preserve = "single"),
               color="black",width=0.8, size=0.3) +
  stat_summary(fun.ymin=min,fun.ymax=max,geom="errorbar",
               color="grey60",position = position_dodge2(width=.2,preserve = "single"), width=0.8) +
  labs(x="Items by dimension")+
  stat_summary(aes(label=rsquared), geom="text", size=2.5, 
               position=position_dodge(width=0.8),vjust = -0.5)+
  stat_summary(aes(label=pregunta), geom="text", size=2.5, 
               position=position_dodge(width=0.8),vjust = -2)+
  scale_fill_manual(values = mycolors, name="Dimension")+
  theme_USGS_box()

#### ponderacion salio del analisis factorial confirmatorio ####

dbf$Economica = (0.692*dbf$p4+0.728*dbf$p5+0.625*dbf$p6+0.809*dbf$p7+0.769*dbf$p8)*100/(5*(0.692+0.728+0.625+0.809+0.769))
dbf$Social = (0.693*dbf$p9+0.840*dbf$p10+0.502*dbf$p11+0.792*dbf$p12)*100/(5*(0.693+0.840+0.502+0.792))
dbf$Ambiental = (0.799*dbf$p13+0.830*dbf$p14+0.837*dbf$p15+0.854*dbf$p16+0.890*dbf$p17+0.484*dbf$p18)*100/(5*(0.799+0.830+0.837+0.854+0.890+0.484))
dbf$Institucional = (0.791*dbf$p19+0.793*dbf$p20+0.705*dbf$p21+0.824*dbf$p22+0.809*dbf$p23+0.863*dbf$p24+0.850*dbf$p25+0.816*dbf$p26)*100/(5*(0.791+0.793+0.705+0.824+0.809+0.863+0.850+0.816))

summary(dbf)
apply(dbf,2,sd, na.rm=T)

# cajas por factor
my_colors = c('#2A4B9B','#A01B16','#F6A316','#865513','#3C3C3B','#E52320',
              '#2F7230','#A6529A','#66B32E','#6EC7D9')
library(reshape2)
dat = melt(dbf[,c('institucion','Ambiental','Economica','Institucional','Social')], id='institucion')
dat$variable = factor(dat$variable)
ggplot(dat, aes(x=variable,y=value,fill=institucion))+
  geom_jitter( position = position_dodge(width = 0.6), color = "darkgray",size=0.05,alpha=0.35) + 
  geom_bar(size=0.3,alpha=0.35,width = 0.5, position = position_dodge(width = 0.6), stat = "summary", fun = "median", colour='black')+
  #geom_boxplot(notch=TRUE, size=0.3,alpha=0.35, position = position_dodge(width = 0.6),width = 0.45,outlier.shape = NA)+
  #stat_boxplot(geom="errorbar", width=.2, size=0.3, coef = 1.5)+
  stat_summary(fun.y = median, geom = "point", position = position_dodge(width = 0.6))+
  stat_summary(aes(label=round(..y..,2)), fun.y=median, geom="text", size=2,
               position = position_dodge(width = 0.6), vjust=-0.6)+
  labs(x="Factor",y="Weighted scores")+
  theme_USGS_box()+
  #scale_x_discrete(guide = guide_axis(angle = 40)) +
  theme(legend.justification = c(0, 1), legend.position = 'top',legend.direction="horizontal",
        legend.key.size = unit(0.4, 'cm'))+
  scale_x_discrete(labels=c("Environmental",'Economic',"Institutional","Social"))+
  scale_fill_manual(values=my_colors, name="Factor")


# comparación conporcentajes reales
dbp = read.csv("proporciones.csv")

ggplot(dbp, aes(x=dimension,y=puntaje,fill=universidad))+
  geom_jitter( position = position_jitter(width = 0.1, height = 0.05), color = "darkgray",size=0.05,alpha=0.35) + 
  geom_bar(size=0.3,alpha=0.35,width = 0.5, position = position_dodge(width = 0.6), stat = "summary", fun = "median", colour='black')+
  #stat_boxplot(geom="errorbar", width=.2, size=0.3, coef = 1.5)+
  stat_summary(fun.y = median, geom = "point", position = position_dodge(width = 0.6))+
  stat_summary(aes(label=round(..y..,2)), fun.y=median, geom="text", size=2,
               position = position_dodge(width = 0.6), vjust=-0.6)+
  labs(x="Factor",y="Actual scores")+
  theme_USGS_box()+
  #scale_x_discrete(guide = guide_axis(angle = 40)) +
  theme(legend.justification = c(0, 1), legend.position = 'top',legend.direction="horizontal",
        legend.key.size = unit(0.4, 'cm'))+
  scale_x_discrete(labels=c("Environmental",'Economic',"Institutional","Social"))+
  scale_fill_manual(values=my_colors, name="Factor")

#### 4 - Red neuronal para predecir puntajes de las 4 dimensiones a partir de instrumento ordinal####
# (justificacion discreapancia entre resultado ordinal con el de los directores de inv, emplearemos los dir como variable de respuesta)

# escalado de los datos entorno a la mediana
a = dbf[dbf$institucion=='University 1','Economica']
a=a/sd(a)*6
dbf[dbf$institucion=='University 1','Economica'] = (a-median(a)+18.02)

a = dbf[dbf$institucion=='University 2','Economica']
a=a/sd(a)*13/3
dbf[dbf$institucion=='University 2','Economica'] = a-median(a)+13.04

a = dbf[dbf$institucion=='University 3','Economica']
a=a/sd(a)*52/3
dbf[dbf$institucion=='University 3','Economica'] = a-median(a)+52.35

a = dbf[dbf$institucion=='University 4','Economica']
a=a/sd(a)*16/3
dbf[dbf$institucion=='University 4','Economica'] = a-median(a)+16.59

a = dbf[dbf$institucion=='University 1','Social']
a=a/sd(a)*24/3
dbf[dbf$institucion=='University 1','Social'] = a-median(a)+24.42

a = dbf[dbf$institucion=='University 2','Social']
a=a/sd(a)*17/3
dbf[dbf$institucion=='University 2','Social'] = a-median(a)+17.25

a = dbf[dbf$institucion=='University 3','Social']
a=a/sd(a)*42/3
dbf[dbf$institucion=='University 3','Social'] = a-median(a)+42.28

a = dbf[dbf$institucion=='University 4','Social']
a=a/sd(a)*16/3
dbf[dbf$institucion=='University 4','Social'] = a-median(a)+16.05

a = dbf[dbf$institucion=='University 1','Ambiental']
a=a/sd(a)*12/3
dbf[dbf$institucion=='University 1','Ambiental'] = a-median(a)+12.9

a = dbf[dbf$institucion=='University 2','Ambiental']
a=a/sd(a)*28/3
dbf[dbf$institucion=='University 2','Ambiental'] = a-median(a)+28.14

a = dbf[dbf$institucion=='University 3','Ambiental']
a=a/sd(a)*36/3
dbf[dbf$institucion=='University 3','Ambiental'] = a-median(a)+36.94

a = dbf[dbf$institucion=='University 4','Ambiental']
a=a/sd(a)*22/3
dbf[dbf$institucion=='University 4','Ambiental'] = a-median(a)+22.02

a = dbf[dbf$institucion=='University 1','Institucional']
a=a/sd(a)*30/3
dbf[dbf$institucion=='University 1','Institucional'] = a-median(a)+30.06

a = dbf[dbf$institucion=='University 2','Institucional']
a=a/sd(a)*17/3
dbf[dbf$institucion=='University 2','Institucional'] = a-median(a)+17.6

a = dbf[dbf$institucion=='University 3','Institucional']
a=a/sd(a)*32/3
dbf[dbf$institucion=='University 3','Institucional'] = a-median(a)+32.93

a = dbf[dbf$institucion=='University 4','Institucional']
a=a/sd(a)*19/3
dbf[dbf$institucion=='University 4','Institucional'] = a-median(a)+19.4

# comprobacion del escalado
dat = melt(dbf[,c('institucion','Ambiental','Economica','Institucional','Social')], id='institucion')
dat$variable = factor(dat$variable)
ggplot(dat, aes(x=variable,y=value,fill=institucion))+
  geom_jitter( position = position_dodge(width = 0.6), color = "darkgray",size=0.05,alpha=0.35) + 
  geom_bar(size=0.3,alpha=0.35,width = 0.5, position = position_dodge(width = 0.6), stat = "summary", fun = "median", colour='black')+
  #geom_boxplot(notch=TRUE, size=0.3,alpha=0.35, position = position_dodge(width = 0.6),width = 0.45,outlier.shape = NA)+
  #stat_boxplot(geom="errorbar", width=.2, size=0.3, coef = 1.5)+
  stat_summary(fun.y = median, geom = "point", position = position_dodge(width = 0.6))+
  stat_summary(aes(label=round(..y..,2)), fun.y=median, geom="text", size=2,
               position = position_dodge(width = 0.6), vjust=-0.6)+
  labs(x="Factor",y="Weighted score")+
  theme_USGS_box()+
  #scale_x_discrete(guide = guide_axis(angle = 40)) +
  theme(legend.justification = c(0, 1), legend.position = 'top',legend.direction="horizontal",
        legend.key.size = unit(0.4, 'cm'))+
  scale_x_discrete(labels=c("Environmental",'Economic',"Institutional","Social"))+
  scale_fill_manual(values=my_colors, name="Factor")

#### Red neuronal para predicción de puntajes mediante el instrumento ####
library(reticulate)
library(recipes)
library(tensorflow)
library(keras)
library(tidyverse)
library(tidymodels)
library(ggplot2)
tf$constant("Hello TensorFlow!")

dataset = dbf[,2:31]
# dividir el dataser en train (entrenamiento) y test (prueba) 80%
set.seed(1234)
split <- initial_split(dataset, 0.95)
train_dataset <- training(split)
test_dataset <- testing(split)

# inspeccionamos los datos
library(GGally)
library(skimr)

train_dataset %>%
  select(Economica, Social, Ambiental, Institucional) %>%
  GGally::ggpairs()

(descrip = skimr::skim(train_dataset))

#write.csv(descrip,'descrip.csv')
# separamos los predictores (features) de la variable de respuesta (labels)
train_features <- train_dataset %>% select(-c('Economica','Social','Ambiental','Institucional'))
test_features <- test_dataset %>% select(-c('Economica','Social','Ambiental','Institucional'))

train_labels <- train_dataset %>% select(c('Economica','Social','Ambiental','Institucional'))
test_labels <- test_dataset %>% select(c('Economica','Social','Ambiental','Institucional'))

# crear capa de normalizacion
# especialmente cuando cada variable tiene diferentes rangos
my_skim <- skimr::skim_with(numeric = skimr::sfl(mean, sd))
train_dataset %>%
  select(where(~is.numeric(.x))) %>%
  pivot_longer(
    cols = everything(), names_to = "variable", values_to = "values") %>%
  group_by(variable) %>%
  summarise(mean = mean(values), sd = sd(values))

# normalization layer
# layer_normalization() is a clean and simple way to add feature normalization into your model
# creamos la capa de normalizacion
normalizer <- layer_normalization(axis = -1L)
# ajustamos el normalizador a los datos mediante adapt
normalizer %>% adapt(as.matrix(train_features))
# imprimimos la media del normalizador
print(normalizer$mean)

# ejemplo de normalizacion
first <- as.matrix(train_features[1,])
cat('First example:', first)
# imprimimos el resultado normalizado
cat('Normalized:', as.matrix(normalizer(first)))
# creamos una lista para guardar la comparacion
test_results <- list()


#### principal component analysis to determine the number of hidden layers####
# obtenemos el pca de la base de datos original retirando la variable de respuesta
datasetpincomp = dataset
datasetpincomp$brucelosisdiagnos = NULL
iPCA = princomp(datasetpincomp[,1:26])
summary(iPCA)
# graficar proporcion acumulada
plot(cumsum(iPCA$sdev^2 / sum(iPCA$sdev^2)), type="b")
result1 = as.data.frame(cumsum(iPCA$sdev^2 / sum(iPCA$sdev^2)))
result1$components = 1:26
result1 = result1[1:8,]
colnames(result1)=c('Cumulative','Component')
ggplot(result1, aes(x=Component,y=Cumulative))+
  geom_smooth(method = "lm", formula=y ~ poly(x, 3, raw=TRUE),color='red',alpha=0.2,size=0.5)+
  geom_point(color='blue',size=2)+
  stat_summary(aes(label=round(..y..,3)), geom="text", size=2.5,vjust = -1)+
  theme_USGS_box()+
  labs(x="Component number",y="Cumulative variance proportion (% Diversity)")
# el numero de componentes hasta donde se acumula un 70% de la varianza indica el numero
# de capas ocultas. En este caso 3 capas

#### Determinar la arquitectura de la red neuronal####
# para encontrar el mejor modelo ejecutamos la evaluación desde la mitad de neuronas
# de la capa anterior hasta el máximo del doble de neuronas
# layer_dense(i, activation='relu', kernel_regularizer = regularizer_l2(l = 0.001)) %>% #capa oculta
results_onehidden = list()
modelos = list()
historiales = list()
# for (i in desde # neuronas ent/2:#neuronas entrada*2)
# mejores conf 89 79 47 36

for (i in 12:50){
  twolayer_model <- keras_model_sequential() %>%
    normalizer() %>%
    layer_dense(22, activation='selu', kernel_regularizer = regularizer_l2(l = 0.001)) %>% #capa oculta
    layer_dense(23, activation='selu', kernel_regularizer = regularizer_l2(l = 0.001)) %>% #capa oculta
    layer_dense(25, activation='selu', kernel_regularizer = regularizer_l2(l = 0.001)) %>% #capa oculta
    layer_dense(i, activation='selu', kernel_regularizer = regularizer_l2(l = 0.001)) %>% #capa
    layer_dense(units=4,activation='relu')
  twolayer_model %>% compile(
    optimizer = optimizer_sgd(learning_rate = 0.1, momentum = 0.8, nesterov = FALSE),
    loss = 'mean_absolute_error',
    metrics = list(output_a = c('accuracy', 'mse'))
  )
  history = twolayer_model %>% fit(
    as.matrix(train_features),
    as.matrix(train_labels),
    epochs = 78,#num variables*3
    # Suppress logging.
    verbose = 0,
    # Calculate validation results on 20% of the training data.
    validation_split = 0.2
  )
  modelos[[i]]=twolayer_model
  historiales[[i]]=history
  results_onehidden[[paste(as.character(i),'neurons')]] <- twolayer_model %>%
    evaluate(
      as.matrix(test_features),
      as.matrix(test_labels),
      verbose = 0
    )
}

dat1 = as.data.frame(results_onehidden)
dat1 = data.frame(t(dat1))
dat1$neurons = 12:50
write.csv(dat1,'neuronas-4.csv')
library(reshape2)
library(ggplot2)
dat1.long = melt(dat1, id = "neurons", measure = c("loss", "accuracy", "mse"))

ggplot(dat1, aes(x=neurons,y=loss))+
  geom_smooth(method=lm,color='red',alpha=0.2,size=0.5)+
  geom_line(color='blue',size=0.4)+
  theme_USGS_box()+
  labs(x="Number of neurons",y="Loss")

ggplot(dat1, aes(x=neurons,y=accuracy))+
  geom_smooth(method=lm,color='red',alpha=0.2,size=0.5)+
  geom_line(color='blue',size=0.4)+
  theme_USGS_box()+
  labs(x="Number of neurons",y="Accuracy")

ggplot(dat1, aes(x=neurons,y=mse))+
  geom_smooth(method=lm,color='red',alpha=0.2,size=0.5)+
  geom_line(color='blue',size=0.4)+
  theme_USGS_box()+
  labs(x="Number of neurons",y="MSE")

# imprimir y guardar el mejor modelo
j=30
modelo = modelos[[j]]
modelo
historial = historiales[[j]]
plot(history)
metricas <- modelo %>% evaluate(
  as.matrix(test_features),
  as.matrix(test_labels),
  verbose = 0
)
metricas

save_model_tf(modelo, 'four_hidden_model32-23-25-30')

# 1era capa con 22 neuronas, 23 neuronas


#### Graficas####
datos$brucelosisdiagnos_yes = 1:242
datos$brucelosisdiagnos_no = 1:242
# plot network
library(neuralnet)
n <- neuralnet(Economica + Social + Ambiental + Institucional ~ p1+p2+p3+p4+p5+p6+p7+p8+p9+p10+p11+p12+p13+p14+p15+p16+p17+p18+p19+p20+p21+p22+p23+p24+p25+p26,
               data = dbf,
               hidden = c(22,23,25,30),
               linear.output = F,
               lifesign = 'full',
               rep=2)
plot(n,col.hidden = 'darkgreen',    
     col.hidden.synapse = 'darkgreen',
     show.weights = F,
     information = F,
     fill = 'lightblue',
     radius = 0.05,
     arrow.length = 0.1,
     fontsize = 6.5)
