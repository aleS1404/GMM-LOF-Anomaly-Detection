# ============================================================
# PROYECTO: DETECCIÓN DE ANOMALÍAS CON GMM Y LOF
# DATASET: NSL-KDD / KDDTrain+.txt
# ============================================================

# 1. Instalar paquetes solo una vez
#install.packages(c(
#  "tidyverse", "mclust", "dbscan", "plotly",
#  "shiny", "shinydashboard", "caret", "DT"
#))

# 2. Cargar librerías
library(tidyverse)
library(mclust)
library(dbscan)
library(plotly)
library(caret)

#install.packages(c("htmlwidgets", "webshot2"))

library(htmlwidgets)
library(webshot2)
# ============================================================
# 3. CARGA DEL DATASET
# ============================================================

columnas <- c(
  "duration", "protocol_type", "service", "flag", "src_bytes", "dst_bytes",
  "land", "wrong_fragment", "urgent", "hot", "num_failed_logins",
  "logged_in", "num_compromised", "root_shell", "su_attempted",
  "num_root", "num_file_creations", "num_shells", "num_access_files",
  "num_outbound_cmds", "is_host_login", "is_guest_login", "count",
  "srv_count", "serror_rate", "srv_serror_rate", "rerror_rate",
  "srv_rerror_rate", "same_srv_rate", "diff_srv_rate",
  "srv_diff_host_rate", "dst_host_count", "dst_host_srv_count",
  "dst_host_same_srv_rate", "dst_host_diff_srv_rate",
  "dst_host_same_src_port_rate", "dst_host_srv_diff_host_rate",
  "dst_host_serror_rate", "dst_host_srv_serror_rate",
  "dst_host_rerror_rate", "dst_host_srv_rerror_rate",
  "attack", "difficulty"
)

datos <- read.csv("KDDTrain+.txt", header = FALSE)
colnames(datos) <- columnas

# Convertimos la etiqueta original en una clase binaria:
# normal = Normal
# cualquier otro ataque = Anomalia
datos$clase_binaria <- ifelse(datos$attack == "normal", "Normal", "Anomalia")
datos$clase_binaria <- factor(datos$clase_binaria, levels = c("Normal", "Anomalia"))

table(datos$clase_binaria)

# ============================================================
# 4. MUESTREO Y PREPROCESAMIENTO
# ============================================================

set.seed(123)

# Se trabaja con una muestra para reducir tiempo de procesamiento
datos_muestra <- datos %>%
  sample_n(10000)

# Variable real para evaluación posterior
y_real <- datos_muestra$clase_binaria
y_real <- factor(y_real, levels = c("Normal", "Anomalia"))

# Se eliminan variables que no entrarán al modelo
x <- datos_muestra %>%
  select(-attack, -difficulty, -clase_binaria)

# Convertir variables categóricas a variables dummy
x_dummy <- model.matrix(~ . - 1, data = x)

# Eliminar columnas con varianza cero o casi cero
# Esto evita errores al escalar y al aplicar GMM
nzv <- nearZeroVar(x_dummy)

if(length(nzv) > 0){
  x_dummy_clean <- x_dummy[, -nzv]
} else {
  x_dummy_clean <- x_dummy
}

# Escalamiento de variables
x_scaled <- scale(x_dummy_clean)

# Verificación de valores problemáticos
sum(is.na(x_scaled))
sum(is.infinite(x_scaled))

# Si existieran NA, se reemplazan por 0 como medida de seguridad
x_scaled[is.na(x_scaled)] <- 0

# ============================================================
# 5. PCA PARA REDUCIR DIMENSIONALIDAD
# ============================================================

# GMM funciona mejor con menos dimensiones
pca <- prcomp(x_scaled, center = FALSE, scale. = FALSE)

# Se toman los primeros 10 componentes principales
x_pca <- pca$x[, 1:10]

# ============================================================
# 6. MODELO GMM
# ============================================================

modelo_gmm <- Mclust(x_pca, G = 1:5)

summary(modelo_gmm)

# La incertidumbre mide qué tan dudosa es la clasificación
# Valores altos = posible anomalía

densidad_gmm <- modelo_gmm$uncertainty

# Calculamos la tasa real de anomalías del dataset
tasa_anomalia_real <- mean(y_real == "Anomalia")
tasa_anomalia_real

# Umbral ajustado a la proporción real de anomalías
umbral_gmm <- quantile(
  densidad_gmm,
  1 - tasa_anomalia_real
)
# Si la confianza del modelo es baja, se marca como anomalía
anomalia_gmm <- ifelse(
  densidad_gmm > umbral_gmm,
  "Anomalia",
  "Normal"
)

anomalia_gmm <- factor(anomalia_gmm, levels = c("Normal", "Anomalia"))

table(anomalia_gmm)

# ============================================================
# 7. MODELO LOF
# ============================================================

# LOF detecta anomalías según baja densidad local
lof_score <- lof(x_scaled, minPts = 20)

# Umbral ajustado a la proporción real de anomalías
# Los valores más altos de LOF indican mayor rareza
umbral_lof <- quantile(lof_score, 1 - tasa_anomalia_real)

anomalia_lof <- ifelse(
  lof_score > umbral_lof,
  "Anomalia",
  "Normal"
)

anomalia_lof <- factor(anomalia_lof, levels = c("Normal", "Anomalia"))

table(anomalia_lof)

# ============================================================
# 8. DATAFRAME PARA VISUALIZACIÓN
# ============================================================

df_vis <- data.frame(
  PC1 = pca$x[, 1],
  PC2 = pca$x[, 2],
  Real = y_real,
  GMM = anomalia_gmm,
  LOF = anomalia_lof,
  LOF_Score = lof_score,
  GMM_Prob = densidad_gmm
)

# ============================================================
# 9. GRÁFICO PCA - GMM
# ============================================================

plot_ly(
  df_vis,
  x = ~PC1,
  y = ~PC2,
  color = ~GMM,
  type = "scatter",
  mode = "markers",
  text = ~paste(
    "Real:", Real,
    "<br>GMM:", GMM,
    "<br>Probabilidad GMM:", round(GMM_Prob, 4)
  )
) %>%
  layout(
    title = "Anomalías detectadas por GMM",
    xaxis = list(title = "Componente Principal 1"),
    yaxis = list(title = "Componente Principal 2")
  )

# ============================================================
# 10. GRÁFICO PCA - LOF
# ============================================================

plot_ly(
  df_vis,
  x = ~PC1,
  y = ~PC2,
  color = ~LOF,
  type = "scatter",
  mode = "markers",
  text = ~paste(
    "Real:", Real,
    "<br>LOF:", LOF,
    "<br>LOF Score:", round(LOF_Score, 4)
  )
) %>%
  layout(
    title = "Anomalías detectadas por LOF",
    xaxis = list(title = "Componente Principal 1"),
    yaxis = list(title = "Componente Principal 2")
  )

# ============================================================
# 11. GRÁFICO TIPO SERIE - GMM
# ============================================================

variable_visual <- x_scaled[, 1]

df_serie_gmm <- data.frame(
  indice = 1:length(variable_visual),
  valor = as.numeric(variable_visual),
  tipo = anomalia_gmm
)

plot_ly() %>%
  add_lines(
    data = df_serie_gmm,
    x = ~indice,
    y = ~valor,
    line = list(color = "blue"),
    name = "Datos"
  ) %>%
  add_markers(
    data = df_serie_gmm[df_serie_gmm$tipo == "Anomalia", ],
    x = ~indice,
    y = ~valor,
    marker = list(color = "red", size = 7),
    name = "Anomalías GMM"
  ) %>%
  layout(
    title = "Datos con posibles anomalías detectadas por GMM",
    xaxis = list(title = "Índice"),
    yaxis = list(title = "Valor estandarizado")
  )

# ============================================================
# 12. GRÁFICO TIPO SERIE - LOF
# ============================================================

df_serie_lof <- data.frame(
  indice = 1:length(variable_visual),
  valor = as.numeric(variable_visual),
  tipo = anomalia_lof
)

plot_ly() %>%
  add_lines(
    data = df_serie_lof,
    x = ~indice,
    y = ~valor,
    line = list(color = "blue"),
    name = "Datos"
  ) %>%
  add_markers(
    data = df_serie_lof[df_serie_lof$tipo == "Anomalia", ],
    x = ~indice,
    y = ~valor,
    marker = list(color = "red", size = 7),
    name = "Anomalías LOF"
  ) %>%
  layout(
    title = "Datos con posibles anomalías detectadas por LOF",
    xaxis = list(title = "Índice"),
    yaxis = list(title = "Valor estandarizado")
  )

# ============================================================
# 13. COMPARACIÓN GMM VS LOF
# ============================================================

confusionMatrix(
  data = anomalia_gmm,
  reference = y_real,
  positive = "Anomalia"
)

confusionMatrix(
  data = anomalia_lof,
  reference = y_real,
  positive = "Anomalia"
)

#ROC GMM
library(pROC)

roc_gmm <- roc(
  y_real,
  densidad_gmm
)

plot(roc_gmm, col = "blue")
auc(roc_gmm)

#ROC LOF
roc_lof <- roc(
  y_real,
  lof_score
)

plot(roc_lof, col = "red", add = TRUE)

auc(roc_lof)

#COMPARACIÓN LOF ROC 
plot(
  roc_gmm,
  col = "blue",
  main = "ROC GMM vs LOF"
)

plot(
  roc_lof,
  col = "red",
  add = TRUE
)

legend(
  "bottomright",
  legend = c("GMM", "LOF"),
  col = c("blue", "red"),
  lwd = 2
)
# ============================================================
# 14. MODELO COMBINADO GMM + LOF
# ============================================================

df_vis$Ensamble <- ifelse(
  df_vis$GMM == "Anomalia" & df_vis$LOF == "Anomalia",
  "Anomalia_confirmada",
  "Normal_o_dudosa"
)

df_vis$Ensamble <- as.factor(df_vis$Ensamble)

table(df_vis$Ensamble)

# ============================================================
# 15. VISUALIZACIÓN DEL ENSAMBLE
# ============================================================

plot_ly(
  df_vis,
  x = ~PC1,
  y = ~PC2,
  color = ~Ensamble,
  type = "scatter",
  mode = "markers",
  text = ~paste(
    "Real:", Real,
    "<br>GMM:", GMM,
    "<br>LOF:", LOF,
    "<br>Ensamble:", Ensamble
  )
) %>%
  layout(
    title = "Anomalías confirmadas por GMM + LOF",
    xaxis = list(title = "Componente Principal 1"),
    yaxis = list(title = "Componente Principal 2")
  )