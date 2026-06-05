# =============================================================================
# PROYECTO: Estimación de humedad del suelo - Parcela de zanahoria, Bogotá
# Fechas de medición: 2022-11-29 | 2023-01-20 | 2023-01-31
# =============================================================================

setwd("C:/ProgramacionSIG2/valramirezlo2/Notebooks/proyecto")

# =============================================================================
# PARTE 1: LIMPIEZA DE DATOS
# =============================================================================

# 1. Intalar librerías 

library(tidyverse)
library(sf)
library(outliers)
library(ggplot2)
library(patchwork)

# 2. Cargar datos
fecha1 <- read.csv("Nodos_zanahoria_entrada_1.csv", sep = ";", dec = ".")
fecha2 <- read.csv("Nodos_zanahoria_entrada_2.csv", sep = ";", dec = ".")
fecha3 <- read.csv("Nodos_zanahoria_entrada_3.csv", sep = ";", dec = ".")

#Añadir columna de fecha y período para identificar cada medición
fecha1$fecha <- as.Date("2022-11-29"); fecha1$periodo <- "P1_Nov22"
fecha2$fecha <- as.Date("2023-01-20"); fecha2$periodo <- "P2_Ene20"
fecha3$fecha <- as.Date("2023-01-31"); fecha3$periodo <- "P3_Ene31"

# Unir los tres períodos en un solo dataframe
datos <- bind_rows(fecha1, fecha2, fecha3)

cat("=== ESTRUCTURA GENERAL ===\n")
cat("Filas:", nrow(datos), "| Columnas:", ncol(datos), "\n\n")

#3. Revisión de valores faltantes (NA)
na_resumen <- datos %>%
  summarise(across(everything(), ~sum(is.na(.)))) %>%
  pivot_longer(everything(), names_to = "Variable", values_to = "NAs")
print(na_resumen)
# Si hay NAs en H (humedad), se imputan con la mediana del período correspondiente

datos <- datos %>%
  group_by(periodo) %>%
  mutate(H = ifelse(is.na(H), median(H, na.rm = TRUE), H)) %>%
  ungroup()

#4. Revisión de rangos esperados

#Rangos razonables para cada variable en campo
rangos_esperados <- list(
  H = c(0,100), #Humedad columétrica (%)
  T = c(5,40),  #Temperatura del suelo (°C)
  pH = c(4,9),  #pH del suelo
  CE = c(0,300),#Conductividad eléctrica (µS/cm)
  N = c(0,20),  #Nitrógeno (mg/kg)
  P = c(0,20),  #Fósforo (mg/kg)
  K = c(0,30)   #Potasio (mg/kg)
)
cat("\n=== VERIFICACION DE RANGOS ===\n")
for (var in names(rangos_esperados)) {
  fuera <- datos %>%
    filter(.data[[var]] < rangos_esperados[[var]][1] |
             .data[[var]] > rangos_esperados[[var]][2]) %>%
    select(Nodo, periodo, all_of(var))
  if (nrow(fuera) > 0) {
    cat("FUERA DE RANGO en", var, ":\n"); print(fuera)
  } else {
    cat("OK", var, "\n")
  }
}

# 5. Detección de outliers con test de Grubbs
cat("\n=== DETECCIÓN DE OUTLIERS (Test de Grubbs, α = 0.05) ===\n")
variables_analizar <- c("H", "T", "CE", "pH")
outliers_detectados <- data.frame()
for (var in variables_analizar) {
  for (per in unique(datos$periodo)) {
    valores <- datos %>% filter(periodo == per) %>% pull(!!sym(var)) %>% na.omit()
    if (length(valores) >= 6) {
      test <- grubbs.test(valores)
      if (test$p.value < 0.05) {
        cat("Outlier en", var, "-", per, "| p =", round(test$p.value, 4), "\n")
        #Identificar el nodo sospechoso
        nodo_out <- datos %>%
          filter(periodo == per) %>%
          mutate(zscore = abs(scale(.data[[var]]))) %>%
          filter(zscore == max(zscore, na.rm = TRUE)) %>%
          select(Nodo, periodo, all_of(var))
        outliers_detectados <- bind_rows(outliers_detectados, nodo_out)
      } else {
        cat("OK", var, "-", per, "\n")
      }
    }
  }
}

# 6. Trtamiento de outliers 
# Reemplazar outlier con mediana del período

if (nrow(outliers_detectados) > 0) {  # Grubbs necesita al menos 6 obs
  for (i in seq_len(nrow(outliers_detectados))) {
    nodo_i <- outliers_detectados$Nodo[i]
    per_i  <- outliers_detectados$periodo[i]
    var_i  <- names(outliers_detectados)[3]
    mediana <- median(datos[[var_i]][datos$periodo == per_i], na.rm = TRUE)
    datos[[var_i]][datos$Nodo == nodo_i & datos$periodo == per_i] <- mediana
    cat("Nodo", nodo_i, per_i, "->", var_i, "=", mediana, "\n")
  }
}

# 7. Revisión de duplicados espaciales
duplicados <- datos %>% group_by(X, Y, periodo) %>% filter(n() > 1)
if (nrow(duplicados) > 0) { print(duplicados) } else { cat("Sin duplicados\n") }

# 8. Conversión a objeto esapcial (32618)
datos_sf <- st_as_sf(datos, coords = c("X", "Y"), crs = 32618)

# 9. Estadísticas descriptivas post-limpieza
resumen_H <- datos %>%
  group_by(periodo, fecha) %>%
  summarise(n = n(), min_H = min(H), media_H = round(mean(H),2),
            max_H = max(H), sd_H = round(sd(H),2), .groups = "drop")
print(resumen_H)

# 10. Exportar datos limpios 
write.csv(datos, "datos_limpios.csv", row.names = FALSE)
st_write(datos_sf, "datos_limpios.gpkg", layer = "nodos_zanahoria",
         delete_layer = TRUE, quiet = TRUE)
cat("Datos limpios exportados\n")

# =============================================================================
# PARTE 2: NORMALIZACION
# =============================================================================

#1. Cargar datos limpios 
datos      <- read.csv("datos_limpios.csv")
datos$fecha   <- as.Date(datos$fecha)
datos$periodo <- as.factor(datos$periodo)


# Variables predictoras que entrarán al modelo
# H es la variable OBJETIVO, no se normaliza aquí
vars_predictoras <- c("T", "pH", "CE", "N", "P", "K")

#2. Diagnóstico de distribuciones PRE-normalización
cat("=== ESTADÍSTICAS PRE-NORMALIZACIÓN ===\n")
datos %>%
  select(all_of(vars_predictoras)) %>%
  summary() %>%
  print()

#3. Elección del método de normalización 
# Se usan DOS métodos según la distribución de cada variable:
#Método 1. 

## MÉTODO 1:
# Min-Max Scaling → lleva valores al rango [0, 1]
# Útil cuando la distribución NO es normal (CE, N, P, K)
# Fórmula: x_norm = (x - min) / (max - min)

## MÉTODO 2:
# Z-score (Estandarización) → media=0, sd=1
# Útil cuando la distribución es aproximadamente normal (T, pH)
# Fórmula: z = (x - media) / sd

# Método Min-Max Scaling
min_max <- function(x) (x - min(x, na.rm=T)) / (max(x, na.rm=T) - min(x, na.rm=T))
#Método Z-score (Estandarización)
z_score <- function(x) (x - mean(x, na.rm=T)) / sd(x, na.rm=T)

# 4. Evaluar normalidad con Shapiro-Wilk
cat("\n=== SHAPIRO-WILK ===\n")
metodo_asignado <- c()
for (var in vars_predictoras) {
  sw     <- shapiro.test(datos[[var]])
  normal <- sw$p.value >= 0.05
  metodo <- ifelse(normal, "Z-score", "Min-Max")
  metodo_asignado[var] <- metodo
  cat(sprintf("%-4s | p = %.4f | %s -> %s\n", var, sw$p.value,
              ifelse(normal, "Normal", "No normal"), metodo))
}

# 6. Aplicar normalización según resultado de Shapiro

datos_norm  <- datos

# Guardar parámetros de normalización (necesarios para desnormalizar después)
params_norm <- list()
for (var in vars_predictoras) {
  if (metodo_asignado[var] == "Z-score") {
    m <- mean(datos[[var]], na.rm=T); s <- sd(datos[[var]], na.rm=T)
    datos_norm[[paste0(var,"_norm")]] <- z_score(datos[[var]])
    params_norm[[var]] <- list(metodo="zscore", media=m, sd=s)
  } else {
    mn <- min(datos[[var]], na.rm=T); mx <- max(datos[[var]], na.rm=T)
    datos_norm[[paste0(var,"_norm")]] <- min_max(datos[[var]])
    params_norm[[var]] <- list(metodo="minmax", min=mn, max=mx)
  }
}

#7. Normalizar también la variable objetivo H
# H se normaliza por separado con Min-Max para el análisis exploratorio
# se usa en su escala original (%) como variable respuesta en el modelo

h_min <- min(datos$H, na.rm=T)
h_max <- max(datos$H, na.rm=T)
datos_norm$H_norm <- min_max(datos$H)
params_norm[["H"]] <- list(metodo="minmax", min=h_min, max=h_max)
cat(sprintf("H -> Min-Max | min=%.2f%% | max=%.2f%%\n", h_min, h_max))

# 8. Verificación de rangos post-normalización

cat("\n=== VERIFICACIÓN POST-NORMALIZACIÓN ===\n")
vars_norm <- paste0(vars_predictoras, "_norm")

resumen_norm <- datos_norm %>%
  select(all_of(vars_norm), H_norm) %>%
  summarise(across(everything(), list(
    min  = ~round(min(., na.rm = TRUE), 4),
    max  = ~round(max(., na.rm = TRUE), 4),
    mean = ~round(mean(., na.rm = TRUE), 4),
    sd   = ~round(sd(., na.rm = TRUE), 4)
  ))) %>%
  pivot_longer(everything(),
               names_to  = c("variable", "stat"),
               names_sep = "_(?=[^_]+$)") %>%
  pivot_wider(names_from = stat, values_from = value)

print(resumen_norm)

#9. Visualización: distribución antes y desupés
plots_antes  <- list()
plots_despues <- list()

for (var in vars_predictoras) {
  var_n <- paste0(var, "_norm")
  
  p1 <- ggplot(datos_norm, aes(x = .data[[var]])) +
    geom_histogram(fill = "#e07b39", color = "white", bins = 15) +
    labs(title = paste("ANTES:", var), x = var, y = "Frecuencia") +
    theme_minimal(base_size = 9)
  
  p2 <- ggplot(datos_norm, aes(x = .data[[var_n]])) +
    geom_histogram(fill = "#2d6a9f", color = "white", bins = 15) +
    labs(title = paste("DESPUÉS:", var_n),
         x = ifelse(metodo_asignado[var] == "Z-score",
                    "z-score", "[0-1]"),
         y = "Frecuencia") +
    theme_minimal(base_size = 9)
  
  plots_antes[[var]]   <- p1
  plots_despues[[var]] <- p2
}

# Combinar con patchwork
combinado <- wrap_plots(c(plots_antes, plots_despues), ncol = 6) +
  plot_annotation(
    title    = "Distribuciones antes y después de la normalización",
    subtitle = "Fila superior: valores originales | Fila inferior: valores normalizados",
    theme    = theme(plot.title = element_text(face = "bold", size = 13))
  )
print(combinado)

#Guardar
ggsave("resultados/distribucion_normalizacion.png", combinado,
       width = 16, height = 6, dpi = 150)
cat("\n→ Gráfico guardado: distribucion_normalizacion.png\n")

# 10. Guardar parámetros de normalización (para desnormalizar después)
saveRDS(params_norm, "resultados/params_normalizacion.rds")
cat("→ Parámetros guardados: params_normalizacion.rds\n")

# =============================================================================
# PARTE 3: ANALISIS EXPLORATORIO (EDA)
# =============================================================================

# 1. Llamar librerías 
library(corrplot)
library(ggpubr)
library(GGally)
library(car)

#2. Cargar datos
datos      <- read.csv("datos_limpios.csv")
datos_norm <- read.csv("resultados/datos_normalizados.csv")
datos$fecha   <- as.Date(datos$fecha)
datos$periodo <- as.factor(datos$periodo)

vars_predictoras <- c("T", "pH", "CE", "N", "P", "K")
vars_modelo      <- c("H", "T", "pH", "CE", "N", "P", "K")

# 3. BLOQUE A: DISTRIBUCIONES Y ESTADÍSTICAS DESCRIPTIVAS

# Boxplots de H (humedad) por períod
p_box <- ggplot(datos, aes(x=periodo, y=H, fill=periodo)) +
  geom_boxplot(alpha=0.7) + geom_jitter(width=0.15, alpha=0.4, size=1.5) +
  scale_fill_manual(values=c("#e07b39","#2d6a9f","#6ab04c")) +
  labs(title="Humedad por periodo", x="Periodo", y="H (%)") +
  theme_minimal() + theme(legend.position="none")
ggsave("resultados/eda_01_boxplot_humedad.png", p_box, width=8, height=5, dpi=150)

# Histogramas de todas las variables
plots_hist <- list()
for (var in vars_modelo) {
  plots_hist[[var]] <- ggplot(datos, aes(x=.data[[var]], fill=periodo)) +
    geom_histogram(bins=12, alpha=0.7, color="white", position="identity") +
    scale_fill_manual(values=c("#e07b39","#2d6a9f","#6ab04c")) +
    labs(title=var) + theme_minimal(base_size=9) +
    theme(legend.position="none")
}

#Guardar 
ggsave("resultados/eda_02_histogramas.png",
       wrap_plots(plots_hist, ncol=4), width=14, height=8, dpi=150)
cat("Graficos de distribucion guardados\n")

# 4. BLOQUE B:CORRELACIONES CON LA VARIABLE OBJETIVO (H)

#Correlación con la variable objetivo (H)
cat("\n=== CORRELACIONES CON H ===\n")
resultados_cor <- data.frame(Variable=vars_predictoras,
                             Pearson_r=NA, Pearson_p=NA)
for (i in seq_along(vars_predictoras)) {
  pc <- cor.test(datos$H, datos[[vars_predictoras[i]]], method="pearson")
  resultados_cor$Pearson_r[i] <- round(pc$estimate, 3)
  resultados_cor$Pearson_p[i] <- round(pc$p.value, 4)
}
resultados_cor <- resultados_cor %>%
  mutate(
    Fuerza = case_when(
      abs(Pearson_r) >= 0.7 ~ "Fuerte",
      abs(Pearson_r) >= 0.4 ~ "Moderada",
      abs(Pearson_r) >= 0.2 ~ "Debil",
      TRUE ~ "Muy debil"
    ),
    Significativa = ifelse(Pearson_p < 0.05, "Si", "No"),
    Decision = case_when(
      abs(Pearson_r) >= 0.4 & Pearson_p < 0.05 ~ "MANTENER",
      abs(Pearson_r) >= 0.2 & Pearson_p < 0.05 ~ "REVISAR",
      TRUE ~ "EXCLUIR"
    )
  )
print(resultados_cor)

# Gráficos de dispersiones H vs cada variable
scatter_plots <- list()
for (var in vars_predictoras) {
  scatter_plots[[var]] <- ggscatter(datos, x=var, y="H",
    color="periodo", palette=c("#e07b39","#2d6a9f","#6ab04c"),
    add="reg.line", cor.coef=TRUE, cor.method="pearson",
    size=2, alpha=0.7) +
    labs(title=paste("H vs", var)) + theme_minimal(base_size=9) +
    theme(legend.position="none")
}
ggsave("resultados/eda_03_dispersiones_H.png",
       wrap_plots(scatter_plots, ncol=3), width=14, height=9, dpi=150)

# 5. BLOQUE C: MATRIZ DE CORRELACIÓN Y MULTICOLINEALIDAD

#Matriz de correlación completa (Pearson)
mat_cor <- cor(datos[, vars_modelo], use="complete.obs", method="pearson")
png("resultados/eda_04_matriz_correlacion.png", width=900, height=800, res=120)
corrplot(mat_cor, method="color", type="upper", order="hclust",
         addCoef.col="black", number.cex=0.75,
         col=colorRampPalette(c("#d4281e","white","#1a6b9a"))(200),
         title="Matriz de correlacion", mar=c(0,0,2,0))
dev.off()

#Detección de multicolinealidad con VIF
# VIF > 10 → multicolinealidad grave (variable a eliminar)
# VIF 5-10 → multicolinealidad moderada (revisar)
# VIF < 5  → aceptable

cat("\n=== FACTOR DE INFLACIÓN DE VARIANZA (VIF) ===\n")

# Modelo lineal auxiliar solo para calcular VIF
modelo_vif  <- lm(H ~ T + pH + CE + N + P + K, data=datos)
vif_valores <- vif(modelo_vif)
vif_df <- data.frame(
  Variable = names(vif_valores),
  VIF      = round(vif_valores, 3),
  Estado   = case_when(
    vif_valores > 10 ~ "Grave",
    vif_valores > 5  ~ "Moderado",
    TRUE             ~ "Aceptable"
  )
)
print(vif_df)

# 6. BLOQUE D: ANÁLISIS ESPACIAL EXPLORATORIO
p_espacial <- ggplot(datos, aes(x=X, y=Y, color=H, size=H)) +
  geom_point(alpha=0.85) +
  scale_color_gradient2(low="#d4a017", mid="#6ab04c", high="#1a6b9a",
                        midpoint=median(datos$H), name="H (%)") +
  scale_size_continuous(range=c(2,7), guide="none") +
  facet_wrap(~periodo, ncol=3) +
  labs(title="Distribucion espacial de H") + theme_minimal()
ggsave("resultados/eda_05_mapa_espacial_H.png", p_espacial, width=14, height=5, dpi=150)

# Evolución temporal de H (promedio por período)
evolucion <- datos %>%
  group_by(fecha, periodo) %>%
  summarise(media_H=mean(H), sd_H=sd(H), .groups="drop")
p_tiempo <- ggplot(evolucion, aes(x=fecha, y=media_H)) +
  geom_ribbon(aes(ymin=media_H-sd_H, ymax=media_H+sd_H), fill="#2d6a9f", alpha=0.2) +
  geom_line(color="#2d6a9f", linewidth=1.2) +
  geom_point(aes(fill=periodo), shape=21, size=4, color="white") +
  scale_fill_manual(values=c("#e07b39","#2d6a9f","#6ab04c")) +
  labs(title="Evolucion temporal de H", x="Fecha", y="H promedio (%)") +
  theme_minimal()
ggsave("resultados/eda_06_evolucion_temporal.png", p_tiempo, width=9, height=5, dpi=150)
cat("EDA completado\n")

# =============================================================================
# PARTE 4: PROCESAMIENTO SENTINEL-1 EN GEE
# =============================================================================

# 1. Librerías 

library(rgee)
library(reticulate)

# 2. Inicializar GEE
ee_Authenticate()
ee_Initialize(drive = TRUE)
googledrive::drive_auth()
cat("=== GEE INICIALIZADO ===\n\n")

# 3. Cargar nodos
datos    <- read.csv("datos_limpios.csv")

# 4.Crear SF con CRS correcto (tus coordenadas están en metros, EPSG 3116)
nodos_sf_original <- st_as_sf(datos %>% distinct(Nodo, X, Y),
                              coords = c("X", "Y"),
                              crs    = 32618)

# 5. Reproyectar a a WGS84 para GEE
nodos_wgs84 <- st_transform(nodos_sf_original, crs = 4326)
coords      <- st_coordinates(nodos_wgs84)

# 6. Definir área de estudio
bbox <- st_bbox(nodos_wgs84)
area_estudio <- ee$Geometry$Rectangle(
  coords   = list(bbox["xmin"]-0.005, bbox["ymin"]-0.005,
                  bbox["xmax"]+0.005, bbox["ymax"]+0.005),
  proj     = "EPSG:4326",
  geodesic = FALSE
)

# 5. Convertir nodos a FeatureCollection de GEE
nodos_ee <- lapply(seq_len(nrow(nodos_wgs84)), function(i) {
  ee$Feature(ee$Geometry$Point(c(coords[i,1], coords[i,2])),
             list(Nodo = nodos_wgs84$Nodo[i]))
})
nodos_fc <- ee$FeatureCollection(nodos_ee)
cat("FeatureCollection creado con", nrow(nodos_wgs84), "puntos\n\n")

# 6. Definir ventanas temporales para cada período
fechas <- list(
  list(periodo="P1_Nov22", fecha_campo="2022-11-29",
       inicio="2022-11-23", fin="2022-12-05"),
  list(periodo="P2_Ene20", fecha_campo="2023-01-20",
       inicio="2023-01-14", fin="2023-01-26"),
  list(periodo="P3_Ene31", fecha_campo="2023-01-31",
       inicio="2023-01-25", fin="2023-02-06")
)
## 7. FUNCIONES DE PREPROCESAMIENTO 

# FUNCIÓN 1: Filtro de speckl Lee (5x5)
#Reducir el ruido granular propio del radar SAR

aplicar_filtro_lee <- function(imagen) {
  kernel         <- ee$Kernel$square(radius=2, units="pixels", normalize=TRUE)
  media_local    <- imagen$reduceNeighborhood(ee$Reducer$mean(), kernel)
  varianza_local <- imagen$reduceNeighborhood(ee$Reducer$variance(), kernel)
  varianza_ruido <- varianza_local$reduce(ee$Reducer$mean())
  peso <- (varianza_local$subtract(varianza_ruido)
           $divide(varianza_local$add(varianza_ruido))
           $max(ee$Image(0))$min(ee$Image(1)))
  imagen_filtrada <- media_local$add(peso$multiply(imagen$subtract(media_local)))
  return(imagen_filtrada$rename(imagen$bandNames()))
}

# Extraer valor SAR del centroide de la parcela por período
centroide <- ee$Geometry$Point(c(mean(coords[,1]), mean(coords[,2])))
cat("Centroide:", mean(coords[,1]), mean(coords[,2]), "\n")

resultados_sar <- data.frame(
  periodo     = character(),
  fecha_img   = character(),
  VV_dB       = numeric(),
  VH_dB       = numeric(),
  ratio_VV_VH = numeric()
)

# 8. Procesamiento por período y exportación
for (f in fechas) {
  cat(sprintf("Procesando %s...\n", f$periodo))
  
  s1_col <- (ee$ImageCollection("COPERNICUS/S1_GRD")
             $filterBounds(centroide)
             $filterDate(f$inicio, f$fin)
             $filter(ee$Filter$eq("instrumentMode", "IW"))
             $filter(ee$Filter$eq("orbitProperties_pass", "DESCENDING"))
             $filter(ee$Filter$listContains("transmitterReceiverPolarisation", "VV"))
             $filter(ee$Filter$listContains("transmitterReceiverPolarisation", "VH"))
             $select(c("VV", "VH"))
  )
  
  n_imgs <- s1_col$size()$getInfo()
  if (n_imgs == 0) { cat("  Sin imagenes\n\n"); next }
  
  fecha_ms  <- as.numeric(as.POSIXct(f$fecha_campo, tz="UTC")) * 1000
  img_base  <- (s1_col
                $map(function(img) img$set("diff", img$date()$millis()$subtract(fecha_ms)$abs()))
                $sort("diff")
                $first()
  )
  fecha_img <- img_base$date()$format("YYYY-MM-dd")$getInfo()
  
  area_buf  <- centroide$buffer(200)
  valor_raw <- img_base$reduceRegion(
    reducer   = ee$Reducer$mean(),
    geometry  = area_buf,
    scale     = 10,
    maxPixels = 1e9
  )$getInfo()
  
  # Los valores YA están en dB (negativos), usar directamente
  VV_dB <- as.numeric(valor_raw$VV)
  VH_dB <- as.numeric(valor_raw$VH)
  ratio <- VV_dB - VH_dB
  
  cat(sprintf("  -> Imagen: %s | VV=%.3f dB | VH=%.3f dB | ratio=%.3f\n",
              fecha_img, VV_dB, VH_dB, ratio))
  
  resultados_sar <- bind_rows(resultados_sar, data.frame(
    periodo     = f$periodo,
    fecha_img   = fecha_img,
    VV_dB       = VV_dB,
    VH_dB       = VH_dB,
    ratio_VV_VH = ratio
  ))
}

cat("\n=== VALORES SAR POR PERÍODO ===\n")
print(resultados_sar)

# 9.Unir con datos in situ
datos_completos <- datos %>%
  left_join(resultados_sar, by = "periodo")

cat("\nNAs en VV:", sum(is.na(datos_completos$VV_dB)), "\n")
cat("Filas totales:", nrow(datos_completos), "\n")

# 10. Exportar
write.csv(datos_completos, "resultados/datos_modelo_completo.csv", row.names = FALSE)
cat("Dataset completo exportado\n")

# =============================================================================
# PARTE 5: MODELO RANDOM FOREST
# =============================================================================
# 1. Librerías
#install.packages("randomForest") # solo primera vez
library(randomForest)
library(caret)

# 2. Cargar dataset completo
datos_completos <- read.csv("resultados/datos_modelo_completo.csv")
datos_completos$periodo <- as.factor(datos_completos$periodo)

cat("=== DATASET CARGADO ===\n")
cat("Filas:", nrow(datos_completos), "\n")
cat("NAs en variables clave:\n")
print(colSums(is.na(datos_completos[, c("H","T","pH","CE","VV_dB","VH_dB","ratio_VV_VH")])))

# 3. Definir variables
# Excluimos N, P, K por multicolinealidad grave detectada en el Paso 3 (VIF > 30)
vars_modelo  <- c("T", "pH", "CE", "VV_dB", "VH_dB", "ratio_VV_VH")
var_objetivo <- "H"

df_modelo <- datos_completos %>%
  select(all_of(c(var_objetivo, vars_modelo, "Nodo", "periodo"))) %>%
  na.omit()

cat("\nObservaciones para el modelo:", nrow(df_modelo), "\n")
cat("Variables predictoras:", paste(vars_modelo, collapse=", "), "\n\n")

# 4. División train/test 80/20
set.seed(42)
idx_train <- createDataPartition(df_modelo$H, p=0.80, list=FALSE)
train_set <- df_modelo[idx_train, ]
test_set  <- df_modelo[-idx_train, ]

cat("=== DIVISIÓN TRAIN/TEST ===\n")
cat("Train:", nrow(train_set), "obs |", "Test:", nrow(test_set), "obs\n\n")

# 5. Entrenamiento modelo RF completo (con SAR)
# ntree=500: número de árboles - más árboles = más estable
# mtry=2: variables consideradas en cada división (floor(6/3)=2, default regresión)
# importance=TRUE: necesario para calcular importancia de variables en Paso 7

cat("=== ENTRENANDO MODELO RF CON SAR ===\n")
set.seed(42)
modelo_rf <- randomForest(
  H ~ T + pH + CE + VV_dB + VH_dB + ratio_VV_VH,
  data        = train_set,
  ntree       = 500,
  mtry        = 2,
  importance  = TRUE,
  keep.forest = TRUE
)
print(modelo_rf)

# 6. Entrenamiento modelo RF sin SAR (solo variables in situ)
# Para comparar el aporte real de Sentinel-1 al modelo

cat("\n=== ENTRENANDO MODELO RF SIN SAR ===\n")
set.seed(42)
modelo_rf_sinSAR <- randomForest(
  H ~ T + pH + CE,
  data        = train_set,
  ntree       = 500,
  mtry        = 1,
  importance  = TRUE,
  keep.forest = TRUE
)
print(modelo_rf_sinSAR)

# 7. Predicciones en test set
pred_conSAR  <- predict(modelo_rf,        newdata=test_set)
pred_sinSAR  <- predict(modelo_rf_sinSAR, newdata=test_set)

# 8. Métricas de evaluación
calcular_metricas <- function(real, pred, nombre) {
  SS_res <- sum((real - pred)^2)
  SS_tot <- sum((real - mean(real))^2)
  R2   <- 1 - (SS_res / SS_tot)
  RMSE <- sqrt(mean((real - pred)^2))
  MAE  <- mean(abs(real - pred))
  cat(sprintf("\n--- %s ---\n", nombre))
  cat(sprintf("R²   = %.4f\n", R2))
  cat(sprintf("RMSE = %.4f %%\n", RMSE))
  cat(sprintf("MAE  = %.4f %%\n", MAE))
  return(data.frame(Modelo=nombre, R2=round(R2,4),
                    RMSE=round(RMSE,4), MAE=round(MAE,4)))
}

cat("\n=== MÉTRICAS EN TEST SET ===")
m1 <- calcular_metricas(test_set$H, pred_conSAR,  "Con SAR (T+pH+CE+VV+VH+ratio)")
m2 <- calcular_metricas(test_set$H, pred_sinSAR,  "Sin SAR (T+pH+CE)")

# Tabla comparativa
cat("\n=== TABLA COMPARATIVA ===\n")
comparacion <- bind_rows(m1, m2)
print(comparacion)

cat(sprintf("\nAporte del SAR: R² %+.4f | RMSE %+.4f%%\n",
            m1$R2 - m2$R2,
            m1$RMSE - m2$RMSE))
cat(ifelse(m1$R2 > m2$R2,
           "-> Sentinel-1 MEJORA el modelo\n",
           "-> Sentinel-1 NO mejora el modelo (limitacion de escala)\n"))

# 9. Validacion cruzada LOO por periodo
# Mas rigurosa para datos temporales: predice un periodo con los otros dos

cat("\n=== VALIDACIÓN LOO POR PERÍODO ===\n")
periodos <- unique(df_modelo$periodo)
resultados_loo <- data.frame()

for (p in periodos) {
  train_loo <- df_modelo %>% filter(periodo != p)
  test_loo  <- df_modelo %>% filter(periodo == p)
  
  set.seed(42)
  rf_loo <- randomForest(
    H ~ T + pH + CE + VV_dB + VH_dB + ratio_VV_VH,
    data=train_loo, ntree=500, mtry=2
  )
  pred_loo <- predict(rf_loo, newdata=test_loo)
  r2_loo   <- 1 - sum((test_loo$H - pred_loo)^2) /
    sum((test_loo$H - mean(test_loo$H))^2)
  rmse_loo <- sqrt(mean((test_loo$H - pred_loo)^2))
  
  cat(sprintf("  Período %s | R²=%.3f | RMSE=%.3f%%\n", p, r2_loo, rmse_loo))
  resultados_loo <- bind_rows(resultados_loo, data.frame(
    periodo=as.character(p), R2=round(r2_loo,4), RMSE=round(rmse_loo,4)
  ))
}
cat(sprintf("\nLOO promedio: R²=%.4f | RMSE=%.4f%%\n",
            mean(resultados_loo$R2), mean(resultados_loo$RMSE)))

# 10. Importancia de variables
cat("\n=== IMPORTANCIA DE VARIABLES (modelo con SAR) ===\n")
importancia <- importance(modelo_rf)
imp_df <- data.frame(
  Variable      = rownames(importancia),
  IncMSE        = round(importancia[, "%IncMSE"], 3),
  IncNodePurity = round(importancia[, "IncNodePurity"], 3)
) %>% arrange(desc(IncMSE))
print(imp_df)
cat("\nVariables con %IncMSE < 0: candidatas a eliminar en iteracion\n")

# 11. Visualizaciones

# Dataframe unificado para grafico comparativo
pred_df <- data.frame(
  H_real  = rep(test_set$H, 2),
  H_pred  = c(pred_conSAR, pred_sinSAR),
  periodo = rep(as.character(test_set$periodo), 2),
  Modelo  = c(rep("Con SAR", nrow(test_set)), rep("Sin SAR", nrow(test_set)))
)

# Grafico 1: Real vs Predicho (comparativo)
p_comp <- ggplot(pred_df, aes(x=H_real, y=H_pred, color=periodo)) +
  geom_point(size=2.5, alpha=0.8) +
  geom_abline(intercept=0, slope=1, linetype="dashed", color="black") +
  scale_color_manual(values=c("#e07b39","#2d6a9f","#6ab04c")) +
  facet_wrap(~Modelo, ncol=2) +
  labs(title="Real vs Predicho: Con SAR vs Sin SAR",
       subtitle="Línea discontinua: predicción perfecta",
       x="H real (%)", y="H predicha (%)", color="Período") +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold"),
        strip.text=element_text(face="bold"))

# Grafico 2: Importancia de variables
p_imp <- ggplot(imp_df, aes(x=reorder(Variable, IncMSE),
                            y=IncMSE, fill=IncMSE > 0)) +
  geom_bar(stat="identity") +
  coord_flip() +
  scale_fill_manual(values=c("#d4281e","#2d6a9f"), guide="none") +
  labs(title="Importancia de variables (%IncMSE)",
       subtitle="Azul: contribuye | Rojo: no contribuye",
       x="Variable", y="% Incremento en MSE") +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold"))

# Grafico 3: Residuales
residuales_df <- data.frame(
  H_pred   = pred_conSAR,
  residual = test_set$H - pred_conSAR,
  periodo  = as.character(test_set$periodo)
)
p_res <- ggplot(residuales_df, aes(x=H_pred, y=residual, color=periodo)) +
  geom_point(size=2.5, alpha=0.8) +
  geom_hline(yintercept=0, linetype="dashed", color="black") +
  scale_color_manual(values=c("#e07b39","#2d6a9f","#6ab04c")) +
  labs(title="Residuales del modelo (con SAR)",
       subtitle="Distribución aleatoria alrededor de 0 = buen ajuste",
       x="H predicha (%)", y="Residual", color="Período") +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold"))

# Grafico 4: Convergencia ntree
p_ntree <- data.frame(ntree=1:500, MSE=modelo_rf$mse) %>%
  ggplot(aes(x=ntree, y=MSE)) +
  geom_line(color="#2d6a9f", linewidth=0.8) +
  labs(title="Convergencia del modelo (MSE vs ntree)",
       x="Número de árboles", y="MSE") +
  theme_minimal(base_size=11) +
  theme(plot.title=element_text(face="bold"))

# Guardar graficos
ggsave("resultados/rf_01_real_vs_predicho.png",   p_comp,  width=12, height=5, dpi=150)
ggsave("resultados/rf_02_importancia.png",         p_imp,   width=8,  height=5, dpi=150)
ggsave("resultados/rf_03_residuales.png",          p_res,   width=8,  height=5, dpi=150)
ggsave("resultados/rf_04_convergencia.png",        p_ntree, width=8,  height=5, dpi=150)
cat("Graficos guardados en resultados/\n")

# 12. Exportar resultados
write.csv(comparacion,    "resultados/rf_comparacion_modelos.csv",  row.names=FALSE)
write.csv(imp_df,         "resultados/rf_importancia_variables.csv", row.names=FALSE)
write.csv(resultados_loo, "resultados/rf_validacion_loo.csv",        row.names=FALSE)
saveRDS(modelo_rf,        "resultados/modelo_rf.rds")

cat("\n=== RESUMEN FINAL PASO 5 ===\n")
cat(sprintf("Modelo CON SAR  -> R²=%.4f | RMSE=%.4f%%\n", m1$R2, m1$RMSE))
cat(sprintf("Modelo SIN SAR  -> R²=%.4f | RMSE=%.4f%%\n", m2$R2, m2$RMSE))
cat(sprintf("LOO promedio    -> R²=%.4f | RMSE=%.4f%%\n",
            mean(resultados_loo$R2), mean(resultados_loo$RMSE)))
cat(sprintf("Variable más importante: %s\n", imp_df$Variable[1]))
cat("\n=============================================================\n")
cat("PASO 5 COMPLETADO\n")
cat("=============================================================\n")

